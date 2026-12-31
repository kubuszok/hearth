package hearth.untyped

import hearth.MacroCommons
import hearth.fp.data.*
import scala.collection.immutable.ListMap

trait UntypedTypes { this: MacroCommons =>

  /** Platform-specific untyped type representation (`c.Type` in 2, `quotes.TypeRepr` in 3).
    *
    * Typed [[Type]] and [[UntypedType]] exist because some macro operations do not require the full knowledge about the
    * type (because they operate on Symbols, and we would have to convert from the typed representation to Symbols to
    * use them), and some require the full knowledge about the type (because e.g. type parameters from the class have to
    * be applied to its methods and their arguments/returned values).
    *
    * The implementation will use the right underlying representation to perform the operations, and where possible
    * convert between typed and untyped representations, but the distinction would be useful in cases where some
    * operations are available to only one of them. Then the user could convert between them in the context where the
    * missing information is available.
    *
    * Note that existential type [[??]], is not an [[UntypedType]] - it's a typed representation, where the macro during
    * **its execution** would know the exact type BUT it's inconvenient for us to use generics to represent that exact
    * type during compilation of the macro itself (not its expansion).
    *
    * @since 0.1.0
    */
  type UntypedType

  val UntypedType: UntypedTypeModule
  trait UntypedTypeModule { this: UntypedType.type =>

    def fromTyped[A: Type]: UntypedType
    def toTyped[A](untyped: UntypedType): Type[A]
    final def as_??(untyped: UntypedType): ?? = toTyped[Any](untyped).as_??

    final def shortName(untyped: UntypedType): String = toTyped[Any](untyped).shortName
    final def fqcn(untyped: UntypedType): String = toTyped[Any](untyped).fqcn
    @deprecated("use UntypedType.print(untyped, PrintOptions.plain)", "0.5.0")
    final def plainPrint(untyped: UntypedType): String = toTyped[Any](untyped).plainPrint
    @deprecated("use UntypedType.print(untyped, PrintOptions.pretty)", "0.5.0")
    final def prettyPrint(untyped: UntypedType): String = toTyped[Any](untyped).prettyPrint

    /** Renders the type as text, see `Type.print`.
      *
      * @since 0.5.0
      */
    final def print(untyped: UntypedType, options: hearth.PrintOptions): String = toTyped[Any](untyped).print(options)

    def position(untyped: UntypedType): Option[Position]

    def fromClass(clazz: java.lang.Class[?]): UntypedType
    def fromClassName(fullyQualifiedName: String): UntypedType

    /** Resolves the runtime `java.lang.Class` of a type when it is available on the classpath, returning `None`
      * otherwise.
      *
      * Total and safe for callers: unresolvable types (user-project types not yet compiled, abstract types, type
      * parameters, ...) yield `None` rather than throwing. The internal `hearthAssertionFailed` below fires ONLY for a
      * genuine maintainer gap - a type flagged built-in by [[isJvmBuiltIn]] for which no `toClass` branch exists - and
      * is never a user-facing failure mode. Branches that legitimately have no runtime class (arrays / `IArray` whose
      * element has none) answer with `None` via [[toClassJvmBuiltInExtra]] instead of falling through to the assertion.
      * The typed-layer counterpart is `Type.classOfType`.
      *
      * @since 0.1.0
      *
      * @param untyped
      *   the type whose runtime class is requested
      * @return
      *   the loaded `java.lang.Class`, or `None` when it cannot be resolved on the classpath
      */
    final def toClass(untyped: UntypedType): Option[java.lang.Class[?]] =
      if (isTypeSystemSpecial(untyped)) {
        if (untyped =:= Type.of[Any].asUntyped) Some(classOf[Any])
        else if (untyped =:= Type.of[AnyRef].asUntyped) Some(classOf[AnyRef])
        else if (untyped =:= Type.of[AnyVal].asUntyped) Some(classOf[AnyVal])
        else if (untyped =:= Type.of[Null].asUntyped) Some(classOf[Null])
        else if (untyped =:= Type.of[Nothing].asInstanceOf[Type[Any]].asUntyped) Some(classOf[Nothing])
        else
          // $COVERAGE-OFF$
          hearthAssertionFailed(
            s"${untyped.prettyPrint} is recognized as type-system-special type, but is not handled by a type-system-special branch"
          )
        // $COVERAGE-ON$
      } else if (isJvmBuiltIn(untyped)) {
        // classOf[Unit].toString == "void" while possibleClassesOfType[Unit]....toString would resolve to "class scala.Unit"
        // If we want to be consistent, we have to fix this manually.
        if (untyped <:< Type.of[Unit].asUntyped) Some(classOf[Unit])
        else if (untyped <:< Type.of[Boolean].asUntyped) Some(classOf[Boolean])
        else if (untyped <:< Type.of[Byte].asUntyped) Some(classOf[Byte])
        else if (untyped <:< Type.of[Short].asUntyped) Some(classOf[Short])
        else if (untyped <:< Type.of[Int].asUntyped) Some(classOf[Int])
        else if (untyped <:< Type.of[Long].asUntyped) Some(classOf[Long])
        else if (untyped <:< Type.of[Float].asUntyped) Some(classOf[Float])
        else if (untyped <:< Type.of[Double].asUntyped) Some(classOf[Double])
        else if (untyped <:< Type.of[Char].asUntyped) Some(classOf[Char])
        else if (untyped <:< Type.of[String].asUntyped) Some(classOf[String])
        else
          untyped.asTyped[Any] match {
            case ArrayCtor(elementType) =>
              toClass(elementType.asUntyped).map { elementClass =>
                scala.reflect.ClassTag(elementClass).newArray(0).getClass()
              }
            case _ =>
              toClassJvmBuiltInExtra(untyped).orElse {
                if (isInJavaLangPackage(untyped))
                  Type.possibleClassesOfType(untyped.asTyped[Any]).collectFirst { case AvailableClass(value) =>
                    value
                  }
                else
                  // A type recognized as a JVM built-in for which NO branch exists is a genuine gap — a new built-in
                  // added to `isJvmBuiltIn` without a corresponding `toClass` branch. Keep asserting so it cannot slip
                  // through silently. Branches that legitimately have no runtime class (e.g. `IArray` with an element
                  // that has none) must answer for themselves in `toClassJvmBuiltInExtra` rather than fall through
                  // here.
                  // $COVERAGE-OFF$
                  hearthAssertionFailed(
                    s"${untyped.prettyPrint} is recognized as built-in type, but is not handled by a built-in branch"
                  )
                // $COVERAGE-ON$
              }
          }
      } else
        Type.possibleClassesOfType(untyped.asTyped[Any]).collectFirst { case AvailableClass(value) =>
          value
        }

    /** Override to add platform-specific built-in type class resolution (e.g. IArray on Scala 3). */
    protected def toClassJvmBuiltInExtra(untyped: UntypedType): Option[java.lang.Class[?]] = None

    // The built-in type lists are constant, but lowering them (`fromTyped`) on every call of the predicates below would
    // cost 8-13 conversions per query, and these run per field in derivation loops. Lower them once per expansion
    // (module objects re-instantiate per expansion, so these lazy vals are effectively expansion-scoped, like the
    // std-extension cached bottom types).
    private lazy val primitiveUntypedTypes: List[UntypedType] =
      Type.primitiveTypes.map(tpe => fromTyped(using tpe.Underlying))
    private lazy val unitUntypedType: UntypedType = fromTyped(using Type.of[Unit])
    private lazy val nothingUntypedType: UntypedType = fromTyped(using Type.of[Nothing])
    private lazy val nullUntypedType: UntypedType = fromTyped(using Type.of[Null])

    // `Nothing` (and `Null` for reference types) is a subtype of everything, so every `<:<`-based check would accept it.
    private def isBottomType(instanceTpe: UntypedType): Boolean =
      instanceTpe =:= nothingUntypedType || instanceTpe =:= nullUntypedType
    private lazy val jvmBuiltInUntypedTypes: List[UntypedType] =
      Type.jvmBuiltInTypes.map(tpe => fromTyped(using tpe.Underlying))
    private lazy val typeSystemSpecialUntypedTypes: List[UntypedType] =
      Type.typeSystemSpecialTypes.map(tpe => fromTyped(using tpe.Underlying))

    /** Whether the given type is a JVM primitive.
      *
      * A primitive is one of the 8 JVM value types that box to `java.lang.Object` (`Boolean`, `Byte`, `Short`, `Int`,
      * `Long`, `Float`, `Double`, `Char`) - these are listed in `Type.primitiveTypes`. '''Additionally `Unit` counts
      * here''': `isPrimitive` returns `true` for `Unit` even though `Unit` is deliberately excluded from
      * `Type.primitiveTypes` (it does not box the way the value types do). The asymmetry exists for parity with
      * scalac's `Symbol.isPrimitive`, which counts `Unit`; without it a `!isPrimitive && isClass && !isAbstract`
      * classifier would wrongly treat `Unit` as an instantiable POJO.
      *
      * @since 0.1.0
      */
    final def isPrimitive(instanceTpe: UntypedType): Boolean =
      !isBottomType(instanceTpe) &&
        (primitiveUntypedTypes.exists(instanceTpe <:< _) || (instanceTpe <:< unitUntypedType))
    final def isArray(instanceTpe: UntypedType): Boolean =
      !isBottomType(instanceTpe) && ArrayCtor.unapply(toTyped[Any](instanceTpe)).isDefined
    def isIArray(instanceTpe: UntypedType): Boolean = false

    /** Whether the given type is a JVM built-in type.
      *
      * The built-in set is open-ended. A type is built-in when it is `<:<` any type in `Type.jvmBuiltInTypes` (the
      * primitives plus `Unit`, `String`, `java.lang.Class`) '''or''' it is an array ([[isArray]]/[[isIArray]]) '''or'''
      * it is a `java.lang.*` type ([[isInJavaLangPackage]]). Arrays and the `java.lang.*` package are unbounded
      * families that cannot be enumerated, so they are detected structurally rather than listed in
      * `Type.jvmBuiltInTypes`.
      *
      * @since 0.1.0
      */
    final def isJvmBuiltIn(instanceTpe: UntypedType): Boolean =
      !isBottomType(instanceTpe) &&
        (jvmBuiltInUntypedTypes.exists(instanceTpe <:< _) || isArray(instanceTpe) || isIArray(instanceTpe) ||
          isInJavaLangPackage(instanceTpe))
    final def isTypeSystemSpecial(instanceTpe: UntypedType): Boolean =
      typeSystemSpecialUntypedTypes.exists(instanceTpe =:= _)

    def isInJavaLangPackage(instanceTpe: UntypedType): Boolean
    def isOpaqueType(instanceTpe: UntypedType): Boolean

    /** Underlying type of an opaque type, as seen from outside its defining scope (Scala 3-only).
      *
      * Resolves the right-hand side of `opaque type X = Y` even through:
      *   - bounds (`opaque type X <: Int = Int` resolves to `Int`, not the bound),
      *   - chains of opaque types (`opaque type Outer = Inner` where `Inner` is itself opaque resolves to the innermost
      *     underlying type),
      *   - applied parameterized opaques (`opaque type Wrapper[A] = List[A]` applied as `Wrapper[Int]` resolves to
      *     `List[Int]`),
      *   - plain aliases to opaque types (`type Alias = X` resolves to `X`'s underlying type).
      *
      * Returns `None` when the type is not an opaque type, or when the underlying type cannot be determined. Always
      * returns `None` on Scala 2 (which has no opaque types).
      *
      * @since 0.4.0
      */
    def opaqueUnderlyingType(instanceTpe: UntypedType): Option[UntypedType]
    def isTuple(instanceTpe: UntypedType): Boolean

    /** Whether `instanceTpe` is a proper type: not a type constructor (`List`, `[X] =>> Either[String, X]`, an `F[_]`
      * type parameter) nor a wildcard.
      *
      * @since 0.4.7
      */
    def isProperType(instanceTpe: UntypedType): Boolean

    /** For a by-name parameter type (`=> A`), `A`; `None` for any other type. */
    private[hearth] def byNameUnderlying(paramTpe: UntypedType): Option[UntypedType]

    /** Whether `tpe` mentions a type parameter of a class applied to a wildcard (`X` of `Box[?]` in the type of a field
      * of `Box[X]`). Always `false` on Scala 2, where it is the parameter itself.
      */
    private[hearth] def mentionsTypeParamOfWildcard(tpe: UntypedType): Boolean = false

    /** While `unsafeNewSubtype` builds the body of an override of `method`, the types of the override's parameters,
      * when the platform hands the parameters out without types and some of them are referred to by later types of the
      * method (`(f: DepFn)(out: f.Out)`); `None` otherwise.
      */
    private[hearth] def generatedOverrideParameterTypes(method: UntypedMethod): Option[List[UntypedType]] = None
    def isNamedTuple(instanceTpe: UntypedType): Boolean = false

    /** The element types of a Scala 3 generic tuple - a `H *: T` chain ending in `EmptyTuple` or a `TupleN`, which is
      * also how tuples of more than 22 elements are typed. `None` for any other type, including `TupleN` itself (a case
      * class), `EmptyTuple`, named tuples and chains with an abstract tail. Always `None` on Scala 2.
      */
    private[hearth] def genericTupleElements(instanceTpe: UntypedType): Option[List[UntypedType]] = None

    /** The union `A | B | ...` of `members`, or `None` on Scala 2, which has no union types.
      *
      * A single member gives the member itself (on Scala 3). The members are not simplified: `A | A` stays as is, and
      * the compiler may simplify it when the type is used.
      *
      * @see
      *   [[unionMembers]] for the inverse
      *
      * @since 0.4.8
      */
    def unionOf(members: NonEmptyList[UntypedType]): Option[UntypedType] = None
    def isUnionType(instanceTpe: UntypedType): Boolean = false

    /** The members of a union type (after dealiasing): `List(A, B, C)` for `A | B | C` (nested unions are flattened),
      * or `None` when the type is not a union - always on Scala 2, which has no union types. The singleton type of a
      * value of a union (`x.type` for `val x: A | B`) is not a union.
      *
      * Unlike [[directChildren]], which treats a union as an enum and refuses one whose members cannot be told apart at
      * runtime, this lists the members as written, including `Null` (`T | Null`).
      *
      * @see
      *   [[unionOf]] for the inverse
      *
      * @since 0.4.8
      */
    def unionMembers(instanceTpe: UntypedType): Option[List[UntypedType]] = None

    /** The members of an intersection type (after dealiasing): `List(A, B, C)` for `A & B & C` (Scala 3) and
      * `A with B with C` (Scala 2), nested intersections flattened. `None` when the type is not an intersection.
      *
      * A refinement is not an intersection: `A { type T = Int }` and `(A with B) { def x: Int }` give `None` (their
      * refined members would be lost), and so does a single-parent compound type. Neither is the singleton type of a
      * value of an intersection (`x.type` for `val x: A & B`).
      *
      * @see
      *   [[intersectionOf]] for the inverse
      *
      * @since 0.4.8
      */
    def intersectionMembers(instanceTpe: UntypedType): Option[List[UntypedType]]

    /** Whether the type is an intersection type - see [[intersectionMembers]].
      *
      * @since 0.4.8
      */
    final def isIntersectionType(instanceTpe: UntypedType): Boolean = intersectionMembers(instanceTpe).isDefined

    /** The intersection of `members`: `A & B & ...` on Scala 3, `A with B with ...` on Scala 2. A single member gives
      * the member itself.
      *
      * @see
      *   [[intersectionMembers]] for the inverse
      *
      * @since 0.4.8
      */
    def intersectionOf(members: NonEmptyList[UntypedType]): UntypedType

    /** The type member `name` of `instanceTpe`, as seen from `instanceTpe` - what `instanceTpe#name` (or `x.name` for a
      * value `x: instanceTpe`) is an alias for.
      *
      * Members are looked up among the declared and inherited ones, so an abstract member fixed by a subclass, a
      * refinement (`PipeDerivation[F] { type Context = Int }`) or a type argument (`type Out = A` in `Box[A]`) gives
      * the type it is fixed to there:
      * {{{
      * trait Derivation { type Context; type Result[A] }
      * object MyDerivation extends Derivation { type Context = String; type Result[A] = Either[String, A] }
      *
      * UntypedType.typeMember(Type.of[MyDerivation.type].asUntyped, "Context") // Some(String)
      * UntypedType.typeMember(Type.of[MyDerivation.type].asUntyped, "Result")  // Some([A] =>> Either[String, A])
      * }}}
      * A member with type parameters gives a type constructor (a type lambda), which can be wrapped with
      * `Type.CtorN.fromUntyped` to apply it to arguments.
      *
      * The singleton type of a value (`pd.type` for `val pd: Derivation { type Context = Int }`, which is also the type
      * of a reference to `pd` on Scala 3) has the type members of the value's type.
      *
      * Returns `None` when `instanceTpe` has no such type member, or when it is abstract (or only bounded) as seen from
      * `instanceTpe` - then there is no type it stands for. A class member (`class Inner` declared in the type) is not
      * a type member here.
      *
      * @since 0.4.8
      */
    def typeMember(instanceTpe: UntypedType, name: String): Option[UntypedType]

    /** The fully-qualified name of the type's symbol, in the form it is written in sources:
      * `"scala.collection.immutable.List"` for `List[Int]`, `"com.example.Outer.Inner"` for a class nested in an object
      * or in a class (also when it is referred to through an instance: `outer.Inner`), `"com.example.Obj"` for the type
      * of an object `Obj.type`.
      *
      * Unlike `fqcn`, which is read from the printed type (and so prints `outer.Inner` for a path-dependent type), this
      * is computed from the symbol and its owners:
      *   - type aliases are dealiased, opaque types and abstract type members keep their own name,
      *   - singleton types of objects, of Scala 3 `enum` cases and of Java enum constants give the name of the object
      *     or the value (`"com.example.Color.Red"`), other singleton and literal types are widened (`1` gives
      *     `"scala.Int"`),
      *   - package objects (and the synthetic objects holding Scala 3 top-level definitions) are skipped, so a type
      *     defined in one is named as if it was defined in the package,
      *   - owners that are methods or values are skipped, as in `Symbol.fullName` of both compilers.
      *
      * `None` for types without a single symbol of a named type: type parameters, wildcards, unions, intersections,
      * refinements of several types, type lambdas.
      *
      * @since 0.4.8
      */
    def symbolFullName(instanceTpe: UntypedType): Option[String]

    /** The parameter types and the result type of a function type: `(List(A, B), C)` for `(A, B) => C`.
      *
      * Read off the `scala.FunctionN` BASE type, so a class that extends a function type (`class P extends (Int =>
      * Boolean)`) is covered too, and so are aliases and singleton types of function values. Returns `None` for
      * non-functions - including Scala 3 context functions (`A ?=> B`, see [[contextFunctionComponents]]), which are
      * not subtypes of `FunctionN`. If a class extends several function types, the first one in its linearization is
      * used.
      *
      * @since 0.4.4
      */
    def functionComponents(instanceTpe: UntypedType): Option[(List[UntypedType], UntypedType)]

    /** The parameter types and the result type of a Scala 3 context function type: `(List(A, B), C)` for
      * `(A, B) ?=> C`. Always `None` on Scala 2 (which has no context functions).
      *
      * @since 0.4.4
      */
    def contextFunctionComponents(instanceTpe: UntypedType): Option[(List[UntypedType], UntypedType)] = None

    /** Whether the type is a function type - see [[functionComponents]].
      *
      * @since 0.4.4
      */
    final def isFunction(instanceTpe: UntypedType): Boolean = functionComponents(instanceTpe).isDefined

    /** Whether the type is a Scala 3 context function type - see [[contextFunctionComponents]].
      *
      * @since 0.4.4
      */
    final def isContextFunction(instanceTpe: UntypedType): Boolean = contextFunctionComponents(instanceTpe).isDefined

    /** Whether the type is a Scala 3 polymorphic function type: `[A] => A => List[A]`, `[A, B <: A] => (A, B) => B`,
      * `[A] => A ?=> List[A]`, ... (a refinement `PolyFunction { def apply[A](...): ... }`). Always `false` on Scala 2
      * (which has no polymorphic functions).
      *
      * A polymorphic function type is not a function type ([[isFunction]] is `false`); its `apply` is listed among its
      * methods (`UntypedMethod.methods`), with its type parameters and value parameters.
      *
      * @since 0.4.6
      */
    def isPolyFunction(instanceTpe: UntypedType): Boolean = false

    /** Whether the given member of the given union type has to be discriminated with a user-provided
      * `scala.reflect.TypeTest[Union, Member]` rather than a runtime class test (Scala 3-only).
      *
      * `true` for non-singleton union members whose runtime class either cannot be determined (abstract types, type
      * parameters) or is not disjoint from another member's runtime class (same/related erasure, e.g. `List[Int]` and
      * `List[String]`). Always `false` on Scala 2 (which has no union types).
      *
      * @since 0.4.0
      */
    def unionMemberRequiresTypeTest(unionTpe: UntypedType, member: UntypedType): Boolean = false

    /** Human-readable reason why [[directChildren]] refused to decompose the given union type (Scala 3-only).
      *
      * Currently provided only when some members are not runtime-distinguishable and no implicit
      * `scala.reflect.TypeTest[Union, Member]` was found for them - the message names the missing instances. Returns
      * `None` when the type is not a refused union, or when the refusal has no actionable fix (e.g. members with static
      * subtype relationships). Always `None` on Scala 2 (which has no union types).
      *
      * @since 0.4.0
      */
    def unionRefusalReason(instanceTpe: UntypedType): Option[String] = None

    /** The predicates from `isAbstract` to `isCaseVal` describe a class, trait, object or enum. A wildcard (`? <: A`)
      * is none of them, whatever its bounds are, so they are all `false` for it.
      */
    def isAbstract(instanceTpe: UntypedType): Boolean
    def isFinal(instanceTpe: UntypedType): Boolean
    def isTrait(instanceTpe: UntypedType): Boolean

    def isClass(instanceTpe: UntypedType): Boolean

    def isSealed(instanceTpe: UntypedType): Boolean
    def isJavaEnum(instanceTpe: UntypedType): Boolean
    def isJavaEnumValue(instanceTpe: UntypedType): Boolean

    def isEnumeration(instanceTpe: UntypedType): Boolean

    def isCase(instanceTpe: UntypedType): Boolean
    def isObject(instanceTpe: UntypedType): Boolean
    def isVal(instanceTpe: UntypedType): Boolean

    final def isCaseClass(instanceTpe: UntypedType): Boolean =
      isClass(instanceTpe) && !isObject(instanceTpe) && isCase(instanceTpe)
    final def isCaseObject(instanceTpe: UntypedType): Boolean = isObject(instanceTpe) && isCase(instanceTpe)
    final def isCaseVal(instanceTpe: UntypedType): Boolean = isVal(instanceTpe) && isCase(instanceTpe)

    def isAvailable(instanceTpe: UntypedType, scope: Accessible): Boolean

    /** Direct parents (the declared supertypes) of `instanceTpe`, e.g. `List(AnyRef, Serializable, ...)`.
      *
      * Only the immediate supertypes as written; use [[baseClasses]] for the full transitive linearization. On Scala 3
      * this is computed via Java reflection to avoid the `TypeRepr#baseClasses` extension-method shadowing.
      *
      * @see
      *   [[baseClasses]]
      *
      * @since 0.4.1
      *
      * @param instanceTpe
      *   the type whose direct supertypes are requested
      */
    def parents(instanceTpe: UntypedType): List[UntypedType]

    /** The full linearized set of base classes of `instanceTpe` - transitive, including `instanceTpe` itself.
      *
      * Contrast [[parents]] (direct supertypes only). On Scala 3, code that also imports `quotes.reflect` should prefer
      * the `baseClassTypes` extension to sidestep the `TypeRepr#baseClasses` shadowing.
      *
      * @see
      *   [[parents]]
      *
      * @since 0.4.1
      *
      * @param instanceTpe
      *   the type whose base classes are requested
      */
    def baseClasses(instanceTpe: UntypedType): List[UntypedType]

    /** Describes a single member override for `unsafeNewSubtype`.
      *
      * The `body` callback is invoked by the platform-specific tree generator once it has synthesized the override's
      * member symbol, so it receives information that only exists at that point and that the shared layer cannot
      * compute on its own (in particular, the return type and type parameters resolved against the freshly created
      * member symbol, which for a generic method like `def f[T](t: T): T` reference NEW type-parameter symbols):
      *
      *   - `self` — a reference to the enclosing `$anon` instance (`this`),
      *   - `parameters` — references to the override's own value parameters,
      *   - `returnType` — the override's result type, fully resolved against the instance type and the re-bound type
      *     parameters (never `Any` for a method whose declared return is concrete, even when the method is generic),
      *   - `typeParameters` — the override's own type parameters (re-bound to the synthesized member), so a body can
      *     name `T` to cast through it; empty for a monomorphic method,
      *   - `returnsThisType` — whether the overridden method declares a `this.type` result. The `returnType` is the
      *     widened parent (indistinguishable from an ordinary method by `=:=`/`<:<`), so this is the only reliable
      *     signal that the body must return `self` (the only inhabitant of the subtype's `this.type`).
      *
      * @since 0.4.0
      */
    @deprecated(
      "use AnonymousInstance.parse[A] / parseWithMixins and its construction builder; the untyped tree generator will not be public in 1.0",
      "0.5.0"
    )
    final case class UntypedOverride(
        method: UntypedMethod,
        body: (UntypedExpr, List[UntypedExpr], UntypedType, List[UntypedType], Boolean) => UntypedExpr
    )

    /** Low-level: synthesizes an anonymous subtype tree of `targetType` (plus any extra `parentTypes`) with the given
      * constructor arguments and member overrides - i.e. `new targetType(...) with parentTypes... { overrides... }`.
      *
      * This is the raw tree generator behind the typed `AnonymousInstance` API. Prefer `AnonymousInstance` unless you
      * specifically need the untyped primitive: it adds validation, method classification and typed override bodies on
      * top of this.
      *
      * @since 0.4.0
      *
      * @param targetType
      *   the primary type to subclass (a class or trait)
      * @param parentTypes
      *   additional parent traits to mix in
      * @param constructor
      *   the constructor of `targetType` to invoke, if any
      * @param constructorArgs
      *   the argument lists passed to `constructor`
      * @param overrides
      *   the member overrides to emit in the anonymous class body
      * @return
      *   the synthesized instance expression, or `Left` with error messages when the input is invalid
      */
    @deprecated(
      "use AnonymousInstance.parse[A] / parseWithMixins and its construction builder; the untyped tree generator will not be public in 1.0",
      "0.5.0"
    )
    def unsafeNewSubtype(
        targetType: UntypedType,
        parentTypes: List[UntypedType],
        constructor: Option[UntypedMethod],
        constructorArgs: List[List[UntypedExpr]],
        overrides: List[UntypedOverride]
    ): Either[NonEmptyVector[String], UntypedExpr] =
      unsafeNewSubtype(targetType, parentTypes, constructor, constructorArgs, overrides, Nil)

    /** Defines an abstract type member in the class body synthesized by `unsafeNewSubtype`.
      *
      * Type members fixed by a refinement of the target (`Alg[F] { type T = String }`) are emitted automatically and
      * need no definition; this is for the members that the parents leave abstract.
      *
      * @since 0.4.6
      */
    @deprecated(
      "use AnonymousInstance.parse[A] / parseWithMixins and its construction builder; the untyped tree generator will not be public in 1.0",
      "0.5.0"
    )
    sealed trait UntypedTypeMemberDefinition extends Product with Serializable {

      /** The name of the abstract type member being defined. */
      def name: String
    }
    object UntypedTypeMemberDefinition {

      /** `type name = tpe` - for a member without type parameters.
        *
        * @since 0.4.6
        */
      case class AliasTo(name: String, tpe: UntypedType) extends UntypedTypeMemberDefinition

      /** `type name = source.name` (`type name[X] = source.name[X]` for a type constructor) - the member of an existing
        * instance of the parent, e.g. the instance being wrapped. `source` has to be a stable reference (a `val`, a
        * parameter, an `object`), because only a stable path can be used as a type's prefix.
        *
        * @since 0.4.6
        */
      case class SameAsIn(name: String, source: UntypedExpr) extends UntypedTypeMemberDefinition
    }

    /** As the 5-argument `unsafeNewSubtype`, but also defines the abstract type members listed in `typeMembers`.
      *
      * A refinement of `targetType` or of `parentTypes` (`Alg[F] { type T = String }`) is not a class that could be
      * extended: the class extends the refined types, and every type member the refinement fixes to an alias is emitted
      * in the class body.
      *
      * @since 0.4.6
      *
      * @param typeMembers
      *   definitions of the abstract type members of the parents which the refinements do not fix
      */
    @deprecated(
      "use AnonymousInstance.parse[A] / parseWithMixins and its construction builder; the untyped tree generator will not be public in 1.0",
      "0.5.0"
    )
    def unsafeNewSubtype(
        targetType: UntypedType,
        parentTypes: List[UntypedType],
        constructor: Option[UntypedMethod],
        constructorArgs: List[List[UntypedExpr]],
        overrides: List[UntypedOverride],
        typeMembers: List[UntypedTypeMemberDefinition]
    ): Either[NonEmptyVector[String], UntypedExpr]

    /** An abstract type member of the parents of an anonymous subtype, see [[abstractTypeMembers]]. */
    final private[hearth] case class UntypedAbstractTypeMember(
        name: String,
        declaredIn: UntypedType,
        isFixedByRefinement: Boolean,
        isTypeConstructor: Boolean
    )

    /** The types that a (possibly refined, possibly intersection) type is made of, which a class can extend: `A` and
      * `B` for `A with B { type T = String }`, the type itself for anything else.
      */
    private[hearth] def refinementParents(instanceTpe: UntypedType): List[UntypedType]

    /** Abstract type members of `parentTypes`, each marked whether a refinement of `targetType` or `parentTypes` fixes
      * it to an alias.
      */
    private[hearth] def abstractTypeMembers(
        targetType: UntypedType,
        parentTypes: List[UntypedType]
    ): List[UntypedAbstractTypeMember]

    def isSubtypeOf(subtype: UntypedType, supertype: UntypedType): Boolean
    def isSameAs(a: UntypedType, b: UntypedType): Boolean

    def companionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)]

    /** The object "standing for" the type: its [[companionObject]] if it has one, otherwise - if the type (after
      * dealiasing) is an abstract or opaque type MEMBER of an object - that object (the type's prefix). Returns the
      * object's (singleton) type and a reference to it.
      *
      * This is the encoding used by newtype libraries, where the type has no companion of its own:
      * {{{
      * object UserName extends Newtype[String] // neotype, zio-prelude, monix-newtypes: `type Type` declared in Newtype
      * type UserName = UserName.Type           // -> UserName
      *
      * object Age { type Repr = Int; type Type <: Base with Tag; ... } // estatico/scala-newtype (@newtype expansion)
      * type Age = Age.Type                                              // -> Age
      * }}}
      * Then e.g. `Type.Ctor1.of[Newtype].unapply` on the object's type extracts the wrapped type, and its `apply`
      * method can be found with the `Method` API.
      *
      * Unlike a same-name lookup, the prefix does not depend on the user's alias: `UserName` and `UserName.Type` give
      * the same object. A type member of a non-object prefix (`val x: HasMember; x.T`) or of a package object gives
      * `None`.
      *
      * @since 0.4.4
      */
    def pseudoCompanionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)]

    /** The object of which the type is a member: the prefix of the fully dealiased type, when that prefix is a stable
      * path to an object (not a package, not a package object, not a Java class's statics). Returns the object's
      * (singleton) type and a reference to it.
      *
      * {{{
      * object WeekDay extends Enumeration { type WeekDay = Value; val Mon, Tue = Value }
      * WeekDay.Value, WeekDay.WeekDay, an alias of either    // -> WeekDay (the object, not Enumeration, which owns Value)
      * object UserName extends Newtype[String]; UserName.Type // -> UserName (also for a type member inherited by it)
      * object Outer { class Inner; object Deep { class C } }  // Outer.Inner -> Outer, Outer.Deep.C -> Outer.Deep
      * Outer.Deep.type                                        // -> Outer
      * }}}
      *
      * `None` when the prefix is a package (a top-level class, `WeekDay.type`, `List[Int]` - also as the dealiased form
      * of `Outer.F[Int]` with `type F[X] = List[X]`), a value that is not an object (`holder.Inner` where `val holder:
      * Holder`) or not a path at all (`Holder#Inner`).
      *
      * For a `scala.Enumeration` it is the enumeration's object: `if (tpe.isEnumeration) tpe.prefixObject`.
      *
      * @since 0.4.8
      */
    def prefixObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)]

    /** Direct subtypes of a sealed hierarchy or enum, keyed by the subtype's SIMPLE name, or `None` when the type is
      * not decomposable.
      *
      * '''The map is keyed by the subtype's SIMPLE name.''' Same-named subtypes declared in different scopes (e.g.
      * `object Color { case object Green }` alongside a top-level `case object Green`) collapse into a single entry,
      * hiding the ambiguity - use [[directChildrenList]] when you must observe every subtype. '''Do not rely on the key
      * format''': it is retained as-is for backward compatibility only. In 0.5.0 the key changes to the subtype's FULL
      * name (without type parameters).
      *
      * @since 0.1.0
      */
    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def directChildren(instanceTpe: UntypedType): Option[ListMap[String, UntypedType]]

    /** Like [[directChildren]], but returns an ordered `List` instead of a `ListMap` keyed by simple name.
      *
      * [[directChildren]] keys by SIMPLE name, so same-named subtypes living in different scopes (e.g.
      * `object Color { case object Green }` alongside a top-level `case object Green`) collapse into one entry and the
      * ambiguity becomes undetectable. This list form preserves every subtype (duplicate simple names included) and
      * their extraction order, so a caller can detect ambiguity and order/flatten as it sees fit. Like
      * [[directChildren]], it lists one level: a nested sealed type is a child itself, its own children are not listed.
      *
      * @since 0.4.1
      */
    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def directChildrenList(instanceTpe: UntypedType): Option[List[(String, UntypedType)]] =
      directChildren(instanceTpe).map(_.toList)

    /** Recursively flattened leaf subtypes of a sealed hierarchy or `enum` as a `NonEmptyMap`, or `None` when the type
      * is not exhaustively decomposable.
      *
      * Unlike [[directChildren]] (one level only), this recurses through nested sealed parents down to the concrete
      * leaf values (`case class`es, `case object`s, `enum` cases, enumeration values); stable singletons and
      * enumeration values are treated as leaves and not recursed into.
      *
      * @see
      *   [[directChildren]]
      *
      * @since 0.1.0
      *
      * @param instanceTpe
      *   the sealed / `enum` type to decompose
      */
    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    final def exhaustiveChildren(instanceTpe: UntypedType): Option[NonEmptyMap[String, UntypedType]] = {
      val isEnum = instanceTpe.isEnumeration
      directChildren(instanceTpe)
        .flatMap(_.foldLeft[Option[Vector[(String, UntypedType)]]](Some(Vector.empty)) {
          case (None, _) => None
          // Stable singleton subtypes (case objects, Scala 3 enum case vals, Java enum values) are leaves:
          // they are matched by value, so we must NOT recurse into them even when their type symbol points
          // at a sealed parent (e.g. Color.Red.type's type symbol is the sealed enum class Color). Keeping
          // the entry as-is preserves the key chosen by directChildren (e.g. plainPrint for union members).
          case (Some(vector), nameSubtype @ (_, subtype)) if subtype.isObject || subtype.isVal =>
            Some(vector :+ nameSubtype)
          case (Some(vector), (_, subtype)) if subtype.isSealed && !subtype.isJavaEnumValue =>
            exhaustiveChildren(subtype).map(vector ++ _.toVector)
          // For enumerations, children are value instances — they may appear abstract due to the Value class
          // being abstract, but they are concrete singleton values, so skip the abstract check.
          case (_, (_, subtype)) if !isEnum && subtype.isAbstract => None
          case (Some(vector), nameSubtype)                        => Some(vector :+ nameSubtype)
        })
        // Skip the <:< filter for enumerations — enum values are not subtypes of the enum object type
        .map(children =>
          if (isEnum) children
          else children.filter(_._2 <:< instanceTpe) // TODO: handle it somehow for GADT in abstract type context
        )
        .map(ListMap.from(_))
        .flatMap(NonEmptyMap.fromListMap(_))
    }

    /** Strips type aliases, e.g. turns `type StringList = List[String]` into `List[String]`.
      *
      * @since 0.4.0
      */
    def dealias(untyped: UntypedType): UntypedType

    /** Extracts the type constructor of an applied type (after dealiasing), e.g. `List` for `List[Int]`.
      *
      * For non-applied types returns the (dealiased) type itself. The result can be re-applied with [[applyTypeArgs]],
      * or wrapped back into the typed layer with `Type.CtorN.fromUntyped`.
      *
      * Singleton types are widened first, e.g. `x.type` (where `val x: List[Int]`) gives `List`, and a literal type `1`
      * gives `Int`. (Since 0.4.4, before that singleton types were returned as-is.)
      *
      * @since 0.4.0
      */
    def typeConstructor(untyped: UntypedType): UntypedType

    /** Type arguments of an applied type, e.g. `List(Int)` for `List[Int]`, `Nil` for non-applied types.
      *
      * Singleton types are widened (and dealiased) first, e.g. `x.type` (where `val x: Map[String, Int]`) gives
      * `List(String, Int)`. (Since 0.4.4, before that singleton types always returned `Nil`.)
      *
      * @since 0.4.0
      */
    def typeArguments(untyped: UntypedType): List[UntypedType]

    /** Applies `args` to the type CONSTRUCTOR of `untyped` (after dealiasing), NOT to `untyped` as written.
      *
      * This means you may pass either a bare constructor (e.g. from [[typeConstructor]]) or an already-applied type -
      * both yield the same result, because an already-applied type's existing arguments are dropped and replaced by
      * `args` (applying them to the type as-given would silently produce malformed types like `F[Any, ?][Int]`).
      *
      * `args.size` should match the constructor's arity; a mismatch produces a malformed type with no error.
      *
      * Like [[typeConstructor]], singleton types are widened first, so `x.type` (where `val x: List[Int]`) re-applied
      * to `String` gives `List[String]`.
      *
      * @since 0.4.0
      *
      * @param untyped
      *   the type whose type constructor is used (dealiased; any existing arguments are dropped)
      * @param args
      *   the replacement type arguments
      * @return
      *   the reconstructed applied type
      */
    def applyTypeArgs(untyped: UntypedType, args: List[UntypedType]): UntypedType

    /** Builds a type lambda from `body` by abstracting over `params`: every occurrence of the i-th of `params` in
      * `body` becomes the lambda's i-th parameter - the inverse of [[applyTypeArgs]].
      *
      * It lets a macro build a type constructor it cannot name in its own sources, e.g. `[F[_]] =>> EitherT[F, E, A]`
      * for some `E` and `A` known only during the expansion, to summon `FunctorK` for it:
      * {{{
      * // `nested` is `EitherT[Marker, E, A]`: some type built with a marker type constructor `Marker[_]` in place of `F`.
      * // [Marker[_]] =>> EitherT[Marker, E, A]
      * val lambda = UntypedType.lambdaOver(nested, List(Type.Ctor1.of[Marker].asUntyped))
      * val functorK = UntypedType.applyTypeArgs(UntypedType.fromTyped[FunctorK[Option]], List(lambda.toOption.get))
      * Expr.summonImplicit(using functorK.asTyped[Any]) // FunctorK[[Marker[_]] =>> EitherT[Marker, E, A]]
      * }}}
      *
      * Each of `params` is a named type without type arguments: a proper type (e.g. a marker `class Marker` or a type
      * parameter `A`), giving a lambda parameter of kind `*`, or a type constructor (e.g. `Type.Ctor1.of[Marker]
      * .asUntyped`), giving a lambda parameter with the same number of type parameters (`F[_]`, `F[_, _]`, ...). The
      * lambda's parameters are unbounded (and so are their own type parameters) and named after `params`.
      *
      * Occurrences are found by the param's symbol (after dealiasing the param), so an alias of a param used in `body`
      * is not abstracted over. A param which does not occur in `body` gives a lambda ignoring that argument.
      *
      * The result:
      *   - can be applied with [[applyTypeArgs]], `Type.CtorN.fromUntyped(lambda).apply` or
      *     `Type.CtorK1.fromUntyped(lambda).apply` (application beta-reduces, so `lambda` applied to `Option` is `=:=`
      *     to `EitherT[Option, E, A]`),
      *   - can be passed as a type argument of another type (with [[applyTypeArgs]]), e.g. to summon a type class for
      *     it,
      *   - is `=:=` to an equivalent lambda or type alias (e.g. `type EitherTOf[F[_]] = EitherT[F, E, A]`).
      *
      * `Type.CtorN.unapply` / `Type.CtorK1.unapply` of a lambda built this way is not supported (it may return `None`
      * or a wrong match).
      *
      * @since 0.4.6
      *
      * @param body
      *   the type to abstract over
      * @param params
      *   the types (or type constructors) to replace with the lambda's parameters, in order
      * @return
      *   the type lambda, or `Left` with an explanation when some of `params` is not a named type without type
      *   arguments, or `params` is empty or contains duplicates
      */
    def lambdaOver(body: UntypedType, params: List[UntypedType]): Either[String, UntypedType]

    /** Checks whether 2 types are built from the same type constructor (compared by type symbol, after dealiasing),
      * ignoring their type arguments, e.g. `List[Int]` and `List[String]` agree, but `List[Int]` and `Vector[Int]` do
      * not.
      *
      * Works for both applied types (`List[Int]`) and bare constructors (`List` obtained from [[typeConstructor]] or
      * `Type.CtorN.asUntyped`). Singleton types are widened first, like in [[typeConstructor]].
      *
      * @since 0.4.0
      */
    def sameTypeConstructorAs(a: UntypedType, b: UntypedType): Boolean

    /** Cheap bucket discriminator for [[hearth.typed.Types# TypeModule.Cache]]: the dealiased type's symbol, or a
      * shared sentinel when the type has no meaningful symbol (refinements etc.).
      *
      * Contract mirrors [[isSameAs]]'s fast negative: two types whose dealiased symbols BOTH exist and differ are never
      * `=:=`, so keying cache buckets by this value can only turn an exotic would-be hit into a miss (which merely
      * recomputes), never group-away a genuine hit into a wrong result.
      *
      * @since 0.4.1
      */
    private[hearth] def cacheBucketKey(untyped: UntypedType): AnyRef

    def annotations(untyped: UntypedType): List[UntypedExpr]
    def annotationTypes(untyped: UntypedType): List[UntypedType]

    /** Annotations attached to the TYPE POSITION of the given type - the `@Ann` in `X @Ann`, represented by
      * `AnnotatedType(X, @Ann)` on both Scala 2 and Scala 3. This is distinct from [[annotations]], which reads
      * annotations declared on the type's SYMBOL (`@Ann class X` / `@Ann val x`). Stacked type annotations (`X @A @B`)
      * are all returned, outermost first, and alias forms (`type Y = X @Ann`) are seen through. Returns `Nil` when the
      * type carries no type-position annotations.
      *
      * @since 0.4.1
      */
    def typeAnnotations(untyped: UntypedType): List[UntypedExpr] = Nil
    def typeAnnotationTypes(untyped: UntypedType): List[UntypedType] = Nil

    private lazy val ArrayCtor = Type.Ctor1.of[Array]

    private object AvailableClass {
      def unapply(className: String): Option[java.lang.Class[?]] = try
        Option(java.lang.Class.forName(className))
      catch {
        case _: Throwable => None
      }
    }
  }

  implicit final class UntypedTypeMethods(private val untyped: UntypedType) {

    def asTyped[A]: Type[A] = UntypedType.toTyped(untyped)
    def as_?? : ?? = UntypedType.as_??(untyped)

    def shortName: String = UntypedType.shortName(untyped)
    def fqcn: String = UntypedType.fqcn(untyped)
    @deprecated("use print(PrintOptions.plain)", "0.5.0")
    def plainPrint: String = UntypedType.plainPrint(untyped)
    @deprecated("use print(PrintOptions.pretty)", "0.5.0")
    def prettyPrint: String = UntypedType.prettyPrint(untyped)

    /** Renders the type as text, see `Type.print`. */
    def print(options: hearth.PrintOptions): String = UntypedType.print(untyped, options)

    def position: Option[Position] = UntypedType.position(untyped)

    def isPrimitive: Boolean = UntypedType.isPrimitive(untyped)
    def isArray: Boolean = UntypedType.isArray(untyped)
    def isIArray: Boolean = UntypedType.isIArray(untyped)
    def isInJavaLangPackage: Boolean = UntypedType.isInJavaLangPackage(untyped)
    def isJvmBuiltIn: Boolean = UntypedType.isJvmBuiltIn(untyped)
    def isTypeSystemSpecial: Boolean = UntypedType.isTypeSystemSpecial(untyped)
    def isOpaqueType: Boolean = UntypedType.isOpaqueType(untyped)
    def opaqueUnderlyingType: Option[UntypedType] = UntypedType.opaqueUnderlyingType(untyped)
    def isTuple: Boolean = UntypedType.isTuple(untyped)
    def isProperType: Boolean = UntypedType.isProperType(untyped)
    def isNamedTuple: Boolean = UntypedType.isNamedTuple(untyped)
    def isUnionType: Boolean = UntypedType.isUnionType(untyped)
    def unionMembers: Option[List[UntypedType]] = UntypedType.unionMembers(untyped)
    def isIntersectionType: Boolean = UntypedType.isIntersectionType(untyped)
    def intersectionMembers: Option[List[UntypedType]] = UntypedType.intersectionMembers(untyped)
    def typeMember(name: String): Option[UntypedType] = UntypedType.typeMember(untyped, name)
    def symbolFullName: Option[String] = UntypedType.symbolFullName(untyped)
    def isFunction: Boolean = UntypedType.isFunction(untyped)
    def isContextFunction: Boolean = UntypedType.isContextFunction(untyped)
    def isPolyFunction: Boolean = UntypedType.isPolyFunction(untyped)
    def functionComponents: Option[(List[UntypedType], UntypedType)] = UntypedType.functionComponents(untyped)
    def contextFunctionComponents: Option[(List[UntypedType], UntypedType)] =
      UntypedType.contextFunctionComponents(untyped)
    def unionMemberRequiresTypeTest(member: UntypedType): Boolean =
      UntypedType.unionMemberRequiresTypeTest(untyped, member)
    def unionRefusalReason: Option[String] = UntypedType.unionRefusalReason(untyped)

    def isAbstract: Boolean = UntypedType.isAbstract(untyped)
    def isFinal: Boolean = UntypedType.isFinal(untyped)
    def isTrait: Boolean = UntypedType.isTrait(untyped)

    def isClass: Boolean = UntypedType.isClass(untyped)

    def isSealed: Boolean = UntypedType.isSealed(untyped)
    def isJavaEnum: Boolean = UntypedType.isJavaEnum(untyped)
    def isJavaEnumValue: Boolean = UntypedType.isJavaEnumValue(untyped)
    def isEnumeration: Boolean = UntypedType.isEnumeration(untyped)

    def isCase: Boolean = UntypedType.isCase(untyped)
    def isObject: Boolean = UntypedType.isObject(untyped)
    def isVal: Boolean = UntypedType.isVal(untyped)

    def isCaseClass: Boolean = UntypedType.isCaseClass(untyped)
    def isCaseObject: Boolean = UntypedType.isCaseObject(untyped)
    def isCaseVal: Boolean = UntypedType.isCaseVal(untyped)

    def isAvailable(scope: Accessible): Boolean = UntypedType.isAvailable(untyped, scope)

    def parents: List[UntypedType] = UntypedType.parents(untyped)
    def baseClasses: List[UntypedType] = UntypedType.baseClasses(untyped)

    /** Alias for [[baseClasses]] that does not collide with `quotes.reflect`'s `TypeRepr#baseClasses`.
      *
      * On Scala 3 `UntypedType` IS `quotes.reflect.TypeRepr`, so the [[baseClasses]] extension above shadows
      * `TypeRepr#baseClasses` (which returns `List[Symbol]`) inside a `MacroCommonsScala3` cake - a footgun, since the
      * two have different element types. Prefer this `baseClassTypes` name in mixed Hearth + `quotes.reflect` code; to
      * reach the reflection one explicitly, call `quotes.reflect.TypeReprMethods.baseClasses(repr)`.
      *
      * @since 0.4.1
      */
    def baseClassTypes: List[UntypedType] = UntypedType.baseClasses(untyped)

    def <:<(other: UntypedType): Boolean = UntypedType.isSubtypeOf(untyped, other)
    def =:=(other: UntypedType): Boolean = UntypedType.isSameAs(untyped, other)

    def primaryConstructor: Option[UntypedMethod] = UntypedMethod.primaryConstructor(untyped)
    @deprecated(
      "use Method.select[T] (import tpe.as_??.Underlying as T) and its toUntypedList, with constructors",
      "0.5.0"
    )
    def constructors: List[UntypedMethod] = UntypedMethod.constructors(untyped)

    /** Methods in stable, deterministic order - see [[UntypedMethod.methods]]. Costlier than [[unsortedMethods]]. */
    @deprecated("use Method.select[T] (import tpe.as_??.Underlying as T) and its toUntypedList, with sorted", "0.5.0")
    def methods: List[UntypedMethod] = UntypedMethod.methods(untyped)

    /** Methods in raw discovery order (cheaper - no position sort) - see [[UntypedMethod.unsortedMethods]]. Recommended
      * when only searching/filtering by name.
      */
    @deprecated("use Method.select[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def unsortedMethods: List[UntypedMethod] = UntypedMethod.unsortedMethods(untyped)

    /** Only the implicit members, without describing the others - see [[UntypedMethod.implicitMethods]]. */
    @deprecated(
      "use Method.select[T] (import tpe.as_??.Underlying as T) and its toUntypedList, with implicitOnly",
      "0.5.0"
    )
    def implicitMethods: List[UntypedMethod] = UntypedMethod.implicitMethods(untyped)

    /** Only the members named `name`, without describing the others - see [[UntypedMethod.unsortedMethodsNamed]]. */
    @deprecated(
      "use Method.select[T] (import tpe.as_??.Underlying as T) and its toUntypedList, with named(name)",
      "0.5.0"
    )
    def unsortedMethodsNamed(name: String): List[UntypedMethod] = UntypedMethod.unsortedMethodsNamed(untyped, name)

    def companionObject: Option[(UntypedType, UntypedExpr)] = UntypedType.companionObject(untyped)
    def pseudoCompanionObject: Option[(UntypedType, UntypedExpr)] = UntypedType.pseudoCompanionObject(untyped)
    def prefixObject: Option[(UntypedType, UntypedExpr)] = UntypedType.prefixObject(untyped)

    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def directChildren: Option[ListMap[String, UntypedType]] = UntypedType.directChildren(untyped)
    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def directChildrenList: Option[List[(String, UntypedType)]] = UntypedType.directChildrenList(untyped)
    @deprecated("use Type.subtypesOf[T] (import tpe.as_??.Underlying as T) and its toUntypedList", "0.5.0")
    def exhaustiveChildren: Option[NonEmptyMap[String, UntypedType]] = UntypedType.exhaustiveChildren(untyped)

    def defaultValue(param: UntypedParameter): Option[UntypedMethod] = UntypedMethod.defaultValue(untyped)(param)

    def typeArguments: List[UntypedType] = UntypedType.typeArguments(untyped)
    def applyTypeArgs(args: List[UntypedType]): UntypedType = UntypedType.applyTypeArgs(untyped, args)
    def sameTypeConstructorAs(other: UntypedType): Boolean = UntypedType.sameTypeConstructorAs(untyped, other)

    def annotations: List[UntypedExpr] = UntypedType.annotations(untyped)
    def annotationTypes: List[UntypedType] = UntypedType.annotationTypes(untyped)
    def typeAnnotations: List[UntypedExpr] = UntypedType.typeAnnotations(untyped)
    def typeAnnotationTypes: List[UntypedType] = UntypedType.typeAnnotationTypes(untyped)
  }
}
