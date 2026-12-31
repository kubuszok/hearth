package hearth
package untyped

import scala.collection.immutable.ListMap

trait UntypedMethods { this: MacroCommons =>

  /** Defines how we should call the method.
    *
    * As an user you shouldn't be concerned with this, but it is important when generating [[Expr]] of a method call,
    * since AST is different for constructors and normal methods calls, and we don't want to require passing an instance
    * if something is a static method or package object method.
    *
    * Internal utilities like [[UntypedMethod.unsafeApply]] can use this to generate the right AST, but it is
    * recommended to use safe `apply` on pattern-matched typed [[Method]] instead.
    *
    * @since 0.1.0
    */
  sealed trait Invocation extends Product with Serializable
  object Invocation {
    sealed trait WithoutInstance extends Invocation

    case object Constructor extends WithoutInstance
    case class OnModule(module: UntypedExpr) extends WithoutInstance
    case object OnInstance extends Invocation
  }

  /** Platform-specific untyped type parameter representation (a type parameter `Symbol` on both platforms).
    *
    * Follows the same abstract type + module pattern as [[UntypedType]] and [[UntypedExpr]].
    *
    * @since 0.4.0
    */
  type UntypedTypeParameter

  val UntypedTypeParameter: UntypedTypeParameterModule
  trait UntypedTypeParameterModule { this: UntypedTypeParameter.type =>
    def name(param: UntypedTypeParameter): String
    def upperBound(param: UntypedTypeParameter): UntypedType
    def lowerBound(param: UntypedTypeParameter): UntypedType
    def upperBoundPrint(param: UntypedTypeParameter): String =
      scala.util.Try(UntypedType.plainPrint(upperBound(param))).getOrElse(upperBound(param).toString)
    def lowerBoundPrint(param: UntypedTypeParameter): String =
      scala.util.Try(UntypedType.plainPrint(lowerBound(param))).getOrElse(lowerBound(param).toString)
  }

  /** Type parameters grouped as they appear in the method signature (e.g. `[A, B][C]` → `List(List(A, B), List(C))`).
    *
    * @since 0.4.0
    */
  type UntypedTypeParameters = List[List[UntypedTypeParameter]]

  /** Map from type parameters to their resolved types, used when applying type arguments.
    *
    * @since 0.4.0
    */
  type UntypedTypeArguments = Map[UntypedTypeParameter, ??]

  /** Describes what one step of the method builder chain expects.
    *
    * Computed by platform code from the method's type signature. Not user-facing — users work with the typed
    * [[MethodExpectation]] in the typed layer.
    *
    * @since 0.4.0
    */
  sealed trait UntypedMethodExpectation extends Product with Serializable
  object UntypedMethodExpectation {
    case object NeedsInstance extends UntypedMethodExpectation
    case class NeedsTypes(typeParams: UntypedTypeParameters) extends UntypedMethodExpectation
    case class NeedsValues(params: UntypedParameters) extends UntypedMethodExpectation
  }

  /** Platform-specific untyped parameter representation (`c.universe.TermSymbol` in 2, `quotes.reflect.Symbol` in 3)
    * together with some helper data, an [[UntypedMethod]] to which it belongs, or its index in the method's parameters
    * (useful if the parameter has a default value).
    *
    * Does not resolve the type of the parameter, yet, because it might depend on the instance's type parameters,
    * method's type parameters, etc.
    *
    * @since 0.1.0
    */
  type UntypedParameter <: UntypedParameterMethods

  val UntypedParameter: UntypedParameterModule
  trait UntypedParameterModule { this: UntypedParameter.type =>

    final def fromTyped(param: Parameter): UntypedParameter = param.asUntyped
  }

  trait UntypedParameterMethods { this: UntypedParameter =>

    def name: String
    def index: Int
    def position: Option[Position]
    def annotations: List[UntypedExpr]

    /** The types of this parameter's [[annotations]], captured separately so the typed layer can re-tag each annotation
      * expression with its type.
      *
      * Needed on Scala 2: `c.untypecheck(ann.tree)` (required before splicing an annotation tree) strips its type, so
      * the type is recorded here beforehand.
      *
      * @since 0.4.0
      */
    def annotationTypes: List[UntypedType]

    /** The annotations of the parameters this one overrides: the parameter at the same position of every method that
      * this parameter's method overrides, or - for a constructor parameter - the members that its field overrides
      * (`case class Dog(name: String) extends Animal` gets the annotations of `Animal`'s `def name`). Nearest first.
      *
      * @since 0.4.8
      */
    def inheritedAnnotations: List[UntypedExpr] = Nil

    /** The types of [[inheritedAnnotations]], as [[annotationTypes]] are of [[annotations]].
      *
      * @since 0.4.8
      */
    def inheritedAnnotationTypes: List[UntypedType] = Nil

    def isByName: Boolean
    def isVararg: Boolean
    def isImplicit: Boolean
    def hasDefault: Boolean

    /** For a by-name parameter (`a: => A`), the underlying type `A`; `None` for any non-by-name parameter.
      *
      * Normalizes a platform difference: on Scala 2 a by-name parameter's type is the applied wrapper `<byname>[A]` (so
      * `A` is recoverable as its sole type argument), while on Scala 3 it is a `ByNameType(A)` which is NOT an applied
      * type (so `typeArguments` returns `Nil`). This surfaces `A` uniformly across platforms.
      *
      * @since 0.4.0
      */
    def byNameUnderlying: Option[UntypedType]

    final def default(instanceTpe: UntypedType): Option[UntypedMethod] = UntypedMethod.defaultValue(instanceTpe)(this)

    /** The expression computing this parameter's default value in a call on `instance`, where `arguments` holds the
      * arguments of the earlier parameter lists: the default of a parameter in a later list takes all the earlier lists
      * as its own parameters (`def f(a: Int)(b: Int = a)` has `def f$default$2(a: Int): Int`).
      */
    final private[hearth] def defaultArgument(
        instanceTpe: UntypedType,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): Option[UntypedExpr] = default(instanceTpe).map { method =>
      // Default value is called on the same instance as its method. The default of a constructor of a generic
      // class is a generic method of the companion, taking the class's type parameters as its own.
      val classTypeParams = method.typeParameters.flatten
      val classTypeArgs = UntypedType.typeArguments(instanceTpe)
      if (classTypeParams.nonEmpty && classTypeParams.sizeCompare(classTypeArgs) == 0)
        method.unsafeApplyWithTypes(instanceTpe)(
          classTypeParams.zip(classTypeArgs.map(_.as_??)).toMap,
          instance,
          arguments
        )
      else method.unsafeApply(instanceTpe)(instance, arguments)
    }
  }

  /** Ordered map of [[UntypedParameter]]s by their name.
    *
    * Parameters are grouped just like the parameters list they represent.
    *
    * @since 0.1.0
    */
  type UntypedParameters = List[ListMap[String, UntypedParameter]]

  val UntypedParameters: UntypedParametersModule
  trait UntypedParametersModule { this: UntypedParameters.type =>

    final def fromTyped(typed: Parameters): UntypedParameters = typed.map { inner =>
      ListMap.from(inner.view.mapValues(_.asUntyped))
    }

    def toTyped[Instance: Type](untyped: UntypedParameters): Parameters
  }

  implicit final class UntypedParametersMethods(private val parameters: UntypedParameters) {

    def asTyped[Instance: Type]: Parameters = UntypedParameters.toTyped(parameters)
  }

  /** Map of argument values by their names.
    *
    * This map is flat because arguments would be matched by their name, so the order in which we have them here is
    * irrelevent, the important part is that all non-optional arguments should be present and have the right type.
    *
    * While it does not not verify if all arguments are present and if they have the expected type, it is expected in
    * [[UntypedMethod.unsafeApply]] that [[UntypedExpr]]s represent the values of the correct type.
    *
    * @since 0.1.0
    */
  type UntypedArguments = Map[String, UntypedExpr]
  object UntypedArguments {

    final def fromTyped(typed: Arguments): UntypedArguments = typed.view.mapValues(_.value.asUntyped).toMap
    final def toTyped(untyped: UntypedArguments): Arguments = untyped.view.mapValues(_.as_??).toMap
  }

  implicit final class UntypedArgumentsMethods(private val arguments: UntypedArguments) {

    def asTyped[Instance: Type]: Arguments = UntypedArguments.toTyped(arguments)

    def adaptToParams(
        instanceTpe: UntypedType,
        instance: Option[UntypedExpr],
        method: UntypedMethod
    ): List[List[UntypedExpr]] = {
      // The default of a parameter in a later list takes all the earlier lists as its own parameters, so the lists
      // are resolved in order.
      var resolved = arguments
      method.parameters.map { params =>
        val adapted = params.view.map { case (paramName, untyped) =>
          def defaultValue = untyped.defaultArgument(instanceTpe, instance, resolved)
          val provided = arguments.get(paramName).orElse(defaultValue).getOrElse {
            // $COVERAGE-OFF$
            hearthRequirementFailed(
              s"""Expected that ${instanceTpe.prettyPrint}'s ${method.name} parameter `$paramName` would be provided or have a default value.
                 |Ensure that all arguments are provided or have a default value.""".stripMargin
            )
            // $COVERAGE-ON$
          }
          paramName -> provided
        }.toList
        resolved = resolved ++ adapted
        // Vararg (repeated) parameters expect an Expr[Seq[A]] argument - splice it as `seq: _*`.
        adapted.map { case (paramName, provided) =>
          if (params(paramName).isVararg) adaptVarargArgument(provided) else provided
        }
      }
    }
  }

  /** Platform-specific: wraps an `Expr[Seq[A]]` argument so that it can be spliced into a vararg (repeated) parameter
    * position - the equivalent of writing `method(seq: _*)` (Scala 2) / `method(seq*)` (Scala 3) in source code.
    *
    * Used by [[UntypedArgumentsMethods.adaptToParams]] when the corresponding [[UntypedParameter]] `isVararg`.
    *
    * @since 0.4.0
    */
  protected def adaptVarargArgument(expr: UntypedExpr): UntypedExpr

  /** Platform-specific method representation (`c.universe.MethodSymbol` in 2, `quotes.reflect.Symbol` in 3).
    *
    * @since 0.1.0
    */
  type UntypedMethod <: UntypedMethodMethods

  val UntypedMethod: UntypedMethodModule
  trait UntypedMethodModule { this: UntypedMethod.type =>

    final def fromTyped(method: Method): UntypedMethod = method.asUntyped
    def toTyped[Instance: Type](untyped: UntypedMethod): Method

    /** The untyped discovery primitives behind the typed [[Method.primaryConstructorOf]]/[[Method.constructorsOf]]/
      * [[Method.methodsOf]] entry points and the [[AnonymousInstance]] method classification: respectively the primary
      * constructor of `instanceTpe` (if any), all of its constructors, and all of its methods.
      *
      * @since 0.1.0
      */
    def primaryConstructor(instanceTpe: UntypedType): Option[UntypedMethod]
    def constructors(instanceTpe: UntypedType): List[UntypedMethod]

    /** All of `instanceTpe`'s methods in a STABLE, deterministic, cross-platform-consistent order: constructor
      * arguments first (by their position in the primary constructor), then declared methods by source [[Position]],
      * then inherited/synthetic methods by name (see [[sortMethods]]).
      *
      * Establishing that order resolves each declared method's [[Position]], which is comparatively expensive (it is
      * what shows up as `positionOf` in profiles). '''Prefer the cheaper [[unsortedMethods]] unless you actually rely
      * on the ordering''' (e.g. presenting members to a user, or emitting them in a reproducible sequence).
      * `methods == sortMethods(unsortedMethods(instanceTpe))`.
      *
      * @since 0.1.0
      */
    def methods(instanceTpe: UntypedType): List[UntypedMethod]

    /** All of `instanceTpe`'s methods in raw discovery order, WITHOUT the [[sortMethods]] pass.
      *
      * Cheaper than [[methods]] - it does not resolve method [[Position]]s - but the order is unspecified and may
      * differ across platforms and compiler versions. '''Recommended''' whenever the result is only searched or
      * filtered by name (`find`/`collectFirst`/`filter`/`exists`/membership) rather than consumed as a deterministic
      * sequence.
      *
      * @since 0.4.1
      */
    def unsortedMethods(instanceTpe: UntypedType): List[UntypedMethod]

    /** The implicit (and `given`) members of `instanceTpe` - the same methods as
      * `unsortedMethods(instanceTpe).filter(_.isImplicit)` - without describing all the other members. On Scala 2 only
      * the implicit members are looked up (the compiler keeps them apart); on Scala 3 the declarations of the base
      * classes are searched instead of computing every member. Users reach it through `Method.select[A].implicitOnly`.
      */
    private[hearth] def implicitMethods(instanceTpe: UntypedType): List[UntypedMethod]

    /** The members of `instanceTpe` named `name` (all overloads) - the same methods as
      * `unsortedMethods(instanceTpe).filter(_.name == name)` - without describing all the other members. Users reach it
      * through `Method.select[A].named(name)`.
      */
    private[hearth] def unsortedMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod]

    /** The implicit members of `instanceTpe` named `name` - the same methods as
      * `unsortedMethods(instanceTpe).filter(m => m.isImplicit && m.name == name)` - describing only those. Users reach
      * it through `Method.select[A].named(name).implicitOnly`.
      */
    private[hearth] def implicitMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod]

    /** The case fields of `instanceTpe` - the same methods as `unsortedMethods(instanceTpe).filter(_.isCaseField)` -
      * without describing the other members, the companion's included: a macro expanded in a case class's companion
      * (e.g. computing the inferred type of its `val`) lists the case fields while that companion is being typed.
      */
    private[hearth] def unsortedCaseFields(instanceTpe: UntypedType): List[UntypedMethod]

    def defaultValue(instanceTpe: UntypedType)(param: UntypedParameter): Option[UntypedMethod]

    def enclosing: Option[UntypedMethod]

    /** We want to keep sorting consistent between Scala 2 and 3, and make it reasonable for both.
      *
      * The challenges are:
      *   - we want to keep methods defined in the type before all inherited or synthetic methods
      *   - we want to keep declared methods in their source order... but [[Position]] can be empty
      *   - inherited methods can come from multiple parental classes, sorting them primarily by position doesn't make
      *     sense (especially if some of these parents might give us empty [[Position]]s)
      *   - so for non-declared methods we sort by name, but for declared methods we sort by position
      *
      * Constructor arguments come first, ordered by their position in the primary constructor. Then declared
      * non-constructor-argument methods, ordered by source position. Then inherited/synthetic methods, ordered by name
      * using [[hearth.fp.NaturalLanguageOrdering]] (which handles _1, _2, ..., _10, _11 correctly), and overloads of
      * one name by their number of parameters, then by their owner's name and their order in its declarations.
      */
    final protected def sortMethods(methods: List[UntypedMethod]): List[UntypedMethod] =
      sortMethodsBy(methods)(identity)

    /** [[sortMethods]] generalized over any element type that can produce an [[UntypedMethod]] key.
      *
      * Because the sort key of each element is computed purely from that element (its ctor-arg index, declaration
      * position, or name), `sortMethodsBy(xs.filter(p)) == sortMethodsBy(xs).filter(p)` - so a caller that wants only
      * some methods (e.g. `caseFields`, `beanGetters`, `method(name)`) can filter FIRST and sort the small subset
      * instead of sorting the whole member list. Pass a `.view.filter(...)` to avoid materializing the intermediate.
      *
      * `toUntyped` is invoked exactly ONCE per element (its key is captured up front), so it is safe to pass a typed
      * `_.asUntyped`. `position` is still resolved only for declared methods (the expensive `positionOf`).
      *
      * @since 0.4.1
      */
    final private[hearth] def sortMethodsBy[M](methods: IterableOnce[M])(toUntyped: M => UntypedMethod): List[M] = {
      import scala.collection.mutable.ListBuffer
      val ctorArgs = ListBuffer.empty[(Int, M)]
      val declared = ListBuffer.empty[((Boolean, Option[Position], Int), M)]
      val others = ListBuffer.empty[(String, UntypedMethod, M)]
      methods.iterator.foreach { m =>
        val u = toUntyped(m)
        if (u.isConstructorArgument) ctorArgs += ((u.constructorArgumentIndex.getOrElse(Int.MaxValue), m))
        else if (u.isDeclared) {
          // Members of a type compiled in another run have no positions on Scala 2, and on Scala 3 they can share one,
          // so the order of the owner's declarations (which is the source order) decides then.
          val position = u.position
          declared += (((position.isEmpty, position, declarationIndex(u)), m))
        } else others += ((u.name, u, m))
      }

      val result = ListBuffer.empty[M]
      ctorArgs.sortBy(_._1).foreach { case (_, m) => result += m }
      declared.sortBy(_._1).foreach { case (_, m) => result += m }
      // Overloads share a name, and the listings discover them in different orders (all members vs the members of one
      // name), so they are ordered by their number of parameters, then by their owner's name and declaration order -
      // computed only for the names that are overloaded. Overloads with as many parameters, one of which is missing
      // from its owner's declarations, have no such order, so then the discovery order stays.
      val byName = others.toVector.sortBy(_._1)(hearth.fp.NaturalLanguageOrdering.caseInsensitive)
      var start = 0
      while (start < byName.length) {
        val name = byName(start)._1
        var end = start + 1
        while (end < byName.length && byName(end)._1 == name) end += 1
        val overloads = byName.slice(start, end)
        if (overloads.length == 1) result += overloads.head._3
        else
          overloads.groupBy(o => parameterCountForOrdering(o._2)).toVector.sortBy(_._1).foreach { case (_, sameCount) =>
            val ordered = sameCount.map(o => declarationOrder(o._2) -> o._3)
            if (sameCount.length == 1 || ordered.exists(_._1.isEmpty)) ordered.foreach(o => result += o._2)
            else ordered.sortBy(_._1.get).foreach(o => result += o._2)
          }
        start = end
      }
      result.toList
    }

    /** Index of the method among its owner's declarations, in source order. */
    protected def declarationIndex(method: UntypedMethod): Int = Int.MaxValue

    /** The full name of the method's owner and [[declarationIndex]], if the method is among the owner's declarations.
      */
    protected def declarationOrder(method: UntypedMethod): Option[(String, Int)] = None

    // The signature of a member whose type is still being inferred (`def f(a: Int) = someMacro`, expanded in its own
    // class) cannot be completed yet, and the compiler throws a `CyclicReference` - such an overload just goes last.
    private def parameterCountForOrdering(method: UntypedMethod): Int =
      try method.parameters.iterator.map(_.size).sum
      catch { case e: Throwable if e.getClass.getName.endsWith("CyclicReference") => Int.MaxValue }

    // Defaults methods' positions are 1-indexed. They are named `methodName$default$indexOfParameter`.

    final protected def defaultValueMethodName(methodName: String, idx: Int): String = methodName + "$default$" + idx

    final protected val possibleConstructorNames: List[String] = List(
      "<init>", // Ctor of non-case class (no `apply`) has `<init>$default$idx` default (on Scala 2, unencoded).
      "apply", // Ctor of case class on Scala 2 has `apply$default$idx` default (= `apply` method).
      "$lessinit$greater" // Ctor of case class on Scala 3 has `$lessinit$greater$default$idx` (no `apply` but encoded).
    )
  }

  trait UntypedMethodMethods { this: UntypedMethod =>

    /** Resolves this untyped method against instance type `Instance`, producing a typed [[Method]] builder chain (its
      * parameter/return types resolved against `Instance`).
      *
      * @since 0.1.0
      */
    def asTyped[Instance: Type]: Method = UntypedMethod.toTyped(this)

    def invocation: Invocation

    def hasTypeParameters: Boolean
    def typeParameters: UntypedTypeParameters
    def parameters: UntypedParameters

    def methodExpectations(instanceTpe: UntypedType): List[UntypedMethodExpectation]

    /** Low-level, unchecked method application: builds the call AST directly, WITHOUT validating that all arguments are
      * present or well-typed. Prefer the safe typed API - `apply` on a pattern-matched [[Method]] variant, or
      * [[Method.fold]]/[[Method.foldF]] - which enforce the builder-chain contract.
      *
      * @since 0.1.0
      */
    def unsafeApply(instanceTpe: UntypedType)(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr
    def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr
    final def unsafeApplyNoInstance(instanceTpe: UntypedType)(arguments: UntypedArguments): UntypedExpr =
      unsafeApply(instanceTpe)(None, arguments)
    final def unsafeApplyInstance(
        instanceTpe: UntypedType
    )(instance: UntypedExpr, arguments: UntypedArguments): UntypedExpr =
      unsafeApply(instanceTpe)(Some(instance), arguments)

    def name: String
    def position: Option[Position]

    def annotations: List[UntypedExpr]

    /** The types of this method's [[annotations]], captured separately so the typed layer can re-tag each annotation
      * expression with its type. Needed on Scala 2, where `c.untypecheck(ann.tree)` (required before splicing an
      * annotation tree) strips its type.
      *
      * @since 0.4.0
      */
    def annotationTypes: List[UntypedType]

    /** The annotations of the methods this one overrides (or implements), nearest first.
      *
      * @since 0.4.8
      */
    def inheritedAnnotations: List[UntypedExpr] = Nil

    /** The types of [[inheritedAnnotations]], as [[annotationTypes]] are of [[annotations]].
      *
      * @since 0.4.8
      */
    def inheritedAnnotationTypes: List[UntypedType] = Nil

    def isConstructor: Boolean

    def isConstructorArgument: Boolean
    def constructorArgumentIndex: Option[Int]

    /** Whether this method is a case-class field accessor.
      *
      * Singletons (case objects, parameterless Scala 3 enum cases) are NOT case-class fields - they are routed to
      * [[SingletonValue]] instead.
      *
      * @since 0.1.0
      */
    def isCaseField: Boolean

    /** Whether this member is a `val` / stable value member.
      *
      * This is not limited to concrete backing fields: it also holds for stable *deferred* (abstract) accessors and for
      * inherited constructor-`val` fields. Consequently an inherited public `val` surfaces as
      * `isVal && isInherited && isAvailable(...)`, rather than as the subclass's private param-accessor plumbing.
      *
      * @since 0.1.0
      */
    def isVal: Boolean
    def isVar: Boolean
    def isLazy: Boolean
    def isDef: Boolean

    /** Whether this member is declared directly on the instance type (as opposed to inherited or synthetic).
      *
      * `isInherited` is derived as `!isDeclared && !isSynthetic`.
      *
      * @since 0.1.0
      */
    def isDeclared: Boolean

    /** Whether this member was synthesized by the compiler (e.g. an accessor or `copy`/`apply` helper).
      *
      * @since 0.1.0
      */
    def isSynthetic: Boolean
    final def isInherited: Boolean = !isDeclared && !isSynthetic
    def isImplicit: Boolean

    /** Whether calling this method only wraps its single argument to add methods to it (`x.method` desugared to
      * `Wrapper(x).method`): an implicit conversion, also the one of an implicit class, or the constructor of an
      * implicit class (`new Wrapper(x).method` written explicitly).
      */
    private[hearth] def isReceiverWrapper: Boolean = isImplicit

    def isFinal: Boolean
    def isAbstract: Boolean

    /** Whether this method overrides a member of a supertype.
      *
      * '''Cross-platform divergence (semantic vs syntactic).''' Scala 2 computes this '''semantically'''
      * (`symbol.overrides.nonEmpty`), while Scala 3 computes it '''syntactically''' (`Flags.Override`). They therefore
      * disagree in two cases:
      *   - `java.lang.Object` methods: `true` on Scala 2 (they override members inherited from `Any`), `false` on Scala
      *     3 (`Object` is the root class);
      *   - a concrete method that implements an abstract member '''without''' writing the `override` keyword (which is
      *     legal Scala): `true` on Scala 2 (it does override), `false` on Scala 3 (no `override` modifier present).
      *
      * Cross-platform derivation code must not branch on this predicate where either case can occur.
      *
      * @since 0.1.0
      */
    def isOverride: Boolean

    /** Whether this member is (unqualified) `private`.
      *
      * Qualified visibility is normalized: `private[pkg]` yields `isPrivate == false` with
      * `privateWithin == Some("pkg")`. To detect qualified-private members, check [[privateWithin]] rather than
      * assuming `isPrivate` covers them.
      *
      * @since 0.1.0
      */
    def isPrivate: Boolean

    /** Whether this member is (unqualified) `protected`.
      *
      * As with [[isPrivate]], qualified visibility is normalized: `protected[pkg]` yields `isProtected == false` with
      * `protectedWithin == Some("pkg")`.
      *
      * @since 0.1.0
      */
    def isProtected: Boolean

    /** The enclosing package/type name of a qualified-private member (`private[pkg]` -> `Some("pkg")`), else `None`.
      *
      * @see
      *   [[isPrivate]] for the normalization contract
      *
      * @since 0.1.0
      */
    def privateWithin: Option[String]

    /** The enclosing package/type name of a qualified-protected member (`protected[pkg]` -> `Some("pkg")`), else
      * `None`.
      *
      * @see
      *   [[isProtected]] for the normalization contract
      *
      * @since 0.1.0
      */
    def protectedWithin: Option[String]

    /** Whether this member is reachable under the given [[Accessible]] scope.
      *
      * @since 0.1.0
      *
      * @param scope
      *   the accessibility scope to check against
      * @return
      *   `true` if the member is available in that scope
      */
    def isAvailable(scope: Accessible): Boolean

    def paramTypePrints(instanceTpe: UntypedType): (List[List[(String, String)]], String)
    def signatureSegments(instanceTpe: UntypedType): List[String]

    @scala.annotation.nowarn("msg=unused explicit parameter")
    def paramTypePrints(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): (List[List[(String, String)]], String) =
      paramTypePrints(instanceTpe)
    @scala.annotation.nowarn("msg=unused explicit parameter")
    def signatureSegments(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): List[String] =
      signatureSegments(instanceTpe)

    /** Renders the method's full signature (modifiers/keywords, type and value parameter clauses, return type), colored
      * per the given [[hearth.treeprinter.SyntaxHighlight]].
      *
      * The shared engine behind [[plainPrint]] (uncolored, a stable comparison key) and [[prettyPrint]] (ANSI-colored
      * for display) - the same printing-trio pattern used by the `Expr`/`Type` printers.
      *
      * @since 0.4.0
      *
      * @param instanceTpe
      *   the type the method is rendered as a member of
      * @param hl
      *   the syntax highlighter controlling coloring (`plain` for none, `ANSI` for color)
      */
    /** The visibility modifier as written in the source: `private`, `protected`, `private[X]` or `protected[X]`, and
      * `public` for a member without one. `private[this]` is `private` (Scala 3 does not tell them apart).
      *
      * E.g. for an error message saying where a member is accessible.
      *
      * @since 0.4.7
      */
    final def visibilityString: String =
      renderVisibility(hearth.treeprinter.SyntaxHighlight.plain).getOrElse("public")

    private def renderVisibility(hl: hearth.treeprinter.SyntaxHighlight): Option[String] = {
      def modifier(keyword: String, within: Option[String]): String =
        hl.highlightKeyword(keyword) + within.fold("")(scope => "[" + hl.highlightTypeDef(scope) + "]")
      if (isPrivate) Some(modifier("private", privateWithin))
      else if (isProtected) Some(modifier("protected", protectedWithin))
      else
        privateWithin
          .map(scope => modifier("private", Some(scope)))
          .orElse(protectedWithin.map(scope => modifier("protected", Some(scope))))
    }

    @scala.annotation.nowarn("msg=unused value|discarded non-Unit value")
    final def renderSignature(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): String = {
      val sb = new StringBuilder
      val typeName = {
        val raw = instanceTpe.plainPrint
        if (hl.TypeDefColor.isEmpty) raw else hl.highlightTypeDef(raw)
      }
      val (_, returnType) = paramTypePrints(instanceTpe, hl)

      if (isConstructor) {
        sb.append(hl.highlightKeyword("new")).append(" ").append(typeName)
      } else {
        sb.append(typeName).append(": ")
        renderVisibility(hl).foreach(visibility => sb.append(visibility).append(" "))
        if (isImplicit) sb.append(hl.highlightKeyword("implicit")).append(" ")
        if (isFinal) sb.append(hl.highlightKeyword("final")).append(" ")
        if (isAbstract && isOverride) sb.append(hl.highlightKeyword("abstract")).append(" ")
        if (isOverride) sb.append(hl.highlightKeyword("override")).append(" ")
        if (isLazy)
          sb.append(hl.highlightKeyword("lazy")).append(" ").append(hl.highlightKeyword("val")).append(" ")
        else if (isVal) sb.append(hl.highlightKeyword("val")).append(" ")
        else if (isVar) sb.append(hl.highlightKeyword("var")).append(" ")
        else sb.append(hl.highlightKeyword("def")).append(" ")
        sb.append(name)
      }

      signatureSegments(instanceTpe, hl).foreach(seg => sb.append(seg))

      if (!isConstructor && returnType.nonEmpty) {
        val _ = sb.append(": ").append(returnType)
      }

      sb.result()
    }

    final def plainPrint(instanceTpe: UntypedType): String =
      renderSignature(instanceTpe, hearth.treeprinter.SyntaxHighlight.plain)

    final def prettyPrint(instanceTpe: UntypedType): String =
      renderSignature(instanceTpe, hearth.treeprinter.SyntaxHighlight.ANSI)
  }

  implicit final lazy val UntypedMethodOrdering: Ordering[UntypedMethod] = {
    // Stabilize order in case of https://github.com/scala/scala3/issues/21672 (does not solve the warnings!)
    implicit val nameOrdering: Ordering[String] = hearth.fp.NaturalLanguageOrdering.caseInsensitive
    Ordering.by[UntypedMethod, (Option[Int], Option[Position], String)](m =>
      (m.constructorArgumentIndex, m.position, m.name)
    )
  }
}
