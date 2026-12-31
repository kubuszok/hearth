package hearth
package untyped

import hearth.fp.ignore
import hearth.fp.data.*
import scala.collection.immutable.ListMap

trait UntypedTypesScala3 extends UntypedTypes { this: MacroCommonsScala3 =>

  import quotes.*, quotes.reflect.*

  final override type UntypedType = TypeRepr

  object UntypedType extends UntypedTypeModule {

    object platformSpecific {

      /** `dealias` cannot see through a recursive alias (`type R = (Int, Option[R])`): it stays the alias' `TypeRef`.
        * Here it is unfolded one step, to `(Int, Option[R])`, with the recursive mention kept as the alias - an
        * ordinary type (`translucentSuperType` would leave it as a compiler-internal `LazyRef`, which has no source
        * representation).
        */
      def unfoldRecursiveAlias(tpe: TypeRepr): Option[TypeRepr] = tpe.dealias match {
        case alias: TypeRef if alias.typeSymbol.isAliasType && !alias.isOpaqueAlias =>
          val aliasSymbol = alias.typeSymbol
          def restoreAlias(t: TypeRepr): TypeRepr = t match {
            case _: TypeRef                               => t
            case AppliedType(tycon, args)                 => tycon.appliedTo(args.map(restoreAlias))
            case AndType(left, right)                     => AndType(restoreAlias(left), restoreAlias(right))
            case OrType(left, right)                      => OrType(restoreAlias(left), restoreAlias(right))
            case other if other.typeSymbol == aliasSymbol => alias
            case other                                    => other
          }
          // The compiler's `=:=`, as `isSameAs` dealiases with this method.
          Some(restoreAlias(alias.translucentSuperType.dealias)).filter(quotes.reflect.TypeReprMethods.=:=(_)(alias))
        case _ => None
      }

      /** `dealias` that also unfolds a recursive alias, see [[unfoldRecursiveAlias]]. */
      def dealiasRecursive(tpe: TypeRepr): TypeRepr = unfoldRecursiveAlias(tpe).getOrElse(tpe.dealias)

      def subtypeName(subtype: Symbol): String = {
        val name = subtype.name
        if name.endsWith('$'.toString) then name.dropRight(1) else name
      }

      /** Whether `module` is an object nested (possibly through other objects) in a class or trait: such an object is a
        * member of an instance, not static.
        */
      private def isInstanceNestedModule(module: Symbol): Boolean = {
        def ownedByInstance(owner: Symbol): Boolean =
          if owner.isNoSymbol || owner.isPackageDef || !owner.isClassDef then false
          else if owner.flags.is(Flags.Module) then ownedByInstance(owner.owner)
          else true
        module.flags.is(Flags.Module) && module.isClassDef && ownedByInstance(module.owner)
      }

      /** `symbol.typeRef`/`termRef` refer to a member through its owner's `this` (`Shape.this.Empty$`), which is only
        * valid inside the owner. When the owner is an object nested in a class, the macro expands outside of it, and
        * erasure fails to reach `Shape.this` ("missing outer accessor"), so we refer to such objects by their path from
        * the enclosing class instead (`Outer.this.Shape.Empty$`).
        */
      private def throughModulePaths(tpe: TypeRepr): TypeRepr = tpe match {
        case thisType: ThisType if isInstanceNestedModule(thisType.typeSymbol) =>
          val moduleClass = thisType.typeSymbol
          thisType.tref match {
            case TypeRef(qualifier, _) => TermRef(throughModulePaths(qualifier), moduleClass.companionModule.name)
            case _                     => tpe
          }
        case termRef @ TermRef(qualifier, _) =>
          val rewritten = throughModulePaths(qualifier)
          if rewritten eq qualifier then termRef else rewritten.select(termRef.termSymbol)
        case typeRef @ TypeRef(qualifier, _) =>
          val rewritten = throughModulePaths(qualifier)
          if rewritten eq qualifier then typeRef else rewritten.select(typeRef.typeSymbol)
        case AppliedType(tycon, args) =>
          val rewritten = throughModulePaths(tycon)
          if rewritten eq tycon then tpe else rewritten.appliedTo(args)
        case _ => tpe
      }

      /** Re-anchors a subtype's prefix at the prefix of the type asked about. A member of a trait used through a stable
        * path to an object extending it (`Obj.Member`) must be seen from that path, not from the trait's `this`
        * (`Trait.this.Member`), which is not a subtype of `Obj.Member` - so `Expr.singletonOf(child).upcast[Parent]`
        * would fail for children of a sealed type declared in a trait and asked about through a mixing-in object.
        */
      private def throughInstancePrefix(instanceTpe: UntypedType, tpe: TypeRepr): TypeRepr =
        // The `TypeRef`/`TermRef` extractors can throw on refs whose name kind does not match (e.g. Java enum values).
        try
          (dealiasRecursive(instanceTpe) match {
            case TypeRef(qual: TermRef, _)                 => Some(qual)
            case AppliedType(TypeRef(qual: TermRef, _), _) => Some(qual)
            case _                                         => None
          }) match {
            case Some(qual) =>
              val asked = dealiasRecursive(instanceTpe)
              // Symbols selected along the path from `qual` to the asked type, each paired with the prefix selecting it
              // (e.g. for `Obj.Outer.Inner` and `qual = Obj.type`: `(Outer, Obj.Outer)`, `(Inner, Obj.Outer.Inner)`).
              def pathOf(t: TypeRepr, acc: List[(Symbol, TypeRepr)]): List[(Symbol, TypeRepr)] = t match {
                case TypeRef(pre, _)       => pathOf(pre, (t.typeSymbol, t) :: acc)
                case TermRef(pre, _)       => pathOf(pre, (t.termSymbol, t) :: acc)
                case AppliedType(tycon, _) => pathOf(tycon, acc)
                case _                     => acc
              }
              val path = pathOf(asked, Nil)
              // Whether `c.this` (the root of the child's prefix) can be named from outside at all: a class nested
              // (possibly through objects) in an instance - a trait or class - has no stable path, unlike a top-level
              // class or a member of a static object.
              def isStaticallyAddressable(c: Symbol): Boolean = {
                def loop(s: Symbol): Boolean =
                  if s.isNoSymbol || s.isPackageDef then true
                  else if s.flags.is(Flags.Module) && s.isClassDef then loop(s.owner)
                  else false
                loop(c.owner)
              }
              // What to put in place of `ThisType(c)` at the root of the child's prefix: `qual` itself when it is
              // already a subtype of `c` (a member of a trait used through an object extending it), otherwise - only
              // when `c` is not statically addressable on its own - the prefix selecting `c` (or `c`'s companion, for
              // a module class like an enum's companion, whose `this` the cases are reached through) from `qual`.
              def replacement(c: Symbol): Option[TypeRepr] =
                if qual <:< c.typeRef then Some(qual)
                else if isStaticallyAddressable(c) then None
                else
                  path.find(_._1 == c).map(_._2).orElse {
                    if c.flags.is(Flags.Module) then path
                      .find(p => p._1.isClassDef && p._1.companionModule.moduleClass == c)
                      .map(p => qual.select(p._1.companionModule))
                    else None
                  }
              def rewrite(t: TypeRepr): TypeRepr = t match {
                case thisType: ThisType              => replacement(thisType.typeSymbol).getOrElse(t)
                case termRef @ TermRef(qualifier, _) =>
                  val rewritten = rewrite(qualifier)
                  if rewritten eq qualifier then termRef else rewritten.select(termRef.termSymbol)
                case typeRef @ TypeRef(qualifier, _) =>
                  val rewritten = rewrite(qualifier)
                  if rewritten eq qualifier then typeRef else rewritten.select(typeRef.typeSymbol)
                case AppliedType(tycon, args) =>
                  val rewritten = rewrite(tycon)
                  if rewritten eq tycon then t else rewritten.appliedTo(args)
                case _ => t
              }
              rewrite(tpe)
            case None => tpe
          }
        catch { case _: ClassCastException => tpe }

      /** Applies type arguments from supertype to subtype if there are any */
      def subtypeTypeOf(instanceTpe: UntypedType, subtype: Symbol): UntypedType = {
        val tpe = throughInstancePrefix(instanceTpe, subtypeTypeOfSymbol(instanceTpe, subtype))
        def ownedByInstanceNestedModule(owner: Symbol): Boolean =
          !owner.isNoSymbol && !owner.isPackageDef &&
            (isInstanceNestedModule(owner) || ownedByInstanceNestedModule(owner.owner))
        if !ownedByInstanceNestedModule(subtype.owner) then tpe
        else
          // The `TypeRef`/`TermRef` extractors can throw on refs whose name kind does not match (e.g. Java enum values).
          try throughModulePaths(tpe)
          catch { case _: ClassCastException => tpe }
      }

      private def subtypeTypeOfSymbol(instanceTpe: UntypedType, subtype: Symbol): UntypedType =
        // A parameterless enum case or a Java enum constant is a `val`: the compiler refers to it with a `TermRef`
        // (`Color.Red.type`), and only that resolves the case's own `Mirror.Singleton` and `ValueOf`, and is a supertype
        // of a reference to the value. A `TypeRef` on the term prints the same, but implicit search treats it as the
        // enum, and a reference to the value is not its subtype.
        if subtype.isTerm then subtype.termRef
        else
          subtype.primaryConstructor.paramSymss match {
            // subtype takes type parameters
            case typeParamSymbols :: _ if typeParamSymbols.exists(_.isType) =>
              // An alias' symbol and type arguments need not line up with the parent's type parameters
              // (`type U[A] = Parent[Any, A]`, possibly chained, renamed or reordered), so we use the dealiased type.
              val parentTpe = instanceTpe.dealias
              // we have to figure how subtypes type params map to parent type params
              val appliedTypeByParam: Map[String, TypeRepr] =
                subtype.typeRef
                  .baseType(parentTpe.typeSymbol)
                  .typeArgs
                  .zip(parentTpe.typeArgs)
                  .foldLeft(Map.empty[String, TypeRepr]) { case (found, (inSubtype, inParent)) =>
                    inferTypeParams(subtype, inSubtype, inParent, found)
                  }
              // A type param which the parent's type arguments do not determine can be anything.
              subtype.typeRef.appliedTo(
                typeParamSymbols
                  .map(param => appliedTypeByParam.getOrElse(param.name, unknownTypeArgument(subtype, param.name)))
              )
            // subtype is monomorphic
            case _ =>
              subtype.typeRef
          }

      /** Finds what the type params of `subtype` are when `inSubtype`, a type mentioning them, is `actual`, e.g. that
        * `X` is `Int` when `List[X]` is `List[Int]`.
        */
      private def inferTypeParams(
          subtype: Symbol,
          inSubtype: TypeRepr,
          actual: TypeRepr,
          found: Map[String, TypeRepr]
      ): Map[String, TypeRepr] = {
        def isTypeParam(symbol: Symbol): Boolean = symbol.isTypeParam && symbol.owner == subtype
        inSubtype.dealias match {
          case AppliedType(constructor, args) =>
            actual.dealias match {
              case AppliedType(actualConstructor, actualArgs)
                  if args.sizeIs == actualArgs.size &&
                    (isTypeParam(constructor.typeSymbol) || constructor.typeSymbol == actualConstructor.typeSymbol) =>
                (constructor :: args).zip(actualConstructor :: actualArgs).foldLeft(found) {
                  case (found, (inSubtype, actual)) => inferTypeParams(subtype, inSubtype, actual, found)
                }
              case _ => found
            }
          case param if isTypeParam(param.typeSymbol) && !found.contains(param.typeSymbol.name) =>
            found.updated(param.typeSymbol.name, actual)
          case _ => found
        }
      }

      private def unknownTypeArgument(subtype: Symbol, paramName: String): TypeRepr =
        subtype.typeRef.memberType(subtype.typeMember(paramName)) match {
          // Only a wildcard with the bounds of the param is of the same kind, when it is a type constructor.
          case bounds @ TypeBounds(_, _: TypeLambda) => bounds
          case _                                     => TypeBounds.empty
        }

      def symbolAvailable(symbol: Symbol, scope: Accessible): Boolean = {
        // For setters (name_=), visibility may only be recorded on the corresponding getter/val.
        // Look it up so that e.g. private[scala] var next propagates to next_=.
        val effectiveSymbol =
          if symbol.name.endsWith("_=") then symbol.owner.fieldMember(symbol.name.stripSuffix("_=")) match {
            case s if !s.isNoSymbol => s
            case _                  => symbol
          }
          else symbol

        val owner = effectiveSymbol.owner
        val enclosing = Symbol.spliceOwner
        def enclosings = Iterator.iterate(enclosing)(_.owner).takeWhile(!_.isNoSymbol)

        def isPrivate: Boolean = effectiveSymbol.flags.is(Flags.Private)
        def isProtected: Boolean = effectiveSymbol.flags.is(Flags.Protected)

        def isPublic: Boolean =
          !isPrivate && !isProtected && effectiveSymbol.privateWithin.isEmpty && effectiveSymbol.protectedWithin.isEmpty
        // `private` (and `protected`) members can be referred to from anywhere inside the owner - its methods, vals and
        // nested definitions, which is what the splice owner usually is - and from the owner's companion.
        def withItsCompanions(sym: Symbol): Set[Symbol] = if sym.isPackageDef then Set(sym)
        else {
          val companionModule = sym.companionModule
          val companionModuleClass = if companionModule.isNoSymbol then companionModule else companionModule.moduleClass
          val module = if sym.flags.is(Flags.Module) && !sym.isClassDef then sym.moduleClass else Symbol.noSymbol
          Set(sym, sym.companionClass, companionModule, companionModuleClass, module).filterNot(_.isNoSymbol)
        }
        def isInsideOwnerOrItsCompanion: Boolean = {
          val candidates = withItsCompanions(owner)
          enclosings.exists(candidates)
        }
        // Scala 3 infers `private[this]` (`Local`) for plain `private` definitions, so the two cannot be told apart and
        // are treated alike. `protected` is not extended to subclasses: there a member can be selected only on a value
        // of the subclass' type, and we do not know which value the macro will select it on.
        def isPrivateButInTheSameClass: Boolean = isPrivate && isInsideOwnerOrItsCompanion
        def isProtectedButInTheSameClass: Boolean = isProtected && isInsideOwnerOrItsCompanion
        def isPrivateWithinButInTheRightPlace: Boolean =
          effectiveSymbol.privateWithin.orElse(effectiveSymbol.protectedWithin).exists { pw =>
            val qualifiers = withItsCompanions(pw.typeSymbol)
            enclosings.exists(qualifiers)
          }

        scope match {
          case Everywhere => isPublic
          case AtCallSite =>
            isPublic || isPrivateButInTheSameClass || isProtectedButInTheSameClass || isPrivateWithinButInTheRightPlace
          case Anywhere                          => true
          case Accessible.ReservedForFutureCases => false
        }
      }

      // NOTE: on Scala 3, `Symbol.pos` under `-Xcheck-macros` warns "Missing symbol position (defaulting to
      // position 0)" for any symbol that has a source file but no span, and then returns a fabricated
      // position-0 `Some` instead of `None`. Synthetic members (e.g. a case class's `_1`..`_N` accessors, pickled
      // into TASTy without spans) never have a user-meaningful source position, so for them we return `None`
      // WITHOUT calling `.pos`. For everything else we keep calling `.pos` on purpose: if that warning ever
      // fires for a new kind of symbol, treat it as a signal - find out which symbol it is and decide
      // explicitly how to handle it (e.g. add another `None` case here, as was done for `Flags.Synthetic`;
      // note that members read from TASTy of another compilation unit also lack spans, so they are the likely
      // next hit - guarding them means returning `None` for `!symbol.isDefinedInCurrentRun` too, at the cost
      // of `Type.position`/`Method.position` becoming `None` for classpath types, like on Scala 2), rather
      // than blanket-mapping fake positions to `None`, which would hide the next case from us.
      def positionOf(symbol: Symbol): Option[Position] =
        if symbol.flags.is(Flags.Synthetic) then None
        else
          symbol.pos
            // Removes values like "/BCDEF/java.base/java/lang/Object.sig" which are not actual positions.
            .filterNot(_.sourceFile.path.endsWith(".sig"))

      implicit val symbolOrdering: Ordering[Symbol] = {
        val stringSorting = hearth.fp.NaturalLanguageOrdering.caseSensitive
        Ordering.by((_: Symbol).pos).orElse(stringSorting.on((_: Symbol).name))
      }

      private def callReflectMethod[R](tpe: TypeRepr, methodName: String): R = {
        val q = quotes
        val reflectModule = ReflectMethodCache.method(q.getClass, "reflect").invoke(q)
        val typeReprMethods = ReflectMethodCache.method(reflectModule.getClass, "TypeReprMethods").invoke(reflectModule)
        val method = ReflectMethodCache.method(typeReprMethods.getClass, methodName, classOf[Object])
        method.invoke(typeReprMethods, tpe).asInstanceOf[R]
      }
      def typeReprBaseClasses(tpe: TypeRepr): List[Symbol] =
        callReflectMethod[List[Symbol]](tpe, "baseClasses")

      // `TypeReprMethods` has no `parents` member on Scala 3.3.x (only `baseClasses`), and `Symbol.declaredParents`
      // does not exist there either. We derive the *direct* parents from the linearization: a base class is a direct
      // parent when no other base class (other than the type itself) has it among ITS own base classes. The result is
      // resolved against the instance type via `baseType` so type arguments are propagated.
      def typeReprDirectParents(tpe: TypeRepr): List[TypeRepr] = {
        val selfSym = tpe.typeSymbol
        val bases = typeReprBaseClasses(tpe).filterNot(_ == selfSym)
        // baseClasses of each base (excluding the base itself and self), used to drop transitive ancestors.
        val ancestorsOfBases: Set[Symbol] =
          bases.flatMap(b => typeReprBaseClasses(b.typeRef).filterNot(s => s == b || s == selfSym)).toSet
        // The linearization lists the mixins last-declared first (`class C extends A with T1 with T2` gives T2, T1, A),
        // so reversing it gives the declaration order.
        bases.filterNot(ancestorsOfBases.contains).reverse.map(tpe.baseType)
      }

      /** The annotations written on `symbol`, in declaration order.
        *
        * The compiler keeps them in the reverse order (each one is prepended when it is entered), and adds annotations
        * of its own (`scala.annotation.internal.SourceFile` on top-level classes, `Child` on sealed ones, ...).
        */
      def sourceAnnotations(symbol: Symbol): List[Term] =
        symbol.annotations.reverse.filterNot(_.tpe.typeSymbol.fullName.startsWith("scala.annotation.internal."))

      /** Makes an annotation tree obtained from `Symbol.annotations` spliceable into macro output.
        *
        * On Scala 3, annotation trees carry no source spans, so splicing them into the macro result is rejected by
        * `-Xcheck-macros` ("position not set"). There is no public API to set a span on an existing tree, but every
        * tree created through the public `quotes.reflect` constructors is automatically assigned the macro-expansion
        * position. So we rebuild the annotation tree node by node: this preserves the structure (constructor call +
        * argument trees), keeping macro-time reading (e.g. `DestructuredExpr`, `Expr.semiEval`) intact while making the
        * tree safe to splice.
        *
        * Tree shapes that cannot appear in (or are irrelevant for) annotation constructor calls are returned as-is.
        */
      // The type of `@(A @field)` is `A @field`: its meta-annotations only tell the compiler where to put it.
      def annotationType(annotation: Term): TypeRepr = {
        def withoutMetaAnnotations(tpe: TypeRepr): TypeRepr = tpe match {
          case AnnotatedType(underlying, _) => withoutMetaAnnotations(underlying)
          case other                        => other
        }
        withoutMetaAnnotations(annotation.tpe)
      }

      def repositionAnnotation(annotation: Term): Term = {
        def rebuild(term: Term): Term = term match {
          case Apply(fun, args)      => Apply(rebuild(fun), args.map(rebuild))
          case TypeApply(fun, args)  => TypeApply(rebuild(fun), args.map(arg => Inferred(arg.tpe)))
          case Select(qualifier, _)  => Select(rebuild(qualifier), term.symbol)
          case New(tpt)              => New(Inferred(tpt.tpe))
          case Literal(constant)     => Literal(constant)
          case ident: Ident          => if ident.symbol.isTerm then Ref(ident.symbol) else ident
          case Typed(expr, tpt)      => Typed(rebuild(expr), Inferred(tpt.tpe))
          case NamedArg(name, arg)   => NamedArg(name, rebuild(arg))
          case Repeated(elems, tpt)  => Repeated(elems.map(rebuild), Inferred(tpt.tpe))
          case Inlined(_, Nil, body) => rebuild(body)
          case other                 => other
        }
        rebuild(annotation)
      }
    }
    import platformSpecific.*

    override def fromTyped[A: Type]: UntypedType = TypeRepr.of[A]
    override def toTyped[A](untyped: UntypedType): Type[A] =
      withoutAnnotatedWildcards(untyped).asType.asInstanceOf[Type[A]]

    // A field `next: List[A @uncheckedVariance]` of `::[?]` has the type `List[(?) @uncheckedVariance]`. Members of such
    // a type get the wildcard itself as their type, while for `List[?]` the compiler uses its bound.
    private def withoutAnnotatedWildcards(tpe: UntypedType): UntypedType = {
      def wildcard(arg: TypeRepr): Option[TypeBounds] = arg match {
        case AnnotatedType(underlying, _) => wildcard(underlying)
        case bounds: TypeBounds           => Some(bounds)
        case _                            => None
      }
      tpe match {
        case AppliedType(constructor, args) if args.exists {
              case a: AnnotatedType => wildcard(a).isDefined; case _ => false
            } =>
          constructor.appliedTo(args.map(arg => wildcard(arg).getOrElse(arg)))
        case _ => tpe
      }
    }

    override def position(untyped: UntypedType): Option[Position] = positionOf(untyped.typeSymbol)

    override def fromClassName(fullyQualifiedName: String): UntypedType =
      Symbol.requiredClass(fullyQualifiedName).typeRef

    override def fromClass(clazz: java.lang.Class[?]): UntypedType =
      TypeRepr.typeConstructorOf(clazz)

    override def isInJavaLangPackage(instanceTpe: UntypedType): Boolean = {
      val sym = instanceTpe.dealias.typeSymbol
      !sym.isNoSymbol && sym.owner.isPackageDef && sym.owner.fullName == "java.lang"
    }

    override def isOpaqueType(instanceTpe: UntypedType): Boolean = {
      val sym = instanceTpe.dealias.typeSymbol
      !isWildcard(instanceTpe) && !sym.isNoSymbol && sym.flags.is(Flags.Opaque)
    }

    override def opaqueUnderlyingType(instanceTpe: UntypedType): Option[UntypedType] = {
      // `TypeRef.translucentSuperType` is the compiler-supported way of looking through an opaque type:
      // on an opaque TypeRef it returns `symbol.opaqueAlias.asSeenFrom(prefix, owner)` - the real RHS,
      // visible from outside the defining scope, correct through bounds (`opaque type X <: Int = Int`
      // resolves to `Int`, not the bound), nested opaque chains, and path-dependent prefixes.
      @scala.annotation.tailrec
      def loop(tpe: TypeRepr): TypeRepr = tpe match {
        case tr: TypeRef if tr.isOpaqueAlias                          => loop(tr.translucentSuperType.dealias)
        case AppliedType(tycon: TypeRef, args) if tycon.isOpaqueAlias =>
          tycon.translucentSuperType.dealias match {
            // For parameterized opaques (`opaque type Wrapper[A] = List[A]`) the translucent supertype of the
            // bare constructor is a TypeLambda - re-apply the original type arguments so that `Wrapper[Int]`
            // resolves to `List[Int]` rather than the bare `List` constructor (`appliedTo` beta-reduces).
            case tl: TypeLambda => loop(tl.appliedTo(args).dealias)
            // Not expected for an opaque constructor, but if the RHS is not a type lambda, stop here rather
            // than dropping the type arguments.
            case _ => tpe
          }
        case _ => tpe
      }
      val result = loop(instanceTpe.dealias)
      if result =:= instanceTpe then None else Some(result)
    }

    override private[hearth] def mentionsTypeParamOfWildcard(tpe: UntypedType): Boolean = tpe match {
      case AppliedType(constructor, args) => (constructor :: args).exists(mentionsTypeParamOfWildcard)
      case TypeBounds(low, high)          => mentionsTypeParamOfWildcard(low) || mentionsTypeParamOfWildcard(high)
      case AndType(left, right)           => mentionsTypeParamOfWildcard(left) || mentionsTypeParamOfWildcard(right)
      case OrType(left, right)            => mentionsTypeParamOfWildcard(left) || mentionsTypeParamOfWildcard(right)
      case ref: TypeRef                   =>
        ref.typeSymbol.isTypeParam && (ref.qualifier match {
          case AppliedType(_, args) => args.exists { case _: TypeBounds => true; case _ => false }
          case _                    => false
        })
      case _ => false
    }

    override private[hearth] def byNameUnderlying(paramTpe: UntypedType): Option[UntypedType] = paramTpe match {
      case ByNameType(underlying) => Some(underlying)
      case _                      => None
    }

    // Only a proper type is a subtype of `Any` (a type constructor is a subtype of `AnyKind` only), except for a
    // wildcard, whose bounds can be.
    override def isProperType(instanceTpe: UntypedType): Boolean = instanceTpe.dealias match {
      case _: TypeBounds => false
      case tpe           => tpe <:< TypeRepr.of[Any]
    }

    override def isTuple(instanceTpe: UntypedType): Boolean = {
      val tupleBase = fromTyped[Tuple]
      val nonEmptyBase = fromTyped[NonEmptyTuple]
      // `Nothing` and `Null` are subtypes of `Tuple` too, but they are not tuples.
      !(instanceTpe <:< fromTyped[Null]) && instanceTpe <:< tupleBase && !(instanceTpe =:= tupleBase) &&
      !(instanceTpe =:= nonEmptyBase)
    }

    private lazy val tupleConsSymbol: Symbol = Symbol.requiredClass("scala.*:")

    override def unionOf(members: NonEmptyList[UntypedType]): Option[UntypedType] =
      Some(members.tail.foldLeft(members.head)(OrType(_, _)))

    override def unionMembers(instanceTpe: UntypedType): Option[List[UntypedType]] = {
      def members(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match {
        case OrType(left, right) => members(left) ++ members(right)
        case _                   => List(tpe)
      }
      instanceTpe.dealias match {
        case union: OrType => Some(members(union))
        case _             => None
      }
    }

    override def intersectionMembers(instanceTpe: UntypedType): Option[List[UntypedType]] = {
      def members(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match {
        case AndType(left, right) => members(left) ++ members(right)
        case _                    => List(tpe)
      }
      instanceTpe.dealias match {
        case intersection: AndType => Some(members(intersection))
        case _                     => None
      }
    }

    override def intersectionOf(members: NonEmptyList[UntypedType]): UntypedType =
      members.tail.foldLeft(members.head)(AndType(_, _))

    override def typeMember(instanceTpe: UntypedType, name: String): Option[UntypedType] = {
      // The refinements of `pd.type` (where `val pd: PipeDerivation[F] { type Context = Int }`) are those of its
      // widened type, and the type of a reference to a val is such a singleton type on Scala 3.
      val tpe = widenSingletons(instanceTpe)
      // `memberType` reads the member's definition as seen from a prefix, which does not include the refinements of the
      // prefix itself (`PipeDerivation[F] { type Context = Int }`), so those are read first.
      val fixedByRefinement = refinementAliases(tpe).reverseIterator.collectFirst { case (`name`, alias) =>
        alias
      }
      fixedByRefinement.orElse {
        val member = tpe.typeSymbol.typeMember(name)
        if member.isNoSymbol || member.isClassDef then None
        else
          tpe.memberType(member) match {
            case TypeBounds(low, high) if low =:= high => Some(high)
            case _                                     => None
          }
      }
    }

    override def symbolFullName(instanceTpe: UntypedType): Option[String] = {
      def namedSymbol(tpe: TypeRepr): Option[Symbol] = tpe.dealias match {
        case term: TermRef if term.termSymbol.flags.is(Flags.Module) => Some(term.termSymbol.moduleClass)
        case term: TermRef if term.termSymbol.flags.is(Flags.Enum)   => Some(term.termSymbol)
        case singleton @ (_: TermRef | _: ConstantType)              => namedSymbol(singleton.widen)
        case ThisType(cls)                                           => Some(cls.typeSymbol)
        case AnnotatedType(underlying, _)                            => namedSymbol(underlying)
        case Refinement(parent, _, _)                                => namedSymbol(parent)
        case AppliedType(tycon, _)                                   => namedSymbol(tycon)
        case ref: TypeRef if !ref.typeSymbol.isNoSymbol && !ref.typeSymbol.flags.is(Flags.Param) =>
          Some(ref.typeSymbol)
        case _ => None
      }
      def isSkippedOwner(owner: Symbol): Boolean = {
        val name = owner.name
        (owner.isTerm && !owner.flags.is(Flags.Module) && !owner.flags.is(Flags.Package)) || name == "package" ||
        name == "package$" || name.endsWith("$package") || name.endsWith("$package$") || name == "<root>" ||
        name == "<empty>" || name == "_root_"
      }
      def segmentName(sym: Symbol): String = {
        val name = sym.name
        if sym.flags.is(Flags.Module) && sym.isClassDef && name.endsWith("$") then name.dropRight(1) else name
      }
      def ownerSegments(owner: Symbol): List[String] =
        if owner.isNoSymbol then Nil
        else if isSkippedOwner(owner) then ownerSegments(owner.maybeOwner)
        // A module and its module class are both owners of what is nested in the object: name it once.
        else if owner.isTerm && owner.flags.is(Flags.Module) then ownerSegments(owner.maybeOwner)
        else ownerSegments(owner.maybeOwner) :+ segmentName(owner)
      namedSymbol(instanceTpe).map(sym => (ownerSegments(sym.maybeOwner) :+ segmentName(sym)).mkString("."))
    }

    override private[hearth] def genericTupleElements(instanceTpe: UntypedType): Option[List[UntypedType]] = {
      // `simplified` reduces match types (`Tuple.Concat[...]`).
      def unfold(tpe: TypeRepr): TypeRepr = dealiasRecursive(tpe.dealias.simplified)
      def elements(tpe: TypeRepr): Option[List[TypeRepr]] = unfold(tpe) match {
        case AppliedType(tycon, List(head, tail)) if tycon.typeSymbol == tupleConsSymbol =>
          elements(tail).map(head :: _)
        case AppliedType(tycon, args) if defn.isTupleClass(tycon.typeSymbol) => Some(args)
        case other if other =:= TypeRepr.of[EmptyTuple]                      => Some(Nil)
        case _                                                               => None
      }
      if !isTuple(instanceTpe) || isNamedTuple(instanceTpe) then None
      else
        unfold(instanceTpe) match {
          case AppliedType(tycon, _) if tycon.typeSymbol == tupleConsSymbol => elements(instanceTpe)
          case _                                                            => None
        }
    }

    // Named tuple detection (Scala 3.7+ only; returns None on 3.3.x where the module doesn't exist)
    private lazy val namedTupleTypeSymbol: Option[Symbol] =
      try
        Symbol
          .requiredModule("scala.NamedTuple")
          .declaredType("NamedTuple")
          .headOption
      catch { case _: Throwable => None }

    override def isNamedTuple(instanceTpe: UntypedType): Boolean =
      namedTupleTypeSymbol.exists { ntSym =>
        // `NamedTuple` is opaque, so dealiasing a `type Person = (name: String, age: Int)` stops at `NamedTuple[N, V]`.
        val dealiased = dealiasRecursive(instanceTpe)
        dealiased.typeSymbol == ntSym || (dealiased match {
          case AppliedType(tycon, _) => tycon.typeSymbol == ntSym
          case _                     => false
        })
      }

    override def isUnionType(instanceTpe: UntypedType): Boolean =
      instanceTpe.dealias match {
        case _: OrType => true
        case _         => false
      }

    // For an `export`-created alias of a real CLASS (e.g. `export Inner.Foo`) the alias's own `typeSymbol` carries none
    // of the class flags, so we resolve through to the underlying class. But ONLY when the dealiased symbol is a
    // non-module class: aliases of OBJECTS (e.g. `type EmptyTuple = EmptyTuple.type`, whose dealias is a module class
    // and must stay `isClass=false`/non-final), direct object types and ordinary aliases stay untouched.
    // The type symbol of a parameterless enum case's `TermRef` is the enum class, so its flags and annotations would be
    // the enum's; the case's own symbol is the `val`.
    private def enumCaseValSymbol(instanceTpe: UntypedType): Option[Symbol] = {
      val term = instanceTpe.dealias.termSymbol
      if !term.isNoSymbol && term.flags.is(Flags.Enum) && !term.flags.is(Flags.Module) then Some(term) else None
    }

    // A wildcard (`? <: Parent`) is a proxy of its upper bound, so its type symbol is the bound's class - but the
    // wildcard is not that class, nor any other class, object or enum.
    private def isWildcard(instanceTpe: UntypedType): Boolean = instanceTpe.dealias match {
      case _: TypeBounds => true
      case _             => false
    }

    private def classificationSymbol(instanceTpe: UntypedType): Symbol = {
      if isWildcard(instanceTpe) then return Symbol.noSymbol
      enumCaseValSymbol(instanceTpe) match {
        case Some(term) => return term
        case None       => ()
      }
      val orig = instanceTpe.typeSymbol
      // The type symbol of `x.type` for `val x: Alias` is the alias, which only the widened type dealiases.
      val dealiased = dealiasRecursive(widenSingletons(instanceTpe)).typeSymbol
      if dealiased != orig && !dealiased.isNoSymbol && dealiased.isClassDef && !dealiased.flags.is(Flags.Module)
      then dealiased
      else orig
    }

    override def isAbstract(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe)
      // We use =:= to check whether A is known to be exactly of the built-in type or is it some upper bound.
      // Also exclude enumeration Value types (they're not abstract)
      !A.isNoSymbol && (A.flags.is(Flags.Abstract) || A.flags.is(Flags.Trait)) &&
      !Type.jvmBuiltInTypes.exists(tpe => instanceTpe =:= tpe.Underlying.asUntyped) &&
      !isEnumeration(instanceTpe)
    }
    private lazy val IArrayCtor = Type.Ctor1.of[IArray]

    override def isIArray(instanceTpe: UntypedType): Boolean =
      IArrayCtor.unapply(toTyped[Any](instanceTpe)).isDefined

    override def toClassJvmBuiltInExtra(untyped: UntypedType): Option[java.lang.Class[?]] =
      untyped.asTyped[Any] match {
        case IArrayCtor(elementType) =>
          // `IArray[E]` erases to an array, so its branch must ALWAYS answer with a `Class` (never fall
          // through to the shared "unhandled built-in" assertion, which exists to catch built-ins that have no branch
          // at all). Use the element's runtime class when resolvable; when it is not — e.g. `IArray[Int | String]`,
          // whose element is a union with no single class — fall back to the erased array-of-Object class.
          Some(
            toClass(elementType.asUntyped)
              .map(elementClass => scala.reflect.ClassTag(elementClass).newArray(0).getClass())
              .getOrElse(classOf[Array[Object]])
          )
        case _ => None
      }

    override def isFinal(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe) // resolve `export`-created aliases of classes
      // String is not being detected as a final in Scala 3, so we need to check it manually.
      // TODO: check if it's not a general issue with Java classes in Scala 3
      !A.isNoSymbol && ((A.flags.is(Flags.Final) || instanceTpe.asTyped[Any] <:< Type.of[String]) || isArray(
        instanceTpe
      ) || isIArray(instanceTpe))
    }

    override def isTrait(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe) // resolve `export`-created aliases of classes
      !A.isNoSymbol && A.flags.is(Flags.Trait)
    }

    override def isClass(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe) // resolve `export`-created aliases of classes
      // String is not being detected as a class in Scala 3, so we need to check it manually.
      // TODO: check if it's not a general issue with Java classes in Scala 3
      !A.isNoSymbol && ((A.isClassDef || instanceTpe.asTyped[Any] <:< Type.of[String]) && !isArray(
        instanceTpe
      ) && !isIArray(instanceTpe))
    }

    override def isSealed(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe) // resolve `export`-created aliases of classes
      !A.isNoSymbol && A.flags.is(Flags.Sealed)
    }
    // `classificationSymbol`, because the type symbol of a constant's `TermRef` (`JEnum.VALUE.type`) is the enum class.
    override def isJavaEnum(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe)
      // Java enum classes have Enum | JavaDefined but may not have Final (e.g. enums with abstract methods)
      // A Java enum nested in a class is a static nested class: it has `JavaStatic` too, like the constants.
      !A.isNoSymbol && instanceTpe <:< fromTyped[java.lang.Enum[?]] && A.flags.is(Flags.Enum | Flags.JavaDefined) &&
      (!A.flags.is(Flags.JavaStatic) || A.isClassDef)
    }
    override def isJavaEnumValue(instanceTpe: UntypedType): Boolean = {
      val A = classificationSymbol(instanceTpe)
      !A.isNoSymbol && instanceTpe <:< fromTyped[java.lang.Enum[?]] && A.flags.is(Flags.Enum | Flags.JavaDefined) &&
      A.flags.is(Flags.JavaStatic) && !A.isClassDef
    }
    override def isEnumeration(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      if A.isNoSymbol || isWildcard(instanceTpe) then false
      else {
        val enumType = fromTyped[scala.Enumeration]
        // Case (a): Object extending Enumeration (e.g. WeekDay.type)
        // For object types, check if the module class extends Enumeration
        val isEnumerationObject = isObject(instanceTpe) && {
          // For WeekDay.type, the typeSymbol is the module term, we need the module class
          val moduleClass = if A.flags.is(Flags.Module) then A.moduleClass else A
          val enumSymbol = enumType.typeSymbol
          !moduleClass.isNoSymbol && {
            val moduleClassType = moduleClass.typeRef
            typeReprBaseClasses(moduleClassType).contains(enumSymbol)
          }
        }
        // Case (b): Value type member of an Enumeration object (e.g. WeekDay.Value, possibly through aliases of
        // aliases like `type P2 = Planet.Planet`)
        val isEnumerationValue = !isEnumerationObject && {
          // TypeRef.unapply can crash with ClassCastException on some TypeReprs (SimpleName vs TypeName),
          // so we use try-catch to guard against it.
          def isTypeRefToValue(tpe: UntypedType): Boolean =
            try
              tpe match {
                case TypeRef(qual, name) if name == "Value" =>
                  // Check if qualifier is a module type that extends Enumeration
                  qual.typeSymbol.flags.is(Flags.Module) && qual <:< enumType
                case _ => false
              }
            catch { case _: ClassCastException => false }

          isTypeRefToValue(instanceTpe) || isTypeRefToValue(dealiasRecursive(instanceTpe)) || {
            // Check via owner: the type symbol's owner chain
            val dealiased = dealiasRecursive(instanceTpe)
            val dealiasedSym = dealiased.typeSymbol
            def checkOwner(sym: Symbol): Boolean = {
              val owner = sym.owner
              !owner.isNoSymbol && owner.flags.is(Flags.Module) && {
                val ownerType = owner.typeRef
                ownerType <:< enumType
              }
            }
            // Check original symbol
            (A.isTypeDef && checkOwner(A)) ||
            // Check dealiased symbol (in case it's a type alias)
            (dealiasedSym != A && dealiasedSym.isTypeDef && checkOwner(dealiasedSym))
          }
        }
        isEnumerationObject || isEnumerationValue
      }
    }

    override def isCase(instanceTpe: UntypedType): Boolean = {
      // Parameterless Scala 3 enum cases (`enum Foo { case A }`) present their singleton with the enum CLASS as the
      // type symbol (no Case flag) while the `Case|Enum|StableRealizable` flags live on the TERM symbol - so we have to
      // inspect both, mirroring `isVal`.
      def hasCase(sym: Symbol): Boolean = !sym.isNoSymbol && sym.flags.is(Flags.Case)
      // Resolve `export`-created aliases of case classes (identity for non-alias/object types); the term symbol still
      // carries the `Case` flag for parameterless enum cases / case objects.
      !isWildcard(instanceTpe) && (hasCase(classificationSymbol(instanceTpe)) || hasCase(instanceTpe.termSymbol))
    }
    override def isObject(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      !isWildcard(instanceTpe) && !A.isNoSymbol && A.flags.is(Flags.Module)
    }
    override def isVal(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      def attempt(sym: Symbol): Boolean =
        sym.flags.is(Flags.Enum) && (sym.flags.is(Flags.JavaStatic) || sym.flags.is(Flags.StableRealizable))
      !isWildcard(instanceTpe) && !A.isNoSymbol && (attempt(A) || attempt(instanceTpe.termSymbol))
    }

    // An intersection or a union has no symbol of its own: it can be referred to where all of its members can.
    override def isAvailable(instanceTpe: UntypedType, scope: Accessible): Boolean =
      widenSingletons(instanceTpe).dealias match {
        case AndType(left, right) => isAvailable(left, scope) && isAvailable(right, scope)
        case OrType(left, right)  => isAvailable(left, scope) && isAvailable(right, scope)
        case _                    => symbolAvailable(instanceTpe.typeSymbol, scope)
      }

    override def parents(instanceTpe: UntypedType): List[UntypedType] =
      instanceTpe.dealias match {
        case AndType(left, right) => List(left, right)
        case dealiased            =>
          if dealiased.typeSymbol.isNoSymbol then Nil
          else typeReprDirectParents(dealiased)
      }

    override def baseClasses(instanceTpe: UntypedType): List[UntypedType] =
      instanceTpe.dealias match {
        // An intersection `A & B` has `NoSymbol` as its `typeSymbol`, so `typeReprBaseClasses` would return Nil and drop
        // every ancestor of both parts. Union the base classes of the parts, deduplicating by symbol (mirrors the
        // `AndType` branch in `parents`).
        case AndType(left, right) =>
          val seen = scala.collection.mutable.Set.empty[Symbol]
          (baseClasses(left) ++ baseClasses(right)).filter(bc => seen.add(bc.typeSymbol))
        case _ =>
          if instanceTpe.typeSymbol.isNoSymbol then Nil
          else typeReprBaseClasses(instanceTpe).map(bc => instanceTpe.baseType(bc))
      }

    private object experimentalReflect {
      private val symbolObj = Symbol.getClass
      private val newClassMethod = symbolObj.getMethods
        .find { m =>
          m.getName == "newClass" && m.getParameterCount == 5
        }
        .getOrElse(throw new NoSuchMethodException("Symbol.newClass with 5 params"))

      private val classDefObj = quotes.reflect.ClassDef.getClass
      private val classDefApplyMethod = classDefObj.getMethods
        .find { m =>
          m.getName == "apply" && m.getParameterCount == 3
        }
        .getOrElse(throw new NoSuchMethodException("ClassDef.apply with 3 params"))

      def newClass(
          owner: Symbol,
          name: String,
          parents: List[TypeRepr],
          decls: Symbol => List[Symbol],
          selfType: Option[TypeRepr]
      ): Symbol =
        newClassMethod
          .invoke(Symbol, owner, name, parents, decls, selfType)
          .asInstanceOf[Symbol]

      def classDefApply(cls: Symbol, parents: List[Tree], body: List[Statement]): ClassDef =
        classDefApplyMethod
          .invoke(quotes.reflect.ClassDef, cls, parents, body)
          .asInstanceOf[ClassDef]

      private lazy val newTypeAliasMethod: Option[java.lang.reflect.Method] = symbolObj.getMethods.find { m =>
        m.getName == "newTypeAlias" && m.getParameterCount == 5
      }

      /** `Symbol.newTypeAlias`, which Scala 3.3 LTS does not have yet: there the symbol is created the way later
        * compilers implement it, with the compiler's own `Symbols.newSymbol`.
        */
      def newTypeAlias(owner: Symbol, name: String, rhs: TypeRepr): Symbol = newTypeAliasMethod match {
        case Some(method) =>
          method.invoke(Symbol, owner, name, Flags.EmptyFlags, rhs, Symbol.noSymbol).asInstanceOf[Symbol]
        case None => compilerNewTypeAlias(owner, name, rhs)
      }

      private def compilerNewTypeAlias(owner: Symbol, name: String, rhs: TypeRepr): Symbol = {
        val classLoader = quotes.getClass.getClassLoader
        def module(className: String): AnyRef =
          java.lang.Class.forName(className, true, classLoader).getField("MODULE$").get(null)
        val contextClass = java.lang.Class.forName("dotty.tools.dotc.core.Contexts$Context", true, classLoader)
        val typeClass = java.lang.Class.forName("dotty.tools.dotc.core.Types$Type", true, classLoader)
        val ctx = quotes.getClass.getMethod("ctx").invoke(quotes)

        val names = module("dotty.tools.dotc.core.Names$")
        val typeName = names.getClass.getMethod("typeName", classOf[String]).invoke(names, name)
        val typeAlias = module("dotty.tools.dotc.core.Types$TypeAlias$")
        val info = typeAlias.getClass.getMethod("apply", typeClass, contextClass).invoke(typeAlias, rhs, ctx)

        val symbols = module("dotty.tools.dotc.core.Symbols$")
        def default(index: Int): AnyRef =
          symbols.getClass.getMethod(s"newSymbol$$default$$$index", contextClass).invoke(symbols, ctx)
        val newSymbol = symbols.getClass.getMethods
          .find(m => m.getName == "newSymbol" && m.getParameterCount == 8)
          .getOrElse(throw new NoSuchMethodException("Symbols.newSymbol with 8 params"))
        // (owner, name, flags, info, privateWithin, coord, nestingLevel), with the context first or last
        val args: List[AnyRef] =
          List(
            owner.asInstanceOf[AnyRef],
            typeName,
            java.lang.Long.valueOf(0L),
            info,
            default(6),
            default(7),
            default(8)
          )
        val argsWithContext = if newSymbol.getParameterTypes.head == contextClass then ctx :: args else args :+ ctx
        newSymbol.invoke(symbols, argsWithContext*).asInstanceOf[Symbol]
      }
    }

    override private[hearth] def refinementParents(instanceTpe: UntypedType): List[UntypedType] = {
      def parts(tpe: TypeRepr): List[TypeRepr] = tpe match {
        case Refinement(parent, _, _) => parts(parent)
        case AndType(left, right)     => parts(left) ++ parts(right)
        case other                    => List(other)
      }
      instanceTpe.dealias match {
        case dealiased @ (_: Refinement | _: AndType) => parts(dealiased)
        case _                                        => List(instanceTpe)
      }
    }

    // The type members that refinements fix to an alias (with the aliased type), outer refinements last.
    private def refinementAliases(tpe: TypeRepr): List[(String, TypeRepr)] = tpe.dealias match {
      case Refinement(parent, name, info) =>
        val alias = info match {
          case TypeBounds(low, high) if low =:= high => List(name -> high)
          case _                                     => Nil
        }
        refinementAliases(parent) ++ alias
      case AndType(left, right) => refinementAliases(left) ++ refinementAliases(right)
      case _                    => Nil
    }

    private def isAbstractTypeMember(member: Symbol): Boolean =
      member.isTypeDef && !member.isClassDef && member.flags.is(Flags.Deferred) && !member.flags.is(Flags.Param)

    override private[hearth] def abstractTypeMembers(
        targetType: UntypedType,
        parentTypes: List[UntypedType]
    ): List[UntypedAbstractTypeMember] = {
      val parents = parentTypes.flatMap(refinementParents)
      val fixedNames = (targetType :: parentTypes).flatMap(refinementAliases).map(_._1).toSet
      val typeMembers = parents.flatMap { parent =>
        parent.typeSymbol.typeMembers.filterNot(_.flags.is(Flags.Param)).map(parent -> _)
      }
      typeMembers
        .groupBy(_._2.name)
        .toList
        .collect {
          // A member that some parent already implements needs no definition.
          case (name, members) if members.forall { case (_, member) => isAbstractTypeMember(member) } =>
            val (parent, member) = members.head
            val isTypeConstructor = parent.memberType(member) match {
              case TypeBounds(_, _: TypeLambda) => true
              case _                            => false
            }
            UntypedAbstractTypeMember(
              name = name,
              declaredIn = parent.baseType(member.owner),
              isFixedByRefinement = fixedNames(name),
              isTypeConstructor = isTypeConstructor
            )
        }
    }

    override def unsafeNewSubtype(
        targetType: UntypedType,
        parentTypes0: List[UntypedType],
        constructor: Option[UntypedMethod],
        constructorArgs: List[List[UntypedExpr]],
        overrides: List[UntypedOverride],
        typeMembers: List[UntypedTypeMemberDefinition]
    ): Either[NonEmptyVector[String], UntypedExpr] = {
      val owner = Symbol.spliceOwner
      val parentTypes = parentTypes0.flatMap(refinementParents)

      def stablePath(source: Term): Option[TypeRepr] = source match {
        case Inlined(_, Nil, inner) => stablePath(inner)
        case Typed(inner, _)        => stablePath(inner)
        case _                      =>
          source.tpe match {
            case path @ (_: TermRef | _: ThisType) => Some(path)
            case _                                 => None
          }
      }
      def parentTypeMember(name: String): Option[(TypeRepr, Symbol)] =
        parentTypes.iterator
          .map(parent => parent -> parent.typeSymbol.typeMember(name))
          .find { case (_, member) => !member.isNoSymbol }
      // An alias of a type constructor has to be a type lambda (`[X] =>> source.F[X]`): a bare `source.F` is not
      // recognized as implementing the member's applications (`F[T]`) in the overridden signatures.
      def memberOfPath(path: TypeRepr, parent: TypeRepr, member: Symbol): TypeRepr =
        parent.memberType(member) match {
          case TypeBounds(_, lambda: TypeLambda) =>
            TypeLambda(
              lambda.paramNames,
              _ => lambda.paramNames.map(_ => TypeBounds.empty),
              typeLambda => path.select(member).appliedTo(typeLambda.paramNames.indices.map(typeLambda.param).toList)
            )
          case _ => path.select(member)
        }

      val fixedAliases: List[(String, TypeRepr)] = (targetType :: parentTypes0)
        .flatMap(refinementAliases)
        .groupBy(_._1)
        .toList
        .sortBy(_._1)
        .map { case (name, aliases) => name -> aliases.last._2 }
      val definedTypeMembers: List[Either[String, (String, TypeRepr)]] = typeMembers.map {
        case UntypedTypeMemberDefinition.AliasTo(name, tpe)     => Right(name -> tpe)
        case UntypedTypeMemberDefinition.SameAsIn(name, source) =>
          (stablePath(source), parentTypeMember(name)) match {
            case (Some(path), Some((parent, member))) => Right(name -> memberOfPath(path, parent, member))
            case (None, _)                            =>
              Left(
                s"Type member `$name` cannot be defined as the member of ${source.show}: it is not a stable reference " +
                  "(a val, a parameter or an object)"
              )
            case (_, None) => Left(s"`$name` is not a type member of the parents")
          }
      }
      val typeMemberErrors = definedTypeMembers.collect { case Left(error) => error }
      if typeMemberErrors.nonEmpty then return Left(NonEmptyVector(typeMemberErrors.head, typeMemberErrors.tail*))
      val typeAliases = fixedAliases ++ definedTypeMembers.collect { case Right(alias) => alias }

      // Resolve a member's result type against its own (re-bound) type parameters. `memberType` is the abstract
      // method's type as seen from the target (a PolyType over the ORIGINAL type-parameter binders for a generic
      // method); applying it to the actual type arguments handed to the DefDef body substitutes those binders with
      // the fresh type parameters and yields the concrete result — `String` for `def f[T](t: T): String`, the
      // re-bound `T` for `def f[T](t: T): T`. (We avoid `Symbol.info`, which is `@experimental`, hence the reuse of
      // `memberType`.)
      def methodResultType(memberType: TypeRepr, typeArgs: List[TypeRepr]): TypeRepr = {
        val applied = memberType match {
          case pt: PolyType if typeArgs.nonEmpty => pt.appliedTo(typeArgs)
          case other                             => other
        }
        def walk(t: TypeRepr): TypeRepr = t match {
          case MethodType(_, _, res) => walk(res)
          case PolyType(_, _, res)   => walk(res)
          // A nullary `def value: Int` (or an abstract `val v: Int`) has member type `ByNameType(Int)` (`=> Int`);
          // the override's declared result is the strict `Int`, so strip the by-name wrapper to avoid synthesizing
          // `null.asInstanceOf[=> Int]` (or an ill-typed val).
          case ByNameType(res) => walk(res)
          case other           => other
        }
        walk(applied)
      }

      // Replaces the final result type of a (possibly curried / polymorphic) member type, preserving every parameter
      // clause. Used to retarget a `this.type` result onto the synthesized subtype.
      def replaceResult(tpe: TypeRepr, newResult: TypeRepr): TypeRepr = tpe match {
        case mt: MethodType => MethodType(mt.paramNames)(_ => mt.paramTypes, _ => replaceResult(mt.resType, newResult))
        case pt: PolyType   =>
          PolyType(pt.paramNames)(_ => pt.paramBounds, _ => replaceResult(pt.resType, newResult))
        // A nullary `def chain: this.type` has member type `ByNameType(...)` (`=> ...`); keep the by-name wrapper so
        // the synthesized symbol stays a method type (Scala 3 rejects a bare value type for a `def`).
        case ByNameType(_) => ByNameType(newResult)
        case _             => newResult
      }

      // Detects a `this.type` result (e.g. `def chain: this.type`). The member type, as seen from the target, has
      // already widened `this.type` to the parent, so the only reliable signal is the symbol's own declared return.
      def returnsThisType(sym: Symbol): Boolean =
        try
          sym.tree match {
            case d: DefDef =>
              d.returnTpt.tpe match {
                case _: ThisType => true
                case _           => false
              }
            case _ => false
          }
        catch { case _: Throwable => false }

      def isContextFunctionType(tpe: TypeRepr): Boolean = {
        val sym = tpe.dealias.typeSymbol
        !sym.isNoSymbol && sym.fullName.startsWith("scala.ContextFunction")
      }

      // A context-function result `def f(x): B ?=> C`. On newer Scala 3 (e.g. 3.8.4) `safeMemberType` desugars the
      // return into a trailing `using` parameter clause (`MethodType(x)(MethodType(using B)(C))`), which makes the
      // synthesized override return `C` where the trait returns `B ?=> C` — a runtime `ClassCastException` at the call
      // site. The source return type is still visible on the symbol's tree, so detect it there and recover both the
      // ContextFunctionN result and the count of REAL (pre-desugaring) value parameter clauses. On 3.3 LTS the member
      // type is not desugared and this collapses to a no-op.
      def contextFunctionReturn(sym: Symbol): Option[(Int, TypeRepr)] =
        try
          sym.tree match {
            case d: DefDef if isContextFunctionType(d.returnTpt.tpe) =>
              val valueClauses = d.paramss.count {
                case _: TermParamClause => true
                case _                  => false
              }
              Some((valueClauses, d.returnTpt.tpe))
            case _ => None
          }
        catch { case _: Throwable => None }

      // Keeps the first `valueClauses` value parameter clauses of `tpe` and replaces everything after with `result`
      // (so a desugared trailing `using` clause from a context-function return is dropped). Type-parameter (Poly)
      // clauses pass through without consuming a value-clause budget.
      def truncateToResult(tpe: TypeRepr, valueClauses: Int, result: TypeRepr): TypeRepr =
        if valueClauses <= 0 then result
        else
          tpe match {
            case mt: MethodType =>
              MethodType(mt.paramNames)(_ => mt.paramTypes, _ => truncateToResult(mt.resType, valueClauses - 1, result))
            case pt: PolyType =>
              PolyType(pt.paramNames)(_ => pt.paramBounds, _ => truncateToResult(pt.resType, valueClauses, result))
            case _ => result
          }

      // Recovers a context-function return that a newer compiler desugared into a trailing `using` clause.
      def withContextFunctionReturn(methodSym: Symbol, rawMemberType: TypeRepr): TypeRepr =
        contextFunctionReturn(methodSym) match {
          case Some((valueClauses, ctxFn)) => truncateToResult(rawMemberType, valueClauses, ctxFn)
          case None                        => rawMemberType
        }
      // Seen from the parent type, a member's reference to an inner type of the parent (`this.Embedded`) becomes the
      // projection `Parent#Embedded`, which does not override it. Seen from the new class's own `this`, it is the new
      // instance's `this.Embedded`.
      def memberTypeInNewClass(cls: Symbol, methodSym: Symbol, fallback: TypeRepr): TypeRepr =
        try withContextFunctionReturn(methodSym, This(cls).tpe.memberType(methodSym))
        catch { case _: Throwable => fallback }

      val overrideDecls = overrides.map { ovr =>
        val methodSym = ovr.method.symbol
        val memberType = withContextFunctionReturn(methodSym, safeMemberType(targetType, methodSym))
        // An abstract `val` must be overridden with a `val`, not a `def` (Scala 3 rejects a method overriding a
        // stable value: "wrong type, expect a method type"). Vars keep the def/setter shape.
        val isValTarget = ovr.method.isVal && !ovr.method.isVar
        val isThisTypeTarget = !isValTarget && returnsThisType(methodSym)
        (ovr, methodSym, memberType, isValTarget, isThisTypeTarget)
      }

      // `new` needs the class itself: an alias of a parent (`type L[F[_]] = Alg[F, String]` applied to a witness) has no
      // constructor of its own.
      val classParentTypes = parentTypes.map(_.dealias)
      val effectiveParents =
        if classParentTypes.headOption.exists(_.typeSymbol.flags.is(Flags.Trait)) then TypeRepr
          .of[AnyRef] :: classParentTypes
        else classParentTypes

      val cls = experimentalReflect.newClass(
        owner,
        "$anon",
        effectiveParents,
        decls = cls =>
          typeAliases.map { case (name, rhs) =>
            experimentalReflect.newTypeAlias(cls, name, rhs)
          } ++ overrideDecls.map { case (ovr, methodSym, memberTypeInParent, isValTarget, isThisTypeTarget) =>
            val memberType = memberTypeInNewClass(cls, methodSym, memberTypeInParent)
            if isValTarget then Symbol.newVal(
              cls,
              ovr.method.name,
              methodResultType(memberType, Nil),
              flags = Flags.Override,
              privateWithin = Symbol.noSymbol
            )
            else {
              // For a `this.type` result, retarget the result onto the synthesized subtype's own `this.type`, so that
              // returning `this` (`ctx.self`) conforms — otherwise the override returns the parent (does not conform).
              val effectiveType =
                if isThisTypeTarget then replaceResult(memberType, This(cls).tpe) else memberType
              Symbol.newMethod(
                cls,
                ovr.method.name,
                effectiveType,
                flags = Flags.Override,
                privateWithin = Symbol.noSymbol
              )
            }
          },
        selfType = None
      )

      // `declaredMethods`/`declaredFields` each preserve creation order, so zipping them with the same-kind subset of
      // `overrideDecls` (also in creation order) keeps the per-member alignment — including overloads sharing a name.
      val methodTargets = overrideDecls.filterNot(_._4)
      val valTargets = overrideDecls.filter(_._4)

      val methodDefs =
        cls.declaredMethods.zip(methodTargets).map {
          case (newMethodSym, (ovr, methodSym, memberTypeInParent, _, isThisTypeTarget)) =>
            val memberType = memberTypeInNewClass(cls, methodSym, memberTypeInParent)
            DefDef(
              newMethodSym,
              argss => {
                val selfExpr: Term = This(cls)
                // Type arguments come first in `argss` for a generic member (re-bound type-parameter references), value
                // arguments are the Terms. Splitting them lets us surface the type parameters to the override body and
                // resolve the return type against this member's own type parameters.
                val typeParamReprs: List[TypeRepr] = argss.flatten.collect { case t: TypeTree => t.tpe }
                val flatParams: List[Term] = argss.flatten.collect { case t: Term => t }
                val returnTpe: TypeRepr =
                  // A result type mentioning a parameter (`def m(f: DepFn): f.Out`) has to mention this member's own
                  // parameter, which applying the member to its parameters substitutes.
                  if !isThisTypeTarget && UntypedMethod.dependsOnEarlierParams(memberType) then {
                    val applied = argss.foldLeft(This(cls).select(newMethodSym): Term) { (fn, clause) =>
                      clause.collect { case t: TypeTree => t.tpe } match {
                        case Nil      => fn.appliedToArgs(clause.collect { case t: Term => t })
                        case typeArgs => fn.appliedToTypes(typeArgs)
                      }
                    }
                    methodResultType(applied.tpe, Nil)
                  } else methodResultType(memberType, typeParamReprs)
                Some(
                  ovr.body(selfExpr, flatParams, returnTpe, typeParamReprs, isThisTypeTarget).changeOwner(newMethodSym)
                )
              }
            )
        }

      val valDefs =
        cls.declaredFields.zip(valTargets).map { case (newValSym, (ovr, methodSym, memberTypeInParent, _, _)) =>
          val valType = methodResultType(memberTypeInNewClass(cls, methodSym, memberTypeInParent), Nil)
          ValDef(newValSym, Some(ovr.body(This(cls), Nil, valType, Nil, false).changeOwner(newValSym)))
        }

      val typeAliasNames = typeAliases.map(_._1).toSet
      val typeAliasDefs = cls.declaredTypes.filter(member => typeAliasNames(member.name)).map(TypeDef(_))

      val overrideDefs = typeAliasDefs ++ methodDefs ++ valDefs

      val classParent = effectiveParents.head
      val ctorSymbol = constructor.map(_.symbol).getOrElse(classParent.typeSymbol.primaryConstructor)
      val parentCtorCall =
        if constructorArgs.nonEmpty then {
          val ctor = New(TypeTree.of(using classParent.asType.asInstanceOf[scala.quoted.Type[Any]]))
            .select(ctorSymbol)
          val applied =
            if classParent.dealias.typeArgs.nonEmpty then ctor.appliedToTypes(classParent.dealias.typeArgs) else ctor
          applied.appliedToArgss(constructorArgs)
        } else {
          val ctor = New(TypeTree.of(using classParent.asType.asInstanceOf[scala.quoted.Type[Any]]))
            .select(ctorSymbol)
          ctor.appliedToNone
        }

      val traitParentTrees = effectiveParents.drop(1).map { tpe =>
        TypeTree.of(using tpe.asType.asInstanceOf[scala.quoted.Type[Any]])
      }
      val classDef = experimentalReflect.classDefApply(cls, parentCtorCall :: traitParentTrees, overrideDefs)
      val newExpr = Block(
        List(classDef),
        Typed(
          Apply(Select(New(TypeIdent(cls)), cls.primaryConstructor), Nil),
          TypeTree.of(using targetType.asType.asInstanceOf[scala.quoted.Type[Any]])
        )
      )

      Right(newExpr)
    }

    // Cache for type comparison results, using identity-based lookup.
    // TypeRepr objects are typically reused for the same type within a macro expansion (e.g. lazy val Type.of[Int]),
    // so identity-based caching effectively deduplicates repeated comparisons across different provider/rule calls.
    private val subtypeCache =
      new java.util.IdentityHashMap[UntypedType, java.util.IdentityHashMap[UntypedType, java.lang.Boolean]]()
    private val sameTypeCache =
      new java.util.IdentityHashMap[UntypedType, java.util.IdentityHashMap[UntypedType, java.lang.Boolean]]()

    override def isSubtypeOf(subtype: UntypedType, supertype: UntypedType): Boolean = {
      if subtype eq supertype then return true
      // Fast negative: if the dealiased subtype is a simple class type (not an AndType, ConstantType, or
      // other compound type) and the supertype is final with a different symbol, they can't be in a subtype
      // relationship (except for bottom types Nothing/Null). We must dealias to avoid false negatives for
      // type aliases that expand to intersection types (e.g. `type Byte1 = 1 with Byte`).
      // We avoid pattern matching on TypeRef because its unapply in some Scala 3 versions throws
      // ClassCastException for enum value types (SimpleName cannot be cast to TypeName).
      val dealiased = subtype.dealias
      val subSym = dealiased.typeSymbol
      if !subSym.isNoSymbol && subSym.isClassDef && dealiased.typeArgs.isEmpty then {
        // An alias has a symbol of its own, and an `export` alias's symbol is final, so the flags are read from the type
        // it stands for.
        val supDealiased = supertype.dealias
        val supSym = supDealiased.typeSymbol
        if subSym != supSym && !supSym.isNoSymbol &&
        supSym.flags.is(Flags.Final) && supDealiased.typeArgs.isEmpty &&
        subSym != defn.NothingClass && subSym != defn.NullClass then return false
      }
      var inner = subtypeCache.get(subtype)
      if inner == null then {
        inner = new java.util.IdentityHashMap()
        subtypeCache.put(subtype, inner): Unit
      }
      val cached = inner.get(supertype)
      if cached != null then return cached.booleanValue()
      val result = quotes.reflect.TypeReprMethods.<:<(subtype)(supertype)
      inner.put(supertype, java.lang.Boolean.valueOf(result)): Unit
      result
    }

    override def isSameAs(a: UntypedType, b: UntypedType): Boolean = {
      if a eq b then return true
      // dealias is cheap - it just follows the alias chain
      val ad = dealiasRecursive(a)
      val bd = dealiasRecursive(b)
      if ad eq bd then return true
      val adSym = ad.typeSymbol
      val bdSym = bd.typeSymbol
      // Fast negative: different non-NoSymbol dealiased symbols means definitely different types.
      // We do NOT use a fast positive here because same symbol doesn't guarantee same type
      // (e.g. singleton/literal types like `true` vs `Boolean`, or path-dependent types like
      // `WeekDay.Value` vs `Planet.Value`).
      if adSym != bdSym && !adSym.isNoSymbol && !bdSym.isNoSymbol then return false
      var inner = sameTypeCache.get(a)
      if inner == null then {
        inner = new java.util.IdentityHashMap()
        sameTypeCache.put(a, inner): Unit
      }
      val cached = inner.get(b)
      if cached != null then return cached.booleanValue()
      val result = quotes.reflect.TypeReprMethods.=:=(a)(b)
      inner.put(b, java.lang.Boolean.valueOf(result)): Unit
      result
    }

    override def companionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] =
      if untyped.isObject then None
      else {
        // An alias has no companion of its own, the aliased class does (opaque types are not dealiased).
        val sym = untyped.dealias.typeSymbol
        val isOpaque = sym.flags.is(Flags.Opaque)
        // First try the standard companionModule lookup (works for classes)
        Option(sym.companionModule)
          .filterNot(module => module.isNoSymbol || isConstructorProxy(module))
          .orElse {
            // For opaque types, companionModule returns NoSymbol because opaque types are type aliases.
            // We need to look for a module with the same name in the owner's declarations.
            if isOpaque then {
              sym.owner.declarations.find { s =>
                s.isValDef && s.name == sym.name && s.flags.is(Flags.Module)
              }
            } else None
          }
          .map { module =>
            // So... if you have `object Foo`, the `Foo` is a `Term` and have a `Symbol` (via `.companionModule`),
            // while its type is `Foo.type` and it has another `Symbol` (via `.moduleClass`).
            // We need to use 2 of them in different places, so we have to pass a tuple.
            val ref = companionRef(untyped, module, isOpaque)
            // A reference through the type's prefix (`Obj.Companion`) has to come with the type seen from that prefix,
            // not with the module class seen from its owner (`Trait.this.Companion`), or the two do not match.
            val companionTpe = ref.tpe match {
              case TermRef(qualifier: TermRef, _) if isObjectPath(qualifier) => ref.tpe.widen
              case _ => subtypeTypeOf(untyped, module.moduleClass)
            }
            (companionTpe, ref)
          }
      }

    // Scala 3 synthesizes an object with only `apply` "constructor proxies" for every class (so that `Foo()` works
    // without `new`), and `companionModule` returns it even for a class without a companion. The flag marking it is not
    // exposed by the Quotes API, so it is recognized by its shape.
    private def isConstructorProxy(module: Symbol): Boolean =
      module.flags.is(Flags.Synthetic) && module.moduleClass.declarations.forall { member =>
        member.name == "apply" && member.flags.is(Flags.Synthetic)
      }

    override def pseudoCompanionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] = {
      def isObjectModule(module: Symbol): Boolean =
        module.flags.is(Flags.Module) && !module.flags.is(Flags.Package) && !module.name.endsWith("$package")
      def prefixObject: Option[(UntypedType, UntypedExpr)] = untyped.dealias match {
        case AppliedType(tycon, _) => pseudoCompanionObjectPrefix(tycon, isObjectModule)
        case tpe                   => pseudoCompanionObjectPrefix(tpe, isObjectModule)
      }
      // `companionObject` only for class-backed and opaque types (where it finds the same-name object)
      val sym = widenSingletons(untyped).dealias.typeSymbol
      val hasOwnCompanion = sym.isClassDef || sym.flags.is(Flags.Opaque)
      (if hasOwnCompanion then companionObject(untyped) else None).orElse(prefixObject)
    }
    private def pseudoCompanionObjectPrefix(
        tycon: UntypedType,
        isObjectModule: Symbol => Boolean
    ): Option[(UntypedType, UntypedExpr)] = tycon match {
      case tr: TypeRef if !tr.typeSymbol.isClassDef =>
        tr.qualifier match {
          case prefix: TermRef if isObjectModule(prefix.termSymbol)         => Some((prefix, Ref.term(prefix)))
          case prefix: ThisType if prefix.typeSymbol.flags.is(Flags.Module) =>
            val module = prefix.typeSymbol.companionModule
            if !module.isNoSymbol && isObjectModule(module) then Some((module.termRef, Ref(module))) else None
          case _ => None
        }
      case _ => None
    }

    // `Ref(module)` refers to the module through its owner's `this` (e.g. `types$package.this.Foo`). For an opaque type's
    // companion that is the path as seen from INSIDE the opaque's defining scope, where the opaque type is transparent,
    // so the results of the companion's methods (`Foo.apply(1)`) would be typed with the dealiased representation
    // (`Int`) rather than the opaque type (`Foo`), failing e.g. `Option.apply[Foo](x: Foo | Null)` on Scala 3.8+.
    // Select the module from the opaque type's own (external) prefix instead.
    // `Ref(module)` goes through the module's owner (`Trait.this.Companion`), which compiles only inside that owner. A
    // class declared in a trait and used through an object extending it (`Obj.Companion`) has to be reached through
    // the stable prefix of the type instead.
    // A path through an object that is not a package and not local: a local object (owned by a method or a block)
    // must not be named from inside its own initializer, which would re-enter its initialization, so `Ref(module)`
    // (through its `this`) is kept for it.
    private def isObjectPath(prefix: TermRef): Boolean = {
      val sym = prefix.termSymbol
      !sym.flags.is(Flags.Package) && !sym.maybeOwner.isTerm
    }

    // Inside a local object (owned by a method or a block), a member of that object is referred to through the
    // object's `this`: even `Ref(member)` would name the object, re-entering its initialization.
    private def insideLocalOwnerObject(member: Symbol): Boolean = {
      val owner = member.owner
      @scala.annotation.tailrec
      def enclosedBy(sym: Symbol): Boolean =
        !sym.isNoSymbol && (sym == owner || (!sym.flags.is(Flags.Package) && enclosedBy(sym.owner)))
      owner.flags.is(Flags.Module) && owner.isClassDef && owner.maybeOwner.isTerm && enclosedBy(Symbol.spliceOwner)
    }

    private def companionRef(untyped: UntypedType, module: Symbol, isOpaque: Boolean): UntypedExpr =
      if insideLocalOwnerObject(module) then This(module.owner).select(module)
      else companionRefThroughPrefix(untyped, module, isOpaque)

    private def companionRefThroughPrefix(untyped: UntypedType, module: Symbol, isOpaque: Boolean): UntypedExpr = {
      val typeRef = untyped.dealias match {
        case AppliedType(tycon, _) => tycon
        case other                 => other
      }
      typeRef match {
        case tr: TypeRef =>
          tr.qualifier match {
            case prefix: TermRef if isOpaque || isObjectPath(prefix) =>
              Ref.term(TermRef(prefix, module.name))
            case _ => Ref(module)
          }
        case _ => Ref(module)
      }
    }

    override def directChildren(instanceTpe: UntypedType): Option[ListMap[String, UntypedType]] =
      directChildrenList(instanceTpe).map(ListMap.from)

    override def directChildrenList(instanceTpe: UntypedType): Option[List[(String, UntypedType)]] =
      // See through aliases of aliases (`type P2 = Planet.Planet`): the enum object is the prefix of the DEALIASED
      // type, not of the outermost alias (whose prefix would be an unrelated object).
      if isEnumeration(instanceTpe) then {
        enumerationObjectType(instanceTpe).flatMap { enumObjectType =>
          // Get the Value type as seen from the enum object (like Scala 2's enumObjectType.member(TypeName("Value")))
          // We look for the "Value" type member in the enum object's declarations or inherited members
          val enumType = fromTyped[scala.Enumeration]
          val enumSymbol = enumType.typeSymbol

          // Find the Value class in scala.Enumeration's declarations
          val valueClassSymOpt = enumSymbol.declarations
            .find(sym => sym.isClassDef && sym.name == "Value")

          valueClassSymOpt.flatMap { valueClassSym =>
            // In Scala 3, path-dependent types make <:< unreliable for Enumeration.this.Value vs WeekDay.Value.
            // Instead, we check if the val's type has Value (or a subclass) in its baseClasses.
            // A private value cannot be referred to from the expansion site, and a `var` cannot be matched on as a
            // stable value, so neither can be a child we generate code for.
            // `declarations` are in declaration order, also for an enumeration read from the classpath, which has no
            // positions to sort by.
            // An enumeration compiled by Scala 2 (e.g. `BigDecimal.RoundingMode`) has its values as stable getters.
            val children = enumObjectType.typeSymbol.declarations
              .filter(term => term.isValDef || (term.isDefDef && term.flags.is(Flags.StableRealizable)))
              .filterNot(term => term.flags.is(Flags.Private) || term.flags.is(Flags.Mutable))
              .filter { term =>
                val termType = safeMemberType(enumObjectType, term).widenByName
                typeReprBaseClasses(termType).contains(valueClassSym)
              }
              .map { term =>
                // Use the singleton type (e.g. WeekDay.Mon.type) rather than the declared type (WeekDay.Value)
                // TermRef gives the properly qualified singleton type
                (subtypeName(term), TermRef(enumObjectType, term.name))
              }

            if children.isEmpty then None
            else Some(children.toList)
          }
        }
      }
      // Since Scala 3.8 the standard library is compiled with Scala 3, which makes `*:` sealed, but its subclasses are an
      // implementation detail of tuples rather than cases to dispatch on.
      else if isTuple(instanceTpe) then None
      else if isSealed(instanceTpe) || isJavaEnum(instanceTpe) then Some {
        def handleSymbols(sym: Symbol): Symbol =
          if sym.flags.is(Flags.Enum) then sym.typeRef.typeSymbol
          else if sym.flags.is(Flags.Module) then sym.typeRef.typeSymbol.moduleClass
          else sym

        // `children` is already in declaration order - the order `Mirror.SumOf` uses for ordinals. Sorting by position
        // would break it for symbols read from the classpath, which have no position during macro expansion, and the
        // same sources would give different orders depending on what the build recompiled.
        // `classificationSymbol` rather than `typeSymbol`: for an alias (`type U[A] = Sealed[Any, A]`) the latter is the
        // alias' symbol, which has no children.
        val enumOrSealed = classificationSymbol(instanceTpe)
        val children =
          if isJavaEnum(instanceTpe) then javaEnumChildrenInDeclarationOrder(enumOrSealed)
          else enumOrSealed.children
        children
          .map(handleSymbols)
          .map(subtypeSymbol => subtypeName(subtypeSymbol) -> subtypeTypeOf(instanceTpe, subtypeSymbol))
      }
      else if isUnionType(instanceTpe) then unionMemberDispatch(instanceTpe).flatMap { dispatch =>
        // Members that cannot be soundly discriminated by a runtime class test are acceptable only when
        // the user provides an implicit scala.reflect.TypeTest[Union, Member] (a total runtime
        // discriminator); otherwise the whole union is refused (see unionRefusalReason for diagnostics).
        val allMembersDiscriminable = dispatch.forall {
          case (member, UnionMemberDispatch.ByTypeTest) => userProvidedUnionTypeTestExists(instanceTpe, member)
          case _                                        => true
        }
        if allMembersDiscriminable then Some(dispatch.map { case (tpe, _) =>
          UntypedType.plainPrint(tpe) -> tpe
        }.toList)
        else None
      }
      else None

    /** The compiler registers a constant of a Java enum read from a class file as the enum's child only once the
      * constant's info is completed, so `children` lists only the constants the compiled code has referred to so far,
      * in the order it referred to them. Completing every constant (the static fields of the companion) first, and then
      * ordering by those fields, gives all of them in declaration order.
      *
      * javac compiles an enum whose constants have bodies into a sealed class permitting the anonymous classes of those
      * bodies, and some compiler versions register those classes as children too - but only the constants can be
      * matched on.
      */
    private def javaEnumChildrenInDeclarationOrder(enumClass: Symbol): List[Symbol] = {
      val statics = enumClass.companionModule
      val constants =
        if statics.isNoSymbol then Nil
        else statics.declaredFields.filter(_.flags.is(Flags.Enum))
      val staticsType = if statics.isTerm then statics.termRef else statics.typeRef
      constants.foreach(constant => staticsType.memberType(constant))
      val declarationIndex = constants.map(_.name).zipWithIndex.toMap
      if declarationIndex.isEmpty then enumClass.children
      else
        enumClass.children
          .filter(child => declarationIndex.contains(child.name))
          .sortBy(child => declarationIndex(child.name))
    }

    /** How a generated pattern match would dispatch on a particular union member. */
    sealed private trait UnionMemberDispatch extends Product with Serializable
    private object UnionMemberDispatch {

      /** Stable singletons (literal types, modules, Scala 3 enum case vals) - matched by value/identity. */
      case object ByValue extends UnionMemberDispatch

      /** Members whose erased class is determinable and disjoint from every other member's - matched with a
        * `case x: Member` class test.
        */
      case object ByClassTest extends UnionMemberDispatch

      /** Members whose erased class is undeterminable (abstract types, type params, refinements) or related to another
        * member's (same/related erasure, e.g. `List[Int]` vs `List[String]`) - a class test would be unsound, so they
        * require a user-provided `scala.reflect.TypeTest[Union, Member]` extractor.
        */
      case object ByTypeTest extends UnionMemberDispatch
    }

    /** Classifies the members of a union type by how a generated pattern match has to dispatch on them.
      *
      * Returns `None` when the type is not a union we could ever decompose: not an `OrType` at all, fewer than 2
      * distinct members after dropping `Nothing` and duplicates, or members with static subtype relationships between
      * them (where "which branch should win" has no sound answer).
      */
    private def unionMemberDispatch(instanceTpe: UntypedType): Option[List[(UntypedType, UnionMemberDispatch)]] = {
      val nothingType = TypeRepr.of[Nothing]

      def flatten(tpe: TypeRepr): List[TypeRepr] = tpe.dealias match {
        case OrType(left, right) => flatten(left) ++ flatten(right)
        case other               => List(other)
      }

      if !isUnionType(instanceTpe) then None
      else {
        val allMembers = flatten(instanceTpe.dealias)

        val members = allMembers
          .filterNot(_ =:= nothingType)
          .foldLeft(Vector.empty[TypeRepr]) { (acc, tpe) =>
            if acc.exists(_ =:= tpe) then acc else acc :+ tpe
          }

        // Need >= 2 members for a meaningful union
        if members.size < 2 then None
        else {
          val hasSubtypeOverlap = members.exists { a =>
            members.exists(b => !(a =:= b) && (a <:< b || b <:< a))
          }
          if hasSubtypeOverlap then None
          else {
            // Stable singleton members (literal types, case objects/modules, Scala 3 enum case vals)
            // are matched BY VALUE (equality/identity test), not by a class test, so they are
            // exempt from the erased-class disjointness requirement below. They never overlap with
            // class-tested members either: that would require a static subtype relationship
            // (e.g. Color.Red.type <:< Color), which was already rejected by the pre-check above.
            def isSingletonMember(tpe: TypeRepr): Boolean = tpe match {
              case _: ConstantType => true
              case _               =>
                val termSym = tpe.termSymbol
                def isModuleRef =
                  !tpe.typeSymbol.isNoSymbol && tpe.typeSymbol.flags.is(Flags.Module)
                def isEnumCaseVal =
                  !termSym.isNoSymbol && termSym.flags.is(Flags.Enum) &&
                    (termSym.flags.is(Flags.JavaStatic) || termSym.flags.is(Flags.StableRealizable))
                isModuleRef || isEnumCaseVal
            }

            // Compute the ERASED CLASS SYMBOL used by the `case x: Member` class test, working at the
            // COMPILER-SYMBOL level (not via `java.lang.Class.forName`) so the check also works for types
            // defined in the SAME compilation run as the macro expansion, whose classfiles do not exist yet.
            //
            // Members whose erased class cannot be determined (abstract types, type params, refinements) cannot
            // be proven to dispatch soundly with a class test, so they require a TypeTest. Union values are boxed
            // at runtime, so primitive value-class symbols are normalized to their boxed counterparts (e.g. `Int`
            // and `java.lang.Integer` are NOT disjoint at runtime).
            def erasedClassSymbol(tpe: TypeRepr): Option[Symbol] = {
              // Opaque types hide their underlying representation, but `opaqueUnderlyingType` can resolve
              // it from outside the defining scope - the class test dispatches on the underlying class
              // (e.g. `OpaqueId(= Long) | String` is accepted, while `OpaqueId | Long` requires TypeTests).
              val classTestedTpe = opaqueUnderlyingType(tpe).getOrElse(tpe)
              // `classSymbol` returns the class symbol of the erased type - for an `AppliedType` this is the
              // tycon's class symbol (e.g. `List[Int]` -> `scala.collection.immutable.List`).
              classTestedTpe.widen.dealias.classSymbol.map(sym => boxedClassSymbols.getOrElse(sym, sym))
            }

            val singletonFlags = members.map(isSingletonMember)
            val classSymbols = members.zip(singletonFlags).map { case (tpe, isSingleton) =>
              if isSingleton then None else erasedClassSymbol(tpe)
            }
            // A class test is sound only when no OTHER member's erased class is RELATED to this one:
            // `case x: List[Int]` would also catch a `Seq[String]` value that happens to be a List,
            // dispatching to the wrong branch. (Equal classes - e.g. List[Int] vs List[String] - are a
            // special case of related ones.) Relatedness is checked at the class level: A and B are related
            // iff A's erased class derives from B's OR vice versa, tested through their class symbols' typeRefs
            // (`TypeRepr.derivesFrom(cls)` is the compiler-symbol-level subclass check).
            def relatedToAnotherMember(i: Int): Boolean = classSymbols(i).exists { a =>
              classSymbols.indices.exists { j =>
                j != i && classSymbols(j).exists(b => a.typeRef.derivesFrom(b) || b.typeRef.derivesFrom(a))
              }
            }

            Some(members.toList.zipWithIndex.map { case (tpe, i) =>
              if singletonFlags(i) then tpe -> UnionMemberDispatch.ByValue
              else
                classSymbols(i) match {
                  case Some(_) if !relatedToAnotherMember(i) => tpe -> UnionMemberDispatch.ByClassTest
                  case _                                     => tpe -> UnionMemberDispatch.ByTypeTest
                }
            })
          }
        }
      }
    }

    /** Union values are boxed at runtime, so primitive class symbols have to be normalized to their boxed counterparts
      * before the disjointness comparison (e.g. `Int` and `java.lang.Integer` are NOT disjoint at runtime). Built once:
      * keyed by the primitive value class symbol, valued by the boxed class symbol.
      */
    private lazy val boxedClassSymbols: Map[Symbol, Symbol] = Map(
      TypeRepr.of[Unit].classSymbol.get -> Symbol.requiredClass("scala.runtime.BoxedUnit"),
      TypeRepr.of[Boolean].classSymbol.get -> Symbol.requiredClass("java.lang.Boolean"),
      TypeRepr.of[Byte].classSymbol.get -> Symbol.requiredClass("java.lang.Byte"),
      TypeRepr.of[Short].classSymbol.get -> Symbol.requiredClass("java.lang.Short"),
      TypeRepr.of[Int].classSymbol.get -> Symbol.requiredClass("java.lang.Integer"),
      TypeRepr.of[Long].classSymbol.get -> Symbol.requiredClass("java.lang.Long"),
      TypeRepr.of[Float].classSymbol.get -> Symbol.requiredClass("java.lang.Float"),
      TypeRepr.of[Double].classSymbol.get -> Symbol.requiredClass("java.lang.Double"),
      TypeRepr.of[Char].classSymbol.get -> Symbol.requiredClass("java.lang.Character")
    )

    private lazy val typeTestSymbol = Symbol.requiredClass("scala.reflect.TypeTest")

    /** Whether a USER-PROVIDED `scala.reflect.TypeTest[Union, Member]` can be summoned at the expansion point.
      *
      * The compiler synthesizes `TypeTest` instances on its own whenever it considers the underlying class test
      * checkable (e.g. for `TypeTest[Int | java.lang.Integer, Int]`) - but members are classified as
      * [[UnionMemberDispatch.ByTypeTest]] precisely because that class test is NOT a sound discriminator at runtime, so
      * compiler-synthesized instances (inlined anonymous classes, returned as `Block` trees) are ignored; only actual
      * givens/implicits (resolved as references to a real symbol) count.
      */
    private def userProvidedUnionTypeTestExists(unionTpe: UntypedType, member: UntypedType): Boolean = {
      @scala.annotation.tailrec
      def isUserProvided(term: Term): Boolean = term match {
        case Inlined(_, _, inner) => isUserProvided(inner)
        case Typed(inner, _)      => isUserProvided(inner)
        case Block(_, _)          => false // compiler-synthesized anonymous TypeTest instance
        case other                => !other.symbol.isNoSymbol
      }
      Implicits.search(typeTestSymbol.typeRef.appliedTo(List(unionTpe.dealias, member))) match {
        case success: ImplicitSearchSuccess => isUserProvided(success.tree)
        case _                              => false
      }
    }

    override def unionMemberRequiresTypeTest(unionTpe: UntypedType, member: UntypedType): Boolean =
      unionMemberDispatch(unionTpe).exists(_.exists { case (tpe, dispatch) =>
        dispatch == UnionMemberDispatch.ByTypeTest && tpe =:= member
      })

    override def unionRefusalReason(instanceTpe: UntypedType): Option[String] =
      unionMemberDispatch(instanceTpe).flatMap { dispatch =>
        val missing = dispatch.collect {
          case (member, UnionMemberDispatch.ByTypeTest) if !userProvidedUnionTypeTestExists(instanceTpe, member) =>
            member
        }
        if missing.isEmpty then None
        else
          Some(
            missing
              .map { member =>
                s"union member ${UntypedType.plainPrint(member)} is not runtime-distinguishable; " +
                  s"provide an implicit scala.reflect.TypeTest[${UntypedType.plainPrint(instanceTpe)}, ${UntypedType.plainPrint(member)}]"
              }
              .mkString(", ")
          )
      }

    // The type of the object of an `Enumeration` (or of its `Value` type).
    private def enumerationObjectType(instanceTpe: UntypedType): Option[UntypedType] = {
      // See through aliases of aliases (`type P2 = Planet.Planet`): the enum object is the prefix of the DEALIASED
      // type, not of the outermost alias (whose prefix would be an unrelated object).
      val enumTpe = dealiasRecursive(instanceTpe)
      if enumTpe.typeSymbol.flags.is(Flags.Module) then Some(enumTpe)
      else {
        val fromTypeRef =
          try
            enumTpe match {
              case TypeRef(qual, _) if qual.typeSymbol.flags.is(Flags.Module) => Some(qual)
              case _                                                          => None
            }
          catch { case _: ClassCastException => None }
        fromTypeRef.orElse {
          val owner = enumTpe.typeSymbol.owner
          if owner.isNoSymbol || !owner.flags.is(Flags.Module) then None
          else Some(owner.typeRef)
        }
      }
    }

    override def prefixObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] = {
      def isObjectModule(module: Symbol): Boolean =
        module.flags.is(Flags.Module) && !module.flags.is(Flags.Package) && !module.flags.is(Flags.JavaDefined) &&
          module.name != "package" && !module.name.endsWith("$package")
      val prefix = dealiasRecursive(untyped) match {
        case AppliedType(tycon: TypeRef, _) => Some(tycon.qualifier)
        case tpe: TypeRef                   => Some(tpe.qualifier)
        case tpe: TermRef                   => Some(tpe.qualifier)
        case _                              => None
      }
      prefix.flatMap {
        case path: TermRef if isObjectModule(path.termSymbol) => Some((path, Ref.term(path)))
        // `Obj.this` (the prefix of a type written inside `Obj`) compiles only inside the object, and the dealiased type
        // can end up outside of it, so the object is referred to by its path.
        case self: ThisType if self.typeSymbol.flags.is(Flags.Module) =>
          val module = self.typeSymbol.companionModule
          if module.isNoSymbol || !isObjectModule(module) then None
          else {
            val ref = Ref(module)
            Some((ref.tpe, ref))
          }
        case _ => None
      }
    }

    override def dealias(untyped: UntypedType): UntypedType =
      untyped.dealias

    // Singleton types of stable references (`x.type` where `val x: F[A]`, a `TermRef`) have no type arguments of their
    // own, so the type-constructor primitives look at the widened (and dealiased) type instead. Non-singletons are
    // returned as-is.
    private def widenSingletons(untyped: UntypedType): UntypedType = untyped.dealias match {
      case singleton if singleton.isSingleton => widenSingletons(singleton.widen).dealias
      case _                                  => untyped
    }

    // `FunctionN` for any N (Scala 3 also synthesizes `Function23`+ for `(A1, ..., A23) => B`), but NOT `ContextFunctionN`.
    private val functionClassName = "scala\\.Function\\d+".r
    override def functionComponents(instanceTpe: UntypedType): Option[(List[UntypedType], UntypedType)] = {
      val tpe = widenSingletons(instanceTpe).dealias
      typeReprBaseClasses(tpe).collectFirst {
        case base if functionClassName.matches(base.fullName) => tpe.baseType(base)
      } collect { case AppliedType(_, args) if args.nonEmpty => (args.init, args.last) }
    }
    override def contextFunctionComponents(instanceTpe: UntypedType): Option[(List[UntypedType], UntypedType)] =
      widenSingletons(instanceTpe).dealias match {
        case tpe @ AppliedType(_, args) if args.nonEmpty && tpe.isContextFunctionType => Some((args.init, args.last))
        case _                                                                        => None
      }

    private lazy val polyFunctionClass: Symbol = Symbol.requiredClass("scala.PolyFunction")
    private val contextFunctionClassName = "scala\\.ContextFunction\\d+".r

    /** The signature of a polymorphic function type `[A1, ..., An] => (P1, ..., Pm) => R`: its type parameters' binder,
      * `P1, ..., Pm`, `R` (both referring to the binder's parameters) and whether it is a context function (`?=>`).
      *
      * Scala 3.10 changed the refinement's `apply` from a method `[A](x: A): R` to a type-parameter-only method
      * returning a function `[A]: A => R`. Both shapes give the same signature, so that nothing built on it depends on
      * the version.
      */
    private[hearth] def polyFunctionSignature(
        instanceTpe: UntypedType
    ): Option[(PolyType, List[TypeRepr], TypeRepr, Boolean)] =
      widenSingletons(instanceTpe).dealias match {
        case Refinement(parent, "apply", poly: PolyType) if parent.typeSymbol == polyFunctionClass =>
          poly.resType match {
            case method: MethodType => Some((poly, method.paramTypes, method.resType, method.isImplicit))
            case AppliedType(function, args) if args.nonEmpty =>
              val functionName = function.typeSymbol.fullName
              if functionClassName.matches(functionName) then Some((poly, args.init, args.last, false))
              else if contextFunctionClassName.matches(functionName) then Some((poly, args.init, args.last, true))
              else None
            case _ => None
          }
        case _ => None
      }
    override def isPolyFunction(instanceTpe: UntypedType): Boolean = polyFunctionSignature(instanceTpe).isDefined

    override def typeConstructor(untyped: UntypedType): UntypedType =
      widenSingletons(untyped).dealias match {
        case AppliedType(tycon, _) => tycon
        case other                 => other
      }

    // Dealiased like `typeConstructor`, so that both together rebuild the type even for an alias reordering its parameters.
    override def typeArguments(untyped: UntypedType): List[UntypedType] =
      widenSingletons(untyped).dealias.typeArgs

    override def applyTypeArgs(untyped: UntypedType, args: List[UntypedType]): UntypedType =
      // Apply to the (dealiased) type CONSTRUCTOR rather than the type as-given, so that re-applying an
      // already-applied type (e.g. a wildcard example `F[Any, ?]`) replaces its arguments instead of silently
      // producing a malformed `F[Any, ?][Int, String]`. This matches Scala 2's `appliedType(typeConstructor, args)`.
      typeConstructor(untyped).appliedTo(args)

    override def lambdaOver(body: UntypedType, params: List[UntypedType]): Either[String, UntypedType] = {
      def isNamedType(ref: TypeRef): Boolean = !ref.typeSymbol.isNoSymbol && ref.typeSymbol.isType
      val symbols = params.map { param =>
        param.dealias match {
          case ref: TypeRef if isNamedType(ref) => Right(ref.typeSymbol)
          // A type constructor (`TypeRepr.of[F]`, `Type.Ctor1.of[F].asUntyped`) is represented by its eta-expansion.
          case tl: TypeLambda =>
            tl.resType match {
              case AppliedType(ref: TypeRef, args)
                  if isNamedType(ref) && args == tl.paramNames.indices.map(tl.param).toList =>
                Right(ref.typeSymbol)
              case _ => Left(s"${plainPrint(param)} is not a named type without type arguments")
            }
          case _ => Left(s"${plainPrint(param)} is not a named type without type arguments")
        }
      }
      symbols.collectFirst { case Left(error) => error } match {
        case Some(error)                                    => Left(error)
        case None if params.isEmpty                         => Left("no types to abstract over were given")
        case None if symbols.distinct.sizeIs < symbols.size =>
          Left(s"types to abstract over are not distinct: ${params.map(plainPrint).mkString(", ")}")
        case None =>
          val paramSymbols = symbols.collect { case Right(symbol) => symbol }
          val anyKind = TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])
          def kindBounds(typeParamCount: Int): TypeBounds =
            if typeParamCount == 0 then anyKind
            else
              TypeBounds(
                TypeRepr.of[Nothing],
                TypeLambda(
                  List.tabulate(typeParamCount)(i => s"X$i"),
                  _ => List.fill(typeParamCount)(anyKind),
                  _ => TypeRepr.of[Any]
                )
              )
          Right(
            TypeLambda(
              paramSymbols.map(_.name),
              _ => paramSymbols.map(symbol => kindBounds(typeParamCount(symbol))),
              lambda => body.substituteTypes(paramSymbols, paramSymbols.indices.map(lambda.param).toList)
            )
          )
      }
    }

    // `Symbol.info` (which would give the kind of any type symbol) is experimental on Scala 3.3, so the kind is read
    // from the class' type parameters or from the abstract type's bounds as seen from its owner.
    private def typeParamCount(symbol: Symbol): Int =
      if symbol.isClassDef then symbol.declaredTypes.count(_.isTypeParam)
      else
        scala.util
          .Try(symbol.owner.typeRef.memberType(symbol))
          .toOption
          .collect {
            case TypeBounds(_, hi: TypeLambda) => hi.paramNames.size
            case alias: TypeLambda             => alias.paramNames.size
          }
          .getOrElse(0)

    override def sameTypeConstructorAs(a: UntypedType, b: UntypedType): Boolean =
      typeConstructor(a).typeSymbol == typeConstructor(b).typeSymbol

    private val noSymbolCacheBucket = new AnyRef
    override private[hearth] def cacheBucketKey(untyped: UntypedType): AnyRef = {
      val symbol = untyped.dealias.typeSymbol
      if symbol.isNoSymbol then noSymbolCacheBucket else symbol
    }

    override def annotations(untyped: UntypedType): List[UntypedExpr] =
      sourceAnnotations(annotatedSymbol(untyped)).map(repositionAnnotation)
    override def annotationTypes(untyped: UntypedType): List[UntypedType] =
      sourceAnnotations(annotatedSymbol(untyped)).map(annotationType)
    private def annotatedSymbol(untyped: UntypedType): Symbol =
      enumCaseValSymbol(untyped).getOrElse(untyped.typeSymbol)

    // Type-position annotations live on `AnnotatedType(underlying, annot)` wrappers (`X @Ann`), not on the type symbol;
    // stacked annotations nest (`X @A @B` => `AnnotatedType(AnnotatedType(X, @A), @B)`), so we walk them all. Dealias so
    // alias forms (`type Y = X @Ann`) are seen through.
    private def annotatedTypeTerms(untyped: UntypedType): List[Term] = {
      // Match `AnnotatedType` BEFORE dealiasing: on Scala 3 `AnnotatedType(X, @Ann).dealias` strips the annotation.
      // Dealias only to see through a plain alias to an annotated type (`type Y = X @Ann`); the `d != tpe` guard stops
      // recursion at a fixpoint.
      def loop(tpe: TypeRepr): List[Term] = tpe match {
        case AnnotatedType(underlying, annot) => annot :: loop(underlying)
        case _                                =>
          val d = tpe.dealias
          if d != tpe then loop(d) else Nil
      }
      loop(untyped)
    }
    override def typeAnnotations(untyped: UntypedType): List[UntypedExpr] =
      annotatedTypeTerms(untyped).map(repositionAnnotation)
    override def typeAnnotationTypes(untyped: UntypedType): List[UntypedType] =
      annotatedTypeTerms(untyped).map(_.tpe)
  }
}

/** Cache of `Class.getMethod` lookups for the reflective calls into `quotes.reflect` extension methods.
  *
  * `Class.getMethod`/`getMethods` scan the class's whole method table on every call, and these lookups used to happen
  * for every type inspected during a macro expansion. The `java.lang.reflect.Method` objects are stateless, so they are
  * cached per receiver class in a [[ClassValue]] - one cache for the whole compiler run (the receiver classes are the
  * compiler's own singletons-per-quotes classes, stable across macro expansions).
  */
private[hearth] object ReflectMethodCache {
  private val cache =
    new ClassValue[java.util.concurrent.ConcurrentHashMap[String, java.lang.reflect.Method]] {
      override def computeValue(
          cls: Class[?]
      ): java.util.concurrent.ConcurrentHashMap[String, java.lang.reflect.Method] =
        new java.util.concurrent.ConcurrentHashMap()
    }

  def method(cls: Class[?], name: String, paramTypes: Class[?]*): java.lang.reflect.Method =
    cache
      .get(cls)
      .computeIfAbsent(name + paramTypes.map(_.getName).mkString("(", ",", ")"), _ => cls.getMethod(name, paramTypes*))
}
