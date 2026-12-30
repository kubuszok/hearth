package hearth

trait EnvironmentCrossQuotesSupport { this: Environments =>

  type Type[A]

  type Expr[A]

  /** Scala 3 needs to provide some platform-specific utilities to use in the compiler plugin. */
  private[hearth] trait CrossQuotesSupport { this: CrossQuotes.type =>

    // Type inference in compiler plugins is hard to get right, so the plugin converts between Type[A] <=>
    // scala.quoted.Type[A] and Expr[A] <=> scala.quoted.Expr[A] by calling these casts.

    final inline def typeCrossToQuotes[A](tpe: Type[A]): scala.quoted.Type[A] = tpe.asInstanceOf[scala.quoted.Type[A]]
    final inline def typeQuotesToCross[A](tpe: scala.quoted.Type[A]): Type[A] = tpe.asInstanceOf[Type[A]]
    final inline def exprCrossToQuotes[A](expr: Expr[A]): scala.quoted.Expr[A] = expr.asInstanceOf[scala.quoted.Expr[A]]
    final inline def exprQuotesToCross[A](expr: scala.quoted.Expr[A]): Expr[A] = expr.asInstanceOf[Expr[A]]

    /** Converts an `UntypedType` (= `TypeRepr`) to a `scala.quoted.Type[?]` for injection into quotes. */
    final def untypedToQuotedType(untyped: Any): Any = {
      given q: scala.quoted.Quotes = currentCtx
      untyped.asInstanceOf[q.reflect.TypeRepr].asType
    }

    /** Whether the type arguments of a type matched against the constructor `hkt` cannot be read off the base type of
      * `hkt`'s class, because `hkt` is a type lambda or an alias that does not apply its parameters in order (`type
      * Swap[A, B] = Either[B, A]`, `[a] =>> (a, a)`, `Either[String, _]`) - then [[unifyTypeArguments]] has to be used.
      *
      * Takes a `TypeRepr` of the current context.
      */
    final private[hearth] def needsUnification(hkt: Any): Boolean = {
      given q: scala.quoted.Quotes = currentCtx
      val unification = new CtorUnification(using q)
      unification.needsUnification(hkt.asInstanceOf[unification.q.reflect.TypeRepr])
    }

    /** The type arguments that applied to the constructor `hkt` give a supertype of `tpe` (in the order of `hkt`'s own
      * parameters), or `None` if there are none, or `hkt` ignores some of its parameters so they cannot be recovered.
      *
      * Takes `TypeRepr`s of the current context and returns them.
      */
    final private[hearth] def unifyTypeArguments(hkt: Any, tpe: Any): Option[List[Any]] = {
      given q: scala.quoted.Quotes = currentCtx
      val unification = new CtorUnification(using q)
      unification.unify(
        hkt.asInstanceOf[unification.q.reflect.TypeRepr],
        tpe.asInstanceOf[unification.q.reflect.TypeRepr]
      )
    }

    /** The number of type parameters of the type constructor `hkt` (a `TypeRepr` of the current context). */
    final private[hearth] def typeConstructorArity(hkt: Any): Int = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      hkt.asInstanceOf[TypeRepr] match {
        case lambda: TypeLambda => lambda.paramNames.size
        case other              =>
          other.dealias match {
            case lambda: TypeLambda => lambda.paramNames.size
            case dealiased          => dealiased.typeSymbol.declaredTypes.count(_.isTypeParam)
          }
      }
    }

    /** The number of type parameters that each type parameter of the type constructor `hkt` takes (0 for a proper type
      * parameter), for a `TypeRepr` of the current context.
      */
    final private[hearth] def typeConstructorParamArities(hkt: Any): List[Int] = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      def arityOfBound(upper: TypeRepr): Int = upper match {
        case lambda: TypeLambda => lambda.paramNames.size
        case _                  => 0
      }
      hkt.asInstanceOf[TypeRepr].dealias match {
        case lambda: TypeLambda => lambda.paramBounds.map(bounds => arityOfBound(bounds.hi))
        case other              =>
          // `Symbol.info` is experimental on Scala 3.3, so a parameter's kind is read from its bounds as a member.
          val cls = other.typeSymbol
          cls.declaredTypes.filter(_.isTypeParam).map { param =>
            scala.util
              .Try(cls.typeRef.memberType(param))
              .toOption
              .collect { case TypeBounds(_, upper) => arityOfBound(upper) }
              .getOrElse(0)
          }
      }
    }

    /** The number of type parameters that the type argument `arg` takes (0 for a proper type or a wildcard), for a
      * `TypeRepr` of the current context.
      */
    final private[hearth] def typeArgumentArity(arg: Any): Int = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      arg.asInstanceOf[TypeRepr].dealias match {
        case _: TypeBounds => 0
        // An unapplied class (what `UntypedType.typeConstructor` returns) conforms to `Any` like a proper type.
        case tpe: TypeRef if tpe.typeSymbol.isClassDef => typeConstructorArity(tpe)
        case tpe if tpe <:< TypeRepr.of[Any]           => 0
        case tpe                                       => typeConstructorArity(tpe)
      }
    }

    /** The first argument of `args` outside of the bounds of its parameter of the type constructor `hkt` (`TypeRepr`s
      * of the current context): its index and the bounds (with the other arguments substituted). Parameters that are
      * type constructors themselves, and wildcard arguments, are not checked.
      */
    final private[hearth] def typeConstructorBoundsViolation(hkt: Any, args: List[Any]): Option[(Int, Any, Any)] = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      val arguments = args.asInstanceOf[List[TypeRepr]]
      val bounds: List[Option[TypeBounds]] = hkt.asInstanceOf[TypeRepr].dealias match {
        case lambda: TypeLambda =>
          val instantiated = instantiatedParamBounds(lambda, arguments)
          lambda.paramBounds.zipWithIndex.map { case (declared, index) =>
            val isConstructor = declared.hi match {
              case _: TypeLambda => true
              case _             => false
            }
            if isConstructor then None else instantiated.map(_(index))
          }
        case other =>
          // `Symbol.info` is experimental on Scala 3.3, so a parameter's bounds are read as a member of the class.
          val cls = other.typeSymbol
          val params = cls.declaredTypes.filter(_.isTypeParam)
          params.map { param =>
            scala.util.Try(cls.typeRef.memberType(param)).toOption.flatMap {
              case TypeBounds(_, _: TypeLambda) => None
              case TypeBounds(lower, upper)     =>
                Some(TypeBounds(lower.substituteTypes(params, arguments), upper.substituteTypes(params, arguments)))
              case _ => None
            }
          }
      }
      arguments
        .zip(bounds)
        .zipWithIndex
        .collectFirst(Function.unlift {
          case ((_: TypeBounds, _), _)                                                             => None
          case ((arg, Some(TypeBounds(lower, upper))), index) if !(lower <:< arg && arg <:< upper) =>
            Some((index, lower, upper))
          case _ => None
        })
    }

    // The bounds of a type lambda's parameters refer to its other parameters, which `TypeRepr.substituteTypes` cannot
    // replace (they are not symbols), so the compiler's own instantiation is called reflectively.
    private def instantiatedParamBounds(using
        q: scala.quoted.Quotes
    )(lambda: q.reflect.TypeLambda, args: List[q.reflect.TypeRepr]): Option[List[q.reflect.TypeBounds]] =
      scala.util.Try {
        val compilerCtx = q.getClass.getMethod("ctx").invoke(q)
        val method =
          lambda.getClass.getMethods.find(m => m.getName == "instantiateParamInfos" && m.getParameterCount == 2).get
        val thunk: Function0[List[q.reflect.TypeRepr]] = () => args
        method.invoke(lambda, thunk, compilerCtx).asInstanceOf[List[q.reflect.TypeBounds]]
      }.toOption

    /** The engine of the type constructor `hkt` (a `TypeRepr` of the current context), without bounds. */
    final private[hearth] def ctorEngineOf(hkt: Any): CtorEngine =
      new CtorEngine(typeConstructorArity(hkt), () => hkt, () => Nil, None)

    /** The `TypeRepr` of a `scala.quoted.Type` of any kind, in the current context. */
    final private[hearth] def quotedTypeToUntyped(quotedType: Any): Any = {
      given q: scala.quoted.Quotes = currentCtx
      etaReduced(q.reflect.TypeRepr.of(using quotedType.asInstanceOf[scala.quoted.Type[Any]]))
    }

    /** `C` instead of its eta-expansion `[A, B] =>> C[A, B]`, which is how the compiler often passes a constructor
      * taking higher-kinded parameters - so that it is printed and applied as on Scala 2.
      */
    final private[hearth] def etaReduced(tpe: Any): Any = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      def containsParamOf(lambda: TypeLambda, t: TypeRepr): Boolean = t match {
        case ref: ParamRef            => ref.binder == lambda
        case AppliedType(tycon, args) => containsParamOf(lambda, tycon) || args.exists(containsParamOf(lambda, _))
        case _                        => false
      }
      tpe.asInstanceOf[TypeRepr] match {
        case lambda @ TypeLambda(names, _, AppliedType(tycon, args))
            if args == names.indices.map(lambda.param).toList && !containsParamOf(lambda, tycon) =>
          tycon
        case other => other
      }
    }

    /** A type lambda taking all parameters of `hkt` (of `arity` proper types) but the one at `position`, which is fixed
      * to `fixed` (`TypeRepr`s of the current context).
      */
    final private[hearth] def typeConstructorWithFixedArgument(hkt: Any, arity: Int, position: Int, fixed: Any): Any = {
      given q: scala.quoted.Quotes = currentCtx
      import q.reflect.*
      TypeLambda(
        List.tabulate(arity - 1)(i => s"_$$${i + 1}"),
        _ => List.fill(arity - 1)(TypeBounds(TypeRepr.of[Nothing], TypeRepr.of[Any])),
        lambda => {
          val remaining = List.tabulate(arity - 1)(lambda.param)
          hkt.asInstanceOf[TypeRepr].appliedTo(remaining.patch(position, List(fixed.asInstanceOf[TypeRepr]), 0))
        }
      )
    }

    /** The implementation shared by every type constructor (`Type.Ctor1`..`Type.Ctor22`, `Type.CtorK1` and the ones
      * defined by users): applying it to type arguments, and reading the type arguments back from a type.
      *
      * `hkt` is the constructor's `TypeRepr` (computed again when needed, so that it is read in the current context),
      * `bounds` the `TypeRepr`s of the lower and upper bound of each parameter (empty if they are not checked) and
      * `quoteMatch` a fallback matching a `scala.quoted.Type` against the constructor with a quote pattern (it returns
      * the arguments as `scala.quoted.Type`s). Without one, the arguments are read structurally.
      */
    final private[hearth] class CtorEngine(
        arity: Int,
        hkt: () => Any,
        bounds: () => List[(Any, Any)],
        quoteMatch: Option[Any => Option[List[Any]]]
    ) {

      private def hktRepr(using q: scala.quoted.Quotes): q.reflect.TypeRepr = hkt().asInstanceOf[q.reflect.TypeRepr]

      private lazy val hktNeedsUnification: Boolean = needsUnification(hkt())

      // Symbol identity is stable across the nested splices of one expansion, so the head symbol can be cached.
      private lazy val fastPathHktSymbol: AnyRef = {
        given q: scala.quoted.Quotes = currentCtx
        val symbol = hktRepr.typeSymbol
        if symbol.isNoSymbol then null else symbol
      }

      // Only for a class or trait head is `HKT` among the base classes of `A` a necessary condition of
      // `A <:< HKT[args]`, which allows the cheap negative arm of the fast path (opaque/abstract heads skip it).
      private lazy val fastPathHktIsClass: Boolean = {
        given q: scala.quoted.Quotes = currentCtx
        fastPathHktSymbol != null && fastPathHktSymbol.asInstanceOf[q.reflect.Symbol].isClassDef
      }

      // `defn` classes, not `TypeRepr.of[Nothing]`: the latter unpickles a quoted type literal on every expansion.
      private lazy val fastPathBottomSymbols: (AnyRef, AnyRef) = {
        given q: scala.quoted.Quotes = currentCtx
        (q.reflect.defn.NothingClass, q.reflect.defn.NullClass)
      }

      // The prefix of a constructor that is a member of a class (`first.Inner` for `object first extends Outer`): the
      // head symbol is shared by every prefix, so `second.Inner[Int]` would pass the fast path. A member of an object
      // or a package is static and is often reached through an alias with another prefix, so it is not compared.
      private lazy val fastPathHktClassMemberPrefix: AnyRef = {
        given q: scala.quoted.Quotes = currentCtx
        import q.reflect.*
        val owner = hktRepr.typeSymbol.owner
        val isClassMember =
          !owner.isNoSymbol && owner.isClassDef && !owner.flags.is(Flags.Module) && !owner.flags.is(Flags.Package)
        hktRepr match {
          case TypeRef(prefix, _) if isClassMember => prefix.asInstanceOf[AnyRef]
          // A constructor passed as `first.Inner` arrives eta-expanded: `[A] =>> first.Inner[A]`.
          case TypeLambda(_, _, AppliedType(TypeRef(prefix, _), _)) if isClassMember => prefix.asInstanceOf[AnyRef]
          case _                                                                     => null
        }
      }

      // A quote pattern `'[IArray[a]]` does not match `IArray[A]`.
      private lazy val isIArray: Boolean = arity == 1 && quoteMatch.isDefined && {
        given q: scala.quoted.Quotes = currentCtx
        hktRepr =:= q.reflect.TypeRepr.of[IArray]
      }

      /** `hkt` applied to `args` (`TypeRepr`s of the current context). */
      def applyUntyped(args: List[Any]): Any = {
        given q: scala.quoted.Quotes = currentCtx
        hktRepr.appliedTo(args.map(etaReduced).asInstanceOf[List[q.reflect.TypeRepr]])
      }

      /** `hkt` applied to `args` (`scala.quoted.Type`s), as a `scala.quoted.Type`. */
      def applyTypes(args: List[Any]): Any = {
        given q: scala.quoted.Quotes = currentCtx
        import q.reflect.*
        val reprs = args.map(arg => TypeRepr.of(using arg.asInstanceOf[scala.quoted.Type[Any]]))
        hktRepr.appliedTo(reprs).asType
      }

      /** The arguments (`TypeRepr`s) that applied to `hkt` give a supertype of `tpe` (a `TypeRepr`). */
      def unapplyUntyped(tpe: Any): Option[List[Any]] = {
        given q: scala.quoted.Quotes = currentCtx
        import q.reflect.*
        unapplyIgnoringBounds(tpe.asInstanceOf[TypeRepr]).filter { args =>
          args.asInstanceOf[List[TypeRepr]].zip(bounds().asInstanceOf[List[(TypeRepr, TypeRepr)]]).forall {
            case (_: TypeBounds, _)    => true
            case (arg, (lower, upper)) => lower <:< arg && arg <:< upper
          }
        }
      }

      /** The arguments (`scala.quoted.Type`s) that applied to `hkt` give a supertype of `tpe` (a `scala.quoted.Type`).
        */
      def unapplyTypes(tpe: Any): Option[List[Any]] = {
        given q: scala.quoted.Quotes = currentCtx
        import q.reflect.*
        unapplyUntyped(TypeRepr.of(using tpe.asInstanceOf[scala.quoted.Type[Any]]))
          .map(_.map(arg => arg.asInstanceOf[TypeRepr].asType))
      }

      private def unapplyIgnoringBounds(using q: scala.quoted.Quotes)(raw: q.reflect.TypeRepr): Option[List[Any]] = {
        import q.reflect.*
        // The fast path and the quote pattern read the arguments of an alias or lambda that reorders, repeats, fixes or
        // ignores its parameters as if it were its body's constructor (a quote pattern also solves an ignored one to
        // `Nothing`).
        if hktNeedsUnification then return unifyTypeArguments(hktRepr, raw)
        def isWildcard(t: TypeRepr): Boolean = t match {
          case TypeBounds(_, _) => true
          case _                => false
        }
        def readable(args: List[TypeRepr]): Boolean = args.size == arity && !args.exists(isWildcard)
        if fastPathHktSymbol != null then {
          // Singleton types (`x.type` where `val x: HKT[...]`) are widened first: otherwise they skip both arms below
          // and the quote pattern solves contravariant parameters to `Nothing`.
          val aRepr = {
            val dealiased = raw.dealias
            if dealiased.isSingleton then dealiased.widen.dealias else dealiased
          }
          val aSym = aRepr.typeSymbol
          // `Nothing` and `Null` conform to every `HKT[...]`, but they are not applications of the constructor.
          if aSym == fastPathBottomSymbols._1 || aSym == fastPathBottomSymbols._2 then return None
          if aSym == fastPathHktSymbol then aRepr match {
            case AppliedType(TypeRef(prefix, _), _)
                if fastPathHktClassMemberPrefix != null &&
                  !(prefix =:= fastPathHktClassMemberPrefix.asInstanceOf[TypeRepr]) =>
              return None
            case AppliedType(_, args) if readable(args) => return Some(args)
            case _                                      => ()
          }
          else if fastPathHktIsClass && aSym.isClassDef then {
            // For a class-headed scrutinee `A <:< HKT[args]` requires `HKT` among `A`'s base classes.
            val hktSymbol = fastPathHktSymbol.asInstanceOf[Symbol]
            if !aRepr.baseClasses.contains(hktSymbol) then return None
            // The quote pattern below SOLVES `A <:< HKT[a, ...]` instead of reading `HKT`'s arguments off `A`'s base
            // type, instantiating a contravariant parameter to its lower bound (e.g. `Nothing` for
            // `class P extends (Int => Boolean)` against `Function1`).
            aRepr.baseType(hktSymbol) match {
              case AppliedType(_, args) if readable(args) => return Some(args)
              case _                                      => ()
            }
          }
        }
        if isIArray then raw match {
          case AppliedType(ctor, List(a)) if ctor =:= TypeRepr.of[IArray] => Some(List(a))
          case _                                                          => None
        }
        else
          quoteMatch match {
            case Some(matcher) =>
              matcher(raw.asType).map(_.map(arg => TypeRepr.of(using arg.asInstanceOf[scala.quoted.Type[Any]])))
            case None =>
              def structural(aRepr: TypeRepr): Option[List[Any]] = aRepr match {
                case AppliedType(ctor, args) if args.size == arity && ctor =:= hktRepr => Some(args)
                case _                                                                 =>
                  aRepr.baseType(hktRepr.typeSymbol) match {
                    case AppliedType(_, args) if args.size == arity => Some(args)
                    case _                                          => None
                  }
              }
              // An ordinary alias (`type X = HKT[...]`) has no outer `AppliedType` shape - retry on the dealiased type
              // (opaque types are kept by `dealias`, so opaque boundaries are preserved).
              structural(raw).orElse {
                val dealiased = raw.dealias
                if dealiased == raw then None else structural(dealiased)
              }
          }
      }
    }

    private class CtorUnification(using val q: scala.quoted.Quotes) {
      import q.reflect.*

      private def lambdaOf(hkt: TypeRepr): Option[TypeLambda] = hkt match {
        case lambda: TypeLambda => Some(lambda)
        case _                  =>
          hkt.dealias match {
            case lambda: TypeLambda => Some(lambda)
            case _                  => None
          }
      }

      private def holeIndex(lambda: TypeLambda, tpe: TypeRepr): Option[Int] = tpe match {
        case ref: ParamRef if ref.binder == lambda => Some(ref.paramNum)
        case _                                     => None
      }

      // Unknown shapes are assumed to contain a hole, so they are left to the other unapply paths.
      private def containsHole(lambda: TypeLambda, tpe: TypeRepr): Boolean = tpe match {
        case ref: ParamRef                 => ref.binder == lambda
        case AppliedType(tycon, args)      => containsHole(lambda, tycon) || args.exists(containsHole(lambda, _))
        case AndType(left, right)          => containsHole(lambda, left) || containsHole(lambda, right)
        case OrType(left, right)           => containsHole(lambda, left) || containsHole(lambda, right)
        case TypeBounds(low, high)         => containsHole(lambda, low) || containsHole(lambda, high)
        case Refinement(parent, _, info)   => containsHole(lambda, parent) || containsHole(lambda, info)
        case AnnotatedType(underlying, _)  => containsHole(lambda, underlying)
        case ByNameType(underlying)        => containsHole(lambda, underlying)
        case _: TypeRef | _: TermRef       => false
        case _: ThisType | _: ConstantType => false
        case _                             => true
      }

      // Holes can only be read back from positions where they are type arguments of an applied type.
      private def isSupported(lambda: TypeLambda, tpe: TypeRepr): Boolean = tpe.dealias match {
        case t if holeIndex(lambda, t).isDefined => true
        case AppliedType(tycon, args)            => !containsHole(lambda, tycon) && args.forall(isSupported(lambda, _))
        case t                                   => !containsHole(lambda, t)
      }

      def needsUnification(hkt: TypeRepr): Boolean = lambdaOf(hkt).exists { lambda =>
        val body = lambda.resType.dealias
        val appliesParametersInOrder = body match {
          case AppliedType(tycon, args) =>
            !containsHole(lambda, tycon) && args.size == lambda.paramNames.size &&
            args.zipWithIndex.forall { case (arg, idx) => holeIndex(lambda, arg).contains(idx) }
          case _ => false
        }
        !appliesParametersInOrder && isSupported(lambda, body)
      }

      def unify(hkt: TypeRepr, tpe: TypeRepr): Option[List[Any]] = lambdaOf(hkt).flatMap { lambda =>
        val found = scala.collection.mutable.Map.empty[Int, TypeRepr]
        def widened(t: TypeRepr): TypeRepr = {
          val dealiased = t.dealias
          if dealiased.isSingleton then dealiased.widen.dealias else dealiased
        }
        def loop(pattern: TypeRepr, scrutinee: TypeRepr): Boolean = {
          val p = pattern.dealias
          holeIndex(lambda, p) match {
            case Some(idx) =>
              found.get(idx) match {
                case Some(previous) => previous =:= scrutinee
                case None           => found(idx) = scrutinee; true
              }
            // Arguments are compared and returned as written (a literal type stays a literal type); only finding a
            // base type needs the widened type.
            case None if !containsHole(lambda, p) => scrutinee.dealias =:= p
            case None                             =>
              p match {
                case AppliedType(tycon, patternArgs) =>
                  val sym = tycon.typeSymbol
                  val t = widened(scrutinee)
                  val base = if sym.isClassDef then t.baseType(sym) else t
                  base match {
                    case AppliedType(baseTycon, baseArgs) =>
                      (if sym.isClassDef then baseTycon.typeSymbol == sym else baseTycon =:= tycon) &&
                      baseArgs.size == patternArgs.size &&
                      patternArgs.zip(baseArgs).forall { case (a, b) => loop(a, b) }
                    case _ => false
                  }
                case _ => false
              }
          }
        }
        val scrutinee = widened(tpe.asInstanceOf[TypeRepr])
        val arity = lambda.paramNames.size
        if !loop(lambda.resType, scrutinee) || found.size != arity then None
        else {
          val args = List.tabulate(arity)(found)
          val hasWildcard = args.exists {
            case TypeBounds(_, _) => true
            case _                => false
          }
          if hasWildcard || scrutinee <:< hkt.appliedTo(args) then Some(args) else None
        }
      }
    }

    protected var currentCtx: scala.quoted.Quotes = _

    /** The `Quotes` the macro was entered with (the outermost context). Set once by the platform on construction. */
    protected def macroEntryCtx: scala.quoted.Quotes

    /** Necessary to use for achieving correct expansion when we extract some Expr.quote inside an Expr.splice,
      * otherwise nested quote-insides can't work.
      */
    final def nestedCtx[A](using newContext: scala.quoted.Quotes)(thunk: => A): A = {
      assert(newContext != currentCtx, "Nested context should not loop")
      val oldContext = currentCtx
      currentCtx = newContext
      try
        thunk
      finally
        currentCtx = oldContext
    }

    /** Runs `thunk` with the macro-ENTRY `Quotes` pinned as the active Cross-Quotes context. */
    final def withMacroEntryCtx[A](thunk: => A): A = {
      val oldContext = currentCtx
      currentCtx = macroEntryCtx
      try thunk
      finally currentCtx = oldContext
    }
  }

  /** Captures the current [[scala.quoted.Quotes]] context for Hearth utlities.
    *
    * As you may have noticed, Hearth API does not take any [[scala.quoted.Quotes]] as an implicit parameter, to make it
    * possible to share the code between Scala 2 and Scala 3 macros.
    *
    * However, Scala 3 macros create a new implicit [[scala.quoted.Quotes]] inside a splice (`${ /* new implicit Quotes
    * */ ... }`), and takes [[scala.quoted.Quotes]] as an implicit parameter when creating an Expr with quoting (`/*
    * using Quotes */ '{}`).
    *
    * Because of that, it is necessary to capture the current [[scala.quoted.Quotes]] within splices (if you aim to call
    * Hearth utilities inside a splice), and restore it before creating an Expr with quoting (when there is a change
    * that some Hearth utility might use it, e.g. during recursive Expr building).
    *
    * These are handled automatically by Cross-Quotes [[Expr.quote]] and [[Expr.splice]] when you are constructing
    * expressions in a cross-compilable way, but have to be handled manually when you are constructing expressions in a
    * Scala 3 specific way.
    *
    * {{{
    * withQuotes { // restores the current Quotes context
    *   '{
    *     val value = ...
    *     ${ passQuotes { recursiveCall('{ value }) } } // captures the current Quotes context
    *   }
    * }
    * }}}
    *
    * @see
    *   [[withQuotes]] for a complementary method
    * @see
    *   [[CrossQuotes.nestedCtx]] for the underlying implementation
    *
    * @since 0.3.0
    */
  final def passQuotes[A](using scala.quoted.Quotes)(thunk: => A): A =
    CrossQuotes.nestedCtx(thunk)

  /** Restores the current [[scala.quoted.Quotes]] context for Scala 3-specific quoting.
    *
    * {{{
    * withQuotes { // restores the current Quotes context
    *   '{
    *     val value = ...
    *     ${ passQuotes { recursiveCall('{ value }) } } // captures the current Quotes context
    *   }
    * }
    * }}}
    *
    * @see
    *   [[passQuotes]] for a complementary method and the explanation
    * @see
    *   [[CrossQuotes.ctx]] for the underlying implementation
    *
    * @since 0.3.0
    */
  final def withQuotes[A](thunk: scala.quoted.Quotes ?=> A): A =
    thunk(using CrossQuotes.ctx[scala.quoted.Quotes])

  /** Runs `thunk` with the macro-ENTRY [[scala.quoted.Quotes]] pinned as Cross-Quotes' active context.
    *
    * When a whole derivation runs INSIDE an `Expr.splice` (e.g. building `new Transformer[A, B] { def transform(src) =
    * $${ derive(src) } }`), every `Expr`/`Type` it creates — including values memoized in a `lazy val`/cache and
    * first-touched during that splice — belongs to that ONE splice evaluation. Reusing them in another evaluation (e.g.
    * deriving a second instance in the same expansion) then aborts on Scala 3 with
    * `ScopeException: Expression created in a splice was used outside of that splice`. Wrapping the derivation in
    * `withMacroEntryCtx` makes those values ENTRY-scoped, so they are usable across evaluations.
    *
    * @since 0.4.1
    */
  final def withMacroEntryCtx[A](thunk: => A): A = CrossQuotes.withMacroEntryCtx(thunk)
}
