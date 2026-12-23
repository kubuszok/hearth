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
      *
      * @since 0.4.8
      */
    final def needsUnification(hkt: Any): Boolean = {
      given q: scala.quoted.Quotes = currentCtx
      val unification = new CtorUnification(using q)
      unification.needsUnification(hkt.asInstanceOf[unification.q.reflect.TypeRepr])
    }

    /** The type arguments that applied to the constructor `hkt` give a supertype of `tpe` (in the order of `hkt`'s own
      * parameters), or `None` if there are none, or `hkt` ignores some of its parameters so they cannot be recovered.
      *
      * Takes `TypeRepr`s of the current context and returns them.
      *
      * @since 0.4.8
      */
    final def unifyTypeArguments(hkt: Any, tpe: Any): Option[List[Any]] = {
      given q: scala.quoted.Quotes = currentCtx
      val unification = new CtorUnification(using q)
      unification.unify(
        hkt.asInstanceOf[unification.q.reflect.TypeRepr],
        tpe.asInstanceOf[unification.q.reflect.TypeRepr]
      )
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
