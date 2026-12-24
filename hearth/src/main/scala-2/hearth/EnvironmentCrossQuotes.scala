package hearth

trait EnvironmentCrossQuotesSupport { this: Environments =>

  private[hearth] trait CrossQuotesSupport { this: CrossQuotes.type =>

    /** Strips free type symbols from expression trees returned by `Expr.splice` workaround methods.
      *
      * When `Expr.splice` inside `Expr.quote` references local type params (e.g. `A`, `B` from `def map[A, B]`), the
      * cross-quotes system wraps the splice body in a workaround method that receives those type params as
      * `WeakTypeTag`-based `Type` values created from free type symbols (`newFreeType("A")`).
      *
      * Hearth utilities (`CaseClass`, `Method`, `LambdaBuilder`, etc.) may use these types to generate expression
      * trees. Those trees contain `TypeTree` nodes whose `.tpe` references the free type symbols. The Scala 2 compiler
      * rejects any macro expansion containing free type symbols.
      *
      * This method walks the tree and replaces `TypeTree` nodes containing free types with equivalent '''untyped'''
      * type tree representations (using `Ident(TypeName("A"))` for free types). The compiler then resolves these by
      * name to the quasiquote's own type params during typechecking.
      *
      * Takes and returns an `Expr` of the current macro context ([[ctx]]).
      *
      * @since 0.4.6
      */
    def stripFreeTypes(expr: Any): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      stripFreeTypesIn(c)(expr.asInstanceOf[c.Expr[Any]])
    }

    /** Prepares an `Expr.splice` placed inside a definition written in `Expr.quote` (a lambda, a `def`, a `lazy val`, a
      * class) for its new owner: the typed parts of the spliced expression with definitions of their own (owned by the
      * place where they were typed) are untypechecked, to be typed again inside the definition they are in now.
      *
      * Takes and returns an `Expr` of the current macro context ([[ctx]]).
      *
      * @since 0.4.8
      */
    def inDefinitionOfQuote(expr: Any): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      val typed = expr.asInstanceOf[c.Expr[Any]]
      val prepared =
        new hearth.typed.DefinitionsResettler[c.type](c).prepareForNewOwner(typed.tree).asInstanceOf[c.Tree]
      if (prepared eq typed.tree) expr else c.Expr[Any](prepared)(c.WeakTypeTag(typed.staticType))
    }

    /** Kept for macros compiled against the previous releases, whose generated code calls it.
      *
      * @since 0.3.0
      */
    @deprecated("Use stripFreeTypes(expr), which takes the context from CrossQuotes.ctx", "0.4.6")
    def stripFreeTypes(ctx: scala.reflect.macros.blackbox.Context)(expr: ctx.Expr[Any]): ctx.Expr[Any] =
      stripFreeTypesIn(ctx)(expr)

    // `isFreeType` is not in the public blackbox.Context API surface.
    private def isFreeType(sym: scala.reflect.api.Universe#Symbol): Boolean =
      try sym.getClass.getMethod("isFreeType").invoke(sym).asInstanceOf[java.lang.Boolean].booleanValue()
      catch { case _: Throwable => false }

    private var localTypeParams: Map[(Any, String, Int), Any] = Map.empty

    /** The type parameter `name` (taking `arity` type arguments of its own) of a method in the generated code
      * (`Expr.quote { def method[G[_], A] = ... }`), as a free type (see `stripFreeTypes`).
      *
      * It is the same one for the same name, so types mentioning it can be compared.
      *
      * Returns a `Type` of the current macro context ([[ctx]]).
      *
      * @since 0.4.7
      */
    def localTypeParam(name: String, arity: Int): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*, c.universe.internal.{polyType, reificationSupport, typeBounds, typeRef}, reificationSupport.*
      localTypeParams.getOrElse(
        (c, name, arity), {
          // Without `DEFERRED` even `Nothing` is not its subtype.
          val sym = newFreeType(name, Flag.PARAM | Flag.DEFERRED)
          val anyBounds = typeBounds(definitions.NothingTpe, definitions.AnyTpe)
          val params = List.tabulate(arity) { i =>
            val param = newNestedSymbol(sym, TypeName(s"X$i"), NoPosition, Flag.PARAM | Flag.DEFERRED, isClass = false)
            setInfo(param, anyBounds)
          }
          setInfo(sym, if (params.isEmpty) anyBounds else polyType(params, anyBounds))
          val created = typeRef(NoPrefix, sym, Nil)
          localTypeParams = localTypeParams.updated((c, name, arity), created)
          created
        }
      )
    }

    /** `tpe` with the free types called `name` replaced by [[localTypeParam]]: the compiler creates a new one for each
      * `WeakTypeTag` that it materializes.
      *
      * Takes and returns a `Type` (`WeakTypeTag`) of the current macro context ([[ctx]]).
      *
      * @since 0.4.7
      */
    def withLocalTypeParam(tpe: Any, name: String, arity: Int): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*
      val shared = localTypeParam(name, arity).asInstanceOf[Type]
      val original = tpe.asInstanceOf[c.WeakTypeTag[?]].tpe
      val replaced = scala.collection.mutable.LinkedHashSet.empty[Symbol]
      original.foreach { part =>
        val sym = part.typeSymbol
        if (sym != shared.typeSymbol && sym.name.toString == name && isFreeType(sym)) replaced += sym
      }
      if (replaced.isEmpty) tpe
      else {
        val from = replaced.toList
        val to = from.map(_ => shared)
        // Only the types materialized by the compiler know the bounds of `def method[A <: Bound]`.
        if (arity == 0)
          from.foreach(sym => c.internal.setInfo(shared.typeSymbol, sym.info.substituteTypes(from, to)))
        c.WeakTypeTag(original.substituteTypes(from, to))
      }
    }

    /** Turns each `marker[Body, W1, L1, U1, ..., Wn, Ln, Un]` (`marker` and the `W`s being free types) into the
      * existential type `Body forSome { type W1 >: L1 <: U1; ...; type Wn >: Ln <: Un }`.
      *
      * What `Type.of[F[A, ?]]` expands to in a method with type parameters builds its existential types this way: a
      * reified existential type would refer to the method it was created in, and to read that the compiler would have
      * to load scala-reflect classes - in the module calling the macro, which usually does not have them.
      *
      * Takes and returns a `Type` (`WeakTypeTag`) of the current macro context ([[ctx]]).
      *
      * @since 0.4.8
      */
    def withExistentialTypes(tpe: Any, markers: List[String]): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*
      val symbolTable = c.universe.asInstanceOf[scala.reflect.internal.SymbolTable]
      val owner = c.internal.enclosingOwner.asInstanceOf[symbolTable.Symbol]
      val markerNames = markers.toSet
      var requantified = false
      val result = tpe.asInstanceOf[c.WeakTypeTag[?]].tpe.map {
        case TypeRef(_, marker, body :: wildcardsWithBounds)
            if markerNames(marker.name.toString) && isFreeType(marker) && wildcardsWithBounds.size % 3 == 0 =>
          requantified = true
          val wildcards = wildcardsWithBounds.grouped(3).toList
          val from = wildcards.map(_.head.typeSymbol)
          val to = from.indices.toList.map { i =>
            owner.newExistential(symbolTable.TypeName("_$" + (i + 1))).asInstanceOf[Symbol]
          }
          to.zip(wildcards).foreach {
            case (quantified, List(_, lower, upper)) =>
              c.internal.setInfo(
                quantified,
                c.internal.typeBounds(lower.substituteSymbols(from, to), upper.substituteSymbols(from, to))
              )
            case _ => ()
          }
          c.internal.existentialType(to, body.substituteSymbols(from, to))
        case other => other
      }
      if (requantified) c.WeakTypeTag(result) else tpe
    }

    /** Whether the type arguments of a type matched against the constructor `hkt` cannot be read off the base type of
      * `hkt`'s class, because `hkt` is a type lambda or an alias that does not apply its parameters in order (`type
      * Swap[A, B] = Either[B, A]`, `Lambda[a => (a, a)]`, `type Fixed[A] = Either[String, A]`) - then
      * [[unifyTypeArguments]] has to be used.
      *
      * Takes a `Type` of the current macro context ([[ctx]]).
      */
    private[hearth] def needsUnification(hkt: Any): Boolean = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      new CtorUnification[c.type](c).needsUnification(hkt.asInstanceOf[c.Type])
    }

    /** The type arguments that applied to the constructor `hkt` give a supertype of `tpe` (in the order of `hkt`'s own
      * parameters), or `None` if there are none, or `hkt` ignores some of its parameters so they cannot be recovered.
      *
      * Takes `Type`s of the current macro context ([[ctx]]) and returns them.
      */
    private[hearth] def unifyTypeArguments(hkt: Any, tpe: Any): Option[List[Any]] = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      new CtorUnification[c.type](c).unify(hkt.asInstanceOf[c.Type], tpe.asInstanceOf[c.Type])
    }

    /** The number of type parameters of the type constructor `hkt` (a `Type` of the current macro context). */
    private[hearth] def typeConstructorArity(hkt: Any): Int = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      hkt.asInstanceOf[c.Type].typeParams.size
    }

    /** The number of type parameters that each type parameter of the type constructor `hkt` takes (0 for a proper type
      * parameter), for a `Type` of the current macro context.
      */
    private[hearth] def typeConstructorParamArities(hkt: Any): List[Int] = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      hkt.asInstanceOf[c.Type].typeParams.map(_.asType.typeParams.size)
    }

    /** The number of type parameters that the type argument `arg` takes (0 for a proper type), for a `Type` of the
      * current macro context.
      */
    private[hearth] def typeArgumentArity(arg: Any): Int = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      arg.asInstanceOf[c.Type].typeParams.size
    }

    /** The first argument of `args` outside of the bounds of its parameter of the type constructor `hkt` (`Type`s of
      * the current macro context): its index and the bounds (with the other arguments substituted). Parameters that are
      * type constructors themselves, and wildcard arguments, are not checked.
      */
    private[hearth] def typeConstructorBoundsViolation(hkt: Any, args: List[Any]): Option[(Int, Any, Any)] = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*
      val params = hkt.asInstanceOf[Type].typeParams
      val arguments = args.asInstanceOf[List[Type]]
      params
        .zip(arguments)
        .zipWithIndex
        .collectFirst(_root_.scala.Function.unlift { case ((param, arg), index) =>
          val isWildcard = arg.typeSymbol.isType && arg.typeSymbol.asType.isExistential
          if (param.asType.typeParams.nonEmpty || isWildcard) None
          else
            param.typeSignature.substituteTypes(params, arguments) match {
              case TypeBounds(lower, upper) if !(lower <:< arg && arg <:< upper) => Some((index, lower, upper))
              case _                                                             => None
            }
        })
    }

    /** The engine of the type constructor `hkt` (a `Type` of the current macro context), without bounds. */
    private[hearth] def ctorEngineOf(hkt: Any): CtorEngine =
      new CtorEngine(typeConstructorArity(hkt), hkt, () => Nil)

    /** A type lambda taking all parameters of `hkt` but the one at `position`, which is fixed to `fixed` (`Type`s of
      * the current macro context).
      */
    private[hearth] def typeConstructorWithFixedArgument(hkt: Any, position: Int, fixed: Any): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      val hktType = hkt.asInstanceOf[c.Type]
      val typeParams = hktType.typeParams
      c.universe.internal.polyType(
        typeParams.patch(position, Nil, 1),
        hktType.typeConstructor.resultType.substituteTypes(List(typeParams(position)), List(fixed.asInstanceOf[c.Type]))
      )
    }

    /** A type constructor argument is kept as written (`scala.List`), so an alias that only renames its class is
      * replaced by the class, as Scala 3 does.
      */
    private def dealiasConstructor(c: scala.reflect.macros.blackbox.Context)(arg: c.Type): c.Type = {
      import c.universe.*
      val params = arg.typeParams
      if (params.isEmpty) arg
      else {
        val body = appliedType(arg, params.map(_.asType.toTypeConstructor)).dealias
        if (body.typeArgs.map(_.typeSymbol) == params) body.typeConstructor else arg
      }
    }

    /** The implementation shared by every type constructor (`Type.Ctor1`..`Type.Ctor22`, `Type.CtorK1` and the ones
      * defined by users): applying it to type arguments, and reading the type arguments back from a type.
      *
      * `hkt` is the constructor's `Type` and `bounds` the `Type`s of the lower and upper bound of each parameter (empty
      * if they are not checked) - of the current macro context ([[ctx]]).
      */
    final private[hearth] class CtorEngine(arity: Int, hkt: Any, bounds: () => List[(Any, Any)]) {

      private lazy val hktNeedsUnification: Boolean = needsUnification(hkt)

      /** `hkt` applied to `args` (`Type`s of the current macro context). */
      def applyUntyped(args: List[Any]): Any = {
        val c = ctx[scala.reflect.macros.blackbox.Context]
        c.universe
          .appliedType(hkt.asInstanceOf[c.Type], args.map(arg => dealiasConstructor(c)(arg.asInstanceOf[c.Type])))
          .dealias
      }

      /** `hkt` applied to `args` (`WeakTypeTag`s of the current macro context), as a `WeakTypeTag`. */
      def applyTypes(args: List[Any]): Any = {
        val c = ctx[scala.reflect.macros.blackbox.Context]
        c.WeakTypeTag(applyUntyped(args.map(_.asInstanceOf[c.WeakTypeTag[?]].tpe)).asInstanceOf[c.Type])
      }

      /** The arguments (`Type`s) that applied to `hkt` give a supertype of `tpe` (a `Type`). */
      def unapplyUntyped(tpe: Any): Option[List[Any]] = {
        val c = ctx[scala.reflect.macros.blackbox.Context]
        import c.universe.*
        val hktType = hkt.asInstanceOf[Type]
        val scrutinee = tpe.asInstanceOf[Type]
        // `baseType` finds the constructor by its symbol alone, so `first.Inner[Int]` would match a constructor of
        // `second.Inner` - the prefix has to be compared when the constructor is a member of a class. A member of an
        // object or a package is static, and is often reached through an alias with another prefix (`scala.Seq`).
        // `baseType` uses the dealiased symbol, so the owner is checked on it: an alias declared in a trait may stand
        // for a static type.
        def prefixMatches(pre: Type): Boolean = {
          val sym = hktType.typeSymbol
          if (sym.owner.isClass && !sym.owner.isModuleClass && !sym.owner.isPackageClass)
            hktType.typeConstructor match {
              case TypeRef(hktPre, hktSym, _) if hktSym == sym => pre =:= hktPre
              case _                                           => true
            }
          else true
        }
        val found: Option[List[Type]] =
          if (hktNeedsUnification) unifyTypeArguments(hktType, scrutinee).map(_.asInstanceOf[List[Type]])
          else
            scrutinee.dealias.widen.baseType(hktType.typeSymbol) match {
              case TypeRef(pre, _, args) if args.size == arity && prefixMatches(pre) => Some(args)
              // A wildcard argument (`HKT[?]`) makes `baseType` return a packed `ExistentialType(_, TypeRef(...))`.
              case ExistentialType(_, TypeRef(pre, _, args)) if args.size == arity && prefixMatches(pre) => Some(args)
              case _                                                                                     =>
                if (scrutinee.typeConstructor == hktType && scrutinee.typeArgs.size == arity) Some(scrutinee.typeArgs)
                else None
            }
        // A bound which is an abstract type (a type parameter of the code creating the constructor, without a `Type`
        // in scope) is not known when the constructor is used, so it does not restrict the match. A wildcard argument
        // (`HKT[?]`) has no type to compare.
        def withinBounds(tp: Type, lower: Type, upper: Type): Boolean = {
          def isKnown(bound: Type): Boolean = {
            val sym = bound.typeSymbol
            !(sym.isParameter || (sym.isType && sym.asType.isAbstract && !sym.isClass))
          }
          (tp.typeSymbol.isType && tp.typeSymbol.asType.isExistential) ||
          ((!isKnown(upper) || tp <:< upper) && (!isKnown(lower) || lower <:< tp))
        }
        found
          .filter { args =>
            args.zip(bounds().asInstanceOf[List[(Type, Type)]]).forall { case (arg, (lower, upper)) =>
              withinBounds(arg, lower, upper)
            }
          }
          .map(_.map(arg => dealiasConstructor(c)(arg)))
      }

      /** The arguments (`WeakTypeTag`s) that applied to `hkt` give a supertype of `tpe` (a `WeakTypeTag`).
        *
        * They are dealiased but not widened: widening decays a literal type (`"fieldName"`) or a singleton type
        * (`x.type`) and an extractor must hand back the argument as written.
        */
      def unapplyTypes(tpe: Any): Option[List[Any]] = {
        val c = ctx[scala.reflect.macros.blackbox.Context]
        unapplyUntyped(tpe.asInstanceOf[c.WeakTypeTag[?]].tpe)
          .map(_.map(arg => c.WeakTypeTag(arg.asInstanceOf[c.Type].dealias)))
      }
    }

    /** A type tree of the constructor `hkt`, which can be applied to type arguments in generated code.
      *
      * A type lambda (`Lambda[a => Either[String, a]]`, `({ type L[a] = Either[String, a] })#L`) is a `PolyType`, and a
      * `TypeTree` holding one cannot be applied: the compiler types `AppliedTypeTree(TypeTree(polyType), args)` as
      * `Any[args]`. So it is emitted as a type projection of a refinement declaring the lambda as a type member, which
      * is what kind-projector itself emits.
      *
      * Takes a `Type` of the current macro context ([[ctx]]) and returns its `Tree`.
      *
      * @since 0.4.8
      */
    def typeConstructorTree(hkt: Any): Any = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*
      hkt.asInstanceOf[Type] match {
        case PolyType(params, result) =>
          def paramDef(param: Symbol): TypeDef =
            TypeDef(
              Modifiers(Flag.PARAM),
              param.name.toTypeName,
              param.asType.typeParams.map(paramDef),
              TypeBoundsTree(EmptyTree, EmptyTree)
            )
          def mentionsParam(tpe: Type): Boolean = tpe.exists(part => params.contains(part.typeSymbol))
          def toTree(tpe: Type): Tree = tpe match {
            case TypeRef(_, sym, args) if params.contains(sym) =>
              if (args.isEmpty) Ident(sym.name.toTypeName)
              else AppliedTypeTree(Ident(sym.name.toTypeName), args.map(toTree))
            case TypeRef(pre, sym, args) if args.nonEmpty && mentionsParam(tpe) =>
              AppliedTypeTree(c.internal.gen.mkAttributedRef(pre, sym), args.map(toTree))
            case other => TypeTree(other)
          }
          val name = TypeName(c.freshName("Lambda"))
          SelectFromTypeTree(
            CompoundTypeTree(
              Template(Nil, noSelfType, List(TypeDef(NoMods, name, params.map(paramDef), toTree(result))))
            ),
            name
          )
        case other => TypeTree(other)
      }
    }

    private class CtorUnification[C <: scala.reflect.macros.blackbox.Context](val c: C) {
      import c.universe.*

      // `toType` of a higher-kinded parameter `F[_]` is `F` applied to its own parameters, which is not a hole.
      private def holesAndBody(hkt: Type): (List[Symbol], Type) = {
        val holes = hkt.typeParams
        (holes, if (holes.isEmpty) hkt else appliedType(hkt, holes.map(_.asType.toTypeConstructor)).dealias)
      }

      private def isHole(holes: List[Symbol], tpe: Type): Boolean =
        tpe.typeArgs.isEmpty && holes.contains(tpe.typeSymbol)

      private def containsHole(holes: List[Symbol], tpe: Type): Boolean =
        tpe.exists(part => holes.contains(part.typeSymbol))

      // Holes can only be read back from positions where they are type arguments of an applied type.
      private def isSupported(holes: List[Symbol], tpe: Type): Boolean = tpe.dealias match {
        case t if isHole(holes, t) => true
        case TypeRef(_, sym, args) => !holes.contains(sym) && args.forall(isSupported(holes, _))
        case t                     => !containsHole(holes, t)
      }

      def needsUnification(hkt: Type): Boolean = {
        val (holes, body) = holesAndBody(hkt)
        val appliesParametersInOrder =
          !holes.contains(body.typeSymbol) && body.typeArgs.size == holes.size &&
            body.typeArgs.zip(holes).forall { case (arg, hole) => isHole(List(hole), arg) }
        holes.nonEmpty && !appliesParametersInOrder && isSupported(holes, body)
      }

      def unify(hkt: Type, tpe: Type): Option[List[Any]] = {
        val (holes, body) = holesAndBody(hkt)
        val found = scala.collection.mutable.Map.empty[Symbol, Type]
        def loop(pattern: Type, scrutinee: Type): Boolean = {
          val p = pattern.dealias
          // Arguments are compared and returned as written (a literal type stays a literal type); only finding a base
          // type needs the widened type.
          val t = scrutinee.dealias
          if (isHole(holes, p)) found.get(p.typeSymbol) match {
            case Some(previous) => previous =:= t
            case None           => found(p.typeSymbol) = t; true
          }
          else if (!containsHole(holes, p)) t =:= p
          else
            p match {
              case TypeRef(_, sym, patternArgs) =>
                val base = if (sym.isClass) t.widen.baseType(sym) else t.widen
                base.typeSymbol == sym && base.typeArgs.size == patternArgs.size &&
                patternArgs.zip(base.typeArgs).forall { case (a, b) => loop(a, b) }
              case _ => false
            }
        }
        val scrutinee = tpe.dealias.widen
        if (holes.isEmpty || !loop(body, scrutinee) || found.size != holes.size) None
        else {
          val args = holes.map(found)
          if (scrutinee <:< appliedType(hkt, args)) Some(args) else None
        }
      }
    }

    private def stripFreeTypesIn(
        ctx: scala.reflect.macros.blackbox.Context
    )(expr: ctx.Expr[Any]): ctx.Expr[Any] = {
      import ctx.universe.*
      val tree = expr.tree

      var hasFree = false
      tree.foreach {
        case tt: TypeTree if tt.tpe != null =>
          tt.tpe.foreach(tpe => if (isFreeType(tpe.typeSymbol)) hasFree = true)
        case id: Ident if id.symbol != null && isFreeType(id.symbol) => hasFree = true
        case _                                                       => ()
      }
      if (!hasFree) return expr

      def typeContainsFreeType(tpe: Type): Boolean = {
        var found = false
        tpe.foreach(t => if (isFreeType(t.typeSymbol)) found = true)
        found
      }

      def packageRef(packageClass: Symbol): Tree =
        if (packageClass == ctx.mirror.RootClass) Ident(termNames.ROOTPKG)
        else
          packageClass.fullName.split('.').foldLeft[Tree](Ident(termNames.ROOTPKG)) { (acc, part) =>
            Select(acc, TermName(part))
          }

      // The empty package has no name, so its members can be referred to only by their own names.
      def packageMemberRef(packageClass: Symbol, name: Name): Tree =
        if (packageClass == ctx.mirror.EmptyPackageClass) Ident(name)
        else Select(packageRef(packageClass), name)

      def typeToTree(t: Type): Tree = t.dealias match {
        case TypeRef(pre, sym, args) =>
          val base: Tree = pre match {
            case NoPrefix                            => Ident(sym.name.toTypeName)
            case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTypeName)
            case _                                   => Select(typeToTree(pre), sym.name.toTypeName)
          }
          if (args.isEmpty) base
          else AppliedTypeTree(base, args.map(typeToTree))
        case SingleType(pre, sym) =>
          pre match {
            case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTermName)
            case _                                   => Select(typeToTree(pre), sym.name.toTermName)
          }
        case ThisType(sym) if sym.isPackageClass => packageRef(sym)
        // A type declared in an object has it as a `ThisType` prefix, but the code is generated outside of the object.
        case ThisType(sym) if sym.isModuleClass && sym.isStatic =>
          ctx.universe.internal.gen.mkAttributedRef(sym.asClass.module)
        case ThisType(sym)                => This(sym.name.toTypeName)
        case ConstantType(const)          => Literal(const)
        case AnnotatedType(_, underlying) => typeToTree(underlying)
        // `Either[A, ?]` - without its quantifier the wildcard would be an unknown type.
        case ExistentialType(quantified, underlying) =>
          def boundTree(bound: Type, trivial: Type): Tree = if (bound =:= trivial) EmptyTree else typeToTree(bound)
          ExistentialTypeTree(
            typeToTree(underlying),
            quantified.map { sym =>
              val bounds = sym.typeSignature match {
                case TypeBounds(lower, upper) =>
                  TypeBoundsTree(boundTree(lower, definitions.NothingTpe), boundTree(upper, definitions.AnyTpe))
                case _ => TypeBoundsTree(EmptyTree, EmptyTree)
              }
              TypeDef(Modifiers(Flag.DEFERRED), sym.name.toTypeName, Nil, bounds)
            }
          )
        case other => TypeTree(other)
      }

      object stripper extends Transformer {
        override def transform(tree: Tree): Tree = tree match {
          case tt: TypeTree if tt.tpe != null && typeContainsFreeType(tt.tpe) =>
            typeToTree(tt.tpe)
          case id: Ident if id.symbol != null && isFreeType(id.symbol) => Ident(id.symbol.name)
          case _                                                       => super.transform(tree)
        }
      }

      ctx.Expr[Any](stripper.transform(tree))
    }

    /** The arguments to put in place of `Expr.splice(seq)*` inside `Expr.quote`, as trees of the current macro context
      * ([[ctx]]).
      *
      * A sequence built with a standard library factory (`Seq(a, b)`, `List(a, b)`, also untyped, as [[VarArgs]] builds
      * it) is spliced as its elements; any other sequence (a `::` chain, a reference, a method call) is spliced as a
      * whole, as `seq: _*`.
      *
      * @since 0.4.6
      */
    def varArgsElements(seq: Any): List[Any] = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      import c.universe.*
      val factoryNames = Set("Seq", "List", "Vector", "IndexedSeq")
      def isStandardCollectionsPath(qualifier: Tree): Boolean =
        qualifier.toString.matches("(_root_\\.)?scala(\\.collection(\\.immutable)?)?")
      def isUntypedFactory(fun: Tree): Boolean = fun match {
        case Select(companion, TermName("apply")) => isUntypedFactory(companion)
        case Ident(TermName(name))                => factoryNames(name)
        case Select(qualifier, TermName(name))    => factoryNames(name) && isStandardCollectionsPath(qualifier)
        case _                                    => false
      }
      def isSeqFactoryApply(fun: Tree): Boolean = fun match {
        case TypeApply(inner, _) => isSeqFactoryApply(inner)
        case _                   =>
          val sym = fun.symbol
          if (sym == null || sym == NoSymbol) isUntypedFactory(fun)
          else
            sym.name == TermName("apply") && sym.owner.isModuleClass &&
            sym.owner.fullName.startsWith("scala.collection.") && sym.isMethod &&
            sym.asMethod.paramLists.flatten.exists(param =>
              definitions.RepeatedParamClass == param.typeSignature.typeSymbol
            )
      }
      seq.asInstanceOf[c.Expr[Any]].tree match {
        case Apply(fun, args) if isSeqFactoryApply(fun) => args
        case tree                                       => List(Typed(tree, Ident(typeNames.WILDCARD_STAR)))
      }
    }
  }
}
