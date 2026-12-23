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

    /** Whether the type arguments of a type matched against the constructor `hkt` cannot be read off the base type of
      * `hkt`'s class, because `hkt` is a type lambda or an alias that does not apply its parameters in order (`type
      * Swap[A, B] = Either[B, A]`, `Lambda[a => (a, a)]`, `type Fixed[A] = Either[String, A]`) - then
      * [[unifyTypeArguments]] has to be used.
      *
      * Takes a `Type` of the current macro context ([[ctx]]).
      *
      * @since 0.4.8
      */
    def needsUnification(hkt: Any): Boolean = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      new CtorUnification[c.type](c).needsUnification(hkt.asInstanceOf[c.Type])
    }

    /** The type arguments that applied to the constructor `hkt` give a supertype of `tpe` (in the order of `hkt`'s own
      * parameters), or `None` if there are none, or `hkt` ignores some of its parameters so they cannot be recovered.
      *
      * Takes `Type`s of the current macro context ([[ctx]]) and returns them.
      *
      * @since 0.4.8
      */
    def unifyTypeArguments(hkt: Any, tpe: Any): Option[List[Any]] = {
      val c = ctx[scala.reflect.macros.blackbox.Context]
      new CtorUnification[c.type](c).unify(hkt.asInstanceOf[c.Type], tpe.asInstanceOf[c.Type])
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

      private def holesAndBody(hkt: Type): (List[Symbol], Type) = {
        val holes = hkt.typeParams
        (holes, if (holes.isEmpty) hkt else appliedType(hkt, holes.map(_.asType.toType)).dealias)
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
        case ThisType(sym)                  => This(sym.name.toTypeName)
        case ConstantType(const)            => Literal(const)
        case AnnotatedType(_, underlying)   => typeToTree(underlying)
        case ExistentialType(_, underlying) => typeToTree(underlying)
        case other                          => TypeTree(other)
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
