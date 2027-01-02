package hearth
package typed

import hearth.fp.data.NonEmptyVector
import hearth.fp.instances.*
import hearth.fp.syntax.*

import scala.collection.immutable.ListMap

trait ExprsScala3 extends Exprs { this: MacroCommonsScala3 =>

  import scala.quoted.{Exprs, FromExpr, Quotes, ToExpr, Varargs}

  final override type Expr[A] = scala.quoted.Expr[A]

  object Expr extends ExprModule {
    import quotes.*, quotes.reflect.*

    object platformSpecific {

      final class ExprCodecImpl[A](using val from: FromExpr[A], val to: ToExpr[A]) extends ExprCodec[A] {
        override def toExpr(value: A): Expr[A] = to(value)
        override def fromExpr(expr: Expr[A]): Option[A] =
          from
            .unapply(expr)
            .orElse(withoutInlineProxy(expr.asTerm).flatMap(rhs => fromExpr(rhs.asExpr.asInstanceOf[Expr[A]])))
      }

      // A non-inline argument (or receiver) of an inline method reaches the macro as a reference to the proxy val
      // binding it, which quote patterns do not see through, while `semiEval` follows it to its right-hand side.
      private def withoutInlineProxy(term: Term): Option[Term] = term match {
        case Inlined(_, Nil, inner) => withoutInlineProxy(inner)
        case Block(Nil, inner)      => withoutInlineProxy(inner).orElse(Some(inner))
        case Typed(inner, _)        => withoutInlineProxy(inner).orElse(Some(inner))
        case ident: Ident
            if !ident.symbol.isNoSymbol && ident.symbol.isValDef && !ident.symbol.owner.isClassDef &&
              !ident.symbol.flags.is(Flags.Mutable) && !ident.symbol.flags.is(Flags.Lazy) &&
              !ident.symbol.flags.is(Flags.Param) =>
          (try Some(ident.symbol.tree)
          catch { case scala.util.control.NonFatal(_) => None }).collect { case ValDef(_, _, Some(rhs)) => rhs }
        case _ => None
      }

      extension (self: ExprCodec.type) {

        def make[A: FromExpr: ToExpr]: ExprCodec[A] = new ExprCodecImpl[A]
      }

      extension [A](expr: Expr[A]) {
        // Required by -Xcheck-macros to pass.
        def resetOwner(using Type[A]): Expr[A] = expr.asTerm.changeOwner(Symbol.spliceOwner).asExprOf[A]
      }

      /** The splice owner of the CURRENTLY-ACTIVE Cross-Quotes context (`CrossQuotes.ctx`), NOT the macro-entry
        * `quotes`. When a derivation runs inside an `Expr.splice` (under `nestedCtx`) — e.g. a whole instance
        * derivation running in `new Show[A] { def show(a) = ${ derive } }` — fresh vals/defs/binds must be owned by
        * that nested splice's owner (here `def show`). Otherwise a `Block` (from `ValDefs.closeScope`) mixing such a
        * symbol with trees built by cross-quoted helpers (owned by the nested owner) aborts under `-Xcheck-macros`:
        * "Block contains definition with different owners". In the common, non-nested case `CrossQuotes.ctx == quotes`,
        * so this is exactly the entry splice owner and nothing changes.
        *
        * Inside the splice of a quoted lambda (`Expr.quote((i: Int) => ... Expr.splice(...))`) that owner is the
        * lambda's `$anonfun`, and so must be the owner of the vals created there: the quote's own definitions and the
        * ones created in nested splices are owned by it, and a `Block` mixing them with macro-owned vals is rejected.
        */
      private[typed] def currentSpliceOwner: Symbol =
        CrossQuotes.ctx[scala.quoted.Quotes].reflect.Symbol.spliceOwner.asInstanceOf[Symbol]

      /** The owner of the vals built with `ValDefBuilder`, which are meant to be cached in a `ValDefsCache` and placed
        * together wherever the cache is turned into definitions - usually the outermost level of the expansion, even
        * when they were built inside the splice of a quoted lambda. So the lambda's `$anonfun` is never their owner,
        * which keeps them consistent with the `def`s built with `ValDefBuilder` (owned by the expansion).
        */
      private[typed] def cachedDefinitionOwner: Symbol = {
        val ctxOwner = currentSpliceOwner
        if ctxOwner.isAnonymousFunction then Symbol.spliceOwner else ctxOwner
      }

      object freshTerm {
        // Workaround to contain @experimental from polluting the whole codebase
        private val impl = quotes.reflect.Symbol.getClass.getMethod("freshName", classOf[String])

        def apply(prefix: String): String = impl.invoke(quotes.reflect.Symbol, prefix).asInstanceOf[String]

        def apply[A: Type](freshName: FreshName, expr: Expr[A]): String = freshName match {
          case FreshName.FromPrefix(prefix)                                        => apply(prefix)
          case FreshName.FromExpr if expr != null && identifierFrom(expr).nonEmpty => apply(identifierFrom(expr))
          case _ => apply(unapplyTypes[A].show(using Printer.TypeReprShortCode).toLowerCase)
        }

        // The printed expression is arbitrary code (`sth.toString()`), not something usable as a name.
        private def identifierFrom[A](expr: Expr[A]): String =
          expr.asTerm.show(using Printer.TreeCode).filter(_.isLetterOrDigit).dropWhile(_.isDigit).toLowerCase

        def bind[A: Type](freshName: FreshName, flags: Flags): Symbol =
          Symbol.newBind(currentSpliceOwner, apply[A](freshName, null), flags, TypeRepr.of[A])

        def defdef[A: Type](freshName: FreshName, expr: Expr[A]): Symbol =
          Symbol.newMethod(
            currentSpliceOwner,
            apply[A](freshName, expr),
            MethodType(Nil)(_ => Nil, _ => TypeRepr.of[A])
          )

        def valdef[A: Type](
            freshName: FreshName,
            expr: Expr[A],
            flags: Flags,
            owner: Symbol = currentSpliceOwner
        ): Symbol =
          Symbol.newVal(owner, apply[A](freshName, expr), TypeRepr.of[A], flags, Symbol.noSymbol)

        // To keep things consistent with Scala 2 for e.g. "Some[String]" we should generate "some" rather than
        // "some[string], so we need to remove types applied to type constructor.
        private def unapplyTypes[A: Type]: TypeRepr =
          TypeRepr.of[A] match {
            case AppliedType(repr, _) => repr
            case otherwise            => otherwise
          }
      }

      // Coverage instrumentation runs after quotes are pickled, so each inline `'{ val _ = $expr }` expands into a
      // sizable tree; repeated per parameter in the high-arity builders, it pushes them over the instrumentable size.
      def suppressUnused[A: Type](expr: Expr[A])(using scala.quoted.Quotes): Term = '{ val _ = $expr }.asTerm

      object implicits {

        given ExprCodecIsFromExpr[A: ExprCodec]: FromExpr[A] = ExprCodec[A] match {
          case impl: ExprCodecImpl[A] => impl.from
          case unknown                =>
            new scala.quoted.FromExpr[A] {
              override def unapply(expr: Expr[A])(using scala.quoted.Quotes): Option[A] = unknown.fromExpr(expr)
            }
        }

        given ExprCodecIsToExpr[A: ExprCodec]: ToExpr[A] = ExprCodec[A] match {
          case impl: ExprCodecImpl[A] => impl.to
          case unknown                =>
            new ToExpr[A] {
              override def apply(value: A)(using scala.quoted.Quotes): Expr[A] = unknown.toExpr(value)
            }
        }
      }
    }
    import platformSpecific.*

    override def plainPrint[A](expr: Expr[A]): String = removeMacroSuffix(expr.asTerm.show(using Printer.TreeCode))
    override def prettyPrint[A](expr: Expr[A]): String = removeMacroSuffix(expr.asTerm.show(using Printer.TreeAnsiCode))

    override def plainAST[A](expr: Expr[A]): String = expr.asTerm.show(using FormattedTreeStructure)
    override def prettyAST[A](expr: Expr[A]): String = expr.asTerm.show(using FormattedTreeStructureAnsi)

    override def summonImplicit[A: Type]: SummoningResult[A] = {
      val reflectResult = parseImplicitSearchResult {
        Implicits.search(TypeRepr.of[A])
      }
      reflectResult match {
        case SummoningResult.Found(_) => reflectResult
        case _                        =>
          scala.quoted.Expr.summon[A](using summon[Type[A]].asInstanceOf[scala.quoted.Type[A]]) match {
            case Some(expr) => SummoningResult.Found(expr)
            case None       => reflectResult
          }
      }
    }
    override def summonImplicitByType(tpe: UntypedType): Option[UntypedExpr] =
      Implicits.search(tpe) match {
        case iss: ImplicitSearchSuccess => Some(iss.tree)
        case _                          => None
      }

    override def summonImplicitIgnoring[A: Type](excluded: UntypedMethod*): SummoningResult[A] =
      parseImplicitSearchResult(searchIgnoring("summonImplicitIgnoring", TypeRepr.of[A], excluded))
    // A macro cannot change the scope of the nested searches, so there is nothing to hide them from.
    override private[hearth] def summonFor[A: Type](config: SummoningConfig): SummoningResult[A] =
      parseImplicitSearchResult(searchIgnoring("summoning[A].ignoring", TypeRepr.of[A], config.ignored))

    private def searchIgnoring(
        apiName: String,
        tpe: TypeRepr,
        excluded: Seq[UntypedMethod]
    ): ImplicitSearchResult =
      searchIgnoringOption.fold[ImplicitSearchResult] {
        // $COVERAGE-OFF$
        hearthRequirementFailed(
          s"""Expr.$apiName on Scala 3 relies on Implicits.searchIgnoring method, which is available since Scala 3.7.0.
             |Use Environment.currentScalaVersion to check if this method is available, or raise the minimum required Scala version for the library.""".stripMargin
        )
        // $COVERAGE-ON$
      } { searchIgnoring =>
        searchIgnoring
          .invoke(
            Implicits,
            /* tpe = */ tpe,
            /* ignored = */ excluded.map(_.symbol)
          )
          .asInstanceOf[ImplicitSearchResult]
      }

    private def parseImplicitSearchResult[A: Type](thunk: ImplicitSearchResult): SummoningResult[A] =
      thunk match {
        case iss: ImplicitSearchSuccess => SummoningResult.Found(iss.tree.asExprOf[A])
        case isf: ImplicitSearchFailure => parseImplicitSearchFailure[A](isf)
      }
    private def parseImplicitSearchFailure[A: Type](isf: ImplicitSearchFailure): SummoningResult[A] =
      // TODO: consider parsing the message to get the list of ambiguous implicit values
      isf match {
        case _: AmbiguousImplicits => SummoningResult.ambiguous(Type[A], Some(isf.explanation))
        case _: DivergingImplicit  => SummoningResult.diverging(Type[A], Some(isf.explanation))
        case _                     => SummoningResult.notFound(Type[A], Some(isf.explanation))
      }

    override def summonImplicitWith[A: Type](
        givens: Seq[??],
        excluded: UntypedMethod*
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] =
      summonWithGivens[A](givens.toList, excluded)

    override private[hearth] def summonWithGivensFor[A: Type](
        givens: List[??],
        config: SummoningConfig
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] =
      summonWithGivens[A](givens, config.ignored)

    private def summonWithGivens[A: Type](
        givenList: List[??],
        excluded: Seq[UntypedMethod]
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] = {
      val givenReprs = givenList.map(offered => UntypedType.fromTyped(using offered.Underlying))
      val givenShapes = givenReprs.map(_.dealias).map {
        case AppliedType(typeConstructor, List(argument)) => Some(typeConstructor -> argument)
        case _                                            => None
      }
      givenList.zip(givenShapes).collectFirst { case (offered, None) => offered } match {
        case Some(unsupported) =>
          Left(
            SummoningResult.notFound(
              Type[A],
              Some(
                s"Expr.summonImplicitWith on Scala 3 supports only givens that are a type constructor applied to a single type (F[B]), got ${unsupported.plainPrint}"
              )
            )
          )
        case None =>
          val shapes = givenShapes.flatten
          val markerConstructor = TypeRepr.typeConstructorOf(classOf[GivenPlaceholder[?, ?]])
          // Only the type arguments are marked: the searched type itself has to stay what the user asked for.
          def marked(tpe: TypeRepr): TypeRepr = tpe match {
            case AppliedType(typeConstructor, arguments) => typeConstructor.appliedTo(arguments.map(markedArgument))
            case other                                   => other
          }
          def markedArgument(argument: TypeRepr): TypeRepr = {
            val markers = shapes.zipWithIndex.collect {
              case ((typeConstructor, givenArgument), index) if givenArgument =:= argument =>
                markerConstructor.appliedTo(List(typeConstructor, ConstantType(IntConstant(index))))
            }
            if markers.nonEmpty then markers.foldLeft(argument)(AndType(_, _)) else marked(argument)
          }
          val probe = marked(TypeRepr.of[A])
          val result =
            if excluded.isEmpty then Implicits.search(probe)
            else searchIgnoring("summonImplicitWith", probe, excluded)
          result match {
            case isf: ImplicitSearchFailure => Left(parseImplicitSearchFailure[A](isf))
            case iss: ImplicitSearchSuccess =>
              val used = givenPlaceholdersUsedBy(iss.tree).filter(givenList.indices.contains).toList.sorted
              Right(
                new ImplicitWithGivens[A](
                  givenList,
                  used,
                  values => givensAndSummonInline[A](used.map(givenReprs), values)
                )
              )
          }
      }
    }

    private lazy val givenPlaceholderProvided: Symbol =
      Symbol.requiredModule("hearth.typed.GivenPlaceholder").methodMember("provided").head

    private def givenPlaceholdersUsedBy(tree: Tree): Set[Int] = {
      def indexOf(typeArgument: TypeTree): Option[Int] = typeArgument.tpe.dealias match {
        case ConstantType(IntConstant(index)) => Some(index)
        case _                                => None
      }
      new TreeAccumulator[Set[Int]] {
        def foldTree(found: Set[Int], tree: Tree)(owner: Symbol): Set[Int] = tree match {
          case TypeApply(function, List(_, _, index)) if function.symbol == givenPlaceholderProvided =>
            found ++ indexOf(index)
          case Inlined(call, bindings, expansion) =>
            val fromCall = call.fold(found)(foldTree(found, _)(owner))
            foldTrees(foldTree(fromCall, expansion)(owner), bindings)(owner)
          case _ => foldOverTree(found, tree)(owner)
        }
      }.foldTree(Set.empty, tree)(Symbol.spliceOwner)
    }

    private def givensAndSummonInline[A: Type](givenReprs: List[TypeRepr], values: List[Expr_??]): Expr[A] = {
      val owner = platformSpecific.currentSpliceOwner
      val givenDefinitions = givenReprs.zip(values).map { case (givenRepr, value) =>
        val symbol = Symbol.newVal(owner, platformSpecific.freshTerm("given"), givenRepr, Flags.Given, Symbol.noSymbol)
        ValDef(symbol, Some(value.value.asTerm.changeOwner(symbol)))
      }
      val summoned = '{ scala.compiletime.summonInline[A] }.asTerm
      if givenDefinitions.isEmpty then summoned.asExprOf[A] else Block(givenDefinitions, summoned).asExprOf[A]
    }
    // $COVERAGE-OFF$
    private lazy val searchIgnoringOption =
      quotes.reflect.Implicits.getClass.getMethods.find(_.getName == "searchIgnoring")
    // $COVERAGE-ON$

    override def upcast[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
      Predef.assert(
        Type[A] <:< Type[B],
        s"Upcasting can only be done to type proved to be super type! Failed ${Type.prettyPrint[A]} <:< ${Type.prettyPrint[B]} check"
      )
      expr.asInstanceOf[Expr[B]] // check that A <:< B without upcasting in code (Scala 3 should get away without it)
    }

    override def suppressUnused[A: Type](expr: Expr[A]): Expr[Unit] =
      Block(List(expr.asTerm), Literal(UnitConstant())).asExprOf[Unit]

    override private[hearth] def destructuredReferences(
        tree: UntypedExpr,
        bindingsBySymbol: Map[Any, DestructuredExpr.Binding]
    ): List[DestructuredExpr.Reference] = dstrFindReferences(tree, bindingsBySymbol)

    override private[hearth] def destructuredCalls(
        tree: UntypedExpr,
        methods: List[UntypedMethod]
    ): List[UntypedExpr] = {
      val symbols = methods.iterator.map(_.symbol).toSet
      val found = List.newBuilder[UntypedExpr]
      // `f[T](a)(b)` is `Apply(Apply(TypeApply(f, T), a), b)`: only the outermost node is the call, the inner ones are
      // its partial applications.
      @scala.annotation.tailrec
      def peel(term: Term, argss: List[List[Term]]): (Term, List[List[Term]]) = term match {
        case Apply(function, args)        => peel(function, args :: argss)
        case TypeApply(function, _)       => peel(function, argss)
        case Inlined(_, Nil, inner: Term) => peel(inner, argss)
        case other                        => (other, argss)
      }
      val accumulator = new TreeAccumulator[Unit] {
        def foldTree(acc: Unit, tree: Tree)(owner: Symbol): Unit = tree match {
          case call @ (_: Apply | _: TypeApply | _: Ident | _: Select) if symbols.contains(call.symbol) =>
            val term = call.asInstanceOf[Term]
            found += term
            val (core, argss) = peel(term, Nil)
            core match {
              case Select(qualifier, _) => foldTree(acc, qualifier)(owner)
              case _                    => ()
            }
            argss.foreach(_.foreach(arg => foldTree(acc, arg)(owner)))
          case _ => foldOverTree(acc, tree)(owner)
        }
      }
      accumulator.foldTree((), tree)(Symbol.spliceOwner)
      found.result()
    }

    override private[hearth] def annotationConstructorCall(
        annotation: UntypedExpr,
        annotationType: UntypedType
    ): Option[(UntypedType, UntypedMethod, List[Annotations.RawArgument])] = {
      @scala.annotation.tailrec
      def constructorCall(term: Term, argumentLists: List[List[Term]]): Option[(Symbol, List[List[Term]])] =
        term match {
          case Apply(function, arguments) => constructorCall(function, arguments :: argumentLists)
          case TypeApply(function, _)     => constructorCall(function, argumentLists)
          case Inlined(_, Nil, inner)     => constructorCall(inner, argumentLists)
          case Select(New(_), _) if term.symbol.isClassConstructor => Some(term.symbol -> argumentLists)
          case _                                                   => None
        }
      // The compiler fills every argument left out of an annotation with a call to its default getter.
      @scala.annotation.tailrec
      def isDefaultGetterCall(term: Term): Boolean = term match {
        case Apply(function, _)     => isDefaultGetterCall(function)
        case TypeApply(function, _) => isDefaultGetterCall(function)
        case _                      =>
          val name = term.symbol.name
          name.startsWith("$lessinit$greater$default$") || name.startsWith("<init>$default$")
      }
      def isRepeatedType(tpt: TypeTree): Boolean = tpt.tpe.typeSymbol == defn.RepeatedParamClass
      // Named arguments that are not literals are stored in local values first, to be evaluated in the written order.
      @scala.annotation.tailrec
      def withoutLocals(term: Term, locals: Map[Symbol, Term]): (Term, Map[Symbol, Term]) = term match {
        case Block(statements, expr) =>
          val values = statements.flatMap {
            case valDef @ ValDef(_, _, Some(rhs)) => List(valDef.symbol -> rhs)
            case _                                => Nil
          }
          if values.sizeCompare(statements) == 0 then withoutLocals(expr, locals ++ values)
          else (term, locals)
        case Inlined(_, Nil, inner) => withoutLocals(inner, locals)
        // An annotation matched by its supertype is upcast to it.
        case Typed(inner, _) => withoutLocals(inner, locals)
        case _               => (term, locals)
      }
      val (call, locals) = withoutLocals(annotation, Map.empty)
      def rawArgument(argument: Term): Annotations.RawArgument = argument match {
        case NamedArg(_, inner)                           => rawArgument(inner)
        case Ident(_) if locals.contains(argument.symbol) => rawArgument(locals(argument.symbol))
        case Typed(Repeated(elements, _), _)              => Annotations.RawArgument.Repeated(elements)
        case Repeated(elements, _)                        => Annotations.RawArgument.Repeated(elements)
        case Typed(sequence, tpt) if isRepeatedType(tpt)  => Annotations.RawArgument.Spread(sequence)
        case _ if isDefaultGetterCall(argument)           => Annotations.RawArgument.Default
        case _                                            => Annotations.RawArgument.Written(argument)
      }
      for {
        (constructorSymbol, argumentLists) <- constructorCall(call, Nil)
        exactType = call.tpe.widen
        constructor <- UntypedMethod.constructors(exactType).find(_.symbol == constructorSymbol)
      } yield (exactType, constructor, argumentLists.flatten.map(rawArgument))
    }

    // `{ @Ann(arguments...) val fresh = expr; fresh }`: the annotation is built in annotation position via
    // `quotes.reflect`'s `New` (which, unlike source-level `new`, works for Java annotations like `@SuppressWarnings`)
    // and carried as an `AnnotatedType` on the fresh `val`'s type. `currentSpliceOwner`/`freshTerm` are the
    // owner-following, `@experimental`-free helpers used by `ValDefs`; `changeOwner` reparents the bound expression
    // onto the fresh symbol so `-Xcheck-macros` accepts the block.
    override def annotated[A: Type, Ann: Type](expr: Expr[A], arguments: List[UntypedExpr]): Expr[A] = {
      val annotationSymbol = TypeRepr.of[Ann].typeSymbol
      def valueParams(ctor: Symbol): List[Symbol] = ctor.paramSymss.flatten.filterNot(_.isType)
      // Pick the constructor that can accept the supplied arguments (required params <= args <= all params). `@nowarn`
      // has a single `(value: String = "")` constructor, so parameterless `@nowarn` reuses it and fills the default.
      val constructor = annotationSymbol.declarations
        .filter(_.isClassConstructor)
        .find { ctor =>
          val params = valueParams(ctor)
          val required = params.count(param => !param.flags.is(Flags.HasDefault))
          arguments.sizeIs >= required && arguments.sizeIs <= params.size
        }
        .getOrElse(annotationSymbol.primaryConstructor)
      // Fill any trailing default parameters (e.g. parameterless `@nowarn` -> the `value` default) from the companion's
      // synthesized `<init>$default$N` getters.
      val companion = annotationSymbol.companionModule
      val fullArguments = valueParams(constructor).zipWithIndex.map { case (param, index) =>
        arguments.lift(index).getOrElse {
          companion.declaredMethod("$lessinit$greater$default$" + (index + 1)) match {
            case default :: _ => Ref(companion).select(default)
            case Nil          =>
              report.errorAndAbort(
                s"Cannot build annotation ${Type.prettyPrint[Ann]}: no argument for parameter `${param.name}` and no default found"
              )
          }
        }
      }
      val annotation = Apply(Select(New(TypeIdent(annotationSymbol)), constructor), fullArguments)
      val name = Symbol.newVal(
        platformSpecific.currentSpliceOwner,
        platformSpecific.freshTerm("annotated"),
        AnnotatedType(TypeRepr.of[A], annotation),
        Flags.EmptyFlags,
        Symbol.noSymbol
      )
      Block(List(ValDef(name, Some(expr.asTerm.changeOwner(name)))), Ref(name)).asExprOf[A]
    }

    // A package needs no rewriting, and a local object (owned by a method or a block) must not be named from inside its
    // own initializer, which would re-enter its initialization.
    // Naming a local object (owned by a method or a block) from inside its own initializer would re-enter its
    // initialization, so inside it the object is referred to as `this`.
    private def isInsideLocalOwnerObject(module: quotes.reflect.Symbol): Boolean = {
      import quotes.reflect.*
      val owner = module.owner
      @scala.annotation.tailrec
      def enclosedBy(sym: Symbol): Boolean =
        !sym.isNoSymbol && (sym == owner || (!sym.flags.is(Flags.Package) && enclosedBy(sym.owner)))
      owner.flags.is(Flags.Module) && owner.isClassDef && owner.maybeOwner.isTerm && enclosedBy(Symbol.spliceOwner)
    }

    private def isStablePath(prefix: quotes.reflect.TermRef): Boolean = {
      import quotes.reflect.*
      val sym = prefix.termSymbol
      !sym.flags.is(Flags.Package) && sym.owner.isClassDef
    }

    override def singletonOf[A: Type]: Option[Expr[A]] = {
      import quotes.reflect.*
      val repr = TypeRepr.of[A]
      val sym = repr.typeSymbol
      val termSym = repr.termSymbol
      // `Ref(module)` goes through the module's owner (`Trait.this.Companion`), valid only inside it; an object reached
      // through a stable path (`Obj.Companion` for a companion declared in a trait) is referred to through that path.
      if sym.flags.is(Flags.Module) then {
        val module = sym.companionModule
        val ref = repr.dealias match {
          case _ if isInsideLocalOwnerObject(module)               => This(module.owner).select(module)
          case TermRef(prefix: TermRef, _) if isStablePath(prefix) => Ref.term(TermRef(prefix, module.name))
          case TypeRef(prefix: TermRef, _) if isStablePath(prefix) => Ref.term(TermRef(prefix, module.name))
          case _                                                   => Ref(module)
        }
        Some(ref.asExprOf[A])
      } else if !termSym.isNoSymbol then {
        // `Ref(termSym)` goes through the term's owner's `this` (`Trait.this.case`), valid only inside the owner; the
        // prefix of the type (`Obj.Enum.case`, after the child types are re-anchored at the prefix of the type asked
        // about) is valid where the type was written.
        val ref = repr.dealias match {
          case TermRef(prefix: TermRef, _) if isStablePath(prefix) => Ref.term(TermRef(prefix, termSym.name))
          case TypeRef(prefix: TermRef, _) if isStablePath(prefix) => Ref.term(TermRef(prefix, termSym.name))
          // `Ref` of a Java static field roots its path at a package without a prefix, so its type would print as
          // `concurrent.TimeUnit.SECONDS.type`; the type asked about already is a valid path to the field.
          case static: TermRef if termSym.flags.is(Flags.JavaDefined | Flags.JavaStatic) => Ref.term(static)
          case _                                                                         => Ref(termSym)
        }
        Some(ref.asExprOf[A])
      }
      // A Java enum nested in a class is a static nested class, so the flags alone do not tell it from a constant.
      else if sym.flags.is(Flags.Enum) && (sym.flags.is(Flags.JavaStatic) || sym.flags.is(Flags.StableRealizable)) &&
      !sym.isClassDef
      then Some(Ref(sym).asExprOf[A])
      else None
    }

    override def typeOf[A](expr: Expr[A]): Type[A] =
      UntypedType.toTyped(expr.asTerm.tpe)

    override def semiEval[A](
        expr: Expr[A],
        overrides: UntypedType => Existential[EvalOverride]
    ): Either[NonEmptyVector[String], A] =
      SemiEval.eval(expr.asTerm, overrides).map(_.asInstanceOf[A])

    private object SemiEval {

      type Result = Either[NonEmptyVector[String], Any]
      type Overrides = UntypedType => Existential[EvalOverride]

      // Thrown out of an evaluated lambda's `apply`, which may be called by the macro long after `semiEval` returned.
      // It is unchecked, because a `java.lang.reflect.Proxy` wraps a checked exception in an
      // `UndeclaredThrowableException`, and it carries the reasons as its message for the macro that catches it.
      final private case class SemiEvalErrors(errors: NonEmptyVector[String])
          extends RuntimeException(errors.toVector.mkString("; "), null, false, false)

      private def throwErrors(errors: NonEmptyVector[String]): Nothing = throw SemiEvalErrors(errors)

      private def semiEvalErrorsIn(throwable: Throwable): Option[NonEmptyVector[String]] =
        Iterator.iterate(throwable)(_.getCause).takeWhile(_ != null).take(8).collectFirst {
          case SemiEvalErrors(errors) =>
            errors
        }

      private def messageOf(throwable: Throwable): String = {
        val cause = throwable match {
          case e: java.lang.reflect.InvocationTargetException if e.getCause != null    => e.getCause
          case e: java.lang.reflect.UndeclaredThrowableException if e.getCause != null => e.getCause
          case other                                                                   => other
        }
        Option(cause.getMessage).getOrElse(cause.getClass.getName)
      }

      // Printing a tree may force types that are still being inferred, so it must not turn a `Left` into a crash.
      private def showSafely(tree: Tree): String =
        try tree.show(using Printer.TreeCode)
        catch { case scala.util.control.NonFatal(_) => tree.getClass.getSimpleName }

      // Listing the methods of a class fails with a `LinkageError` when one of their signatures mentions a class that
      // cannot be loaded (e.g. an inline accessor taking a package as a parameter). Escaping the macro, it would make the
      // compiler suspend the whole compilation unit as if it depended on a class compiled in the same run.
      // Inspecting a tree may also make the compiler complete a type that is still being inferred (e.g. a `val`
      // without a type ascription, typed by `typeCheckErrors`), which throws a `CyclicReference`; aborting the macro
      // for that would hide that the value is simply not available at compile time.
      def eval(term: Term, overrides: Overrides): Result =
        try evalWithLocals(term, Map.empty, overrides)
        catch {
          case e: LinkageError =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate ${showSafely(term)}: reflection failed with $e"))
          case SemiEvalErrors(errors)                    => Left(errors)
          case e: Exception if !isCompilerControlFlow(e) =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate ${showSafely(term)}: the compiler failed with $e"))
        }

      // The compiler suspends a macro expansion that needs a class compiled in the same run by throwing an exception,
      // which must reach it.
      private def isCompilerControlFlow(e: Exception): Boolean = e.getClass.getName.contains("Suspend")

      private def evalWithLocals(term: Term, locals: Map[Symbol, Any], overrides: Overrides): Result = {
        if overrides != null then {
          val tpe: UntypedType = term.tpe.widen
          val existentialOverride = overrides(tpe)
          import existentialOverride.Underlying
          existentialOverride.value match {
            case Some(f) =>
              val expr =
                term.asExprOf(using Underlying.asInstanceOf[scala.quoted.Type[Any]]).asInstanceOf[Expr[Underlying]]
              return f(expr).left.map(NonEmptyVector.one(_))
            case None => ()
          }
        }
        term match {
          // A `final val` without a type ascription has a constant type, so its value is known without loading its
          // owner - which may be compiled together with the macro expansion. Scala 2 inlines such references as
          // literals, Scala 3 keeps the reference.
          case ref: Ref if constantOfStableReference(ref.tpe).isDefined =>
            return Right(constantOfStableReference(ref.tpe).get)
          case ref: Ref =>
            refusalOf(ref.symbol) match {
              case Some(error) =>
                return definitionRhsOf(ref.symbol) match {
                  case Some((Nil, rhs)) => followingDefinitionOf(ref.symbol)(evalWithLocals(rhs, locals, overrides))
                  case _                => Left(NonEmptyVector.one(error))
                }
              case None => ()
            }
          case _ => ()
        }
        term match {
          case Inlined(_, Nil, inner) =>
            evalWithLocals(inner, locals, overrides)

          // Non-inline arguments of an inline method are bound to proxy vals of the `Inlined` node.
          case Inlined(_, bindings, inner) =>
            evalBlock(bindings, inner, locals, overrides)

          // The arguments are already in the positional order (with the defaults filled in), only the names are kept.
          case NamedArg(_, arg) =>
            evalWithLocals(arg, locals, overrides)

          // The synthesized `ValueOf` given is not always reducible by the reflective evaluator below (e.g. it yields
          // an opaque `ValueOf` whose `.value` getter does not reduce), but it is fully determined by its type
          // argument, so we reconstruct it from the type.
          case ValueOfExpr(value) =>
            Right(new scala.ValueOf(value))

          case Block(List(ddef: DefDef), Closure(_, Some(samType)))
              if samType <:< TypeRepr.of[PartialFunction[Nothing, Any]] =>
            evalPartialFunction(ddef, locals, overrides)

          case Block(List(ddef: DefDef), closure: Closure) =>
            evalLambda(ddef, locals, overrides)

          case Block(stats, expr) =>
            evalBlock(stats, expr, locals, overrides)

          case Literal(constant) =>
            Right(extractConstant(constant))

          case If(condition, thenBranch, elseBranch) =>
            evalWithLocals(condition, locals, overrides).flatMap {
              case flag: java.lang.Boolean =>
                evalWithLocals(if flag.booleanValue then thenBranch else elseBranch, locals, overrides)
              case other => Left(NonEmptyVector.one(s"The condition of an if evaluated to a non-Boolean: $other"))
            }

          case Match(scrutinee, cases) =>
            evalWithLocals(scrutinee, locals, overrides).flatMap(evalMatch(_, cases, locals, overrides))

          // A Java class has no companion module at runtime: its static members are fields of the class itself, so a
          // qualified `JavaClass.member` cannot be evaluated by first evaluating `JavaClass`.
          case Select(_, _) | Ident(_)
              if term.symbol.flags.is(Flags.JavaStatic) && !term.symbol.isDefDef &&
                !term.symbol.flags.is(Flags.Module) =>
            resolveStaticField(term.symbol)

          case _ if term.symbol.flags.is(Flags.Module) =>
            resolveModule(term.symbol)

          case Typed(Repeated(elems, _), _) =>
            elems.iterator.map(t => evalWithLocals(t, locals, overrides)).toList.parSequence.map(_.toList)

          case Repeated(elems, _) =>
            elems.iterator.map(t => evalWithLocals(t, locals, overrides)).toList.parSequence.map(_.toList)

          case Typed(inner, _) =>
            evalWithLocals(inner, locals, overrides)

          case TypeApply(Select(qualifier, name), typeArgs) if name == "isInstanceOf" && typeArgs.sizeIs == 1 =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              runtimeClassOf(typeArgs.head.tpe) match {
                case Some(clazz) => Right(clazz.isInstance(receiver))
                case None        => Right(true)
              }
            }

          case TypeApply(Select(qualifier, _), _) if term.symbol.name == "asInstanceOf" =>
            evalWithLocals(qualifier, locals, overrides)

          case TypeApply(inner, _) =>
            evalWithLocals(inner, locals, overrides)

          case Apply(_, _) =>
            evalApplyWithLocals(term, locals, overrides)

          case Select(qualifier, name) if term.symbol.isDefDef =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              invokeMethod(receiver, term.symbol, name, Nil)
            }

          case Select(qualifier, name) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              invokeGetter(receiver, name)
            }

          case Ident(_) if locals.contains(term.symbol) =>
            Right(locals(term.symbol))

          case Ident(_)
              if term.symbol.flags.is(Flags.Enum) &&
                (term.symbol.flags.is(Flags.JavaStatic) || term.symbol.flags.is(Flags.StableRealizable)) =>
            resolveStaticField(term.symbol)

          case Ident(_) if isLocalGivenAlias(term.symbol) =>
            localDefinitionRhs(term.symbol) match {
              case Some(rhs) => followingDefinitionOf(term.symbol)(evalWithLocals(rhs, locals, overrides))
              case None      => Left(NonEmptyVector.one(localRefusalOf(term.symbol)))
            }

          case Ident(_) if term.symbol.isDefDef =>
            resolveMethodOnOwner(term)

          case Ident(_) if isOwnedByModule(term.symbol) =>
            resolveModule(term.symbol.owner).flatMap { receiver =>
              invokeGetter(receiver, term.symbol.name)
            }

          case Ident(_) if term.symbol.owner.isClassDef && moduleOfPrefix(term).isDefined =>
            resolveModule(moduleOfPrefix(term).get).flatMap { receiver =>
              invokeGetter(receiver, term.symbol.name)
            }

          case Ident(_) if isLocalDefinition(term.symbol) =>
            localDefinitionRhs(term.symbol) match {
              case Some(rhs) => followingDefinitionOf(term.symbol)(evalWithLocals(rhs, locals, overrides))
              case None      => Left(NonEmptyVector.one(localRefusalOf(term.symbol)))
            }

          case Ident(_) =>
            resolveStableRef(term)

          case other =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate expression: ${showSafely(other)}"))
        }
      }

      // Definitions whose right-hand side is being evaluated, so that one referring to itself (directly or through
      // others, e.g. a lazy val or two given instances using each other) fails instead of overflowing the stack.
      private val followedDefinitions = scala.collection.mutable.Set.empty[Symbol]

      private def followingDefinitionOf(sym: Symbol)(evaluate: => Result): Result =
        if followedDefinitions.contains(sym) then Left(
          NonEmptyVector.one(s"Cannot semi-evaluate ${sym.name}: its definition refers to itself")
        )
        else {
          followedDefinitions += sym
          try evaluate
          finally followedDefinitions -= sym
        }

      // A `val`, `lazy val` or `given` of an object compiled together with the expansion cannot be loaded by
      // reflection, but the compiler keeps its tree when the code is compiled with `-Yretain-trees` (and the trees of
      // inline definitions); a default getter's right-hand side is the default value as written. Members of a class
      // instance are not followed, since their right-hand side may depend on the instance.
      private def isFollowableMember(sym: Symbol): Boolean =
        !sym.isNoSymbol && !sym.flags.is(Flags.Mutable) && isOwnedByModule(sym) &&
          (sym.isValDef || (sym.isDefDef && (sym.flags.is(Flags.Given) || isDefaultGetter(sym))))

      private def definitionRhsOf(sym: Symbol): Option[(List[Symbol], Term)] =
        if !isFollowableMember(sym) then None
        else
          (try Some(sym.tree)
          catch { case scala.util.control.NonFatal(_) => None }).collect {
            case ValDef(_, _, Some(rhs))                                                  => (Nil, rhs)
            case ddef @ DefDef(_, _, _, Some(rhs)) if ddef.termParamss.forall(!_.isGiven) =>
              (ddef.termParamss.flatMap(_.params).map(_.symbol), rhs)
          }

      // Reading the flags of a symbol completes its type, so the flags of a `val` owning a local definition (e.g. the
      // proxy of an inline method's argument) must not be read while that val's type is being inferred: it would be
      // a `CyclicReference`. A module class is a class, which is known without completing anything.
      private def isOwnedByModule(sym: Symbol): Boolean = sym.owner.isClassDef && sym.owner.flags.is(Flags.Module)

      private def isDefaultGetter(sym: Symbol): Boolean = sym.name.contains("$default$")

      private def evalMatch(
          scrutinee: Any,
          cases: List[CaseDef],
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result =
        matchingCase(scrutinee, cases, locals, overrides).flatMap {
          case Some((body, caseLocals)) => evalWithLocals(body, caseLocals, overrides)
          case None                     =>
            Left(NonEmptyVector.one(s"No case of the match matched ${if scrutinee == null then "null" else scrutinee}"))
        }

      // `Right(Some((body, locals with the case's bindings)))` of the first case whose pattern and guard accept the
      // scrutinee, `Right(None)` when no case does.
      private def matchingCase(
          scrutinee: Any,
          cases: List[CaseDef],
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Either[NonEmptyVector[String], Option[(Term, Map[Symbol, Any])]] =
        cases match {
          case Nil                                   => Right(None)
          case CaseDef(pattern, guard, body) :: rest =>
            matchPattern(scrutinee, pattern, locals, overrides).flatMap {
              case None              => matchingCase(scrutinee, rest, locals, overrides)
              case Some(boundByCase) =>
                val caseLocals = locals ++ boundByCase
                guard.fold[Either[NonEmptyVector[String], Boolean]](Right(true)) { condition =>
                  evalWithLocals(condition, caseLocals, overrides).flatMap {
                    case flag: java.lang.Boolean => Right(flag.booleanValue)
                    case other => Left(NonEmptyVector.one(s"The guard of a case evaluated to a non-Boolean: $other"))
                  }
                } flatMap { accepted =>
                  if accepted then Right(Some((body, caseLocals)))
                  else matchingCase(scrutinee, rest, locals, overrides)
                }
            }
        }

      // `Right(None)` when the pattern does not match, `Right(Some(bindings))` when it does.
      private def matchPattern(
          scrutinee: Any,
          pattern: Tree,
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Either[NonEmptyVector[String], Option[Map[Symbol, Any]]] = pattern match {
        case Wildcard()     => Right(Some(Map.empty))
        case Bind(_, inner) =>
          matchPattern(scrutinee, inner, locals, overrides).map(_.map(_ + (pattern.symbol -> scrutinee)))
        case Literal(constant)       => Right(Option.when(sameValue(scrutinee, extractConstant(constant)))(Map.empty))
        case TypedOrTest(inner, tpt) =>
          isInstanceOfPatternType(scrutinee, tpt.tpe).flatMap { matches =>
            if matches then matchPattern(scrutinee, inner, locals, overrides) else Right(None)
          }
        case Alternatives(alternatives) =>
          alternatives.foldLeft[Either[NonEmptyVector[String], Option[Map[Symbol, Any]]]](Right(None)) {
            case (Right(None), alternative) => matchPattern(scrutinee, alternative, locals, overrides)
            case (matched, _)               => matched
          }
        case stable: Term if unsupportedPattern(stable).isEmpty =>
          evalWithLocals(stable, locals, overrides).map(value => Option.when(sameValue(scrutinee, value))(Map.empty))
        case other =>
          Left(NonEmptyVector.one(s"Cannot semi-evaluate a match with the pattern ${showSafely(other)}"))
      }

      private def sameValue(scrutinee: Any, value: Any): Boolean =
        scala.runtime.BoxesRunTime.equals(scrutinee.asInstanceOf[AnyRef], value.asInstanceOf[AnyRef])

      private def isInstanceOfPatternType(value: Any, tpe: TypeRepr): Either[NonEmptyVector[String], Boolean] =
        if value == null then Right(false)
        else if tpe.dealias.widen =:= TypeRepr.of[Any] || tpe.dealias.widen =:= TypeRepr.of[AnyRef] then Right(true)
        else
          runtimeClassOf(tpe)
            .map(_.isInstance(value))
            .toRight(NonEmptyVector.one(s"Cannot semi-evaluate a type pattern for ${tpe.show}"))

      // Patterns that `matchPattern` can check, so a lambda using any other fails upfront instead of when applied.
      private def unsupportedPattern(pattern: Tree): Option[String] = pattern match {
        case Wildcard() | Literal(_)    => None
        case Bind(_, inner)             => unsupportedPattern(inner)
        case TypedOrTest(inner, _)      => unsupportedPattern(inner)
        case Alternatives(alternatives) => alternatives.iterator.flatMap(unsupportedPattern).nextOption()
        case Ident(_) | Select(_, _) if pattern.symbol.isTerm && !pattern.symbol.isDefDef => None
        case _: Unapply => Some("an extractor pattern")
        case _          => Some(s"the pattern ${showSafely(pattern)}")
      }

      private def evalLambda(ddef: DefDef, locals: Map[Symbol, Any], overrides: Overrides): Result = {
        val paramsClauses = ddef.paramss
        val allParams = paramsClauses.flatMap(_.params).collect { case vd: ValDef => vd }
        ddef.rhs match {
          case None       => Left(NonEmptyVector.one("Lambda has no body"))
          case Some(body) =>
            unsupportedInLambdaBody(body) match {
              case Some(construct) =>
                Left(NonEmptyVector.one(s"Cannot semi-evaluate a lambda whose body uses $construct"))
              case None => evalLambdaWithBody(allParams, body, locals, overrides)
            }
        }
      }

      // A `PartialFunction` literal is typed as a closure of a one-parameter method; the compiler implements
      // `isDefinedAt` from its cases only later, so a `Function1` built from the method would be defined everywhere.
      private def evalPartialFunction(ddef: DefDef, locals: Map[Symbol, Any], overrides: Overrides): Result =
        (ddef.paramss.flatMap(_.params), ddef.rhs) match {
          case (List(param: ValDef), Some(body)) =>
            unsupportedInLambdaBody(body) match {
              case Some(construct) =>
                Left(NonEmptyVector.one(s"Cannot semi-evaluate a partial function whose body uses $construct"))
              case None =>
                val casesOnParam = withoutTypedAndInlined(body) match {
                  case Match(scrutinee, cases) if withoutTypedAndInlined(scrutinee).symbol == param.symbol =>
                    Some(cases)
                  case _ => None
                }
                Right(new SemiEvaluatedPartialFunction(overrides)({ argument =>
                  val argumentLocals = locals + (param.symbol -> argument)
                  casesOnParam match {
                    case Some(cases) => matchingCase(argument, cases, argumentLocals, overrides)
                    case None        => Right(Some((body, argumentLocals)))
                  }
                }))
            }
          case _ => Left(NonEmptyVector.one("Cannot semi-evaluate a partial function that does not take one parameter"))
        }

      private def withoutTypedAndInlined(term: Term): Term = term match {
        case Typed(inner, _)        => withoutTypedAndInlined(inner)
        case Inlined(_, Nil, inner) => withoutTypedAndInlined(inner)
        case _                      => term
      }

      // Defined where `matchingCaseOf` finds a case, whose body is evaluated only when the function is applied.
      final private class SemiEvaluatedPartialFunction(overrides: Overrides)(
          matchingCaseOf: Any => Either[NonEmptyVector[String], Option[(Term, Map[Symbol, Any])]]
      ) extends scala.runtime.AbstractPartialFunction[Any, Any] {

        private def caseFor(argument: Any): Option[(Term, Map[Symbol, Any])] =
          matchingCaseOf(argument) match {
            case Right(found) => found
            case Left(errors) => throwErrors(errors)
          }

        override def isDefinedAt(argument: Any): Boolean = caseFor(argument).isDefined

        override def applyOrElse[A1 <: Any, B1 >: Any](argument: A1, default: A1 => B1): B1 =
          caseFor(argument) match {
            case Some((body, caseLocals)) =>
              evalWithLocals(body, caseLocals, overrides) match {
                case Right(value) => value.asInstanceOf[B1]
                case Left(errors) => throwErrors(errors)
              }
            case None => default(argument)
          }
      }

      // The lambda's body is only evaluated when the function is applied, long after `semiEval` returned it, so a body
      // that cannot be evaluated would make a `Right` that throws when used.
      private def unsupportedInLambdaBody(body: Term): Option[String] =
        new TreeAccumulator[Option[String]] {
          def foldTree(found: Option[String], tree: Tree)(owner: Symbol): Option[String] =
            found.orElse(tree match {
              case Match(_, cases) if cases.exists(c => unsupportedPattern(c.pattern).isDefined) =>
                cases.iterator.flatMap(c => unsupportedPattern(c.pattern)).nextOption().map(p => s"a match with $p")
              case Match(scrutinee, cases) =>
                foldTrees(None, scrutinee :: cases.flatMap(c => c.guard.toList :+ c.rhs))(owner)
              case _: While                           => Some("a while loop")
              case _: Try                             => Some("a try")
              case _: Return                          => Some("a return")
              case _: Assign                          => Some("an assignment")
              case _: ClassDef                        => Some("a class definition")
              case Block(List(_: DefDef), _: Closure) => foldOverTree(None, tree)(owner)
              case Block(stats, _) if stats.exists { case _: ValDef => false; case _ => true } =>
                Some("a local definition")
              case _ => foldOverTree(None, tree)(owner)
            })
        }.foldTree(None, body)(Symbol.spliceOwner)

      // A local definition (e.g. an inline method's argument proxy, a local `lazy val` or `given`) cannot be read by
      // reflection, but the compiler keeps its tree. A lazy one may refer to itself, which `followingDefinitionOf`
      // turns into an error.
      private def isLocalDefinition(sym: Symbol): Boolean =
        !sym.isNoSymbol && !sym.owner.isClassDef && (sym.isValDef || sym.isDefDef)

      private def isLocalGivenAlias(sym: Symbol): Boolean =
        isLocalDefinition(sym) && sym.isDefDef && sym.flags.is(Flags.Given) && sym.paramSymss.isEmpty

      private def localDefinitionRhs(sym: Symbol): Option[Term] =
        if sym.flags.is(Flags.Mutable) || sym.flags.is(Flags.Param) then None
        else
          (try Some(sym.tree)
          catch { case scala.util.control.NonFatal(_) => None }).collect {
            case ValDef(_, _, Some(rhs))                                   => rhs
            case DefDef(_, Nil, _, Some(rhs)) if sym.flags.is(Flags.Given) => rhs
          }

      private def localRefusalOf(sym: Symbol): String =
        if sym.flags.is(Flags.Mutable)
        then s"Cannot semi-evaluate ${sym.name}: it is a var, and its value at compile time is not its value at runtime"
        else if sym.flags.is(Flags.Param)
        then s"Cannot semi-evaluate ${sym.name}: it is a parameter of ${sym.owner.name}, so its value is only known at runtime"
        else if sym.isDefDef
        then s"Cannot semi-evaluate ${sym.name}: it is a local method, which semiEval does not call"
        else
          s"Cannot semi-evaluate ${sym.name}: the right-hand side of this local definition is not available to the macro"

      private def refusalOf(sym: Symbol): Option[String] =
        if sym.isNoSymbol then None
        else if sym.flags.is(Flags.Mutable) && sym.owner.isClassDef then Some(
          s"Cannot semi-evaluate ${sym.name}: it is a var, and its value at compile time is not its value at runtime"
        )
        else {
          val cls =
            if sym.isClassDef then sym
            else if sym.flags.is(Flags.Module) then sym.moduleClass
            else sym.owner
          if !cls.isNoSymbol && cls.isClassDef && !cls.flags.is(Flags.Package) && isCompiledWithTheExpansion(cls)
          then Some(
            s"Cannot semi-evaluate ${sym.name}: ${cls.fullName.stripSuffix("$")} is compiled together with the code " +
              "expanding the macro, so it cannot be loaded at compile time" +
              (if isFollowableMember(sym)
               then " (its right-hand side is used instead when the compiler keeps its tree, e.g. with -Yretain-trees)"
               else "")
          )
          else None
        }

      private val compiledWithTheExpansion = scala.collection.mutable.HashMap.empty[Symbol, Boolean]

      private def isCompiledWithTheExpansion(cls: Symbol): Boolean =
        compiledWithTheExpansion.getOrElseUpdate(
          cls,
          cls.isDefinedInCurrentRun || (outputDirectories.nonEmpty && moduleCandidates(cls.fullName).iterator.exists {
            className =>
              scala.util
                .Try(java.lang.Class.forName(className, false, getClass.getClassLoader))
                .toOption
                .exists(CompilationOutput.isLoadedFrom(outputDirectories, _))
          })
        )

      // The macro API does not expose the output directory, so it is read from the compiler's settings reflectively.
      private lazy val outputDirectories: List[String] = scala.util
        .Try {
          val ctx = quotes.getClass.getMethod("ctx").invoke(quotes)
          val settings = ctx.getClass.getMethod("settings").invoke(ctx)
          val outputDir = settings.getClass.getMethod("outputDir").invoke(settings)
          val state = ctx.getClass.getMethod("settingsState").invoke(ctx)
          val valueIn = outputDir.getClass.getMethods.find(m => m.getName == "valueIn" && m.getParameterCount == 1).get
          val dir = valueIn.invoke(outputDir, state)
          List(CompilationOutput.canonicalPath(dir.getClass.getMethod("path").invoke(dir).toString))
        }
        .getOrElse(Nil)

      private def evalLambdaWithBody(
          allParams: List[ValDef],
          body: Term,
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result = {
        val arity = allParams.size
        val isFunctionXXL = arity > 22
        val functionClass =
          if isFunctionXXL then java.lang.Class.forName("scala.runtime.FunctionXXL")
          else java.lang.Class.forName(s"scala.Function$arity")
        val proxy = java.lang.reflect.Proxy.newProxyInstance(
          functionClass.getClassLoader,
          Array(functionClass),
          (_: Any, method: java.lang.reflect.Method, rawArgs: Array[AnyRef]) =>
            if method.getName == "apply" then {
              val args =
                if isFunctionXXL then rawArgs(0).asInstanceOf[Array[AnyRef]]
                else if rawArgs == null then Array.empty[AnyRef]
                else rawArgs
              var newLocals = locals
              var i = 0
              while i < allParams.size do {
                newLocals = newLocals + (allParams(i).symbol -> args(i))
                i += 1
              }
              evalWithLocals(body, newLocals, overrides) match {
                case Right(v)     => v.asInstanceOf[AnyRef]
                case Left(errors) => throwErrors(errors)
              }
            } else method.invoke(this, rawArgs*)
        )
        Right(proxy)
      }

      private def evalBlock(
          stats: List[Statement],
          expr: Term,
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result =
        stats
          .foldLeft[Either[NonEmptyVector[String], Map[Symbol, Any]]](Right(locals)) {
            case (Left(errors), _)                  => Left(errors)
            case (Right(currentLocals), vd: ValDef) =>
              vd.rhs match {
                case Some(rhs) =>
                  evalWithLocals(rhs, currentLocals, overrides).map(value => currentLocals + (vd.symbol -> value))
                case None =>
                  Left(NonEmptyVector.one(s"Cannot evaluate val without rhs: ${vd.name}"))
              }
            case (_, stat) =>
              Left(NonEmptyVector.one(s"Cannot semi-evaluate statement: ${stat.show(using Printer.TreeCode)}"))
          }
          .flatMap(finalLocals => evalWithLocals(expr, finalLocals, overrides))

      private def evalApplyWithLocals(term: Term, locals: Map[Symbol, Any], overrides: Overrides): Result = {
        val (core, argLists) = flattenApply(term)
        val allArgs = argLists.flatten
        val coreSymbol = core match {
          case TypeApply(fun, _) => fun.symbol
          case _                 => core.symbol
        }
        refusalOf(coreSymbol) match {
          case Some(error) =>
            return definitionRhsOf(coreSymbol) match {
              case Some((params, rhs)) if params.sizeCompare(allArgs) == 0 =>
                allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                  followingDefinitionOf(coreSymbol)(evalWithLocals(rhs, locals ++ params.zip(argValues), overrides))
                }
              case _ => Left(NonEmptyVector.one(error))
            }
          case None => ()
        }
        // `&&` and `||` evaluate their right operand only when it decides the result, which guards it (e.g.
        // `s.nonEmpty && s.head == 'a'`).
        (core, allArgs) match {
          case (Select(left, op @ ("&&" | "||")), List(right)) if left.tpe.widen =:= TypeRepr.of[Boolean] =>
            return evalWithLocals(left, locals, overrides).flatMap {
              case flag: java.lang.Boolean if flag.booleanValue == (op == "||") => Right(flag)
              case _: java.lang.Boolean => evalWithLocals(right, locals, overrides)
              case other => Left(NonEmptyVector.one(s"The operand of $op evaluated to a non-Boolean: $other"))
            }
          case _ => ()
        }
        core match {
          case Select(New(tpt), "<init>") =>
            evalConstructor(tpt.tpe, allArgs, locals, overrides)
          case Select(_, _) | TypeApply(Select(_, _), _) | Ident(_) | TypeApply(Ident(_), _)
              if coreSymbol.isDefDef && coreSymbol.flags.is(Flags.JavaDefined) &&
                coreSymbol.flags.is(Flags.JavaStatic) =>
            // Scala 3 passes the variable arguments of a Java varargs method as one sequence (the ones given one by one
            // wrapped by the compiler), so only a varargs call ends with a repeated argument.
            val isVarargs = allArgs.lastOption.exists {
              case Typed(Repeated(_, _), _) => true
              case Typed(_, tpt)            => isRepeatedParameter(tpt.tpe)
              case _                        => false
            }
            val varargsSpreadLast = Option.when(isVarargs)(true)
            allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
              invokeJavaStaticMethod(coreSymbol, argValues, varargsSpreadLast)
            }
          case Select(qualifier, name) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(receiver, core.symbol, name, argValues)
              }
            }
          case TypeApply(Select(qualifier, name), _) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(
                  receiver,
                  core match { case TypeApply(sel, _) => sel.symbol; case _ => core.symbol },
                  name,
                  argValues
                )
              }
            }
          case TypeApply(inner, _) =>
            evalWithLocals(inner, locals, overrides).flatMap { func =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(func, "apply", argValues)
              }
            }
          case Ident(_) if core.symbol.isDefDef && isOwnedByModule(core.symbol) =>
            resolveModule(core.symbol.owner).flatMap { receiver =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(receiver, core.symbol, core.symbol.name, argValues)
              }
            }
          case Ident(_) if core.symbol.isDefDef =>
            moduleOfPrefix(core).fold(resolveModuleForInheritedMethod(core.symbol))(resolveModule).flatMap { receiver =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(receiver, core.symbol.name, argValues)
              }
            }
          case _ =>
            evalWithLocals(core, locals, overrides).flatMap { func =>
              allArgs.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(func, "apply", argValues)
              }
            }
        }
      }

      private def flattenApply(term: Term): (Term, List[List[Term]]) = term match {
        case Apply(inner, args) =>
          val (core, argLists) = flattenApply(inner)
          (core, argLists :+ args)
        case TypeApply(inner, _) =>
          flattenApply(inner)
        case other =>
          (other, Nil)
      }

      private def extractConstant(constant: Constant): Any = constant match {
        case BooleanConstant(v) => v
        case ByteConstant(v)    => v
        case ShortConstant(v)   => v
        case IntConstant(v)     => v
        case LongConstant(v)    => v
        case FloatConstant(v)   => v
        case DoubleConstant(v)  => v
        case CharConstant(v)    => v
        case StringConstant(v)  => v
        case NullConstant()     => null
        case ClassOfConstant(_) => null
      }

      private def resolveModule(sym: Symbol): Result = {
        val name = sym.fullName
        val candidates = moduleCandidates(name)
        candidates
          .collectFirst { case ModuleSingleton(value) => value }
          .toRight(NonEmptyVector.one(s"Cannot resolve module: $name"))
      }

      private val valueOfSymbol = TypeRepr.of[scala.ValueOf[Any]].typeSymbol

      /** The value witnessed by a `scala.ValueOf[A]` type, derived from `A`: the constant of a literal singleton type,
        * or the instance of an object singleton type. `None` when `tpe` is not a `ValueOf`, or its argument is neither
        * (so evaluation falls through to the generic handling).
        */
      private def valueOfValue(tpe: TypeRepr): Option[Any] =
        tpe.baseType(valueOfSymbol) match {
          case AppliedType(_, List(arg)) =>
            arg.dealias match {
              case ConstantType(constant)                                      => Some(extractConstant(constant))
              case dealiased if constantOfStableReference(dealiased).isDefined =>
                constantOfStableReference(dealiased)
              case dealiased =>
                val termSym = dealiased.termSymbol
                val moduleSym =
                  if !termSym.isNoSymbol && termSym.flags.is(Flags.Module) then termSym
                  else dealiased.typeSymbol
                if !moduleSym.isNoSymbol && moduleSym.flags.is(Flags.Module) then resolveModule(moduleSym).toOption
                else {
                  // $COVERAGE-OFF$ a ValueOf argument that is neither a literal constant nor a module is not reachable from tests
                  None
                  // $COVERAGE-ON$
                }
            }
          case _ => None
        }

      /** The constant of `obj.finalVal.type` (a reference to a `final val` whose type is a literal type). */
      private def constantOfStableReference(tpe: TypeRepr): Option[Any] = tpe match {
        case ref: TermRef if !ref.termSymbol.flags.is(Flags.Mutable) =>
          ref.widenTermRefByName match {
            case ConstantType(constant) => Some(extractConstant(constant))
            case _                      => None
          }
        case _ => None
      }

      private object ValueOfExpr {
        def unapply(term: Term): Option[Any] = valueOfValue(term.tpe)
      }

      // A member that a module inherits is owned by the parent (`wrapString` by `LowPriorityImplicits`, not `Predef`),
      // so the module an unqualified reference was selected from is only known from the reference's prefix.
      private def moduleOfPrefix(ident: Term): Option[Symbol] = ident.tpe match {
        case TermRef(prefix, _) =>
          val module = prefix match {
            case ThisType(tref) => tref.typeSymbol
            case _: TermRef     => prefix.termSymbol
            case _              => Symbol.noSymbol
          }
          Option.when(!module.isNoSymbol && module.flags.is(Flags.Module) && !module.flags.is(Flags.Package))(module)
        case _ => None
      }

      // Only reached when the reference's prefix does not name a module. Picks the first module of the owner's package
      // that extends the owner, which is a guess when several do.
      private def resolveModuleForInheritedMethod(sym: Symbol): Result = {
        val owner = sym.owner
        val ownerClassName = owner.fullName.replace("$.", "$")
        try {
          val ownerClass = java.lang.Class.forName(ownerClassName)
          val candidates = owner.owner.declarations.iterator
            .filter(s => s.flags.is(Flags.Module) && !s.isNoSymbol)
            .flatMap(s => moduleCandidates(s.fullName).iterator)
            .toList
            .distinct
          val result = candidates.iterator
            .flatMap { cn =>
              try {
                val clazz = java.lang.Class.forName(cn)
                if ownerClass.isAssignableFrom(clazz) then Some(clazz.getField("MODULE$").get(null))
                else None
              } catch { case _: Throwable => None }
            }
            .nextOption()
          result.toRight(
            NonEmptyVector.one(s"Cannot find module extending ${owner.fullName} for method ${sym.name}")
          )
        } catch {
          case _: Throwable =>
            Left(NonEmptyVector.one(s"Cannot resolve class for ${owner.fullName}"))
        }
      }

      private def resolveMethodOnOwner(ident: Term): Result = {
        val sym = ident.symbol
        val owner = sym.owner
        if isOwnedByModule(sym) then resolveModule(owner).flatMap { receiver =>
          val clazz = receiver.getClass
          val name = bytecodeNameOf(sym)
          val methods = clazz.getMethods.filter(m => m.getName == name || m.getName == sym.name).distinct
          methods.find(_.getParameterCount == 0) match {
            case Some(method) =>
              try Right(ReflectiveInvocation.invoke(method, receiver, Nil))
              catch {
                case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
                case e: java.lang.reflect.InvocationTargetException =>
                  Left(NonEmptyVector.one(s"Method '${sym.name}' threw: ${messageOf(e)}"))
                case e: Throwable =>
                  Left(NonEmptyVector.one(s"Method '${sym.name}' invocation failed: ${e.getMessage}"))
              }
            case None =>
              val arities = methods.iterator.map(_.getParameterCount).toSet.toList.sorted.mkString(", ")
              Left(
                NonEmptyVector.one(
                  s"Cannot invoke method '${sym.name}' on ${owner.fullName} with 0 args " +
                    s"(available arities: $arities)"
                )
              )
          }
        }
        else
          moduleOfPrefix(ident).fold(resolveModuleForInheritedMethod(sym))(resolveModule).flatMap { receiver =>
            invokeMethod(receiver, sym.name, Nil)
          }
      }

      private def resolveStableRef(term: Term): Result = {
        val tpe = term.tpe
        val termSym = tpe.termSymbol
        if !termSym.isNoSymbol && termSym.flags.is(Flags.Module) then resolveModule(termSym)
        else {
          val typeSym = tpe.typeSymbol
          if typeSym.flags.is(Flags.Module) then resolveModule(typeSym)
          else {
            val candidates = moduleCandidates(term.symbol.fullName)
            candidates
              .collectFirst { case ModuleSingleton(value) => value }
              .toRight(
                NonEmptyVector.one(s"Cannot semi-evaluate expression: ${term.show(using Printer.TreeCode)}")
              )
          }
        }
      }

      private def isRepeatedParameter(paramType: TypeRepr): Boolean = paramType match {
        case AnnotatedType(underlying, _) => underlying.typeSymbol == defn.RepeatedParamClass
        case tpe                          => tpe.typeSymbol == defn.RepeatedParamClass
      }

      // A Java class has no companion module at runtime: its static methods are methods of the class itself, so a
      // qualified `JavaClass.method(...)` cannot be evaluated by first evaluating `JavaClass`.
      private def invokeJavaStaticMethod(sym: Symbol, args: List[Any], varargsSpreadLast: Option[Boolean]): Result = {
        val name = sym.name
        val javaClass = moduleCandidates(sym.owner.fullName).iterator
          .map(_.stripSuffix("$"))
          .flatMap(className => scala.util.Try(java.lang.Class.forName(className)).toOption)
          .nextOption()
        javaClass match {
          case None            => Left(NonEmptyVector.one(s"Cannot resolve class for ${sym.owner.fullName}"))
          case Some(javaClass) =>
            val candidates = javaClass.getDeclaredMethods.iterator
              .filter(m => m.getName == name && java.lang.reflect.Modifier.isStatic(m.getModifiers))
              .toList
            val resolved = varargsSpreadLast match {
              case Some(spreadLast) =>
                candidates.iterator
                  .flatMap { method =>
                    ReflectiveInvocation.javaVarargsArguments(method, args, spreadLast).map(method -> _)
                  }
                  .nextOption()
                  .toRight(
                    NonEmptyVector.one(s"No varargs method '$name' accepting $args found on ${javaClass.getName}")
                  )
              case None => findMatchingMethod(candidates.filterNot(_.isVarArgs), args)
            }
            resolved.flatMap { case (method, preparedArgs) =>
              try Right(ReflectiveInvocation.invoke(method, null, preparedArgs))
              catch {
                case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
                case e: java.lang.reflect.InvocationTargetException =>
                  Left(NonEmptyVector.one(s"Method '$name' threw: ${messageOf(e)}"))
                case e: Throwable =>
                  Left(NonEmptyVector.one(s"Method '$name' invocation failed: ${e.getMessage}"))
              }
            }
        }
      }

      private def resolveStaticField(sym: Symbol): Result = {
        val ownerName = sym.owner.fullName
        val valueName = sym.name
        val candidates = moduleCandidates(ownerName)
        // A Java enum value is a static field of the enum class, while a parameterless Scala 3 enum case is a static
        // field of the companion's module class (`Color$.Green`).
        def staticField(className: String): Option[Any] =
          try Option(java.lang.Class.forName(className).getField(valueName).get(null))
          catch { case _: Throwable => None }
        val result = candidates.iterator
          .flatMap(className => staticField(className.stripSuffix("$")).orElse(staticField(className)))
          .nextOption()
        result.toRight(
          NonEmptyVector.one(
            s"Cannot resolve static field: ${sym.fullName}"
          )
        )
      }

      private def moduleCandidates(fullName: String): Array[String] = {
        val normalized = fullName.replace("$.", "$")
        val name = normalized.replace('.', '/')
        val withDollar = if name.endsWith("$") then name else name + "$"
        val withoutDollar = withDollar.stripSuffix("$")
        val bases = Array(withDollar.replace('/', '.'), withoutDollar.replace('/', '.'))
        bases.flatMap { base =>
          Iterator
            .iterate(base)(_.reverse.replaceFirst("\\.", "\\$").reverse)
            .take(base.count(_ == '.') + 1)
            .toArray
            .reverse
        }.distinct
      }

      private object ModuleSingleton {
        def unapply(className: String): Option[Any] = try
          Option(java.lang.Class.forName(className).getField("MODULE$").get(null))
        catch { case _: Throwable => None }
      }

      private def runtimeClassOf(tpe: TypeRepr): Option[java.lang.Class[?]] = {
        val dealiased = tpe.dealias.widen
        val name = dealiased.typeSymbol.fullName
        val primitives = Map(
          "scala.Boolean" -> classOf[java.lang.Boolean],
          "scala.Byte" -> classOf[java.lang.Byte],
          "scala.Short" -> classOf[java.lang.Short],
          "scala.Int" -> classOf[java.lang.Integer],
          "scala.Long" -> classOf[java.lang.Long],
          "scala.Float" -> classOf[java.lang.Float],
          "scala.Double" -> classOf[java.lang.Double],
          "scala.Char" -> classOf[java.lang.Character]
        )
        primitives.get(name).orElse {
          moduleCandidates(name)
            .filterNot(_.endsWith("$"))
            .iterator
            .flatMap(n =>
              try Some(java.lang.Class.forName(n))
              catch { case _: Throwable => None }
            )
            .nextOption()
        }
      }

      private def evalConstructor(
          tpe: TypeRepr,
          argTrees: List[Term],
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result = {
        val className = tpe.typeSymbol.fullName
        val classOpt = moduleCandidates(className)
          .filterNot(_.endsWith("$"))
          .iterator
          .flatMap { name =>
            try Some(java.lang.Class.forName(name))
            catch { case _: Throwable => None }
          }
          .nextOption()
        classOpt match {
          case None        => Left(NonEmptyVector.one(s"Cannot resolve class for constructor: $className"))
          case Some(clazz) =>
            argTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
              findAndInvokeConstructor(clazz, argValues)
            }
        }
      }

      private def invokeGetter(receiver: Any, name: String): Result =
        invokeMethod(receiver, name, Nil)

      // When the method is found but fails (e.g. an evaluated lambda whose body cannot be evaluated), its reasons are
      // kept: replacing them with "cannot invoke" would hide that the call happened.
      private def invokeMethod(receiver: Any, sym: Symbol, name: String, args: List[Any]): Result = {
        val bytecodeName = bytecodeNameOf(sym)
        // `s.split('.')` calls `StringOps.split(Char)` on the erased value class, i.e. on the `String` itself, and
        // `String` has its own `split(String)`: looking the method up on the receiver by name would call that one.
        val onErasedValueClass =
          if isErasedValueClassReceiver(receiver, sym) then invokeValueClassExtension(receiver, sym, bytecodeName, args)
          else None
        onErasedValueClass.getOrElse(invokeOnReceiver(receiver, sym, name, bytecodeName, args))
      }

      private def isErasedValueClassReceiver(receiver: Any, sym: Symbol): Boolean = {
        val owner = sym.owner
        receiver != null && owner.isClassDef && owner.typeRef <:< TypeRepr.of[AnyVal] &&
        runtimeClassOf(owner.typeRef).exists(valueClass => !valueClass.isInstance(receiver))
      }

      private def invokeOnReceiver(
          receiver: Any,
          sym: Symbol,
          name: String,
          bytecodeName: String,
          args: List[Any]
      ): Result =
        invokeReflectively(receiver, bytecodeName, args)
          .orElse(if bytecodeName != name then invokeReflectively(receiver, name, args) else None)
          .getOrElse {
            evalPrimitiveOp(receiver, name, args).left.flatMap { _ =>
              invokeValueClassExtension(receiver, sym, bytecodeName, args).getOrElse(
                Left(
                  NonEmptyVector.one(
                    s"Cannot invoke method '$name' on ${receiver.getClass.getName} with ${args.size} args"
                  )
                )
              )
            }
          }

      // `s` and `raw` are compiler intrinsics with no method to call at runtime (Scala 2 rewrites them before the macro
      // sees them, Scala 3 does not), so they are interpreted the way the standard library implements them.
      private def interpolate(receiver: Any, name: String, args: List[Any]): Option[Result] = (receiver, args) match {
        case (context: StringContext, List(values: scala.collection.Seq[?])) if name == "s" || name == "raw" =>
          val process: String => String = if name == "s" then StringContext.processEscapes else identity
          Some(
            try Right(StringContext.standardInterpolator(process, values, context.parts))
            catch {
              case scala.util.control.NonFatal(e) =>
                Left(NonEmptyVector.one(s"String interpolation '$name' failed: ${messageOf(e)}"))
            }
          )
        case _ => None
      }

      // A value class (e.g. `StringOps` from `augmentString`, `RichInt` from `intWrapper`) is erased to its underlying
      // value, so its methods are not on the receiver's class but are `name$extension(underlying, args...)` methods of
      // its companion module.
      // `None` when the value class has no extension method accepting these arguments.
      private def invokeValueClassExtension(
          receiver: Any,
          sym: Symbol,
          name: String,
          args: List[Any]
      ): Option[Result] = {
        val owner = sym.owner
        if !(owner.isClassDef && owner.typeRef <:< TypeRepr.of[AnyVal]) then None
        else
          moduleCandidates(owner.fullName).iterator
            .collectFirst { case ModuleSingleton(module) => module }
            .flatMap { module =>
              val extensionName = scala.reflect.NameTransformer.encode(name) + "$extension"
              val candidates = module.getClass.getMethods.filter(_.getName == extensionName).toList
              findMatchingMethod(candidates, receiver :: args).toOption.flatMap { case (method, preparedArgs) =>
                try Some(Right(method.invoke(module, preparedArgs.iterator.map(_.asInstanceOf[AnyRef]).toSeq*)))
                catch {
                  case e: Throwable if semiEvalErrorsIn(e).isDefined  => Some(Left(semiEvalErrorsIn(e).get))
                  case e: java.lang.reflect.InvocationTargetException =>
                    Some(Left(NonEmptyVector.one(s"Method '$name' threw: ${messageOf(e)}")))
                  case _: Throwable => None
                }
              }
            }
      }

      private def invokeMethod(receiver: Any, name: String, args: List[Any]): Result =
        invokeReflectively(receiver, name, args).getOrElse(evalPrimitiveOp(receiver, name, args))

      // `None` when the receiver has no matching method.
      private def invokeReflectively(receiver: Any, name: String, args: List[Any]): Option[Result] = {
        if name == "asInstanceOf" && args.isEmpty then return Some(Right(receiver))
        interpolate(receiver, name, args).orElse {
          val clazz = receiver.getClass
          val encodedName = scala.reflect.NameTransformer.encode(name)
          val candidates = (clazz.getMethods.filter(_.getName == name) ++
            (if encodedName != name then clazz.getMethods.filter(_.getName == encodedName)
             else Array.empty[java.lang.reflect.Method])).distinct.toList
          findMatchingMethod(candidates, args).toOption.map { case (method, preparedArgs) =>
            try Right(ReflectiveInvocation.invoke(method, receiver, preparedArgs))
            catch {
              case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
              case e: java.lang.reflect.InvocationTargetException =>
                Left(NonEmptyVector.one(s"Method '$name' threw: ${messageOf(e)}"))
              case e: Throwable =>
                Left(NonEmptyVector.one(s"Method '$name' invocation failed: ${e.getMessage}"))
            }
          }
        }
      }

      private def evalPrimitiveOp(receiver: Any, name: String, args: List[Any]): Result = {
        val decodedName = scala.reflect.NameTransformer.decode(name)
        // In arithmetic a Char is its Int code (`'a' + 1 == 98`, `'a'.toInt == 97`), but Character is not a Number.
        def charAsInt(value: Any): Any = value match {
          case c: java.lang.Character => java.lang.Integer.valueOf(c.charValue.toInt)
          case other                  => other
        }
        val isArithmetic = receiver.isInstanceOf[Number] || receiver.isInstanceOf[java.lang.Character]
        val (operand, operands) = if isArithmetic then (charAsInt(receiver), args.map(charAsInt)) else (receiver, args)
        (operand, decodedName, operands) match {
          case (a: Number, _, List(b: Number))                       => evalNumericBinaryOp(a, b, decodedName)
          case (a: Number, "unary_-", Nil)                           => evalUnaryMinus(a)
          case (a: Number, "unary_+", Nil)                           => Right(a)
          case (a: Number, "unary_~", Nil)                           => evalUnaryBitwiseNot(a)
          case (a: Number, _, Nil) if decodedName.startsWith("to")   => evalNumericConversion(a, decodedName)
          case (a: java.lang.Boolean, _, List(b: java.lang.Boolean)) => evalBooleanOp(a, b, decodedName)
          case (a: java.lang.Boolean, "unary_!", Nil)                => Right(!a)
          case (a: String, "+", List(b))                             => Right(a + b)
          case (a: Comparable[?], _, List(b))                        => evalComparisonOp(a, b, decodedName)
          case _                                                     =>
            Left(
              NonEmptyVector.one(
                s"No method '$decodedName' with ${args.size} parameters found on ${receiver.getClass.getName}"
              )
            )
        }
      }

      private def evalNumericBinaryOp(a: Number, b: Number, op: String): Result = (a, b) match {
        case (a: java.lang.Double, b: Number) => evalDoubleBinOp(a.doubleValue, b.doubleValue, op)
        case (a: Number, b: java.lang.Double) => evalDoubleBinOp(a.doubleValue, b.doubleValue, op)
        case (a: java.lang.Float, b: Number)  => evalFloatBinOp(a.floatValue, b.floatValue, op)
        case (a: Number, b: java.lang.Float)  => evalFloatBinOp(a.floatValue, b.floatValue, op)
        case (a: java.lang.Long, b: Number)   => evalLongBinOp(a.longValue, b.longValue, op)
        case (a: Number, b: java.lang.Long)   => evalLongBinOp(a.longValue, b.longValue, op)
        case (a: Number, b: Number)           => evalIntBinOp(a.intValue, b.intValue, op)
      }

      private def evalIntBinOp(a: Int, b: Int, op: String): Result = op match {
        case "+"   => Right(a + b: java.lang.Integer)
        case "-"   => Right(a - b: java.lang.Integer)
        case "*"   => Right(a * b: java.lang.Integer)
        case "/"   => Right(a / b: java.lang.Integer)
        case "%"   => Right(a % b: java.lang.Integer)
        case "&"   => Right(a & b: java.lang.Integer)
        case "|"   => Right(a | b: java.lang.Integer)
        case "^"   => Right(a ^ b: java.lang.Integer)
        case "<<"  => Right(a << b: java.lang.Integer)
        case ">>"  => Right(a >> b: java.lang.Integer)
        case ">>>" => Right(a >>> b: java.lang.Integer)
        case ">"   => Right(a > b: java.lang.Boolean)
        case "<"   => Right(a < b: java.lang.Boolean)
        case ">="  => Right(a >= b: java.lang.Boolean)
        case "<="  => Right(a <= b: java.lang.Boolean)
        case "=="  => Right((a == b): java.lang.Boolean)
        case "!="  => Right((a != b): java.lang.Boolean)
        case _     => Left(NonEmptyVector.one(s"Unsupported Int operation: $op"))
      }

      private def evalLongBinOp(a: Long, b: Long, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Long)
        case "-"  => Right(a - b: java.lang.Long)
        case "*"  => Right(a * b: java.lang.Long)
        case "/"  => Right(a / b: java.lang.Long)
        case "%"  => Right(a % b: java.lang.Long)
        case "&"  => Right(a & b: java.lang.Long)
        case "|"  => Right(a | b: java.lang.Long)
        case "^"  => Right(a ^ b: java.lang.Long)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Long operation: $op"))
      }

      private def evalDoubleBinOp(a: Double, b: Double, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Double)
        case "-"  => Right(a - b: java.lang.Double)
        case "*"  => Right(a * b: java.lang.Double)
        case "/"  => Right(a / b: java.lang.Double)
        case "%"  => Right(a % b: java.lang.Double)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Double operation: $op"))
      }

      private def evalFloatBinOp(a: Float, b: Float, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Float)
        case "-"  => Right(a - b: java.lang.Float)
        case "*"  => Right(a * b: java.lang.Float)
        case "/"  => Right(a / b: java.lang.Float)
        case "%"  => Right(a % b: java.lang.Float)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Float operation: $op"))
      }

      private def evalUnaryMinus(a: Number): Result = a match {
        case a: java.lang.Integer => Right(-a.intValue: java.lang.Integer)
        case a: java.lang.Long    => Right(-a.longValue: java.lang.Long)
        case a: java.lang.Double  => Right(-a.doubleValue: java.lang.Double)
        case a: java.lang.Float   => Right(-a.floatValue: java.lang.Float)
        case _                    => Left(NonEmptyVector.one(s"Cannot negate: ${a.getClass.getName}"))
      }

      private def evalUnaryBitwiseNot(a: Number): Result = a match {
        case a: java.lang.Integer => Right(~a.intValue: java.lang.Integer)
        case a: java.lang.Long    => Right(~a.longValue: java.lang.Long)
        case _                    => Left(NonEmptyVector.one(s"Cannot bitwise-not: ${a.getClass.getName}"))
      }

      private def evalNumericConversion(a: Number, name: String): Result = name match {
        case "toInt"    => Right(a.intValue: java.lang.Integer)
        case "toLong"   => Right(a.longValue: java.lang.Long)
        case "toDouble" => Right(a.doubleValue: java.lang.Double)
        case "toFloat"  => Right(a.floatValue: java.lang.Float)
        case "toShort"  => Right(a.shortValue: java.lang.Short)
        case "toByte"   => Right(a.byteValue: java.lang.Byte)
        case "toChar"   => Right(a.intValue.toChar: java.lang.Character)
        case _          => Left(NonEmptyVector.one(s"Unsupported conversion: $name"))
      }

      private def evalBooleanOp(a: Boolean, b: Boolean, op: String): Result = op match {
        case "&&" | "&" => Right(a & b: java.lang.Boolean)
        case "||" | "|" => Right(a | b: java.lang.Boolean)
        case "^"        => Right(a ^ b: java.lang.Boolean)
        case "=="       => Right((a == b): java.lang.Boolean)
        case "!="       => Right((a != b): java.lang.Boolean)
        case _          => Left(NonEmptyVector.one(s"Unsupported Boolean operation: $op"))
      }

      private def evalComparisonOp(a: Comparable[?], b: Any, op: String): Result =
        try {
          val cmp = a.asInstanceOf[Comparable[Any]].compareTo(b)
          op match {
            case ">"  => Right((cmp > 0): java.lang.Boolean)
            case "<"  => Right((cmp < 0): java.lang.Boolean)
            case ">=" => Right((cmp >= 0): java.lang.Boolean)
            case "<=" => Right((cmp <= 0): java.lang.Boolean)
            case "==" => Right((cmp == 0): java.lang.Boolean)
            case "!=" => Right((cmp != 0): java.lang.Boolean)
            case _    => Left(NonEmptyVector.one(s"Unsupported comparison: $op"))
          }
        } catch {
          case _: ClassCastException =>
            Left(NonEmptyVector.one(s"Cannot compare ${a.getClass.getName} with ${b.getClass.getName}"))
        }

      private def bytecodeNameOf(sym: Symbol): String =
        sym.annotations
          .collectFirst {
            case ann if ann.tpe.typeSymbol.fullName == "scala.annotation.targetName" =>
              ann.asInstanceOf[Apply] match {
                case Apply(_, List(Literal(StringConstant(targetName)))) => targetName
                case _                                                   => sym.name
              }
          }
          .getOrElse(sym.name)

      private def findAndInvokeConstructor(clazz: java.lang.Class[?], args: List[Any]): Result = {
        val ctors = clazz.getConstructors.toList
        findMatchingExecutable(ctors, args, "constructor") match {
          case Right((ctor, preparedArgs)) =>
            try Right(ctor.newInstance(preparedArgs.iterator.map(_.asInstanceOf[AnyRef]).toSeq*))
            catch {
              case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
              case e: java.lang.reflect.InvocationTargetException =>
                Left(NonEmptyVector.one(s"Constructor threw: ${messageOf(e)}"))
              case e: Throwable =>
                Left(NonEmptyVector.one(s"Constructor invocation failed: ${e.getMessage}"))
            }
          case Left(err) => Left(err)
        }
      }

      private def findMatchingMethod(
          candidates: List[java.lang.reflect.Method],
          args: List[Any]
      ): Either[NonEmptyVector[String], (java.lang.reflect.Method, List[Any])] =
        findMatchingExecutable(candidates, args, "method")

      private def findMatchingExecutable[E <: java.lang.reflect.Executable](
          candidates: List[E],
          args: List[Any],
          kind: String
      ): Either[NonEmptyVector[String], (E, List[Any])] = {
        val byArity = candidates.filter(_.getParameterCount == args.size)
        val exactMatch =
          if byArity.isEmpty then None
          else if byArity.sizeIs == 1 then Some((byArity.head, adaptArgs(byArity.head, args)))
          else {
            val matching = byArity.filter { exec =>
              val paramTypes = exec.getParameterTypes
              args.zip(paramTypes).forall { case (arg, paramType) =>
                arg == null || boxedType(paramType).isAssignableFrom(arg.getClass)
              }
            }
            matching match {
              case single :: Nil => Some((single, args))
              case Nil           =>
                byArity
                  .find { exec =>
                    val adapted = adaptArgs(exec, args)
                    exec.getParameterTypes.zip(adapted).forall { case (paramType, arg) =>
                      arg == null || boxedType(paramType).isAssignableFrom(arg.getClass)
                    }
                  }
                  .map(exec => (exec, adaptArgs(exec, args)))
              case multiple => Some((multiple.minBy(_.getParameterTypes.count(_ == classOf[Object])), args))
            }
          }
        exactMatch match {
          case Some(result) => Right(result)
          case None         => tryVarargs(candidates, args, kind)
        }
      }

      private def adaptArgs(exec: java.lang.reflect.Executable, args: List[Any]): List[Any] =
        exec.getParameterTypes.toList.zip(args).map { case (paramType, arg) =>
          arg match {
            case vo: ValueOf[?] if !boxedType(paramType).isAssignableFrom(arg.getClass) => vo.value
            case _                                                                      => arg
          }
        }

      private def tryVarargs[E <: java.lang.reflect.Executable](
          candidates: List[E],
          args: List[Any],
          kind: String
      ): Either[NonEmptyVector[String], (E, List[Any])] = {
        val varargsCandidates = candidates.filter { exec =>
          val params = exec.getParameterTypes
          params.nonEmpty && args.size >= params.length - 1 &&
          (classOf[scala.collection.Seq[?]].isAssignableFrom(params.last) || params.last.isArray)
        }
        varargsCandidates match {
          case exec :: _ =>
            val params = exec.getParameterTypes
            val normalCount = params.length - 1
            val (normalArgs, varargArgs) = args.splitAt(normalCount)
            val wrappedArgs =
              if params.last.isArray then normalArgs :+ varargArgs.toArray
              else normalArgs :+ varargArgs
            Right((exec, wrappedArgs))
          case Nil =>
            Left(
              NonEmptyVector.one(
                s"No $kind with ${args.size} parameters found among ${candidates.size} candidates"
              )
            )
        }
      }

      private def boxedType(clazz: java.lang.Class[?]): java.lang.Class[?] = clazz match {
        case c if c == java.lang.Boolean.TYPE   => classOf[java.lang.Boolean]
        case c if c == java.lang.Byte.TYPE      => classOf[java.lang.Byte]
        case c if c == java.lang.Short.TYPE     => classOf[java.lang.Short]
        case c if c == java.lang.Integer.TYPE   => classOf[java.lang.Integer]
        case c if c == java.lang.Long.TYPE      => classOf[java.lang.Long]
        case c if c == java.lang.Float.TYPE     => classOf[java.lang.Float]
        case c if c == java.lang.Double.TYPE    => classOf[java.lang.Double]
        case c if c == java.lang.Character.TYPE => classOf[java.lang.Character]
        case other                              => other
      }
    }

    override def semiQuote[A: Type](
        value: A,
        overrides: UntypedType => Existential[QuoteOverride]
    ): Either[String, Expr[A]] =
      semiQuoteInternal(value, overrides)

    override lazy val NullExprCodec: ExprCodec[Null] = {
      given FromExpr[Null] = new {
        override def unapply(expr: Expr[Null])(using scala.quoted.Quotes): Option[Null] = expr match {
          case '{ null } => Some(null)
          case _         => None
        }
      }
      given ToExpr[Null] = new {
        override def apply(value: Null)(using scala.quoted.Quotes): Expr[Null] = '{ null }
      }
      ExprCodec.make[Null]
    }
    override lazy val UnitExprCodec: ExprCodec[Unit] = {
      given FromExpr[Unit] = new {
        override def unapply(expr: Expr[Unit])(using scala.quoted.Quotes): Option[Unit] = expr match {
          case '{ () } => Some(())
          case _       => None
        }
      }
      given ToExpr[Unit] = new {
        override def apply(value: Unit)(using scala.quoted.Quotes): Expr[Unit] = '{ () }
      }
      ExprCodec.make[Unit]
    }
    override lazy val BooleanExprCodec: ExprCodec[Boolean] = ExprCodec.make[Boolean]
    override lazy val ByteExprCodec: ExprCodec[Byte] = ExprCodec.make[Byte]
    override lazy val ShortExprCodec: ExprCodec[Short] = {
      given FromExpr[Short] = new {
        override def unapply(expr: Expr[Short])(using scala.quoted.Quotes): Option[Short] = expr match {
          case '{ (${ inner }: Int).toShort } => scala.quoted.Expr.unapply(inner).map(_.toShort)
          case _                              =>
            expr.asTerm match {
              case Literal(ShortConstant(value)) => Some(value)
              case _                             => None
            }
        }
      }
      ExprCodec.make[Short]
    }
    override lazy val IntExprCodec: ExprCodec[Int] = ExprCodec.make[Int]
    override lazy val LongExprCodec: ExprCodec[Long] = ExprCodec.make[Long]
    override lazy val FloatExprCodec: ExprCodec[Float] = ExprCodec.make[Float]
    override lazy val DoubleExprCodec: ExprCodec[Double] = ExprCodec.make[Double]
    override lazy val CharExprCodec: ExprCodec[Char] = ExprCodec.make[Char]
    override lazy val StringExprCodec: ExprCodec[String] = ExprCodec.make[String]

    // TODO: the ExprCodecs below are of PoC quality. Each should have unit tests keeping Scala 2 and Scala 3 in sync
    // (which would require adding missing implementations to both sides, and expanding the built-in FromExpr and
    // ToExpr with more cases).

    override def ClassExprCodec[A: Type]: ExprCodec[java.lang.Class[A]] = {
      // Emit a proper class LITERAL (`Literal(ClassOfConstant(tpe))`, rendered as `classOf[fqcn]`) so the encoding
      // survives a downstream re-typecheck and matches Scala 2's `Literal(Constant(tpe))`.
      given ToExpr[java.lang.Class[A]] = new {
        override def apply(value: java.lang.Class[A])(using scala.quoted.Quotes): Expr[java.lang.Class[A]] =
          Literal(ClassOfConstant(TypeRepr.of[A])).asExprOf[java.lang.Class[A]]
      }
      given FromExpr[java.lang.Class[A]] = new {
        override def unapply(expr: Expr[java.lang.Class[A]])(using scala.quoted.Quotes): Option[java.lang.Class[A]] = {
          def matchTerm(tree: Tree): Option[java.lang.Class[A]] = tree match {
            case Inlined(_, _, tree)                                               => matchTerm(tree)
            case Literal(ClassOfConstant(typeRepr)) if typeRepr =:= TypeRepr.of[A] => Type.classOfType[A]
            case Applied(ref: Ref, List(typeTree: TypeTree))
                if ref.symbol == defn.Predef_classOf && typeTree.tpe =:= TypeRepr.of[A] =>
              Type.classOfType[A]
            case TypeApply(Ident("classOf"), List(typeTree)) if typeTree.tpe =:= TypeRepr.of[A] => Type.classOfType[A]
            case _                                                                              => None
          }
          matchTerm(expr.asTerm)
        }
      }
      ExprCodec.make[java.lang.Class[A]]
    }
    override def ClassTagExprCodec[A: Type]: ExprCodec[scala.reflect.ClassTag[A]] = {
      given FromExpr[scala.reflect.ClassTag[A]] = new {
        override def unapply(
            expr: Expr[scala.reflect.ClassTag[A]]
        )(using scala.quoted.Quotes): Option[scala.reflect.ClassTag[A]] = expr match {
          case '{ scala.reflect.ClassTag[a](${ _ }) } if TypeRepr.of[a] =:= TypeRepr.of[A] =>
            Type.classOfType[A].map(scala.reflect.ClassTag(_))
          case _ => None
        }
      }
      ExprCodec.make[scala.reflect.ClassTag[A]]
    }

    override lazy val BigIntExprCodec: ExprCodec[BigInt] = {
      given FromExpr[BigInt] = new {
        override def unapply(expr: Expr[BigInt])(using scala.quoted.Quotes): Option[BigInt] = expr match {
          case '{ BigInt(${ Expr(s) }: String) }       => Some(BigInt(s))
          case '{ BigInt.apply(${ Expr(s) }: String) } => Some(BigInt(s))
          case '{ BigInt(${ Expr(i) }: Int) }          => Some(BigInt(i))
          case '{ BigInt.apply(${ Expr(i) }: Int) }    => Some(BigInt(i))
          case '{ BigInt(${ Expr(l) }: Long) }         => Some(BigInt(l))
          case '{ BigInt.apply(${ Expr(l) }: Long) }   => Some(BigInt(l))
          case _                                       => None
        }
      }
      given ToExpr[BigInt] = new {
        override def apply(value: BigInt)(using scala.quoted.Quotes): Expr[BigInt] = {
          val s = value.toString
          '{ BigInt(${ Expr(s) }) }
        }
      }
      ExprCodec.make[BigInt]
    }

    override lazy val BigDecimalExprCodec: ExprCodec[BigDecimal] = {
      given FromExpr[BigDecimal] = new {
        override def unapply(expr: Expr[BigDecimal])(using scala.quoted.Quotes): Option[BigDecimal] = expr match {
          case '{ BigDecimal(${ Expr(s) }: String) }       => Some(BigDecimal(s))
          case '{ BigDecimal.apply(${ Expr(s) }: String) } => Some(BigDecimal(s))
          case '{ BigDecimal(${ Expr(i) }: Int) }          => Some(BigDecimal(i))
          case '{ BigDecimal.apply(${ Expr(i) }: Int) }    => Some(BigDecimal(i))
          case '{ BigDecimal(${ Expr(l) }: Long) }         => Some(BigDecimal(l))
          case '{ BigDecimal.apply(${ Expr(l) }: Long) }   => Some(BigDecimal(l))
          case '{ BigDecimal(${ Expr(d) }: Double) }       => Some(BigDecimal(d))
          case '{ BigDecimal.apply(${ Expr(d) }: Double) } => Some(BigDecimal(d))
          case _                                           => None
        }
      }
      given ToExpr[BigDecimal] = new {
        override def apply(value: BigDecimal)(using scala.quoted.Quotes): Expr[BigDecimal] = {
          val s = value.toString
          '{ BigDecimal(${ Expr(s) }) }
        }
      }
      ExprCodec.make[BigDecimal]
    }

    override lazy val StringContextExprCodec: ExprCodec[StringContext] = {
      given FromExpr[StringContext] = new {
        override def unapply(expr: Expr[StringContext])(using scala.quoted.Quotes): Option[StringContext] = expr match {
          case '{ StringContext(${ Varargs(Exprs(parts)) }*) }       => Some(StringContext(parts*))
          case '{ new StringContext(${ Varargs(Exprs(parts)) }*) }   => Some(StringContext(parts*))
          case '{ StringContext.apply(${ Varargs(Exprs(parts)) }*) } => Some(StringContext(parts*))
          case _                                                     => None
        }
      }
      given ToExpr[StringContext] = new {
        override def apply(value: StringContext)(using scala.quoted.Quotes): Expr[StringContext] = {
          val parts = value.parts.map(Expr(_)).toSeq
          '{ StringContext(${ Varargs(parts) }*) }
        }
      }
      ExprCodec.make[StringContext]
    }

    // In the code below we cannot just `import platformSpecific.implicits.given`, because Expr.make[Coll[A]] would use
    // implicit ExprCodec[Coll[A]] from the companion object, which would create a circular dependency. Instead, we
    // want to extract the implicit ToExpr[A] and FromExpr[A] from the ExprCodec[A], and then use it in the code below.

    override def ArrayExprCodec[A: ExprCodec: Type]: ExprCodec[Array[A]] = {
      given ExprCodec[scala.reflect.ClassTag[A]] = ClassTagExprCodec[A]
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given FromExpr[Array[A]] = new {
        private lazy val classTagFromType: Option[scala.reflect.ClassTag[A]] =
          Type.classOfType[A].map(scala.reflect.ClassTag(_))
        private def extractElements(expr: Expr[Array[A]])(using scala.quoted.Quotes): Option[Array[A]] = {
          import scala.quoted.quotes.reflect.*
          def unwrap(term: Term): Term = term match {
            case Inlined(_, _, inner) => unwrap(inner)
            case Block(Nil, inner)    => unwrap(inner)
            case other                => other
          }
          def extractArgs(args: List[Term]): Option[List[A]] = {
            val elements = args.flatMap { arg =>
              arg.asExprOf[A] match {
                case '{ ${ Expr(v) } } => Some(v)
                case _                 => None
              }
            }
            if elements.size == args.size then Some(elements) else None
          }
          unwrap(expr.asTerm) match {
            // Generic: Array.apply[T](args*)(using ct) - Apply(Apply(TypeApply(sel, _), args), List(ct))
            case Apply(Apply(TypeApply(sel, _), args), _) if sel.symbol.fullName == "scala.Array$.apply" =>
              extractArgs(args).flatMap(elems => classTagFromType.map(ct => elems.toArray(using ct)))
            // Specialized: Array.apply(first, Seq(rest*): _*) - e.g. Array.apply(1: Int, Seq(): _*)
            // These are the primitive overloads like Array.apply(x: Int, xs: Int*): Array[Int]
            case Apply(sel, args) if sel.symbol.fullName == "scala.Array$.apply" =>
              // For specialized overloads, first arg is the first element, second arg is varargs (Typed(..., Repeated))
              args match {
                case first :: Typed(Repeated(restArgs, _), _) :: Nil =>
                  extractArgs(first :: restArgs).flatMap(elems => classTagFromType.map(ct => elems.toArray(using ct)))
                case first :: rest :: Nil =>
                  // The varargs tail is not always a bare `Typed(Repeated(...))` (it can be wrapped, e.g. inlined).
                  rest.asExprOf[Seq[A]] match {
                    case Varargs(restExprs) =>
                      extractArgs(first :: restExprs.map(_.asTerm).toList)
                        .flatMap(elems => classTagFromType.map(ct => elems.toArray(using ct)))
                    case _ => None
                  }
                case _ =>
                  extractArgs(args).flatMap(elems => classTagFromType.map(ct => elems.toArray(using ct)))
              }
            case _ => None
          }
        }
        override def unapply(expr: Expr[Array[A]])(using scala.quoted.Quotes): Option[Array[A]] = expr match {
          case '{ Array[A]((${ Varargs(Exprs(inner)) })*)(using (${ Expr(ct) }: scala.reflect.ClassTag[A])) } =>
            Some(inner.toArray(using ct))
          case '{ Array.apply[A]((${ Varargs(Exprs(inner)) })*)(using (${ Expr(ct) }: scala.reflect.ClassTag[A])) } =>
            Some(inner.toArray(using ct))
          case '{ Array.empty[A](using (${ Expr(ct) }: scala.reflect.ClassTag[A])) } =>
            Some(Array.empty[A](using ct))
          case '{ Array[A]((${ Varargs(Exprs(inner)) })*)(using ${ _ }: scala.reflect.ClassTag[A]) } =>
            classTagFromType.map(ct => inner.toArray(using ct))
          case '{ Array.apply[A]((${ Varargs(Exprs(inner)) })*)(using ${ _ }: scala.reflect.ClassTag[A]) } =>
            classTagFromType.map(ct => inner.toArray(using ct))
          case '{ Array.empty[A](using ${ _ }: scala.reflect.ClassTag[A]) } =>
            classTagFromType.map(ct => Array.empty[A](using ct))
          case '{ Array.emptyBooleanArray } if TypeRepr.of[A] =:= TypeRepr.of[Boolean] =>
            Some(Array.empty[Boolean].asInstanceOf[Array[A]])
          case '{ Array.emptyByteArray } if TypeRepr.of[A] =:= TypeRepr.of[Byte] =>
            Some(Array.empty[Byte].asInstanceOf[Array[A]])
          case '{ Array.emptyShortArray } if TypeRepr.of[A] =:= TypeRepr.of[Short] =>
            Some(Array.empty[Short].asInstanceOf[Array[A]])
          case '{ Array.emptyCharArray } if TypeRepr.of[A] =:= TypeRepr.of[Char] =>
            Some(Array.empty[Char].asInstanceOf[Array[A]])
          case '{ Array.emptyIntArray } if TypeRepr.of[A] =:= TypeRepr.of[Int] =>
            Some(Array.empty[Int].asInstanceOf[Array[A]])
          case '{ Array.emptyLongArray } if TypeRepr.of[A] =:= TypeRepr.of[Long] =>
            Some(Array.empty[Long].asInstanceOf[Array[A]])
          case '{ Array.emptyFloatArray } if TypeRepr.of[A] =:= TypeRepr.of[Float] =>
            Some(Array.empty[Float].asInstanceOf[Array[A]])
          case '{ Array.emptyDoubleArray } if TypeRepr.of[A] =:= TypeRepr.of[Double] =>
            Some(Array.empty[Double].asInstanceOf[Array[A]])
          case other =>
            extractElements(other)
        }
      }
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      given ToExpr[Array[A]] =
        if Type[A] =:= Type[Boolean] then ToExpr.ArrayOfBooleanToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Byte] then ToExpr.ArrayOfByteToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Short] then ToExpr.ArrayOfShortToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Int] then ToExpr.ArrayOfIntToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Long] then ToExpr.ArrayOfLongToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Float] then ToExpr.ArrayOfFloatToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Double] then ToExpr.ArrayOfDoubleToExpr.asInstanceOf[ToExpr[Array[A]]]
        else if Type[A] =:= Type[Char] then ToExpr.ArrayOfCharToExpr.asInstanceOf[ToExpr[Array[A]]]
        else
          new ToExpr[Array[A]] {
            override def apply(value: Array[A])(using scala.quoted.Quotes): Expr[Array[A]] =
              Type
                .classOfType[A]
                .map { clazz =>
                  given scala.reflect.ClassTag[A] = scala.reflect.ClassTag(clazz)
                  ToExpr.ArrayToExpr[A]
                }
                // $COVERAGE-OFF$
                .getOrElse {
                  hearthAssertionFailed(
                    s"Could not figure out ClassTag[${Type.prettyPrint[A]}] - support for such cases is still experimental"
                  )
                }
                // $COVERAGE-ON$
                .apply(value)
          }
      ExprCodec.make[Array[A]]
    }
    override def IArrayExprCodec[A: ExprCodec: Type]: ExprCodec[IArray[A]] = {
      val arrayCodec: ExprCodec[Array[A]] = ArrayExprCodec[A]
      given FromExpr[IArray[A]] = new {
        private val fromExprArray: FromExpr[Array[A]] =
          platformSpecific.implicits.ExprCodecIsFromExpr[Array[A]](using arrayCodec)
        override def unapply(expr: Expr[IArray[A]])(using scala.quoted.Quotes): Option[IArray[A]] =
          // IArray is an opaque type alias for Array, so match the unsafeFromArray wrapper and delegate
          expr match {
            case '{ IArray.unsafeFromArray[A]($arrayExpr: Array[A]) } =>
              fromExprArray.unapply(arrayExpr).map(IArray.unsafeFromArray(_))
            case _ => None
          }
      }
      given ToExpr[IArray[A]] = new ToExpr[IArray[A]] {
        override def apply(value: IArray[A])(using scala.quoted.Quotes): Expr[IArray[A]] = {
          given ToExpr[Array[A]] = platformSpecific.implicits.ExprCodecIsToExpr[Array[A]](using arrayCodec)
          val arrayExpr: Expr[Array[A]] = summon[ToExpr[Array[A]]].apply(value.unsafeArray.asInstanceOf[Array[A]])
          '{ IArray.unsafeFromArray($arrayExpr) }
        }
      }
      ExprCodec.make[IArray[A]]
    }
    override def SeqExprCodec[A: ExprCodec: Type]: ExprCodec[Seq[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      // The standard `FromExpr[Seq]` does not read `Seq.empty`, which is how the `ToExpr` below writes an empty Seq.
      given FromExpr[Seq[A]] = new {
        private val standard = FromExpr.SeqFromExpr[A]
        override def unapply(expr: Expr[Seq[A]])(using scala.quoted.Quotes): Option[Seq[A]] = expr match {
          case '{ Seq.empty[A] } => Some(Seq.empty[A])
          case _                 => standard.unapply(expr)
        }
      }
      // Default implementation of ToExpr[Seq[A]] is not correct, uses VarArgs so for e.g.
      //   Seq(1)
      // we would print expression generating...
      //   1
      given ToExpr[Seq[A]] = new {
        override def apply(value: Seq[A])(using scala.quoted.Quotes): Expr[Seq[A]] = {
          val xs = value.map(summon[ToExpr[A]].apply)
          if xs.isEmpty then '{ Seq.empty[A] } else '{ Seq(${ Varargs(xs) }*) }
        }
      }
      ExprCodec.make[Seq[A]]
    }
    override def ListExprCodec[A: ExprCodec: Type]: ExprCodec[List[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      ExprCodec.make[List[A]]
    }
    override lazy val NilExprCodec: ExprCodec[Nil.type] =
      ExprCodec.make[Nil.type]
    override def VectorExprCodec[A: ExprCodec: Type]: ExprCodec[Vector[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given FromExpr[Vector[A]] = new {
        override def unapply(expr: Expr[Vector[A]])(using scala.quoted.Quotes): Option[Vector[A]] = expr match {
          case '{ Vector((${ Varargs(Exprs(inner)) }: Seq[A])*) }       => Some(inner.toVector)
          case '{ Vector.apply((${ Varargs(Exprs(inner)) }: Seq[A])*) } => Some(inner.toVector)
          case '{ Vector.empty[A] }                                     => Some(Vector.empty[A])
          case _                                                        => None
        }
      }
      given ToExpr[Vector[A]] = new {
        override def apply(value: Vector[A])(using scala.quoted.Quotes): Expr[Vector[A]] = '{
          Vector[A]((${ Varargs(value.map(Expr(_)).toSeq) })*)
        }
      }
      ExprCodec.make[Vector[A]]
    }
    override def MapExprCodec[K: ExprCodec: Type, V: ExprCodec: Type]: ExprCodec[Map[K, V]] = {
      given FromExpr[K] = platformSpecific.implicits.ExprCodecIsFromExpr[K]
      given FromExpr[V] = platformSpecific.implicits.ExprCodecIsFromExpr[V]
      given ToExpr[K] = platformSpecific.implicits.ExprCodecIsToExpr[K]
      given ToExpr[V] = platformSpecific.implicits.ExprCodecIsToExpr[V]
      ExprCodec.make[Map[K, V]]
    }
    override def SetExprCodec[A: ExprCodec: Type]: ExprCodec[Set[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      ExprCodec.make[Set[A]]
    }
    override def OptionExprCodec[A: ExprCodec: Type]: ExprCodec[Option[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      ExprCodec.make[Option[A]]
    }
    override def SomeExprCodec[A: ExprCodec: Type]: ExprCodec[Some[A]] = {
      given FromExpr[A] = platformSpecific.implicits.ExprCodecIsFromExpr[A]
      given ToExpr[A] = platformSpecific.implicits.ExprCodecIsToExpr[A]
      ExprCodec.make[Some[A]]
    }
    override lazy val NoneExprCodec: ExprCodec[None.type] =
      ExprCodec.make[None.type]
    override def EitherExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Either[L, R]] = {
      given FromExpr[L] = platformSpecific.implicits.ExprCodecIsFromExpr[L]
      given FromExpr[R] = platformSpecific.implicits.ExprCodecIsFromExpr[R]
      given ToExpr[L] = platformSpecific.implicits.ExprCodecIsToExpr[L]
      given ToExpr[R] = platformSpecific.implicits.ExprCodecIsToExpr[R]
      ExprCodec.make[Either[L, R]]
    }
    override def LeftExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Left[L, R]] = {
      given FromExpr[L] = platformSpecific.implicits.ExprCodecIsFromExpr[L]
      given ToExpr[L] = platformSpecific.implicits.ExprCodecIsToExpr[L]
      ExprCodec.make[Left[L, R]]
    }
    override def RightExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Right[L, R]] = {
      given FromExpr[R] = platformSpecific.implicits.ExprCodecIsFromExpr[R]
      given ToExpr[R] = platformSpecific.implicits.ExprCodecIsToExpr[R]
      ExprCodec.make[Right[L, R]]
    }

    override lazy val LanguageVersionExprCodec: ExprCodec[LanguageVersion] = {
      given FromExpr[LanguageVersion] = new {
        override def unapply(expr: Expr[LanguageVersion])(using scala.quoted.Quotes): Option[LanguageVersion] =
          expr match {
            case '{ LanguageVersion.Scala2_13 }                    => Some(LanguageVersion.Scala2_13)
            case '{ LanguageVersion.Scala3 }                       => Some(LanguageVersion.Scala3)
            case '{ (LanguageVersion.Scala2_13: LanguageVersion) } => Some(LanguageVersion.Scala2_13)
            case '{ (LanguageVersion.Scala3: LanguageVersion) }    => Some(LanguageVersion.Scala3)
            case _                                                 => None
          }
      }
      given ToExpr[LanguageVersion] = new {
        override def apply(value: LanguageVersion)(using scala.quoted.Quotes): Expr[LanguageVersion] = value match {
          case LanguageVersion.Scala2_13 => '{ LanguageVersion.Scala2_13: LanguageVersion }
          case LanguageVersion.Scala3    => '{ LanguageVersion.Scala3: LanguageVersion }
        }
      }
      ExprCodec.make[LanguageVersion]
    }

    override lazy val PlatformExprCodec: ExprCodec[Platform] = {
      given FromExpr[Platform] = new {
        override def unapply(expr: Expr[Platform])(using scala.quoted.Quotes): Option[Platform] = expr match {
          case '{ Platform.Jvm }                => Some(Platform.Jvm)
          case '{ Platform.Js }                 => Some(Platform.Js)
          case '{ Platform.Native }             => Some(Platform.Native)
          case '{ (Platform.Jvm: Platform) }    => Some(Platform.Jvm)
          case '{ (Platform.Js: Platform) }     => Some(Platform.Js)
          case '{ (Platform.Native: Platform) } => Some(Platform.Native)
          case _                                => None
        }
      }
      given ToExpr[Platform] = new {
        override def apply(value: Platform)(using scala.quoted.Quotes): Expr[Platform] = value match {
          case Platform.Jvm    => '{ Platform.Jvm: Platform }
          case Platform.Js     => '{ Platform.Js: Platform }
          case Platform.Native => '{ Platform.Native: Platform }
        }
      }
      ExprCodec.make[Platform]
    }

    override lazy val JDKVersionExprCodec: ExprCodec[JDKVersion] = {
      given FromExpr[JDKVersion] = new {
        override def unapply(expr: Expr[JDKVersion])(using scala.quoted.Quotes): Option[JDKVersion] = expr match {
          case '{ JDKVersion(${ Expr(major) }, ${ Expr(minor) }) }       => Some(JDKVersion(major, minor))
          case '{ JDKVersion.apply(${ Expr(major) }, ${ Expr(minor) }) } => Some(JDKVersion(major, minor))
          case '{ new JDKVersion(${ Expr(major) }, ${ Expr(minor) }) }   => Some(JDKVersion(major, minor))
          case _                                                         => None
        }
      }
      given ToExpr[JDKVersion] = new {
        override def apply(value: JDKVersion)(using scala.quoted.Quotes): Expr[JDKVersion] = {
          val major = value.major
          val minor = value.minor
          '{ JDKVersion(${ Expr(major) }, ${ Expr(minor) }) }
        }
      }
      ExprCodec.make[JDKVersion]
    }

    override lazy val ScalaVersionExprCodec: ExprCodec[ScalaVersion] = {
      given FromExpr[ScalaVersion] = new {
        override def unapply(expr: Expr[ScalaVersion])(using scala.quoted.Quotes): Option[ScalaVersion] = expr match {
          case '{ ScalaVersion(${ Expr(major) }, ${ Expr(minor) }, ${ Expr(patch) }) } =>
            Some(ScalaVersion(major, minor, patch))
          case '{ ScalaVersion.apply(${ Expr(major) }, ${ Expr(minor) }, ${ Expr(patch) }) } =>
            Some(ScalaVersion(major, minor, patch))
          case '{ new ScalaVersion(${ Expr(major) }, ${ Expr(minor) }, ${ Expr(patch) }) } =>
            Some(ScalaVersion(major, minor, patch))
          case _ => None
        }
      }
      given ToExpr[ScalaVersion] = new {
        override def apply(value: ScalaVersion)(using scala.quoted.Quotes): Expr[ScalaVersion] = {
          val major = value.major
          val minor = value.minor
          val patch = value.patch
          '{ ScalaVersion(${ Expr(major) }, ${ Expr(minor) }, ${ Expr(patch) }) }
        }
      }
      ExprCodec.make[ScalaVersion]
    }

    // Expr(lang) and Expr(plat) in quoted patterns/splices go through Hearth's ExprCodec,
    // not standard FromExpr/ToExpr, so no local givens needed for LanguageVersion/Platform.
    override lazy val HearthVersionExprCodec: ExprCodec[HearthVersion] = {
      given FromExpr[HearthVersion] = new {
        override def unapply(expr: Expr[HearthVersion])(using scala.quoted.Quotes): Option[HearthVersion] = expr match {
          case '{ HearthVersion(${ Expr(version) }, ${ Expr(lang) }, ${ Expr(plat) }) } =>
            Some(HearthVersion(version, lang, plat))
          case '{ HearthVersion.apply(${ Expr(version) }, ${ Expr(lang) }, ${ Expr(plat) }) } =>
            Some(HearthVersion(version, lang, plat))
          case '{ new HearthVersion(${ Expr(version) }, ${ Expr(lang) }, ${ Expr(plat) }) } =>
            Some(HearthVersion(version, lang, plat))
          case _ => None
        }
      }
      given ToExpr[HearthVersion] = new {
        override def apply(value: HearthVersion)(using scala.quoted.Quotes): Expr[HearthVersion] = {
          val version = value.version
          val lang = value.languageVersion
          val plat = value.platform
          '{ HearthVersion(${ Expr(version) }, ${ Expr(lang) }, ${ Expr(plat) }) }
        }
      }
      ExprCodec.make[HearthVersion]
    }

  }

  final override type VarArgs[A] = Expr[Seq[A]]

  object VarArgs extends VarArgsModule {
    override def toIterable[A](args: VarArgs[A]): Iterable[Expr[A]] = toIterableOption(args).getOrElse(Nil)
    override def toIterableOption[A](args: VarArgs[A]): Option[Iterable[Expr[A]]] = scala.quoted.Varargs.unapply(args)
    override def from[A: Type](iterable: Iterable[Expr[A]]): Expr[Seq[A]] = scala.quoted.Varargs(iterable.toSeq)
    override def asSeqExpr[A: Type](args: VarArgs[A]): Expr[Seq[A]] = args
  }

  import Expr.platformSpecific.*

  sealed trait MatchCase[A] extends Product with Serializable

  object MatchCase extends MatchCaseModule {
    import quotes.*, quotes.reflect.{MatchCase as _, *}

    final private case class TypeMatch[A](name: Symbol, expr: Expr_??, result: A) extends MatchCase[A]
    final private case class EqValue[A](name: Symbol, matchedExpr: Expr_??, valueExpr: Expr_??, result: A)
        extends MatchCase[A]
    final private case class TypeTestMatch[A](name: Symbol, typeTest: Term, expr: Expr_??, result: A)
        extends MatchCase[A]
    final private case class AnyOf[A](name: Symbol, patterns: List[Tree], expr: Expr_??, result: A) extends MatchCase[A]

    private def resultOf[A](matchCase: MatchCase[A]): A = matchCase match {
      case TypeMatch(_, _, result)        => result
      case EqValue(_, _, _, result)       => result
      case TypeTestMatch(_, _, _, result) => result
      case AnyOf(_, _, _, result)         => result
    }

    private def withResult[A](matchCase: MatchCase[?], result: A): MatchCase[A] = matchCase match {
      case TypeMatch(name, expr, _)                 => TypeMatch(name, expr, result)
      case EqValue(name, matchedExpr, valueExpr, _) => EqValue(name, matchedExpr, valueExpr, result)
      case TypeTestMatch(name, typeTest, expr, _)   => TypeTestMatch(name, typeTest, expr, result)
      case AnyOf(name, patterns, expr, _)           => AnyOf(name, patterns, expr, result)
    }

    override def typeMatch[A: Type](freshName: FreshName): MatchCase[Expr[A]] = {
      val name = freshTerm.bind[A](freshName, Flags.EmptyFlags)
      val expr: Expr[A] = Ref(name).asExprOf[A]
      TypeMatch(name, expr.as_??, expr)
    }

    override def eqValue[A: Type](expr: Expr[A], freshName: FreshName): MatchCase[Expr[A]] = {
      val name = freshTerm.bind[A](freshName, Flags.EmptyFlags)
      val matched: Expr[A] = Ref(name).asExprOf[A]
      EqValue(name, matched.as_??, expr.as_??, matched)
    }

    private lazy val typeTestSymbol = Symbol.requiredClass("scala.reflect.TypeTest")

    override def typeTestMatch[A: Type, B: Type](freshName: FreshName): MatchCase[Expr[B]] = {
      val typeTest = Implicits.search(typeTestSymbol.typeRef.appliedTo(List(TypeRepr.of[A], TypeRepr.of[B]))) match {
        case success: ImplicitSearchSuccess => success.tree
        case _                              =>
          assertionFailed(
            s"MatchCase.typeTestMatch: no implicit scala.reflect.TypeTest[${Type.plainPrint[A]}, ${Type.plainPrint[B]}] found at the macro expansion point"
          )
      }
      val name = freshTerm.bind[B](freshName, Flags.EmptyFlags)
      val expr: Expr[B] = Ref(name).asExprOf[B]
      TypeTestMatch(name, typeTest, expr.as_??, expr)
    }

    @scala.annotation.tailrec
    private def stripInlined(term: Term): Term = term match {
      case Inlined(_, Nil, inner) => stripInlined(inner)
      case _                      => term
    }

    // A parameterless enum case is a `TermRef` to its `val` (the type symbol of which is the enum class), while a Java
    // enum value (and, on older shapes, an enum case) is typed with the value's own symbol.
    private def enumCaseSymbolOf(tpe: TypeRepr): Option[Symbol] = {
      def isEnumCase(sym: Symbol): Boolean =
        !sym.isNoSymbol && sym.flags.is(Flags.Enum) &&
          (sym.flags.is(Flags.JavaStatic) || sym.flags.is(Flags.StableRealizable))
      Option(tpe.termSymbol).filter(isEnumCase).orElse(Option(tpe.typeSymbol).filter(isEnumCase))
    }

    /** `_ : Matched` */
    private def typePattern[Matched: Type]: Tree = enumCaseSymbolOf(TypeRepr.of[Matched]) match {
      // Match a parameterless enum case by a SINGLETON TYPE TEST: `case arg : value.type`, which dotty compiles
      // to a reference-equality check (`arg eq value`). This dispatches BY VALUE (so it works even though the
      // case's declared type is erased) while avoiding both traps of a plain `case arg @ value` pattern: the
      // value reference sits in TYPE position, so a lowercase enum case is never reinterpreted as a catch-all
      // variable pattern (scala/scala3#20350), and matching is by `eq` (not a checkcast), so it
      // never fails on other members of a union scrutinee. `Singleton(Ref(sym))` builds the `value.type` tree.
      case Some(enumCase) => Typed(Wildcard(), Singleton(Ref(enumCase)))
      case None           => Typed(Wildcard(), TypeTree.of[Matched])
    }

    /** The pattern matching only the value, or `None` if the value is not stable and has to be compared in a guard. */
    private def valuePattern[Value: Type](value: Term): Option[Tree] = stripInlined(value) match {
      case lit: Literal => Some(lit)
      case _            =>
        val tpe = TypeRepr.of[Value]
        if tpe.typeSymbol.flags.is(Flags.Module) then Some(Ref(tpe.typeSymbol.companionModule))
        else if enumCaseSymbolOf(tpe).isDefined then Some(typePattern[Value])
        else if !tpe.termSymbol.isNoSymbol then Some(value)
        else None
    }

    override def anyOf[A: Type, B](
        alternatives: NonEmptyVector[MatchCase[B]],
        freshName: FreshName
    ): MatchCase[Expr[A]] = {
      val patterns = alternatives.toVector.toList.flatMap {
        case TypeMatch(_, expr, _) =>
          import expr.Underlying as Matched
          List(typePattern[Matched])
        case EqValue(_, _, valueExpr, _) =>
          import valueExpr.{Underlying as Value, value}
          List(
            valuePattern[Value](value.asTerm).getOrElse(
              assertionFailed(
                s"MatchCase.anyOf: ${value.plainPrint} is not a stable value, so it cannot be matched on in an alternative"
              )
            )
          )
        case TypeTestMatch(_, typeTest, _, _) =>
          List(Unapply(Select.unique(typeTest, "unapply"), Nil, List(Wildcard())))
        case AnyOf(_, patterns, _, _) => patterns
      }
      val name = freshTerm.bind[A](freshName, Flags.EmptyFlags)
      val expr: Expr[A] = Ref(name).asExprOf[A]
      AnyOf(name, patterns, expr.as_??, expr)
    }

    override def matchOn[A: Type, B: Type](toMatch: Expr[A])(cases: NonEmptyVector[MatchCase[Expr[B]]]): Expr[B] = {
      val uncheckedAnnot = Apply(
        Select(New(TypeTree.of[unchecked]), TypeRepr.of[unchecked].typeSymbol.primaryConstructor),
        Nil
      )
      val uncheckedToMatch = Typed(
        toMatch.asTerm.changeOwner(Expr.platformSpecific.currentSpliceOwner),
        Annotated(TypeTree.of[A], uncheckedAnnot)
      )

      val caseTrees = cases
        .map {
          case TypeMatch(name, expr, result) =>
            import expr.{Underlying as Matched, value as toSuppress}

            // val body = '{ val _ = $toSuppress; $result }
            val body = Block(
              List(Expr.suppressUnused(toSuppress).asTerm),
              // Re-own the case body to the splice owner (like the scrutinee above). Without this, definitions
              // nested in the body that were built in another context — e.g. a `ValDefs.createVal` whose value
              // contains an inline lambda — keep stale owners and trip "Block contains definitions with different
              // owners" when the body is spliced into the CaseDef.
              stripInlined(result.asTerm).changeOwner(Expr.platformSpecific.currentSpliceOwner)
            )

            CaseDef(Bind(name, typePattern[Matched]), None, body)

          case TypeTestMatch(name, typeTest, expr, result) =>
            import expr.value as toSuppress

            // val body = '{ val _ = $toSuppress; $result }
            val body = Block(
              List(Expr.suppressUnused(toSuppress).asTerm),
              // Re-own the case body to the splice owner (like the scrutinee above). Without this, definitions
              // nested in the body that were built in another context — e.g. a `ValDefs.createVal` whose value
              // contains an inline lambda — keep stale owners and trip "Block contains definitions with different
              // owners" when the body is spliced into the CaseDef.
              stripInlined(result.asTerm).changeOwner(Expr.platformSpecific.currentSpliceOwner)
            )

            // case tt(name @ _) => ... - the TypeTest instance is the extractor, its unapply is total
            // over the scrutinee and returns Some only for values of the narrowed type. This is the same
            // tree shape the compiler itself produces when it inserts a contextual TypeTest for an
            // uncheckable `case name: Matched =>`.
            CaseDef(
              Unapply(Select.unique(typeTest, "unapply"), Nil, List(Bind(name, Wildcard()))),
              None,
              body
            )

          case EqValue(name, matchedExpr, valueExpr, result) =>
            import matchedExpr.value as toSuppress
            import valueExpr.{Underlying as ValueType, value as valueRef}
            // val body = '{ val _ = $valueRef; $result }
            val body = Block(
              List(Expr.suppressUnused(toSuppress).asTerm),
              // Re-own the case body to the splice owner (like the scrutinee above). Without this, definitions
              // nested in the body that were built in another context — e.g. a `ValDefs.createVal` whose value
              // contains an inline lambda — keep stale owners and trip "Block contains definitions with different
              // owners" when the body is spliced into the CaseDef.
              stripInlined(result.asTerm).changeOwner(Expr.platformSpecific.currentSpliceOwner)
            )
            val valueTerm = valueRef.asTerm
            valuePattern[ValueType](valueTerm) match {
              case Some(pattern) => CaseDef(Bind(name, pattern), None, body)
              case None          =>
                val eqMethod = TypeRepr.of[Any].typeSymbol.methodMember("==").head
                CaseDef(Bind(name, Wildcard()), Some(Apply(Select(Ref(name), eqMethod), List(valueTerm))), body)
            }

          case AnyOf(name, patterns, expr, result) =>
            import expr.value as toSuppress

            // val body = '{ val _ = $toSuppress; $result }
            val body = Block(
              List(Expr.suppressUnused(toSuppress).asTerm),
              // Re-owned for the same reason as the bodies above.
              stripInlined(result.asTerm).changeOwner(Expr.platformSpecific.currentSpliceOwner)
            )
            val pattern = patterns match {
              case single :: Nil => single
              case _             => Alternatives(patterns)
            }
            CaseDef(Bind(name, pattern), None, body)
        }
        .toVector
        .toList

      Match(uncheckedToMatch, caseTrees).asExprOf[B]
    }

    override def partition[A, B, C](matchCase: MatchCase[A])(f: A => Either[B, C]): Either[MatchCase[B], MatchCase[C]] =
      f(resultOf(matchCase)) match {
        case Left(value)  => Left(withResult(matchCase, value))
        case Right(value) => Right(withResult(matchCase, value))
      }

    override val traverse: fp.Traverse[MatchCase] = new fp.Traverse[MatchCase] {

      override def traverse[G[_]: fp.Applicative, A, B](fa: MatchCase[A])(f: A => G[B]): G[MatchCase[B]] =
        f(resultOf(fa)).map(withResult(fa, _))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: MatchCase[A])(f: A => G[B]): G[MatchCase[B]] =
        f(resultOf(fa)).map(withResult(fa, _))
    }

    override val directStyle: fp.DirectStyle[MatchCase] = new fp.DirectStyle[MatchCase] {
      private val saved = scala.collection.mutable.Map.empty[Any, MatchCase[?]]

      override protected def scopedUnsafe[A](owner: fp.DirectStyle.ScopeOwner[MatchCase])(thunk: => A): MatchCase[A] = {
        val result = fp.effect.DirectStyleExecutor(thunk)
        val matchCase = saved
          .remove(owner)
          // $COVERAGE-OFF$
          .getOrElse(
            hearthRequirementFailed("MatchCase.directStyle: runSafe was not called inside scoped")
          )
        // $COVERAGE-ON$
        withResult(matchCase, result)
      }

      override protected def runUnsafe[A](owner: fp.DirectStyle.ScopeOwner[MatchCase])(value: => MatchCase[A]): A = {
        val matchCase = fp.effect.DirectStyleExecutor(value)
        saved(owner) = matchCase
        resultOf(matchCase)
      }
    }
  }

  final class ValDefs[A] private[typed] (
      private val definitions: Vector[quotes.reflect.Statement],
      private val value: A
  )

  object ValDefs extends ValDefsModule {
    import quotes.*, quotes.reflect.*

    override def createVal[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm.valdef[A](freshName, value, Flags.EmptyFlags)
      new ValDefs[Expr[A]](
        Vector(ValDef(name, Some(value.asTerm.changeOwner(name)))),
        Ref(name).asExprOf[A]
      )
    }
    override def createVar[A: Type](
        initialValue: Expr[A],
        freshName: FreshName
    ): ValDefs[(Expr[A], Expr[A] => Expr[Unit])] = {
      val name = freshTerm.valdef[A](freshName, initialValue, Flags.Mutable)
      new ValDefs[(Expr[A], Expr[A] => Expr[Unit])](
        Vector(ValDef(name, Some(initialValue.asTerm.changeOwner(name)))),
        (Ref(name).asExprOf[A], expr => Assign(Ref(name), expr.asTerm).asExprOf[Unit])
      )
    }
    override def createLazy[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm.valdef[A](freshName, value, Flags.Lazy)
      new ValDefs[Expr[A]](
        Vector(ValDef(name, Some(value.asTerm.changeOwner(name)))),
        Ref(name).asExprOf[A]
      )
    }
    override def createDef[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm.defdef[A](freshName, value)
      new ValDefs[Expr[A]](
        Vector(DefDef(name, _ => Some(value.asTerm.changeOwner(name)))),
        Ref(name).appliedToArgss(List(Nil)).asExprOf[A]
      )
    }

    private[typed] def implicitDef(
        freshName: FreshName,
        typeParameters: List[TypeParameterDefinition],
        signature: List[UntypedType] => (List[??], ??),
        body: ValDefBuilder.ImplicitDefContext => Expr_??
    ): Statement = {
      val name = freshName match {
        case FreshName.FromPrefix(prefix) => freshTerm(prefix)
        case _                            => freshTerm("implicitDef")
      }
      def valueType(typeParameterTypes: List[TypeRepr]): TypeRepr = {
        val (parameterTypes, resultType) = signature(typeParameterTypes)
        val result = resultType.Underlying.asUntyped
        if parameterTypes.isEmpty then { if typeParameters.isEmpty then ByNameType(result) else result }
        else
          ImplicitMethodTypes(
            parameterTypes.map(_ => freshTerm("evidence")),
            parameterTypes.map(_.Underlying.asUntyped),
            result
          )
      }
      val info =
        if typeParameters.isEmpty then valueType(Nil)
        else
          PolyType(typeParameters.map(param => freshTerm(param.name)))(
            polyType => {
              val typeParameterTypes = typeParameters.indices.toList.map(polyType.param)
              // A type constructor parameter is bounded by type lambdas of its kind: by default `[X] =>> Any` for `F[_]`,
              // and a type constructor bounding `F[X]` is applied to `X` (`F <: [X] =>> Iterable[X]`).
              def lambdaOfKind(kind: List[TypeParameterDefinition], body: List[TypeRepr] => TypeRepr): TypeRepr =
                TypeLambda(
                  kind.map(param => freshTerm(param.name)),
                  _ => kind.map(boundsOf),
                  lambda => body(kind.indices.toList.map(lambda.param))
                )
              def ofKind(kind: List[TypeParameterDefinition], bound: TypeRepr): TypeRepr =
                if kind.isEmpty then bound else lambdaOfKind(kind, bound.appliedTo)
              def boundsOf(param: TypeParameterDefinition): TypeBounds = TypeBounds(
                param.lowerBound(typeParameterTypes).fold(TypeRepr.of[Nothing])(ofKind(param.typeParameters, _)),
                param
                  .upperBound(typeParameterTypes)
                  .fold(
                    if param.typeParameters.isEmpty then TypeRepr.of[Any]
                    else lambdaOfKind(param.typeParameters, _ => TypeRepr.of[Any])
                  )(ofKind(param.typeParameters, _))
              )
              typeParameters.map(boundsOf)
            },
            polyType => valueType(typeParameters.indices.toList.map(polyType.param))
          )
      val symbol = Symbol.newMethod(currentSpliceOwner, name, info, Flags.Implicit, Symbol.noSymbol)
      DefDef(
        symbol,
        paramss => {
          // The compiler passes references to the parameters: types for the type parameters, terms for the others.
          val typeParameterTypes = paramss.flatten.collect { case typeTree: TypeTree => typeTree.tpe }
          val parameterExprs = paramss.flatten.collect { case term: Term => UntypedExpr.as_??(term) }
          val expected = signature(typeParameterTypes)._2.Underlying.asUntyped
          val term =
            withQuotes(body(new ValDefBuilder.ImplicitDefContext(typeParameterTypes, parameterExprs)).value.asTerm)
          if !(term.tpe <:< expected) then hearthRequirementFailed(
            s"The body of ${symbol.name} has type ${term.tpe.show}, which does not conform to its result type ${expected.show}"
          )
          Some(term.changeOwner(symbol))
        }
      )
    }

    /** `MethodType` of the public API creates only non-implicit parameter lists, so the compiler's own
      * `ImplicitMethodType` is called.
      */
    private object ImplicitMethodTypes {

      def apply(names: List[String], parameterTypes: List[TypeRepr], resultType: TypeRepr): TypeRepr = {
        val classLoader = quotes.getClass.getClassLoader
        def module(className: String): AnyRef =
          java.lang.Class.forName(className, true, classLoader).getField("MODULE$").get(null)
        val ctx = quotes.getClass.getMethod("ctx").invoke(quotes)
        val namesModule = module("dotty.tools.dotc.core.Names$")
        val termNames =
          names.map(n => namesModule.getClass.getMethod("termName", classOf[String]).invoke(namesModule, n))
        val companion = module("dotty.tools.dotc.core.Types$ImplicitMethodType$")
        val applyMethod = companion.getClass.getMethods
          .find { m =>
            m.getName == "apply" && m.getParameterCount == 4 &&
            m.getParameterTypes()(0) == classOf[scala.collection.immutable.List[?]] &&
            m.getParameterTypes()(1) == classOf[scala.Function1[?, ?]]
          }
          .getOrElse(
            throw new NoSuchMethodException("ImplicitMethodType.apply(paramNames)(paramInfosExp, resultTypeExp)")
          )
        val parameterInfos: scala.Function1[Any, List[TypeRepr]] = _ => parameterTypes
        val result: scala.Function1[Any, TypeRepr] = _ => resultType
        applyMethod.invoke(companion, termNames, parameterInfos, result, ctx).asInstanceOf[TypeRepr]
      }
    }

    override def partition[A, B, C](scoped: ValDefs[A])(f: A => Either[B, C]): Either[ValDefs[B], ValDefs[C]] =
      f(scoped.value) match {
        case Left(value)  => Left(new ValDefs[B](scoped.definitions, value))
        case Right(value) => Right(new ValDefs[C](scoped.definitions, value))
      }

    override def closeScope[A](scoped: ValDefs[Expr[A]]): Expr[A] =
      if scoped.definitions.isEmpty then scoped.value
      else {
        val referenced = withoutUnreferencedDefinitions(scoped.definitions.toList, scoped.value.asTerm)
        val (definitions, value) = LazyValHolders.rewrite(referenced, scoped.value.asTerm)
        Block(definitions, value).asExpr.asInstanceOf[Expr[A]]
      }

    /** The definitions without the `def`s and `lazy val`s that neither `value` nor the other definitions it uses refer
      * to.
      *
      * Such a definition (e.g. a cached `def` of a type that the derivation ended up not needing) would only be
      * reported in the user's code by `-Wunused`. A `val` or a `var` is evaluated whether it is used or not, and an
      * implicit is used by the compiler without a reference, so they stay.
      */
    private def withoutUnreferencedDefinitions(definitions: List[Statement], value: Term): List[Statement] = {
      def isNotImplicit(symbol: Symbol): Boolean = !symbol.flags.is(Flags.Implicit) && !symbol.flags.is(Flags.Given)
      def isDroppable(definition: Statement): Boolean = definition match {
        case _: DefDef => isNotImplicit(definition.symbol)
        case _: ValDef => isNotImplicit(definition.symbol) && definition.symbol.flags.is(Flags.Lazy)
        case _         => false
      }
      val droppable: Map[Symbol, Statement] = definitions.collect {
        case definition if isDroppable(definition) => definition.symbol -> definition
      }.toMap
      if droppable.isEmpty then definitions
      else {
        val referenced = scala.collection.mutable.Set.empty[Symbol]
        var pending: List[Tree] = value :: definitions.filterNot(isDroppable)
        val collector = new TreeTraverser {
          override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
            tree match {
              case ref: Ident if droppable.contains(ref.symbol) && referenced.add(ref.symbol) =>
                pending = droppable(ref.symbol) :: pending
              case _ => ()
            }
            traverseTreeChildren(tree)(owner)
          }
        }
        while pending.nonEmpty do {
          val tree = pending.head
          pending = pending.tail
          collector.traverseTree(tree)(Symbol.spliceOwner)
        }
        definitions.filter(definition => !isDroppable(definition) || referenced(definition.symbol))
      }
    }

    /** Moves the `lazy val`s of a block to holder objects, when there are more than `lazyValHolderThreshold` of them.
      *
      * The definitions of a scope are local to the expansion, and a local definition reading another local `lazy val`
      * gets it as a parameter once the compiler lifts it to a method: a hundred of them make every call pass a hundred
      * arguments, and over 254 the JVM refuses the method. An object is a single local, whatever it contains, so every
      * moved `lazy val` becomes a member of such an object, and its references become selects (`holder.name`).
      */
    private object LazyValHolders {

      // Symbol.newModule, ClassDef.module (and Symbol.freshName, see `freshTerm`) are experimental on Scala 3.3 LTS, which
      // we have to compile with, so they are called by reflection - like the rest of the experimental API we use.
      private lazy val newModuleMethod: java.lang.reflect.Method = Symbol.getClass.getMethods
        .find(m => m.getName == "newModule" && m.getParameterCount == 7)
        .getOrElse(throw new NoSuchMethodException("Symbol.newModule with 7 params"))
      private lazy val classDefModuleMethod: java.lang.reflect.Method = quotes.reflect.ClassDef.getClass.getMethods
        .find(m => m.getName == "module" && m.getParameterCount == 3)
        .getOrElse(throw new NoSuchMethodException("ClassDef.module with 3 params"))

      // The parents are a `List[TypeRepr]` on Scala 3.3 LTS, and a `Symbol => List[TypeRepr]` on the newer compilers.
      private lazy val newModuleTakesParentsFunction: Boolean =
        newModuleMethod.getParameterTypes()(4).getName == "scala.Function1"

      private def newModule(owner: Symbol, name: String, decls: Symbol => List[Symbol]): Symbol = {
        // Serializable like the scala.runtime.LazyRefs it replaces: a serializable lambda capturing it stays serializable.
        val parents: List[TypeRepr] = List(TypeRepr.of[Object], TypeRepr.of[java.io.Serializable])
        val parentsFunction: scala.Function1[Symbol, List[TypeRepr]] = new scala.Function1[Symbol, List[TypeRepr]] {
          def apply(cls: Symbol): List[TypeRepr] = parents
        }
        val parentsArgument: AnyRef = if newModuleTakesParentsFunction then parentsFunction else parents
        newModuleMethod
          .invoke(Symbol, owner, name, Flags.Lazy, Flags.Final, parentsArgument, decls, Symbol.noSymbol)
          .asInstanceOf[Symbol]
      }

      private def moduleDefs(module: Symbol, body: List[Statement]): List[Statement] = {
        val (valDef, classDef) = classDefModuleMethod
          .invoke(quotes.reflect.ClassDef, module, List(TypeTree.of[Object], TypeTree.of[java.io.Serializable]), body)
          .asInstanceOf[(ValDef, ClassDef)]
        List(valDef, classDef)
      }

      // Implicit searches look for local implicits, not for the members of the holders.
      private def isLazyVal(statement: Statement): Boolean = statement match {
        case valDef: ValDef =>
          valDef.symbol.flags.is(Flags.Lazy) && !valDef.symbol.flags.is(Flags.Module) &&
          !valDef.symbol.flags.is(Flags.Implicit) && !valDef.symbol.flags.is(Flags.Given) && valDef.rhs.isDefined
        case _ => false
      }

      /** Definitions that can be moved around, without breaking the rule of a block: a reference forward over a `val`
        * (or any other statement evaluated in place) is an error. Everything else (a `val`, a `var`, an expression)
        * separates the block into segments.
        */
      private def isMovable(statement: Statement): Boolean = statement match {
        case _: DefDef | _: ClassDef => true
        case valDef: ValDef          => valDef.symbol.flags.is(Flags.Lazy) || valDef.symbol.flags.is(Flags.Module)
        case _                       => false
      }

      private type Holder = (Symbol, List[(ValDef, Symbol)])

      // The experimental API we call by reflection can change or disappear in a future compiler: then the block simply keeps
      // its old shape (no holders) instead of breaking every macro that caches more than the threshold of lazy vals.
      private lazy val reflectionAvailable: Boolean =
        scala.util
          .Try(Seq(newModuleMethod, classDefModuleMethod).nonEmpty && (newModuleTakesParentsFunction || true))
          .getOrElse(false)

      def rewrite(definitions: List[Statement], value: Term): (List[Statement], Term) =
        if !reflectionAvailable then (definitions, value)
        else
          try rewriteUnsafe(definitions, value)
          catch { case scala.util.control.NonFatal(_) => (definitions, value) }

      private def rewriteUnsafe(definitions: List[Statement], value: Term): (List[Statement], Term) = {
        val allLazyVals = definitions.filter(isLazyVal)
        if lazyValHolderThreshold < 0 || allLazyVals.size <= lazyValHolderThreshold then (definitions, value)
        else {
          val owner = allLazyVals.head.symbol.owner
          // Each segment (the statements between two statements evaluated in place) gets holders of its own: this way
          // no reference gets moved over a `val`, whatever was in the block.
          val segments: List[List[Statement]] = {
            val builder = List.newBuilder[List[Statement]]
            var current = List.empty[Statement]
            definitions.foreach { statement =>
              if isMovable(statement) then current = statement :: current
              else {
                if current.nonEmpty then builder += current.reverse
                current = Nil
                builder += List(statement)
              }
            }
            if current.nonEmpty then builder += current.reverse
            builder.result()
          }
          val holders: List[List[Holder]] = segments.map { segment =>
            segment.filter(isLazyVal).asInstanceOf[List[ValDef]].grouped(lazyValHolderSize).toList.map { group =>
              var members = List.empty[Symbol]
              val module = newModule(
                owner,
                Expr.platformSpecific.freshTerm("lazyValHolder"),
                cls => {
                  members = group.map { valDef =>
                    Symbol.newVal(cls, valDef.symbol.name, valDef.tpt.tpe, Flags.Lazy, Symbol.noSymbol)
                  }
                  members
                }
              )
              (module, group.zip(members))
            }
          }
          val selects: Map[Symbol, Term] = holders.flatten.flatMap { case (module, members) =>
            members.map { case (valDef, member) => valDef.symbol -> (Select(Ref(module), member): Term) }
          }.toMap
          val replaceReferences = new TreeMap {
            override def transformTerm(tree: Term)(owner: Symbol): Term = tree match {
              case ident: Ident if selects.contains(ident.symbol) => selects(ident.symbol)
              case _                                              => super.transformTerm(tree)(owner)
            }
          }
          val rewritten = segments.zip(holders).flatMap { case (segment, segmentHolders) =>
            val holderDefs: List[Statement] = segmentHolders.flatMap { case (module, members) =>
              moduleDefs(
                module,
                members.map { case (valDef, member) =>
                  ValDef(member, Some(replaceReferences.transformTerm(valDef.rhs.get)(member).changeOwner(member)))
                }
              )
            }
            // The holders go where the first moved `lazy val` of the segment was.
            val firstMoved = segment.indexWhere(isLazyVal)
            segment.zipWithIndex.flatMap {
              case (statement, index) if isLazyVal(statement) => if index == firstMoved then holderDefs else Nil
              case (statement, _) => List(replaceReferences.transformStatement(statement)(owner))
            }
          }
          (rewritten, replaceReferences.transformTerm(value)(owner))
        }
      }
    }

    override val traverse: fp.ApplicativeTraverse[ValDefs] = new fp.ApplicativeTraverse[ValDefs] {

      override def pure[A](a: A): ValDefs[A] = new ValDefs[A](Vector.empty, a)

      override def map2[A, B, C](fa: ValDefs[A], fb: => ValDefs[B])(f: (A, B) => C): ValDefs[C] = {
        // fb is by-name, so we MUST evaluate it exactly once: forcing it twice (once for .definitions and
        // once for .value) would materialize its definitions twice, e.g. create a fresh val/var/def twice
        // and leave the .value referring to a definition that was discarded.
        val fbValue = fb
        new ValDefs[C](fa.definitions ++ fbValue.definitions, f(fa.value, fbValue.value))
      }

      override def traverse[G[_]: fp.Applicative, A, B](fa: ValDefs[A])(f: A => G[B]): G[ValDefs[B]] =
        f(fa.value).map(b => new ValDefs[B](fa.definitions, b))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: ValDefs[A])(f: A => G[B]): G[ValDefs[B]] =
        f(fa.value).map(b => new ValDefs[B](fa.definitions, b))
    }

    override val directStyle: fp.DirectStyle[ValDefs] = new fp.DirectStyle[ValDefs] {
      private val saved = scala.collection.mutable.Map.empty[Any, Vector[quotes.reflect.Statement]]

      override protected def scopedUnsafe[A](owner: fp.DirectStyle.ScopeOwner[ValDefs])(thunk: => A): ValDefs[A] = {
        val result = fp.effect.DirectStyleExecutor(thunk)
        val defs = saved.remove(owner).getOrElse(Vector.empty)
        new ValDefs[A](defs, result)
      }

      override protected def runUnsafe[A](owner: fp.DirectStyle.ScopeOwner[ValDefs])(value: => ValDefs[A]): A = {
        val vd = fp.effect.DirectStyleExecutor(value)
        saved(owner) = saved.getOrElse(owner, Vector.empty) ++ vd.definitions
        vd.value
      }
    }
  }

  final class ValDefBuilder[Signature, Returned, Value] private (
      private val mk: ValDefBuilder.Mk[Signature, Returned],
      private val value: Value
  ) {

    // Set only on a builder fresh from `ofVal`/`ofLazy`/`ofDef0`: the definition's symbol is created eagerly (the value
    // refers to it), with its flags, so the implicit one is created anew rather than derived from this one.
    private var implicitVariant: () => ValDefBuilder[Signature, Returned, Value] = null
  }

  object ValDefBuilder extends ValDefBuilderModule {
    import quotes.*, quotes.reflect.*

    import Expr.platformSpecific.*

    sealed private[typed] trait Mk[Signature, Returned] private[typed] {

      def build(body: Expr[Returned]): ValDefs[Signature]

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache

      def isBuilt(cache: ValDefsCache, key: String): Boolean
    }

    final private[typed] class MkValDef[Signature, Returned] private[typed] (
        signature: Signature,
        mkKey: String => ValDefsCache.Key,
        buildValDef: Expr[Returned] => Statement
    ) extends Mk[Signature, Returned] {

      def build(body: Expr[Returned]): ValDefs[Signature] =
        new ValDefs[Signature](Vector(buildValDef(body)), signature)

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache =
        cache.set(mkKey(key), signature, buildValDef(body))

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache =
        cache.forwardDeclare(mkKey(key), signature)

      def isBuilt(cache: ValDefsCache, key: String): Boolean =
        cache.isBuilt(mkKey(key))
    }

    final private[typed] class MkVar[Signature, Returned] private[typed] (
        getter: Signature,
        setter: Expr[Returned] => Expr[Unit],
        mkGetterKey: String => ValDefsCache.Key,
        mkSetterKey: String => ValDefsCache.Key,
        buildVar: Expr[Returned] => Statement
    ) extends Mk[Signature, Returned] {

      def build(body: Expr[Returned]): ValDefs[Signature] =
        new ValDefs[Signature](Vector(buildVar(body)), getter)

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache =
        cache.set(mkGetterKey(key), getter, buildVar(body)).set(mkSetterKey(key), setter, null.asInstanceOf[Statement])

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache =
        cache.forwardDeclare(mkGetterKey(key), getter).forwardDeclare(mkSetterKey(key), setter)

      def isBuilt(cache: ValDefsCache, key: String): Boolean =
        cache.isBuilt(mkGetterKey(key))
    }

    // Shared by all `ofDefN` arities: inlining this into each of them used to make the high-arity ones too large for
    // coverage instrumentation.
    private def mkDefDef[Signature, Returned: Type](
        name: Symbol,
        signature: Signature,
        params: List[(Symbol, Expr_??)]
    ): MkValDef[Signature, Returned] = new MkValDef[Signature, Returned](
      signature = signature,
      mkKey = (key: String) =>
        new ValDefsCache.Key(key, params.map(_._2.Underlying.asUntyped), Type[Returned].asUntyped),
      buildValDef = (body: Expr[Returned]) =>
        DefDef(
          name,
          {
            case List(args) if args.sizeCompare(params) == 0 && args.forall { case _: Term => true; case _ => false } =>
              val terms = args.collect { case term: Term => term }
              withQuotes {
                Some {
                  Block(
                    params.zip(terms).flatMap { case ((param, paramExpr), term) =>
                      import paramExpr.{Underlying as Param, value as paramRef}
                      List(ValDef(param, Some(term)), suppressUnused[Param](paramRef))
                    },
                    body.asTerm.changeOwner(name)
                  )
                }
              }
            // $COVERAGE-OFF$
            case args =>
              val preview =
                args.map(_.map(_.show(using FormattedTreeStructureAnsi).mkString("(", ", ", ")"))).mkString("\n")
              val arguments = if params.sizeIs == 1 then "argument" else "arguments"
              hearthAssertionFailed(s"Expected ${params.size} Term $arguments, got:\n$preview")
            // $COVERAGE-ON$
          }
        )
    )

    private def withImplicit(isImplicit: Boolean, flags: Flags): Flags =
      if isImplicit then flags | Flags.Implicit else flags

    private def withImplicitVariant[Signature, Returned, Value](
        mkBuilder: Boolean => ValDefBuilder[Signature, Returned, Value]
    ): ValDefBuilder[Signature, Returned, Value] = {
      val builder = mkBuilder(false)
      builder.implicitVariant = () => mkBuilder(true)
      builder
    }

    override def asImplicit[Signature, Returned, Value](
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefBuilder[Signature, Returned, Value] =
      if builder.implicitVariant != null then builder.implicitVariant()
      else
        hearthRequirementFailed(
          "ValDefBuilder.asImplicit can only be called on a builder created by ofVal, ofLazy or ofDef0, before it is mapped or traversed"
        )

    override def ofVal[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Unit] = withImplicitVariant(ofValBuilder[Returned](freshName, _))
    private def ofValBuilder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Unit] = {
      val name = freshTerm.valdef[Returned](
        freshName,
        null,
        withImplicit(isImplicit, Flags.EmptyFlags),
        Expr.platformSpecific.cachedDefinitionOwner
      )
      val self = Ref(name).asExprOf[Returned]
      new ValDefBuilder[Expr[Returned], Returned, Unit](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => ValDef(name, Some(body.asTerm.changeOwner(name)))
        ),
        ()
      )
    }
    override def ofVar[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned] => Expr[Unit]] = {
      val name = freshTerm.valdef[Returned](freshName, null, Flags.Mutable, Expr.platformSpecific.cachedDefinitionOwner)
      val self = Ref(name).asExprOf[Returned]
      val setter = (body: Expr[Returned]) => Assign(Ref(name), body.asTerm).asExprOf[Unit]
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned] => Expr[Unit]](
        new MkVar[Expr[Returned], Returned](
          getter = self,
          setter = setter,
          mkGetterKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          mkSetterKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[Returned].asUntyped), Type[Unit].asUntyped),
          buildVar = (body: Expr[Returned]) => ValDef(name, Some(body.asTerm.changeOwner(name)))
        ),
        setter
      )
    }
    override def ofLazy[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = withImplicitVariant(
      ofLazyBuilder[Returned](freshName, _)
    )
    private def ofLazyBuilder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = {
      val name = freshTerm.valdef[Returned](
        freshName,
        null,
        withImplicit(isImplicit, Flags.Lazy),
        Expr.platformSpecific.cachedDefinitionOwner
      )
      val self = Ref(name).asExprOf[Returned]
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned]](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => ValDef(name, Some(body.asTerm.changeOwner(name)))
        ),
        self
      )
    }

    // format: off
    override def ofDef0[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = withImplicitVariant(ofDef0Builder[Returned](freshName, _))
    private def ofDef0Builder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = {
      // An implicit search does not consider a method with an empty parameter list, only a parameterless one.
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        if isImplicit then ByNameType(TypeRepr.of[Returned])
        else MethodType(List())(_ => List(), _ => TypeRepr.of[Returned]),
        withImplicit(isImplicit, Flags.EmptyFlags),
        Symbol.noSymbol
      )
      val self = (if isImplicit then Ref(name) else Ref(name).appliedToArgss(List(Nil))).asExprOf[Returned]
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned]](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) =>
            DefDef(
              name,
              {
                case List(Nil) | Nil =>
                  Some {
                    body.asTerm.changeOwner(name)
                  }
                // $COVERAGE-OFF$
                case args =>
                  val preview =
                    args.map(_.map(_.show(using FormattedTreeStructureAnsi).mkString("(", ", ", ")"))).mkString("\n")
                  hearthAssertionFailed(s"Expected 0 Term arguments, got:\n$preview")
                // $COVERAGE-ON$
              }
            )
        ),
        self
      )
    }
    override def ofDef1[A: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName
    ): ValDefBuilder[Expr[A] => Expr[Returned], Returned, (Expr[A] => Expr[Returned], Expr[A])] = {
      val a0 = freshTerm[A](freshA, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0))(_ => List(TypeRepr.of[A]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A]) => Ref(name).appliedToArgss(List(List(a.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      new ValDefBuilder[Expr[A] => Expr[Returned], Returned, (Expr[A] => Expr[Returned], Expr[A])](
        mkDefDef[Expr[A] => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??)),
        (self, aExpr)
      )
    }
    override def ofDef2[A: Type, B: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B]) => Expr[Returned], Returned, ((Expr[A], Expr[B]) => Expr[Returned], (Expr[A], Expr[B]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0))(_ => List(TypeRepr.of[A], TypeRepr.of[B]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      new ValDefBuilder[(Expr[A], Expr[B]) => Expr[Returned], Returned, ((Expr[A], Expr[B]) => Expr[Returned], (Expr[A], Expr[B]))](
        mkDefDef[(Expr[A], Expr[B]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??)),
        (self, (aExpr, bExpr))
      )
    }
    override def ofDef3[A: Type, B: Type, C: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C]) => Expr[Returned], (Expr[A], Expr[B], Expr[C]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C]) => Expr[Returned], (Expr[A], Expr[B], Expr[C]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??)),
        (self, (aExpr, bExpr, cExpr))
      )
    }
    override def ofDef4[A: Type, B: Type, C: Type, D: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr))
      )
    }
    override def ofDef5[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr))
      )
    }
    override def ofDef6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr))
      )
    }
    override def ofDef7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr))
      )
    }
    override def ofDef8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr))
      )
    }
    override def ofDef9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr))
      )
    }
    override def ofDef10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr))
      )
    }
    override def ofDef11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr))
      )
    }
    override def ofDef12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr))
      )
    }
    override def ofDef13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr))
      )
    }
    override def ofDef14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr))
      )
    }
    override def ofDef15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr))
      )
    }
    override def ofDef16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr))
      )
    }
    override def ofDef17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr))
      )
    }
    override def ofDef18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val r0 = freshTerm[R](freshR, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0, r0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q], TypeRepr.of[R]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm, r.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags, name)
      val rExpr = Ref(r1).asExprOf[R]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??, r1 -> rExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr))
      )
    }
    override def ofDef19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val r0 = freshTerm[R](freshR, null)
      val s0 = freshTerm[S](freshS, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0, r0, s0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q], TypeRepr.of[R], TypeRepr.of[S]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm, r.asTerm, s.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags, name)
      val rExpr = Ref(r1).asExprOf[R]
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags, name)
      val sExpr = Ref(s1).asExprOf[S]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??, r1 -> rExpr.as_??, s1 -> sExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr))
      )
    }
    override def ofDef20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val r0 = freshTerm[R](freshR, null)
      val s0 = freshTerm[S](freshS, null)
      val t0 = freshTerm[T](freshT, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0, r0, s0, t0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q], TypeRepr.of[R], TypeRepr.of[S], TypeRepr.of[T]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm, r.asTerm, s.asTerm, t.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags, name)
      val rExpr = Ref(r1).asExprOf[R]
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags, name)
      val sExpr = Ref(s1).asExprOf[S]
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags, name)
      val tExpr = Ref(t1).asExprOf[T]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??, r1 -> rExpr.as_??, s1 -> sExpr.as_??, t1 -> tExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr))
      )
    }
    override def ofDef21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val r0 = freshTerm[R](freshR, null)
      val s0 = freshTerm[S](freshS, null)
      val t0 = freshTerm[T](freshT, null)
      val u0 = freshTerm[U](freshU, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0, r0, s0, t0, u0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q], TypeRepr.of[R], TypeRepr.of[S], TypeRepr.of[T], TypeRepr.of[U]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm, r.asTerm, s.asTerm, t.asTerm, u.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags, name)
      val rExpr = Ref(r1).asExprOf[R]
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags, name)
      val sExpr = Ref(s1).asExprOf[S]
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags, name)
      val tExpr = Ref(t1).asExprOf[T]
      val u1 = freshTerm.valdef[U](freshU, null, Flags.EmptyFlags, name)
      val uExpr = Ref(u1).asExprOf[U]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??, r1 -> rExpr.as_??, s1 -> sExpr.as_??, t1 -> tExpr.as_??, u1 -> uExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr, uExpr))
      )
    }
    override def ofDef22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName,
        freshV: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]))] = {
      val a0 = freshTerm[A](freshA, null)
      val b0 = freshTerm[B](freshB, null)
      val c0 = freshTerm[C](freshC, null)
      val d0 = freshTerm[D](freshD, null)
      val e0 = freshTerm[E](freshE, null)
      val f0 = freshTerm[F](freshF, null)
      val g0 = freshTerm[G](freshG, null)
      val h0 = freshTerm[H](freshH, null)
      val i0 = freshTerm[I](freshI, null)
      val j0 = freshTerm[J](freshJ, null)
      val k0 = freshTerm[K](freshK, null)
      val l0 = freshTerm[L](freshL, null)
      val m0 = freshTerm[M](freshM, null)
      val n0 = freshTerm[N](freshN, null)
      val o0 = freshTerm[O](freshO, null)
      val p0 = freshTerm[P](freshP, null)
      val q0 = freshTerm[Q](freshQ, null)
      val r0 = freshTerm[R](freshR, null)
      val s0 = freshTerm[S](freshS, null)
      val t0 = freshTerm[T](freshT, null)
      val u0 = freshTerm[U](freshU, null)
      val v0 = freshTerm[V](freshV, null)
      val name = Symbol.newMethod(
        Symbol.spliceOwner,
        freshTerm[Returned](freshName, null),
        MethodType(List(a0, b0, c0, d0, e0, f0, g0, h0, i0, j0, k0, l0, m0, n0, o0, p0, q0, r0, s0, t0, u0, v0))(_ => List(TypeRepr.of[A], TypeRepr.of[B], TypeRepr.of[C], TypeRepr.of[D], TypeRepr.of[E], TypeRepr.of[F], TypeRepr.of[G], TypeRepr.of[H], TypeRepr.of[I], TypeRepr.of[J], TypeRepr.of[K], TypeRepr.of[L], TypeRepr.of[M], TypeRepr.of[N], TypeRepr.of[O], TypeRepr.of[P], TypeRepr.of[Q], TypeRepr.of[R], TypeRepr.of[S], TypeRepr.of[T], TypeRepr.of[U], TypeRepr.of[V]), _ => TypeRepr.of[Returned])
      )
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U], v: Expr[V]) => Ref(name).appliedToArgss(List(List(a.asTerm, b.asTerm, c.asTerm, d.asTerm, e.asTerm, f.asTerm, g.asTerm, h.asTerm, i.asTerm, j.asTerm, k.asTerm, l.asTerm, m.asTerm, n.asTerm, o.asTerm, p.asTerm, q.asTerm, r.asTerm, s.asTerm, t.asTerm, u.asTerm, v.asTerm))).asExprOf[Returned]
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags, name)
      val aExpr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags, name)
      val bExpr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags, name)
      val cExpr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags, name)
      val dExpr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags, name)
      val eExpr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags, name)
      val fExpr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags, name)
      val gExpr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags, name)
      val hExpr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags, name)
      val iExpr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags, name)
      val jExpr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags, name)
      val kExpr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags, name)
      val lExpr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags, name)
      val mExpr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags, name)
      val nExpr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags, name)
      val oExpr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags, name)
      val pExpr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags, name)
      val qExpr = Ref(q1).asExprOf[Q]
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags, name)
      val rExpr = Ref(r1).asExprOf[R]
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags, name)
      val sExpr = Ref(s1).asExprOf[S]
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags, name)
      val tExpr = Ref(t1).asExprOf[T]
      val u1 = freshTerm.valdef[U](freshU, null, Flags.EmptyFlags, name)
      val uExpr = Ref(u1).asExprOf[U]
      val v1 = freshTerm.valdef[V](freshV, null, Flags.EmptyFlags, name)
      val vExpr = Ref(v1).asExprOf[V]
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]))](
        mkDefDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned](name, self, List(a1 -> aExpr.as_??, b1 -> bExpr.as_??, c1 -> cExpr.as_??, d1 -> dExpr.as_??, e1 -> eExpr.as_??, f1 -> fExpr.as_??, g1 -> gExpr.as_??, h1 -> hExpr.as_??, i1 -> iExpr.as_??, j1 -> jExpr.as_??, k1 -> kExpr.as_??, l1 -> lExpr.as_??, m1 -> mExpr.as_??, n1 -> nExpr.as_??, o1 -> oExpr.as_??, p1 -> pExpr.as_??, q1 -> qExpr.as_??, r1 -> rExpr.as_??, s1 -> sExpr.as_??, t1 -> tExpr.as_??, u1 -> uExpr.as_??, v1 -> vExpr.as_??)),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr, uExpr, vExpr))
      )
    }
    // format: on

    override def build[Signature, Returned](
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): ValDefs[Signature] =
      builder.mk.build(builder.value)

    override def buildCached[Signature, Returned](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): ValDefsCache =
      builder.mk.buildCached(cache, key, builder.value)

    override def forwardDeclare[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefsCache =
      builder.mk.forwardDeclare(cache, key)

    override def isBuilt[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): Boolean =
      builder.mk.isBuilt(cache, key)

    override private[typed] def buildImplicitDef(
        builder: ImplicitDefBuilder,
        body: ValDefBuilder.ImplicitDefContext => Expr_??
    ): ValDefs[Unit] =
      new ValDefs[Unit](Vector(implicitDefStatement(builder, body)), ())

    override private[typed] def buildCachedImplicitDef(
        cache: ValDefsCache,
        key: String,
        builder: ImplicitDefBuilder,
        body: ValDefBuilder.ImplicitDefContext => Expr_??
    ): ValDefsCache =
      if cache.isBuilt(ValDefsCache.implicitDefKey(key)) then hearthRequirementFailed(
        s"buildCachedWith('$key'): an implicit def with this key was already built"
      )
      else cache.set(ValDefsCache.implicitDefKey(key), (), implicitDefStatement(builder, body))

    override private[typed] def forwardDeclareImplicitDef(cache: ValDefsCache, key: String): ValDefsCache =
      cache.forwardDeclare(ValDefsCache.implicitDefKey(key), ())

    override private[typed] def isImplicitDefDeclared(cache: ValDefsCache, key: String): Boolean =
      cache.get[Unit](ValDefsCache.implicitDefKey(key)).isDefined

    override private[typed] def isImplicitDefBuilt(cache: ValDefsCache, key: String): Boolean =
      cache.isBuilt(ValDefsCache.implicitDefKey(key))

    private def implicitDefStatement(
        builder: ImplicitDefBuilder,
        body: ValDefBuilder.ImplicitDefContext => Expr_??
    ): Statement = ValDefs.implicitDef(builder.freshName, builder.typeParameters, builder.signature, body)

    override def partition[Signature, Returned, A, B, C](
        builder: ValDefBuilder[Signature, Returned, A]
    )(f: A => Either[B, C]): Either[ValDefBuilder[Signature, Returned, B], ValDefBuilder[Signature, Returned, C]] =
      f(builder.value) match {
        case Left(value)  => Left(new ValDefBuilder[Signature, Returned, B](builder.mk, value))
        case Right(value) => Right(new ValDefBuilder[Signature, Returned, C](builder.mk, value))
      }

    override def traverse[Signature, Returned]: fp.Traverse[ValDefBuilder[Signature, Returned, *]] =
      new fp.Traverse[ValDefBuilder[Signature, Returned, *]] {

        override def traverse[G[_]: fp.Applicative, A, B](fa: ValDefBuilder[Signature, Returned, A])(
            f: A => G[B]
        ): G[ValDefBuilder[Signature, Returned, B]] =
          f(fa.value).map(b => new ValDefBuilder[Signature, Returned, B](fa.mk, b))

        override def parTraverse[G[_]: fp.Parallel, A, B](fa: ValDefBuilder[Signature, Returned, A])(
            f: A => G[B]
        ): G[ValDefBuilder[Signature, Returned, B]] =
          f(fa.value).map(b => new ValDefBuilder[Signature, Returned, B](fa.mk, b))
      }

    override def directStyle[Signature, Returned]: fp.DirectStyle[ValDefBuilder[Signature, Returned, *]] =
      new fp.DirectStyle[ValDefBuilder[Signature, Returned, *]] {
        private val saved = scala.collection.mutable.Map.empty[Any, Mk[Signature, Returned]]

        override protected def scopedUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[ValDefBuilder[Signature, Returned, *]]
        )(thunk: => A): ValDefBuilder[Signature, Returned, A] = {
          val result = fp.effect.DirectStyleExecutor(thunk)
          val mk = saved
            .remove(owner)
            // $COVERAGE-OFF$
            .getOrElse(
              hearthRequirementFailed("ValDefBuilder.directStyle: runSafe was not called inside scoped")
            )
          // $COVERAGE-ON$
          new ValDefBuilder[Signature, Returned, A](mk, result)
        }

        override protected def runUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[ValDefBuilder[Signature, Returned, *]]
        )(value: => ValDefBuilder[Signature, Returned, A]): A = {
          val vdb = fp.effect.DirectStyleExecutor(value)
          saved(owner) = vdb.mk
          vdb.value
        }
      }
  }

  final class ValDefsCache private[typed] (val definitions: ListMap[ValDefsCache.Key, ValDefsCache.Value]) {

    private[typed] def forwardDeclare(key: ValDefsCache.Key, signature: Any): ValDefsCache =
      definitions.get(key) match {
        case Some(existing) if existing.definition.isDefined =>
          // Key already fully built (e.g. by a previous parallel branch with shared semantics). Skip.
          this
        case _ =>
          new ValDefsCache(definitions.updated(key, new ValDefsCache.Value(signature, None)))
      }

    private[typed] def isBuilt(key: ValDefsCache.Key): Boolean =
      definitions.get(key).exists(_.definition.isDefined)

    private[typed] def set(
        key: ValDefsCache.Key,
        signature: Any,
        definition: quotes.reflect.Statement
    ): ValDefsCache =
      definitions.get(key) match {
        case Some(existing) if existing.definition.isDefined =>
          // Key already fully built (e.g. by a previous parallel branch with shared semantics). Skip.
          this
        case Some(existing) if existing.signature != signature =>
          // $COVERAGE-OFF$
          hearthRequirementFailed(
            s"Def with key $key already exists with different signature, you probably created it twice in 2 branches, without noticing"
          )
        // $COVERAGE-ON$
        case _ =>
          new ValDefsCache(definitions.updated(key, new ValDefsCache.Value(signature, Some(definition))))
      }

    private[typed] def get[Signature](key: ValDefsCache.Key): Option[Signature] =
      definitions.get(key).map(_.signature.asInstanceOf[Signature])
  }

  object ValDefsCache extends ValDefsCacheModule {
    import quotes.*, quotes.reflect.*

    // Implicit `def`s are not called by name, so they are told apart from the other definitions by their key alone.
    private[typed] def implicitDefKey(key: String): Key = new Key(key, Seq.empty, TypeRepr.of[Nothing])

    final private[typed] case class Key(name: String, args: Seq[UntypedType], returned: UntypedType) {

      override def hashCode(): Int = name.hashCode()

      override def equals(other: Any): Boolean = other match {
        case that: Key =>
          name == that.name && args.length == that.args.length && {
            val length = args.length
            var i = 0
            while i < length && args(i) =:= that.args(i) do i += 1
            i == length
          } && returned =:= that.returned
        case _ => false
      }

      override def toString: String =
        s"def $name(${args.view.map(_.prettyPrint).mkString(", ")}): ${returned.prettyPrint}"
    }

    final private[typed] case class Value(signature: Any, definition: Option[Statement])

    override def empty: ValDefsCache = new ValDefsCache(ListMap.empty)

    // format: off
    override def get0Ary[Returned: Type](cache: ValDefsCache, key: String): Option[Expr[Returned]] =
      cache.get[Expr[Returned]](new Key(key, Seq.empty, Type[Returned].asUntyped))
    override def get1Ary[A: Type, Returned: Type](cache: ValDefsCache, key: String): Option[Expr[A] => Expr[Returned]] =
      cache.get[Expr[A] => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped), Type[Returned].asUntyped))
    override def get2Ary[A: Type, B: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped), Type[Returned].asUntyped))
    override def get3Ary[A: Type, B: Type, C: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped), Type[Returned].asUntyped))
    override def get4Ary[A: Type, B: Type, C: Type, D: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped), Type[Returned].asUntyped))
    override def get5Ary[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped), Type[Returned].asUntyped))
    override def get6Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped), Type[Returned].asUntyped))
    override def get7Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped), Type[Returned].asUntyped))
    override def get8Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped), Type[Returned].asUntyped))
    override def get9Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped), Type[Returned].asUntyped))
    override def get10Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped), Type[Returned].asUntyped))
    override def get11Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped), Type[Returned].asUntyped))
    override def get12Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped), Type[Returned].asUntyped))
    override def get13Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped), Type[Returned].asUntyped))
    override def get14Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped), Type[Returned].asUntyped))
    override def get15Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped), Type[Returned].asUntyped))
    override def get16Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped), Type[Returned].asUntyped))
    override def get17Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped), Type[Returned].asUntyped))
    override def get18Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped), Type[Returned].asUntyped))
    override def get19Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped), Type[Returned].asUntyped))
    override def get20Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped), Type[Returned].asUntyped))
    override def get21Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped), Type[Returned].asUntyped))
    override def get22Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped, Type[V].asUntyped), Type[Returned].asUntyped))
    // format: on

    override def toValDefs(cache: ValDefsCache): ValDefs[Unit] = {
      // filter out setters (we are forward declaring them, but they are built together with their setters)
      val (pending, definitions) = cache.definitions.filter(_._2.definition != Some(null)).partitionMap {
        case (_, ValDefsCache.Value(_, Some(definition))) => Right(definition)
        case (key, ValDefsCache.Value(_, None))           => Left(key)
      }
      if pending.nonEmpty then {
        hearthRequirementFailed(
          s"""Definitions were forward declared, but not built:
             |${pending.map(p => "  " + p.toString).mkString("\n")}
             |Make sure, that you built all the forwarded definitions.
             |Also, make sure, that you build forwrded definitions as a part of the ValDefsCache, not outside of it.definitions
             |Otherwise you would leak some definition outside if the scope it is available in which this check prevents.
             |""".stripMargin
        )
      } else {
        new ValDefs[Unit](definitions.toVector, ())
      }
    }
  }

  final class LambdaBuilder[From[_], To] private (private val mk: LambdaBuilder.Mk[From], private val value: To)

  object LambdaBuilder extends LambdaBuilderModule {
    import quotes.*, quotes.reflect.*

    import Expr.platformSpecific.*

    private trait Mk[From[_]] {

      def apply[To: Type](body: Expr[To]): Expr[From[To]]
    }

    // format: off
    override def of1[A: Type](
        freshA: FreshName
    ): LambdaBuilder[A => *, Expr[A]] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      new LambdaBuilder[A => *, Expr[A]](
        new Mk[A => *] {
          override def apply[To: Type](body: Expr[To]): Expr[A => To] = withQuotes {

            // The parameters' vals and the definitions of the body must share an owner, and the parameters are owned
            // by the splice owner current when the builder was created - inside the splice of a quoted lambda that is
            // the lambda, not the macro expansion.
            def mkBody(a: Expr[A]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A) => ${ mkBody('a) } }
          }
        },
        a1Expr
      )
    }
    override def of2[A: Type, B: Type](
        freshA: FreshName,
        freshB: FreshName
    ): LambdaBuilder[(A, B) => *, (Expr[A], Expr[B])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      new LambdaBuilder[(A, B) => *, (Expr[A], Expr[B])](
        new Mk[(A, B) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B) => ${ mkBody('a, 'b) } }
          }
        },
        (a1Expr, b1Expr)
      )
    }
    def of3[A: Type, B: Type, C: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName
    ): LambdaBuilder[(A, B, C) => *, (Expr[A], Expr[B], Expr[C])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      new LambdaBuilder[(A, B, C) => *, (Expr[A], Expr[B], Expr[C])](
        new Mk[(A, B, C) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C) => ${ mkBody('a, 'b, 'c) } }
          }
        },
        (a1Expr, b1Expr, c1Expr)
      )
    }
    def of4[A: Type, B: Type, C: Type, D: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName
    ): LambdaBuilder[(A, B, C, D) => *, (Expr[A], Expr[B], Expr[C], Expr[D])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      new LambdaBuilder[(A, B, C, D) => *, (Expr[A], Expr[B], Expr[C], Expr[D])](
        new Mk[(A, B, C, D) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D) => ${ mkBody('a, 'b, 'c, 'd) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr)
      )
    }
    def of5[A: Type, B: Type, C: Type, D: Type, E: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName
    ): LambdaBuilder[(A, B, C, D, E) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      new LambdaBuilder[(A, B, C, D, E) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E])](
        new Mk[(A, B, C, D, E) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E) => ${ mkBody('a, 'b, 'c, 'd, 'e) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr)
      )
    }
    def of6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      new LambdaBuilder[(A, B, C, D, E, F) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F])](
        new Mk[(A, B, C, D, E, F) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr)
      )
    }
    def of7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      new LambdaBuilder[(A, B, C, D, E, F, G) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G])](
        new Mk[(A, B, C, D, E, F, G) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr)
      )
    }
    def of8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      new LambdaBuilder[(A, B, C, D, E, F, G, H) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H])](
        new Mk[(A, B, C, D, E, F, G, H) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr)
      )
    }
    def of9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I])](
        new Mk[(A, B, C, D, E, F, G, H, I) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr)
      )
    }
    def of10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J])](
        new Mk[(A, B, C, D, E, F, G, H, I, J) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr)
      )
    }
    def of11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr)
      )
    }
    def of12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr)
      )
    }
    def of13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val m1Expr = Ref(m1).asExprOf[M]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr)
      )
    }
    def of14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val m1Expr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val n1Expr = Ref(n1).asExprOf[N]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr)
      )
    }
    def of15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val m1Expr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val n1Expr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val o1Expr = Ref(o1).asExprOf[O]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr)
      )
    }
    def of16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val m1Expr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val n1Expr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val o1Expr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val p1Expr = Ref(p1).asExprOf[P]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr)
      )
    }
    def of17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val b1Expr = Ref(b1).asExprOf[B]
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val c1Expr = Ref(c1).asExprOf[C]
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val d1Expr = Ref(d1).asExprOf[D]
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val e1Expr = Ref(e1).asExprOf[E]
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val f1Expr = Ref(f1).asExprOf[F]
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val g1Expr = Ref(g1).asExprOf[G]
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val h1Expr = Ref(h1).asExprOf[H]
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val i1Expr = Ref(i1).asExprOf[I]
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val j1Expr = Ref(j1).asExprOf[J]
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val k1Expr = Ref(k1).asExprOf[K]
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val l1Expr = Ref(l1).asExprOf[L]
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val m1Expr = Ref(m1).asExprOf[M]
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val n1Expr = Ref(n1).asExprOf[N]
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val o1Expr = Ref(o1).asExprOf[O]
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val p1Expr = Ref(p1).asExprOf[P]
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val q1Expr = Ref(q1).asExprOf[Q]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr)
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr)
      )
    }
    def of18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type](
        freshA: FreshName, freshB: FreshName, freshC: FreshName, freshD: FreshName, freshE: FreshName, freshF: FreshName, freshG: FreshName, freshH: FreshName, freshI: FreshName, freshJ: FreshName, freshK: FreshName, freshL: FreshName, freshM: FreshName, freshN: FreshName, freshO: FreshName, freshP: FreshName, freshQ: FreshName, freshR: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1Expr = Ref(b1).asExprOf[B]
      val c1Expr = Ref(c1).asExprOf[C]
      val d1Expr = Ref(d1).asExprOf[D]
      val e1Expr = Ref(e1).asExprOf[E]
      val f1Expr = Ref(f1).asExprOf[F]
      val g1Expr = Ref(g1).asExprOf[G]
      val h1Expr = Ref(h1).asExprOf[H]
      val i1Expr = Ref(i1).asExprOf[I]
      val j1Expr = Ref(j1).asExprOf[J]
      val k1Expr = Ref(k1).asExprOf[K]
      val l1Expr = Ref(l1).asExprOf[L]
      val m1Expr = Ref(m1).asExprOf[M]
      val n1Expr = Ref(n1).asExprOf[N]
      val o1Expr = Ref(o1).asExprOf[O]
      val p1Expr = Ref(p1).asExprOf[P]
      val q1Expr = Ref(q1).asExprOf[Q]
      val r1Expr = Ref(r1).asExprOf[R]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr),
                ValDef(r1, Some(r.asTerm)),
                suppressUnused(r1Expr),
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q, r: R) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q, 'r) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr, r1Expr)
      )
    }

    def of19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type](
        freshA: FreshName, freshB: FreshName, freshC: FreshName, freshD: FreshName, freshE: FreshName, freshF: FreshName, freshG: FreshName, freshH: FreshName, freshI: FreshName, freshJ: FreshName, freshK: FreshName, freshL: FreshName, freshM: FreshName, freshN: FreshName, freshO: FreshName, freshP: FreshName, freshQ: FreshName, freshR: FreshName, freshS: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags)
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1Expr = Ref(b1).asExprOf[B]
      val c1Expr = Ref(c1).asExprOf[C]
      val d1Expr = Ref(d1).asExprOf[D]
      val e1Expr = Ref(e1).asExprOf[E]
      val f1Expr = Ref(f1).asExprOf[F]
      val g1Expr = Ref(g1).asExprOf[G]
      val h1Expr = Ref(h1).asExprOf[H]
      val i1Expr = Ref(i1).asExprOf[I]
      val j1Expr = Ref(j1).asExprOf[J]
      val k1Expr = Ref(k1).asExprOf[K]
      val l1Expr = Ref(l1).asExprOf[L]
      val m1Expr = Ref(m1).asExprOf[M]
      val n1Expr = Ref(n1).asExprOf[N]
      val o1Expr = Ref(o1).asExprOf[O]
      val p1Expr = Ref(p1).asExprOf[P]
      val q1Expr = Ref(q1).asExprOf[Q]
      val r1Expr = Ref(r1).asExprOf[R]
      val s1Expr = Ref(s1).asExprOf[S]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr),
                ValDef(r1, Some(r.asTerm)),
                suppressUnused(r1Expr),
                ValDef(s1, Some(s.asTerm)),
                suppressUnused(s1Expr),
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q, r: R, s: S) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q, 'r, 's) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr, r1Expr, s1Expr)
      )
    }

    def of20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type](
        freshA: FreshName, freshB: FreshName, freshC: FreshName, freshD: FreshName, freshE: FreshName, freshF: FreshName, freshG: FreshName, freshH: FreshName, freshI: FreshName, freshJ: FreshName, freshK: FreshName, freshL: FreshName, freshM: FreshName, freshN: FreshName, freshO: FreshName, freshP: FreshName, freshQ: FreshName, freshR: FreshName, freshS: FreshName, freshT: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags)
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags)
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1Expr = Ref(b1).asExprOf[B]
      val c1Expr = Ref(c1).asExprOf[C]
      val d1Expr = Ref(d1).asExprOf[D]
      val e1Expr = Ref(e1).asExprOf[E]
      val f1Expr = Ref(f1).asExprOf[F]
      val g1Expr = Ref(g1).asExprOf[G]
      val h1Expr = Ref(h1).asExprOf[H]
      val i1Expr = Ref(i1).asExprOf[I]
      val j1Expr = Ref(j1).asExprOf[J]
      val k1Expr = Ref(k1).asExprOf[K]
      val l1Expr = Ref(l1).asExprOf[L]
      val m1Expr = Ref(m1).asExprOf[M]
      val n1Expr = Ref(n1).asExprOf[N]
      val o1Expr = Ref(o1).asExprOf[O]
      val p1Expr = Ref(p1).asExprOf[P]
      val q1Expr = Ref(q1).asExprOf[Q]
      val r1Expr = Ref(r1).asExprOf[R]
      val s1Expr = Ref(s1).asExprOf[S]
      val t1Expr = Ref(t1).asExprOf[T]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr),
                ValDef(r1, Some(r.asTerm)),
                suppressUnused(r1Expr),
                ValDef(s1, Some(s.asTerm)),
                suppressUnused(s1Expr),
                ValDef(t1, Some(t.asTerm)),
                suppressUnused(t1Expr),
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q, r: R, s: S, t: T) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q, 'r, 's, 't) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr, r1Expr, s1Expr, t1Expr)
      )
    }

    def of21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type](
        freshA: FreshName, freshB: FreshName, freshC: FreshName, freshD: FreshName, freshE: FreshName, freshF: FreshName, freshG: FreshName, freshH: FreshName, freshI: FreshName, freshJ: FreshName, freshK: FreshName, freshL: FreshName, freshM: FreshName, freshN: FreshName, freshO: FreshName, freshP: FreshName, freshQ: FreshName, freshR: FreshName, freshS: FreshName, freshT: FreshName, freshU: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags)
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags)
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags)
      val u1 = freshTerm.valdef[U](freshU, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1Expr = Ref(b1).asExprOf[B]
      val c1Expr = Ref(c1).asExprOf[C]
      val d1Expr = Ref(d1).asExprOf[D]
      val e1Expr = Ref(e1).asExprOf[E]
      val f1Expr = Ref(f1).asExprOf[F]
      val g1Expr = Ref(g1).asExprOf[G]
      val h1Expr = Ref(h1).asExprOf[H]
      val i1Expr = Ref(i1).asExprOf[I]
      val j1Expr = Ref(j1).asExprOf[J]
      val k1Expr = Ref(k1).asExprOf[K]
      val l1Expr = Ref(l1).asExprOf[L]
      val m1Expr = Ref(m1).asExprOf[M]
      val n1Expr = Ref(n1).asExprOf[N]
      val o1Expr = Ref(o1).asExprOf[O]
      val p1Expr = Ref(p1).asExprOf[P]
      val q1Expr = Ref(q1).asExprOf[Q]
      val r1Expr = Ref(r1).asExprOf[R]
      val s1Expr = Ref(s1).asExprOf[S]
      val t1Expr = Ref(t1).asExprOf[T]
      val u1Expr = Ref(u1).asExprOf[U]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr),
                ValDef(r1, Some(r.asTerm)),
                suppressUnused(r1Expr),
                ValDef(s1, Some(s.asTerm)),
                suppressUnused(s1Expr),
                ValDef(t1, Some(t.asTerm)),
                suppressUnused(t1Expr),
                ValDef(u1, Some(u.asTerm)),
                suppressUnused(u1Expr),
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q, r: R, s: S, t: T, u: U) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q, 'r, 's, 't, 'u) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr, r1Expr, s1Expr, t1Expr, u1Expr)
      )
    }

    def of22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type](
        freshA: FreshName, freshB: FreshName, freshC: FreshName, freshD: FreshName, freshE: FreshName, freshF: FreshName, freshG: FreshName, freshH: FreshName, freshI: FreshName, freshJ: FreshName, freshK: FreshName, freshL: FreshName, freshM: FreshName, freshN: FreshName, freshO: FreshName, freshP: FreshName, freshQ: FreshName, freshR: FreshName, freshS: FreshName, freshT: FreshName, freshU: FreshName, freshV: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V])] = {
      val a1 = freshTerm.valdef[A](freshA, null, Flags.EmptyFlags)
      val b1 = freshTerm.valdef[B](freshB, null, Flags.EmptyFlags)
      val c1 = freshTerm.valdef[C](freshC, null, Flags.EmptyFlags)
      val d1 = freshTerm.valdef[D](freshD, null, Flags.EmptyFlags)
      val e1 = freshTerm.valdef[E](freshE, null, Flags.EmptyFlags)
      val f1 = freshTerm.valdef[F](freshF, null, Flags.EmptyFlags)
      val g1 = freshTerm.valdef[G](freshG, null, Flags.EmptyFlags)
      val h1 = freshTerm.valdef[H](freshH, null, Flags.EmptyFlags)
      val i1 = freshTerm.valdef[I](freshI, null, Flags.EmptyFlags)
      val j1 = freshTerm.valdef[J](freshJ, null, Flags.EmptyFlags)
      val k1 = freshTerm.valdef[K](freshK, null, Flags.EmptyFlags)
      val l1 = freshTerm.valdef[L](freshL, null, Flags.EmptyFlags)
      val m1 = freshTerm.valdef[M](freshM, null, Flags.EmptyFlags)
      val n1 = freshTerm.valdef[N](freshN, null, Flags.EmptyFlags)
      val o1 = freshTerm.valdef[O](freshO, null, Flags.EmptyFlags)
      val p1 = freshTerm.valdef[P](freshP, null, Flags.EmptyFlags)
      val q1 = freshTerm.valdef[Q](freshQ, null, Flags.EmptyFlags)
      val r1 = freshTerm.valdef[R](freshR, null, Flags.EmptyFlags)
      val s1 = freshTerm.valdef[S](freshS, null, Flags.EmptyFlags)
      val t1 = freshTerm.valdef[T](freshT, null, Flags.EmptyFlags)
      val u1 = freshTerm.valdef[U](freshU, null, Flags.EmptyFlags)
      val v1 = freshTerm.valdef[V](freshV, null, Flags.EmptyFlags)
      val a1Expr = Ref(a1).asExprOf[A]
      val b1Expr = Ref(b1).asExprOf[B]
      val c1Expr = Ref(c1).asExprOf[C]
      val d1Expr = Ref(d1).asExprOf[D]
      val e1Expr = Ref(e1).asExprOf[E]
      val f1Expr = Ref(f1).asExprOf[F]
      val g1Expr = Ref(g1).asExprOf[G]
      val h1Expr = Ref(h1).asExprOf[H]
      val i1Expr = Ref(i1).asExprOf[I]
      val j1Expr = Ref(j1).asExprOf[J]
      val k1Expr = Ref(k1).asExprOf[K]
      val l1Expr = Ref(l1).asExprOf[L]
      val m1Expr = Ref(m1).asExprOf[M]
      val n1Expr = Ref(n1).asExprOf[N]
      val o1Expr = Ref(o1).asExprOf[O]
      val p1Expr = Ref(p1).asExprOf[P]
      val q1Expr = Ref(q1).asExprOf[Q]
      val r1Expr = Ref(r1).asExprOf[R]
      val s1Expr = Ref(s1).asExprOf[S]
      val t1Expr = Ref(t1).asExprOf[T]
      val u1Expr = Ref(u1).asExprOf[U]
      val v1Expr = Ref(v1).asExprOf[V]
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => To] = withQuotes {

            def mkBody(a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U], v: Expr[V]) = Block(
              List(
                ValDef(a1, Some(a.asTerm)),
                suppressUnused(a1Expr),
                ValDef(b1, Some(b.asTerm)),
                suppressUnused(b1Expr),
                ValDef(c1, Some(c.asTerm)),
                suppressUnused(c1Expr),
                ValDef(d1, Some(d.asTerm)),
                suppressUnused(d1Expr),
                ValDef(e1, Some(e.asTerm)),
                suppressUnused(e1Expr),
                ValDef(f1, Some(f.asTerm)),
                suppressUnused(f1Expr),
                ValDef(g1, Some(g.asTerm)),
                suppressUnused(g1Expr),
                ValDef(h1, Some(h.asTerm)),
                suppressUnused(h1Expr),
                ValDef(i1, Some(i.asTerm)),
                suppressUnused(i1Expr),
                ValDef(j1, Some(j.asTerm)),
                suppressUnused(j1Expr),
                ValDef(k1, Some(k.asTerm)),
                suppressUnused(k1Expr),
                ValDef(l1, Some(l.asTerm)),
                suppressUnused(l1Expr),
                ValDef(m1, Some(m.asTerm)),
                suppressUnused(m1Expr),
                ValDef(n1, Some(n.asTerm)),
                suppressUnused(n1Expr),
                ValDef(o1, Some(o.asTerm)),
                suppressUnused(o1Expr),
                ValDef(p1, Some(p.asTerm)),
                suppressUnused(p1Expr),
                ValDef(q1, Some(q.asTerm)),
                suppressUnused(q1Expr),
                ValDef(r1, Some(r.asTerm)),
                suppressUnused(r1Expr),
                ValDef(s1, Some(s.asTerm)),
                suppressUnused(s1Expr),
                ValDef(t1, Some(t.asTerm)),
                suppressUnused(t1Expr),
                ValDef(u1, Some(u.asTerm)),
                suppressUnused(u1Expr),
                ValDef(v1, Some(v.asTerm)),
                suppressUnused(v1Expr),
              ),
              body.asTerm.changeOwner(a1.owner)
            ).asExprOf[To]

            '{ (a: A, b: B, c: C, d: D, e: E, f: F, g: G, h: H, i: I, j: J, k: K, l: L, m: M, n: N, o: O, p: P, q: Q, r: R, s: S, t: T, u: U, v: V) => ${ mkBody('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l, 'm, 'n, 'o, 'p, 'q, 'r, 's, 't, 'u, 'v) } }
          }
        },
        (a1Expr, b1Expr, c1Expr, d1Expr, e1Expr, f1Expr, g1Expr, h1Expr, i1Expr, j1Expr, k1Expr, l1Expr, m1Expr, n1Expr, o1Expr, p1Expr, q1Expr, r1Expr, s1Expr, t1Expr, u1Expr, v1Expr)
      )
    }
    // format: on

    override def build[From[_], To: Type](builder: LambdaBuilder[From, Expr[To]]): Expr[From[To]] =
      builder.mk(builder.value)

    override def partition[From[_], A, B, C](builder: LambdaBuilder[From, A])(
        f: A => Either[B, C]
    ): Either[LambdaBuilder[From, B], LambdaBuilder[From, C]] =
      f(builder.value) match {
        case Left(value)  => Left(new LambdaBuilder[From, B](builder.mk, value))
        case Right(value) => Right(new LambdaBuilder[From, C](builder.mk, value))
      }

    override def traverse[From[_]]: fp.Traverse[LambdaBuilder[From, *]] = new fp.Traverse[LambdaBuilder[From, *]] {

      override def traverse[G[_]: fp.Applicative, A, B](fa: LambdaBuilder[From, A])(
          f: A => G[B]
      ): G[LambdaBuilder[From, B]] =
        f(fa.value).map(b => new LambdaBuilder[From, B](fa.mk, b))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: LambdaBuilder[From, A])(
          f: A => G[B]
      ): G[LambdaBuilder[From, B]] =
        f(fa.value).map(b => new LambdaBuilder[From, B](fa.mk, b))
    }

    override def directStyle[From[_]]: fp.DirectStyle[LambdaBuilder[From, *]] =
      new fp.DirectStyle[LambdaBuilder[From, *]] {
        private val saved = scala.collection.mutable.Map.empty[Any, Mk[From]]

        override protected def scopedUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[LambdaBuilder[From, *]]
        )(thunk: => A): LambdaBuilder[From, A] = {
          val result = fp.effect.DirectStyleExecutor(thunk)
          val mk = saved
            .remove(owner)
            // $COVERAGE-OFF$
            .getOrElse(
              hearthRequirementFailed("LambdaBuilder.directStyle: runSafe was not called inside scoped")
            )
          // $COVERAGE-ON$
          new LambdaBuilder[From, A](mk, result)
        }

        override protected def runUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[LambdaBuilder[From, *]]
        )(value: => LambdaBuilder[From, A]): A = {
          val lb = fp.effect.DirectStyleExecutor(value)
          saved(owner) = lb.mk
          lb.value
        }
      }
  }

  override protected def destructureExpr(expr: UntypedExpr): DestructuredExpr =
    dstrImpl(expr, dstrExternalBindings(expr))

  /** Local values referenced by `tree` but defined outside of it (locals/parameters of the enclosing method).
    *
    * They are registered upfront - one `LocalBinding` per symbol - so that every `LocalReference` to the same external
    * value shares the binding instance, exactly like references to bindings defined inside the tree.
    */
  private def dstrExternalBindings(treeAny: Any): Map[Any, DestructuredExpr.Binding] = {
    import quotes.reflect.*
    val defined = scala.collection.mutable.Set.empty[Any]
    val referenced = scala.collection.mutable.LinkedHashMap.empty[Any, Any]
    val accumulator = new TreeAccumulator[Unit] {
      def foldTree(acc: Unit, tree: Tree)(owner: Symbol): Unit = {
        tree match {
          case vd: ValDef                                     => defined += vd.symbol
          case ident: Ident if dstrIsLocalValue(ident.symbol) =>
            referenced.getOrElseUpdate(ident.symbol, ident.tpe.widen)
          case _ => ()
        }
        foldOverTree(acc, tree)(owner)
      }
    }
    accumulator.foldTree((), treeAny.asInstanceOf[Tree])(Symbol.spliceOwner)
    val external = referenced.iterator.collect {
      case (sym, tpe) if !defined(sym) => sym -> dstrLocalBinding(sym, tpe, isExternal = true)
    }.toMap
    val bindings = external.map { case (sym, binding) => sym -> (binding: DestructuredExpr.Binding) }
    external.foreach { case (sym, binding) =>
      binding.inlineProxy = dstrIsInlineProxy(sym)
      binding.parseRhs = () =>
        dstrDefinitionRhs(sym).map { rhs =>
          dstrImpl(rhs, dstrExternalBindings(rhs) ++ bindings)
        }
    }
    bindings
  }

  // The quotes API does not expose the compiler's `InlineProxy` flag, but `Flags` are the compiler's flag sets.
  private def dstrIsInlineProxy(symAny: Any): Boolean = {
    import quotes.reflect.*
    val kindFlags = 3L // TERMS | TYPES: a flag set has to share a kind and a flag with the tested flag
    scala.util
      .Try {
        val compilerFlags = java.lang.Class
          .forName("dotty.tools.dotc.core.Flags$", true, quotes.getClass.getClassLoader)
          .getField("MODULE$")
          .get(null)
        val inlineProxy = compilerFlags.getClass.getMethod("InlineProxy").invoke(compilerFlags) match {
          case bits: java.lang.Long => bits.longValue
          case _                    => 0L
        }
        val common = (symAny.asInstanceOf[Symbol].flags: Any) match {
          case bits: java.lang.Long => bits.longValue & inlineProxy
          case _                    => 0L
        }
        (common & kindFlags) != 0L && (common & ~kindFlags) != 0L
      }
      .getOrElse(false)
  }

  private def dstrDefinitionRhs(symAny: Any): Option[Any] = {
    import quotes.reflect.*
    scala.util
      .Try(symAny.asInstanceOf[Symbol].tree)
      .toOption
      .collect { case ValDef(_, _, Some(rhs)) => rhs }
  }

  private def dstrUnitTpe: ?? = {
    import quotes.reflect.*
    UntypedType.as_??(TypeRepr.of[Unit])
  }

  private def dstrPosOf(treeAny: Any): Option[Position] = {
    import quotes.reflect.*
    scala.util.Try(treeAny.asInstanceOf[Tree].pos).toOption
  }

  /** A statement (definition/import) cannot be a standalone `Term` - wrap it as `{ statement; () }`. */
  private def dstrStatementAsTerm(statAny: Any): UntypedExpr = {
    import quotes.reflect.*
    Block(List(statAny.asInstanceOf[Statement]), Literal(UnitConstant()))
  }

  private def dstrLocalBinding(symAny: Any, tpeAny: Any, isExternal: Boolean): DestructuredExpr.LocalBinding = {
    import quotes.reflect.*
    val sym = symAny.asInstanceOf[Symbol]
    val flags = sym.flags
    new DestructuredExpr.LocalBinding(
      name = sym.name,
      tpe = UntypedType.as_??(tpeAny.asInstanceOf[TypeRepr]),
      isMutable = flags.is(Flags.Mutable),
      isLazy = flags.is(Flags.Lazy),
      isImplicit = flags.is(Flags.Given) || flags.is(Flags.Implicit),
      isSynthetic = flags.is(Flags.Synthetic),
      isExternal = isExternal,
      position = sym.pos,
      bindingSymbol = sym
    )
  }

  /** Whether `sym` is a value local to a method/block (a local val/var/lazy val or a method parameter) - as opposed to
    * a member of a class/object (those are resolved as `MethodCall`s/`Singleton`s).
    */
  private def dstrIsLocalValue(symAny: Any): Boolean = {
    import quotes.reflect.*
    val sym = symAny.asInstanceOf[Symbol]
    !sym.isNoSymbol && sym.isTerm && sym.isValDef && !sym.flags.is(Flags.Module) && {
      val owner = sym.maybeOwner
      !owner.isNoSymbol && owner.isTerm
    }
  }

  private def dstrStatements(
      statsAny: List[Any],
      bindings: Map[Any, DestructuredExpr.Binding]
  ): List[DestructuredExpr] = {
    import quotes.reflect.*
    statsAny.map(_.asInstanceOf[Statement]).flatMap {
      // `object Foo` is encoded as a module val + a module class: report it once (as the val)
      case cd: ClassDef if cd.symbol.flags.is(Flags.Module) => Nil
      case vd: ValDef if vd.symbol.flags.is(Flags.Module)   =>
        List(
          new DestructuredExpr.LocalDefinition(
            dstrUnitTpe,
            "object",
            vd.name,
            () => dstrStatementAsTerm(vd),
            dstrPosOf(vd)
          )
        )
      case vd: ValDef =>
        val binding = bindings(vd.symbol).asInstanceOf[DestructuredExpr.LocalBinding]
        val rhs = vd.rhs match {
          case Some(rhsTerm) => dstrImpl(rhsTerm, bindings)
          case None          =>
            new DestructuredExpr.NonDestructurable(
              binding.tpe,
              dstrStatementAsTerm(vd),
              "<val with no right-hand side>"
            )
        }
        List(new DestructuredExpr.ValDefinition(dstrUnitTpe, binding, rhs, () => dstrStatementAsTerm(vd)))
      case imp: Import =>
        val selectors = imp.selectors.map {
          case SimpleSelector(name) if name == "_" => "*"
          case SimpleSelector(name)                => name
          case RenameSelector(from, to)            => s"$from => $to"
          case OmitSelector(name)                  => s"$name => _"
          case GivenSelector(_)                    => "given"
        }
        List(
          new DestructuredExpr.Import(
            dstrUnitTpe,
            dstrImpl(imp.expr, bindings),
            selectors,
            () => dstrStatementAsTerm(imp),
            dstrPosOf(imp)
          )
        )
      case dd: DefDef =>
        List(
          new DestructuredExpr.LocalDefinition(
            dstrUnitTpe,
            "def",
            dd.name,
            () => dstrStatementAsTerm(dd),
            dstrPosOf(dd)
          )
        )
      case cd: ClassDef =>
        val kind = if cd.symbol.flags.is(Flags.Trait) then "trait" else "class"
        List(
          new DestructuredExpr.LocalDefinition(dstrUnitTpe, kind, cd.name, () => dstrStatementAsTerm(cd), dstrPosOf(cd))
        )
      case td: TypeDef =>
        List(
          new DestructuredExpr.LocalDefinition(
            dstrUnitTpe,
            "type",
            td.name,
            () => dstrStatementAsTerm(td),
            dstrPosOf(td)
          )
        )
      case term: Term => List(dstrImpl(term, bindings))
      case other      =>
        List(
          new DestructuredExpr.NonDestructurable(
            dstrUnitTpe,
            dstrStatementAsTerm(other),
            other.show(using Printer.TreeShortCode)
          )
        )
    }
  }

  /** Registers the `val`s defined by `stats` (their scope is the rest of the block, and they have unique symbols). */
  private def dstrWithBlockBindings(
      statsAny: List[Any],
      bindings: Map[Any, DestructuredExpr.Binding]
  ): Map[Any, DestructuredExpr.Binding] = {
    import quotes.reflect.*
    bindings ++ statsAny.map(_.asInstanceOf[Statement]).collect {
      case vd: ValDef if !vd.symbol.flags.is(Flags.Module) =>
        (vd.symbol: Any) -> (dstrLocalBinding(vd.symbol, vd.tpt.tpe, isExternal = false): DestructuredExpr.Binding)
    }
  }

  private def dstrBlock(
      statsAny: List[Any],
      resultAny: Any,
      originalTermAny: Any,
      bindings: Map[Any, DestructuredExpr.Binding]
  ): DestructuredExpr = {
    import quotes.reflect.*
    val originalTerm = originalTermAny.asInstanceOf[Term]
    val blockBindings = dstrWithBlockBindings(statsAny, bindings)
    new DestructuredExpr.Block(
      dstrTpeOf(originalTerm),
      dstrStatements(statsAny, blockBindings),
      dstrImpl(resultAny, blockBindings),
      () => originalTerm
    )
  }

  private def dstrTpeOf(termAny: Any): ?? = {
    import quotes.reflect.*
    UntypedType.as_??(termAny.asInstanceOf[Term].tpe.widen)
  }

  sealed private trait DstrCallStep
  final private case class DstrTypeStep(targs: List[Any]) extends DstrCallStep
  final private case class DstrValueStep(args: List[Any]) extends DstrCallStep

  private def dstrImpl(termAny: Any, lambdaParams: Map[Any, DestructuredExpr.Binding]): DestructuredExpr = {
    import quotes.reflect.*
    val term = termAny.asInstanceOf[Term]
    term match {
      case Inlined(_, Nil, inner) => dstrImpl(inner, lambdaParams)
      // inline bindings (proxies of inline method arguments) are kept: their scope is the inlined body
      case Inlined(_, inlineBindings, inner)                 => dstrBlock(inlineBindings, inner, term, lambdaParams)
      case Block(Nil, inner)                                 => dstrImpl(inner, lambdaParams)
      case Typed(inner, tpt) if !dstrIsRepeatedParamTpt(tpt) => dstrImpl(inner, lambdaParams)

      // A tuple of more than 22 elements is built as `TupleXXL.apply(elems*)` cast to the tuple type with the
      // compiler-internal `$asInstanceOf$`, which no type lists among its methods. The cast is not in the source, so we
      // keep the call it wraps and only give it the tuple type.
      case TypeApply(cast @ Select(inner, _), List(_)) if dstrIsTypeCast(cast.symbol) =>
        dstrImpl(inner, lambdaParams) match {
          case call: DestructuredExpr.MethodCall =>
            new DestructuredExpr.MethodCall(dstrTpeOf(term), call.method, call.applied, () => term)
          case other => other
        }

      case Literal(constant) =>
        new DestructuredExpr.Literal(dstrTpeOf(term), dstrExtractConstant(constant), () => term)

      case Block(List(ddef: DefDef), _: Closure) =>
        dstrLambda(ddef, term, lambdaParams)

      case Block(List(anonymousClass: ClassDef), _) if dstrPolyLambdaApply(anonymousClass, term).isDefined =>
        dstrLambda(dstrPolyLambdaApply(anonymousClass, term).get, term, lambdaParams)

      case Block(stats, result) =>
        dstrBlock(stats, result, term, lambdaParams)

      case Ident(_) if lambdaParams.contains(term.symbol) =>
        lambdaParams(term.symbol) match {
          case param: DestructuredExpr.Lambda.Param =>
            new DestructuredExpr.Lambda.ParamRef(dstrTpeOf(term), param, () => term)
          case local: DestructuredExpr.LocalBinding =>
            new DestructuredExpr.LocalReference(dstrTpeOf(term), local, () => term)
        }

      case Ident(name) if term.symbol.flags.is(Flags.Module) =>
        new DestructuredExpr.Singleton(dstrTpeOf(term), dstrSingletonPath(term).getOrElse(name), () => term)

      case _ if dstrSingletonPath(term).isDefined =>
        new DestructuredExpr.Singleton(dstrTpeOf(term), dstrSingletonPath(term).get, () => term)

      case _ =>
        dstrTryMethodCall(term, lambdaParams).getOrElse {
          new DestructuredExpr.NonDestructurable(
            dstrTpeOf(term),
            term,
            term.show(using Printer.TreeShortCode)
          )
        }
    }
  }

  // The quotes API does not expose `defn.Any_typeCast`.
  private def dstrIsTypeCast(symAny: Any): Boolean = {
    import quotes.reflect.*
    val sym = symAny.asInstanceOf[Symbol]
    sym.name == "$asInstanceOf$" && sym.owner == defn.AnyClass
  }

  // A reference to an object nested in another object (`Shape.Circle`), a parameterless enum case (`Color.Red`) and
  // `Nil` (a `val` of the `scala` package object whose type is an object) are singletons too, not just an `Ident` of a
  // top-level object. They are named by their path of enclosing objects, without the packages (which, on Scala 3,
  // are modules as well).
  private def dstrSingletonPath(termAny: Any): Option[String] = {
    import quotes.reflect.*
    val term = termAny.asInstanceOf[Term]
    def isPackageLike(sym: Symbol): Boolean = {
      val name = sym.name.stripSuffix("$")
      sym.isPackageDef || sym.flags.is(Flags.Package) || name == "package" || name.endsWith("$package")
    }
    def isObject(sym: Symbol): Boolean = sym.flags.is(Flags.Module) && !isPackageLike(sym)
    def isStableValue(sym: Symbol): Boolean =
      sym.isTerm && !sym.flags.is(Flags.Mutable) &&
        (sym.isValDef || (sym.isDefDef && sym.paramSymss.isEmpty && sym.flags.is(Flags.StableRealizable)))
    val sym = term.symbol
    val isSingleton = !sym.isNoSymbol && !isPackageLike(sym) && (isObject(sym) ||
      (sym.isTerm && sym.flags.is(Flags.Enum) && sym.flags.is(Flags.StableRealizable)) ||
      (isStableValue(sym) && isObject(term.tpe.widen.typeSymbol)))
    def path(sym: Symbol): String = {
      val owner = sym.owner
      val name = sym.name.stripSuffix("$")
      if !owner.isNoSymbol && isObject(owner) then s"${path(owner)}.$name" else name
    }
    term match {
      case _: Ident | _: Select if isSingleton => Some(path(sym))
      case _                                   => None
    }
  }

  private def dstrTryMethodCall(
      termAny: Any,
      lambdaParams: Map[Any, DestructuredExpr.Binding]
  ): Option[DestructuredExpr.MethodCall] = {
    import quotes.reflect.*
    val term = termAny.asInstanceOf[Term]
    val (coreAny, steps) = dstrFlattenCall(term)
    val core = coreAny.asInstanceOf[Term]

    core match {
      case Select(New(tpt), "<init>") =>
        val ctorTpe: UntypedType = tpt.tpe
        val ctors = UntypedMethod.constructors(ctorTpe)
        val ctor = ctors.find(_.symbol == core.symbol).orElse(ctors.headOption)
        ctor.map { method =>
          val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
          // `new Box[Int](1)` applies the class's type arguments, which are part of the constructed type, not of the
          // constructor's own signature - as on Scala 2, where they only appear in `New`'s type.
          val valueSteps = steps.filterNot(_.isInstanceOf[DstrTypeStep])
          dstrBuildAppliedSteps(valueSteps, lambdaParams, applied)
          new DestructuredExpr.MethodCall(
            dstrTpeOf(term),
            method.asTyped[Any](using UntypedType.toTyped[Any](ctorTpe)),
            applied.result(),
            () => term
          )
        }

      case Select(qualifier, _) =>
        val qualTpe = qualifier.tpe
        val methodSym = core.symbol
        val resolved =
          if dstrIsPolyFunctionApply(core) then dstrResolvePolyFunctionApply(qualTpe)
          else dstrResolveMethod(qualTpe, methodSym)
        resolved.map { method =>
          val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
          applied += new DestructuredExpr.MethodCall.AppliedInstance(dstrImpl(qualifier, lambdaParams))
          dstrBuildAppliedSteps(steps, lambdaParams, applied)
          new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
        }

      case Ident(_) if !core.symbol.isNoSymbol && core.symbol.flags.is(Flags.ExtensionMethod) =>
        val methodSym = core.symbol
        steps match {
          case DstrValueStep(receiver :: restArgs) :: restSteps =>
            val receiverTerm = receiver.asInstanceOf[Term]
            val qualTpe = receiverTerm.tpe
            dstrResolveMethod(qualTpe, methodSym)
              .map { method =>
                val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
                applied += new DestructuredExpr.MethodCall.AppliedInstance(dstrImpl(receiverTerm, lambdaParams))
                if restArgs.nonEmpty then applied += new DestructuredExpr.MethodCall.AppliedValues(
                  restArgs.map(a => dstrArg(a, lambdaParams))
                )
                dstrBuildAppliedSteps(restSteps, lambdaParams, applied)
                new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
              }
              .orElse {
                val ownerTpe = methodSym.owner.typeRef
                dstrResolveMethod(ownerTpe, methodSym).map { method =>
                  val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
                  applied += new DestructuredExpr.MethodCall.AppliedInstance(dstrImpl(receiverTerm, lambdaParams))
                  if restArgs.nonEmpty then applied += new DestructuredExpr.MethodCall.AppliedValues(
                    restArgs.map(a => dstrArg(a, lambdaParams))
                  )
                  dstrBuildAppliedSteps(restSteps, lambdaParams, applied)
                  new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
                }
              }
          case DstrTypeStep(_) :: DstrValueStep(receiver :: restArgs) :: restSteps =>
            val receiverTerm = receiver.asInstanceOf[Term]
            val qualTpe = receiverTerm.tpe
            val typeStep = steps.head.asInstanceOf[DstrTypeStep]
            dstrResolveMethod(qualTpe, methodSym)
              .orElse {
                dstrResolveMethod(methodSym.owner.typeRef, methodSym)
              }
              .map { method =>
                val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
                applied += new DestructuredExpr.MethodCall.AppliedInstance(dstrImpl(receiverTerm, lambdaParams))
                applied += new DestructuredExpr.MethodCall.AppliedTypes(
                  typeStep.targs.map(t => UntypedType.as_??(t.asInstanceOf[TypeTree].tpe))
                )
                if restArgs.nonEmpty then applied += new DestructuredExpr.MethodCall.AppliedValues(
                  restArgs.map(a => dstrArg(a, lambdaParams))
                )
                dstrBuildAppliedSteps(restSteps, lambdaParams, applied)
                new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
              }
          case _ => None
        }

      case Ident(_) if !core.symbol.isNoSymbol =>
        val methodSym = core.symbol
        val ownerSym = methodSym.owner
        if ownerSym.flags.is(Flags.Module) then {
          val moduleTpe = ownerSym.typeRef
          dstrResolveMethod(moduleTpe, methodSym).map { method =>
            val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
            if dstrIsSynthesizedReference(core) then applied += new DestructuredExpr.MethodCall.AppliedInstance(
              dstrImpl(Ref(ownerSym.companionModule), lambdaParams)
            )
            dstrBuildAppliedSteps(steps, lambdaParams, applied)
            new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
          }
        } else
          // A member that an object inherits from a trait (`object syntax extends Conversions`) is owned by the trait,
          // so only the prefix of the reference's type says which object it was imported from.
          dstrInheritedMemberPrefix(core).flatMap { prefixAny =>
            val prefixRef = prefixAny.asInstanceOf[Term]
            dstrResolveMethod(prefixRef.tpe, methodSym).map { method =>
              val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
              if dstrIsSynthesizedReference(core) then applied += new DestructuredExpr.MethodCall.AppliedInstance(
                dstrImpl(prefixRef, lambdaParams)
              )
              dstrBuildAppliedSteps(steps, lambdaParams, applied)
              new DestructuredExpr.MethodCall(dstrTpeOf(term), method, applied.result(), () => term)
            }
          }

      case _ => None
    }
  }

  /** The object (or other stable value) whose member an `Ident` refers to, when the member was declared in one of its
    * parents.
    */
  private def dstrInheritedMemberPrefix(identAny: Any): Option[Any] = {
    import quotes.reflect.*
    def isStableValue(sym: Symbol): Boolean =
      sym.isTerm && !sym.isNoSymbol && !sym.flags.is(Flags.Mutable) && !sym.flags.is(Flags.Package) &&
        (sym.flags.is(Flags.Module) || sym.isValDef)
    identAny.asInstanceOf[Term].tpe match {
      case TermRef(prefix @ TermRef(_, _), _) if isStableValue(prefix.termSymbol) =>
        scala.util.Try(Ref.term(prefix.asInstanceOf[TermRef])).toOption
      case TermRef(ThisType(classRef), _) if classRef.typeSymbol.flags.is(Flags.Module) =>
        val module = classRef.typeSymbol.companionModule
        if module.isNoSymbol || module.flags.is(Flags.Package) then None else Some(Ref(module))
      case _ => None
    }
  }

  /** The typer drops the prefix of a member of a static object both when the member was imported (`twice(1)`) and when
    * it inserted the member itself, e.g. as an implicit argument (`Scale.default`). Only the former was written in the
    * source; the latter gets a zero-length span.
    */
  private def dstrIsSynthesizedReference(termAny: Any): Boolean = {
    import quotes.reflect.*
    scala.util
      .Try {
        val pos = termAny.asInstanceOf[Term].pos
        pos.start == pos.end
      }
      .getOrElse(false)
  }

  private def dstrFlattenCall(termAny: Any): (Any, List[DstrCallStep]) = {
    import quotes.reflect.*
    val term = termAny.asInstanceOf[Term]
    term match {
      // Since Scala 3.10 a polymorphic function's `apply[A]` returns a function, so `f[A](a)` is `f.apply[A].apply(a)`.
      // Before, it was `f.apply[A](a)`: we flatten both into the latter.
      case Select(typeApplied @ TypeApply(polyApply: Select, _), "apply") if dstrIsPolyFunctionApply(polyApply) =>
        dstrFlattenCall(typeApplied)
      case Apply(inner, args) =>
        val (core, steps) = dstrFlattenCall(inner)
        (core, steps :+ DstrValueStep(args))
      case TypeApply(inner, targs) =>
        val (core, steps) = dstrFlattenCall(inner)
        (core, steps :+ DstrTypeStep(targs))
      case other =>
        (other, Nil)
    }
  }

  private def dstrBuildAppliedSteps(
      steps: List[DstrCallStep],
      lambdaParams: Map[Any, DestructuredExpr.Binding],
      applied: scala.collection.mutable.Builder[DestructuredExpr.MethodCall.Applied, List[
        DestructuredExpr.MethodCall.Applied
      ]]
  ): Unit = {
    import quotes.reflect.*
    steps.foreach {
      case DstrTypeStep(targs) =>
        applied += new DestructuredExpr.MethodCall.AppliedTypes(
          targs.map(t => UntypedType.as_??(t.asInstanceOf[TypeTree].tpe))
        )
      case DstrValueStep(args) =>
        applied += new DestructuredExpr.MethodCall.AppliedValues(
          args.map(a => dstrArg(a, lambdaParams))
        )
    }
  }

  /** Destructures a single value argument, handling vararg (repeated) argument trees.
    *
    * Individual elements (`m(1, 2, 3)`) arrive as `Typed(Repeated(elems, _), _)` (or a bare `Repeated`) and become one
    * [[DestructuredExpr.Varargs]] slot. A spread sequence (`m(seq*)`) arrives as `Typed(seq, <repeated tpt>)` and is
    * unwrapped to the destructured sequence expression itself - matching what Scala 2 produces for `m(seq: _*)`.
    */
  private def dstrArg(argAny: Any, lambdaParams: Map[Any, DestructuredExpr.Binding]): DestructuredExpr = {
    import quotes.reflect.*
    argAny.asInstanceOf[Term] match {
      case Repeated(elems, elemTpt)                         => dstrVarargs(elems, elemTpt, lambdaParams)
      case Typed(Repeated(elems, elemTpt), _)               => dstrVarargs(elems, elemTpt, lambdaParams)
      case Typed(inner, tpt) if dstrIsRepeatedParamTpt(tpt) => dstrImpl(inner, lambdaParams)
      case other                                            => dstrImpl(other, lambdaParams)
    }
  }

  private def dstrIsRepeatedParamTpt(tptAny: Any): Boolean = {
    import quotes.reflect.*
    tptAny.asInstanceOf[TypeTree].tpe match {
      case AppliedType(tycon, _)   => tycon.typeSymbol == defn.RepeatedParamClass
      case AnnotatedType(_, annot) => annot.tpe.typeSymbol == defn.RepeatedAnnot
      case _                       => false
    }
  }

  private def dstrVarargs(
      elemsAny: List[Any],
      elemTptAny: Any,
      lambdaParams: Map[Any, DestructuredExpr.Binding]
  ): DestructuredExpr = {
    import quotes.reflect.*
    val elems = elemsAny.map(_.asInstanceOf[Term])
    val elemTpe = elemTptAny.asInstanceOf[TypeTree].tpe.widen
    val seqTpe = TypeRepr.of[scala.collection.immutable.Seq[Any]] match {
      case AppliedType(tycon, _) => tycon.appliedTo(elemTpe)
      case other                 => other
    }
    new DestructuredExpr.Varargs(
      UntypedType.as_??(seqTpe),
      elems.map(e => dstrImpl(e, lambdaParams)),
      () =>
        Select.overloaded(
          Ref(Symbol.requiredModule("scala.collection.immutable.Seq")),
          "apply",
          List(elemTpe),
          elems
        )
    )
  }

  private def dstrResolveMethod(qualTpeAny: Any, methodSymAny: Any): Option[Method] = {
    import quotes.reflect.*
    val qualTpe = qualTpeAny.asInstanceOf[TypeRepr]
    val methodSym = methodSymAny.asInstanceOf[Symbol]
    val instanceTpe: UntypedType = qualTpe.widen
    UntypedMethod
      .unsortedMethodsOfSymbol(instanceTpe, methodSym)
      .headOption
      .map(_.asTyped(using UntypedType.toTyped[Any](instanceTpe)))
  }

  /** `f.apply` of a polymorphic function `f`: a member of a refinement, so the tree has no symbol to resolve it by. */
  private def dstrIsPolyFunctionApply(selectAny: Any): Boolean = {
    import quotes.reflect.*
    selectAny.asInstanceOf[Select] match {
      case select @ Select(qualifier, "apply") =>
        select.symbol.isNoSymbol && UntypedType.isPolyFunction(qualifier.tpe.widen)
      case _ => false
    }
  }

  private def dstrResolvePolyFunctionApply(qualTpeAny: Any): Option[Method] = {
    import quotes.reflect.*
    val instanceTpe: UntypedType = qualTpeAny.asInstanceOf[TypeRepr].widen
    UntypedMethod
      .unsortedMethods(instanceTpe)
      .find(method => method.name == "apply" && method.symbol.maybeOwner == Symbol.requiredClass("scala.PolyFunction"))
      .map(_.asTyped(using UntypedType.toTyped[Any](instanceTpe)))
  }

  /** Before Scala 3.10 a polymorphic lambda `[A] => (a: A) => body` is `{ final class $anon extends PolyFunction { def
    * apply[A](a: A) = body }; new $anon }`: returns the `apply`.
    */
  private def dstrPolyLambdaApply(classDefAny: Any, termAny: Any): Option[Any] = {
    import quotes.reflect.*
    val classDef = classDefAny.asInstanceOf[ClassDef]
    if !UntypedType.isPolyFunction(termAny.asInstanceOf[Term].tpe.widen) then None
    else
      classDef.body.collectFirst {
        case apply: DefDef if apply.name == "apply" && apply.leadingTypeParams.nonEmpty => apply
      }
  }

  private def dstrLambda(
      ddefAny: Any,
      originalTermAny: Any,
      outerLambdaParams: Map[Any, DestructuredExpr.Binding]
  ): DestructuredExpr = {
    import quotes.reflect.*
    val originalTerm = originalTermAny.asInstanceOf[Term]
    val outerDef = ddefAny.asInstanceOf[DefDef]
    // Since Scala 3.10 a polymorphic lambda `[A] => (a: A) => body` is a closure taking only the type parameters and
    // returning the closure taking the value parameters.
    val ddef = outerDef.rhs.map(rhs => dstrStripTypingNoise(rhs).asInstanceOf[Term]) match {
      case Some(Block(List(valueParamsDef: DefDef), _: Closure))
          if outerDef.leadingTypeParams.nonEmpty && outerDef.termParamss.isEmpty =>
        valueParamsDef
      case _ => outerDef
    }
    val typeParams = outerDef.leadingTypeParams.map { typeDef =>
      val (lower, upper) = typeDef.rhs match {
        case bounds: TypeBoundsTree => (bounds.low.tpe, bounds.hi.tpe)
        case _                      => (TypeRepr.of[Nothing], UntypedTypeParameter.upperBound(typeDef.symbol))
      }
      new DestructuredExpr.Lambda.TypeParam(
        typeDef.name,
        UntypedType.as_??(typeDef.symbol.typeRef),
        UntypedType.as_??(lower),
        UntypedType.as_??(upper)
      )
    }
    val allVds = ddef.paramss.flatMap(_.params).collect { case vd: ValDef => vd }
    val params = allVds.map { vd =>
      val tpe = UntypedType.as_??(vd.tpt.tpe)
      val param = new DestructuredExpr.Lambda.Param(vd.name, tpe, tpe)
      param.bindingSymbol = vd.symbol
      param
    }
    val isContextual = ddef.termParamss.headOption.exists(clause => clause.isGiven || clause.isImplicit)
    val newLambdaParams = outerLambdaParams ++ allVds.zip(params).map { case (vd, p) => (vd.symbol: Any) -> p }
    val body = ddef.rhs match {
      case Some(bodyTerm) => dstrImpl(bodyTerm, newLambdaParams)
      case None           =>
        new DestructuredExpr.NonDestructurable(
          dstrTpeOf(originalTerm),
          originalTerm,
          "<lambda with no body>"
        )
    }
    val lambda = new DestructuredExpr.Lambda(dstrTpeOf(originalTerm), params, body, () => originalTerm)
    lambda.contextual = isContextual
    lambda.typeParameters = typeParams
    lambda
  }

  private def dstrStripTypingNoise(termAny: Any): Any = {
    import quotes.reflect.*
    termAny.asInstanceOf[Term] match {
      case Inlined(_, Nil, inner) => dstrStripTypingNoise(inner)
      case Block(Nil, inner)      => dstrStripTypingNoise(inner)
      case Typed(inner, _)        => dstrStripTypingNoise(inner)
      case other                  => other
    }
  }

  private def dstrExtractConstant(constantAny: Any): Any = {
    import quotes.reflect.*
    constantAny.asInstanceOf[Constant] match {
      case BooleanConstant(v) => v
      case ByteConstant(v)    => v
      case ShortConstant(v)   => v
      case IntConstant(v)     => v
      case LongConstant(v)    => v
      case FloatConstant(v)   => v
      case DoubleConstant(v)  => v
      case CharConstant(v)    => v
      case StringConstant(v)  => v
      case NullConstant()     => null
      case UnitConstant()     => ()
      case _: ClassOfConstant => null
    }
  }

  private[hearth] def dstrFindReferences(
      treeAny: Any,
      bindingsBySymbol: Map[Any, DestructuredExpr.Binding]
  ): List[DestructuredExpr.Reference] = {
    import quotes.reflect.*
    val found = List.newBuilder[DestructuredExpr.Reference]
    val accumulator = new TreeAccumulator[Unit] {
      def foldTree(acc: Unit, tree: Tree)(owner: Symbol): Unit = tree match {
        case ident: Ident if bindingsBySymbol.contains(ident.symbol) =>
          found += new DestructuredExpr.Reference(bindingsBySymbol(ident.symbol), dstrPosOf(ident))
        case _ => foldOverTree(acc, tree)(owner)
      }
    }
    accumulator.foldTree((), treeAny.asInstanceOf[Tree])(Symbol.spliceOwner)
    found.result()
  }

  override protected def trySummonExprCodec[F: Type](): Option[ExprCodec[F]] = {
    import quotes.reflect.*
    val fRepr = TypeRepr.of(using Type[F].asInstanceOf[scala.quoted.Type[Any]])
    val exprCodecSym = Symbol.requiredClass("hearth.typed.Exprs.ExprCodec")
    val exprCodecF = exprCodecSym.typeRef.appliedTo(List(fRepr))
    Implicits.search(exprCodecF) match {
      case iss: ImplicitSearchSuccess =>
        Expr
          .semiEval(iss.tree.asExprOf[Any].asInstanceOf[Expr[ExprCodec[F]]])
          .toOption
          .map(_.asInstanceOf[ExprCodec[F]])
      case _ => None
    }
  }
}
