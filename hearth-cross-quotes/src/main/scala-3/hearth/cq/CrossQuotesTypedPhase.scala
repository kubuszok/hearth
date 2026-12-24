package hearth
package cq

import dotty.tools.dotc.ast.TreeMapWithImplicits
import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.ast.tpd.*
import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.core.Annotations.{ConcreteAnnotation, ConcreteBodyAnnotation}
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Decorators.*
import dotty.tools.dotc.core.Flags.*
import dotty.tools.dotc.core.Names.*
import dotty.tools.dotc.core.Phases.Phase
import dotty.tools.dotc.core.StdNames.*
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.plugins.PluginPhase
import dotty.tools.dotc.report
import dotty.tools.dotc.reporting.Diagnostic
import dotty.tools.dotc.typer.Implicits.SearchFailureType
import dotty.tools.dotc.typer.Typer
import dotty.tools.dotc.util.SourcePosition
import dotty.tools.dotc.util.Spans.Span
import java.io.File as JFile
import scala.jdk.OptionConverters.*

/** The symbol-aware ("typed") mode of Cross-Quotes on Scala 3, enabled with `-P:hearth.cross-quotes:typed=true`.
  *
  * Instead of rewriting the untyped trees that merely look like `Expr.quote`/`Expr.splice`/`Type.of`/`Type.CtorN.of`
  * before the typer (see [[CrossQuotesPhase]]), this phase runs after the typer, finds the calls whose symbol is one of
  * Hearth's `@compileTimeOnly` stubs, and replaces them with the typed trees that the typer would have produced for
  * native quotes:
  *
  * {{{
  * Expr.quote[A](body)  ~>  { given casted$T: scala.quoted.Type[T] = <Type[T] found by implicit search>.asInstanceOf
  *                            val quotes$macro$N = CrossQuotes.ctx[scala.quoted.Quotes]
  *                            '{ body }.apply(quotes$macro$N).asInstanceOf[Expr[A]] }
  * Expr.splice[A](expr) ~>  ${ (q: Quotes) ?=> CrossQuotes.nestedCtx(using q)(expr.asInstanceOf[scala.quoted.Expr[A]]) }
  * Type.of[A]           ~>  scala.quoted.Type.of[A](using quotes).asInstanceOf[Type[A]]
  * Type.CtorN.of[F]     ~>  new Type.CtorN.Bounded.Impl[Nothing, Any, ..., F]()(using scala.quoted.Type.of[...], ...)
  * }}}
  *
  * so code that only looks like Cross-Quotes (a local `object Expr { def quote ... }`) is left alone, and the
  * `scala.quoted.Type` givens are found by a real implicit search instead of being guessed from the syntax. The
  * compiler's own Staging phase checks the levels and heals the types afterwards, as for hand-written quotes.
  */
final class CrossQuotesTypedPhase(loggingEnabled: (Option[JFile], Int, Int) => Boolean, evidencesOnly: Boolean = false)
    extends PluginPhase {
  // With `typed=false` the quotes are rewritten before the typer, and this phase only materializes `Type.Ctor.Of`,
  // which that rewriting cannot do without types.
  override def phaseName: String =
    if evidencesOnly then "hearth:cross-quotes-evidences" else "hearth:cross-quotes-typed"

  // Before posttyper, so that Pickler (TASTy) and Staging see real quotes.
  override def runsAfter: Set[String] = Set("typer")
  override def runsBefore: Set[String] = Set("posttyper")

  override def allowsImplicitSearch: Boolean = true

  // A MiniPhase does not reliably call an overridden `run`, so the whole unit is rewritten here.
  override def transformUnit(tree: Tree)(using Context): Tree =
    CrossQuotesStubs.resolve match {
      case Some(stubs) =>
        val rewriter = new CrossQuotesTypedTreeMap(this, stubs, loggingEnabled, evidencesOnly)
        val result = rewriter.transform(tree)
        if rewriter.rewrittenAny then ctx.compilationUnit.needsStaging = true
        result
      case None => tree
    }
}

/** How a `Type.CtorN.of`-like stub maps its type arguments onto the `Impl` class that has the implementation. */
private enum CtorStub {
  case Plain(arity: Int, ctorModule: Symbol)
  case UpperBounded(arity: Int, ctorModule: Symbol)
  case Bounded(arity: Int, ctorModule: Symbol)
  case K1(ctorK1Module: Symbol)
}

final private class CrossQuotesStubs(
    val macroCommons: ClassSymbol,
    val exprModuleVal: Symbol,
    val typeModuleVal: Symbol,
    val exprQuote: Symbol,
    val exprSplice: Symbol,
    val typeOf: Symbol,
    val ctorOf: Map[Symbol, CtorStub],
    val ctorTraits: List[Symbol],
    val ctorMarker: Symbol,
    val ctorEvidenceOf: Symbol,
    val ignore: Symbol
)
private object CrossQuotesStubs {

  /** `None` when Hearth is not on the classpath, so there is nothing to rewrite. */
  def resolve(using Context): Option[CrossQuotesStubs] = {
    val macroCommons = getClassIfDefined("hearth.MacroCommons")
    val exprs = getClassIfDefined("hearth.typed.ExprsCrossQuotes")
    val types = getClassIfDefined("hearth.typed.TypesCrossQuotes")
    val ctors = getClassIfDefined("hearth.typed.TypeConstructors")
    val exprsModule = getClassIfDefined("hearth.typed.Exprs")
    val typesModule = getClassIfDefined("hearth.typed.Types")
    if !macroCommons.exists || !exprs.exists || !types.exists || !ctors.exists || !exprsModule.exists ||
    !typesModule.exists
    then None
    else {
      def nested(owner: Symbol, name: String): Symbol = owner.info.decl(typeName(name)).symbol
      def method(owner: Symbol, name: String): Symbol = owner.info.decl(termName(name)).symbol
      def module(owner: Symbol, name: String): Symbol = owner.info.decl(termName(name)).symbol

      val exprCrossQuotes = nested(exprs, "ExprCrossQuotes")
      val typeCrossQuotes = nested(types, "TypeCrossQuotes")
      val ctorsTrait = nested(ctors, "Ctors")

      val ctorOf = (1 to 22).flatMap { n =>
        val ctorModule = module(ctorsTrait, s"Ctor$n")
        if !ctorModule.exists then Nil
        else {
          val ctorClass = ctorModule.moduleClass
          List(
            method(ctorClass, "of") -> CtorStub.Plain(n, ctorModule),
            method(module(ctorClass, "Bounded").moduleClass, "of") -> CtorStub.Bounded(n, ctorModule),
            method(module(ctorClass, "UpperBounded").moduleClass, "of") -> CtorStub.UpperBounded(n, ctorModule)
          )
        }
      }.toMap
      val ctorTraits = nested(ctorsTrait, "CtorK1") :: (1 to 22).toList.map { n =>
        nested(module(ctorsTrait, s"Ctor$n").moduleClass, "Bounded")
      }
      val ctorK1Module = module(ctorsTrait, "CtorK1")
      val ctorK1Of =
        if ctorK1Module.exists then Map(method(ctorK1Module.moduleClass, "of") -> CtorStub.K1(ctorK1Module))
        else Map.empty

      Some(
        new CrossQuotesStubs(
          macroCommons = macroCommons.asClass,
          exprModuleVal = exprsModule.info.decl(termName("Expr")).symbol,
          typeModuleVal = typesModule.info.decl(termName("Type")).symbol,
          exprQuote = method(exprCrossQuotes, "quote"),
          exprSplice = method(exprCrossQuotes, "splice"),
          typeOf = method(typeCrossQuotes, "of"),
          ctorOf = (ctorOf ++ ctorK1Of).filter(_._1.exists),
          ctorTraits = ctorTraits.filter(_.exists),
          ctorMarker = nested(ctorsTrait, "Ctor"),
          ctorEvidenceOf = module(ctorsTrait, "Ctor") match {
            case ctorModule if ctorModule.exists =>
              module(ctorModule.moduleClass, "Of") match {
                case ofModule if ofModule.exists => method(ofModule.moduleClass, "materialize")
                case _                           => NoSymbol
              }
            case _ => NoSymbol
          },
          ignore = getPackageClassIfDefined("hearth.fp").info.decl(termName("package")).symbol match {
            case packageObject if packageObject.exists => packageObject.moduleClass.info.decl(termName("ignore")).symbol
            case _                                     => NoSymbol
          }
        )
      )
    }
  }
}

final private class CrossQuotesTypedTreeMap(
    phase: Phase,
    stubs: CrossQuotesStubs,
    loggingEnabled: (Option[JFile], Int, Int) => Boolean,
    evidencesOnly: Boolean
) extends TreeMapWithImplicits {

  var rewrittenAny: Boolean = false

  private var counter = 0
  // The quotation level relative to the code being compiled (`Expr.quote` +1, `Expr.splice` -1).
  private var level = 0
  // Parameters of the enclosing splices' closures, innermost first: a quote inside a splice has to use its `Quotes`.
  private var spliceQuotes = List.empty[Symbol]
  // Definitions inside the enclosing quotes - Staging handles references to them natively.
  private var quotedDefinitions = Set.empty[Symbol]
  // Implicit vals/defs whose own definition is being transformed: summoning one of them in its own RHS would read
  // the value being initialized (null, or an infinite loop).
  private var definedImplicits = Set.empty[Symbol]
  // Types that the enclosing rewritten calls already give a `scala.quoted.Type` to. A nested quote has to be healed
  // with the same tag: a tag of its own, defined inside the splice, would be out of scope when the enclosing quote is
  // pickled.
  private var enclosingTagged = List.empty[Type]
  // Local implicit `Type`s already referenced by a rewritten call (see `localTypeImplicitsReferences`).
  private var referencedTypeImplicits = Set.empty[Symbol]

  private def log(message: => String, src: SourcePosition)(using Context): Unit =
    if loggingEnabled(src.source.jfile.toScala, src.startLine + 1, src.startColumn + 1) then ctx.reporter.report(
      new Diagnostic.Info(message, src)
    )

  extension (sym: Symbol) private def isOwnedByMacroCommons(using Context): Boolean =
    sym.owner.isClass && stubs.macroCommons.derivesFrom(sym.owner)

  // `AnyK1`/`AnyK2` stand for constructors found while the macro runs (`Type.decompose1`), so inside a quote they are
  // healed with their `Type.CtorN` like abstract types, instead of being references to the macro's own classes.
  extension (sym: Symbol) private def isConstructorLabel(using Context): Boolean =
    sym.isClass && sym.isOwnedByMacroCommons && (sym.name == typeName("AnyK1") || sym.name == typeName("AnyK2"))

  override def transform(tree: Tree)(using Context): Tree =
    if evidencesOnly then transformEvidencesOnly(tree) else transformAll(tree)

  // The untyped rewriting turns only the evidences it recognises by name (`Type.CtorN`, `Type.CtorK1`) into givens,
  // before the typer. The native quotes it makes are healed by Staging, after this phase, so the type constructors
  // they need without such a given get one here, from the other evidences in scope - the same rule as the typed mode.
  private def transformEvidencesOnly(tree: Tree)(using Context): Tree = tree match {
    case TypeApply(fn, List(tpt)) if stubs.ctorEvidenceOf.exists && fn.symbol == stubs.ctorEvidenceOf =>
      logged(tree, "Type.Ctor.Of")(rewriteCtorEvidenceOf(tree, fn, tpt.tpe))
    case app @ Apply(Select(quote: Quote, apply), List(_)) if apply == nme.apply =>
      withEvidencesOfFreeConstructors(app, List(quote.body), Nil)
    case app @ Apply(TypeApply(fn, List(tpt)), List(_)) if fn.symbol == defn.QuotedTypeModule_of =>
      withEvidencesOfFreeConstructors(app, Nil, List(tpt.tpe))
    case definition: ValOrDefDef if definition.symbol.isOneOf(GivenOrImplicit) =>
      val saved = definedImplicits
      definedImplicits = saved + definition.symbol
      try super.transform(definition)
      finally definedImplicits = saved
    case _ => super.transform(tree)
  }

  private def transformAll(tree: Tree)(using Context): Tree = tree match {
    case Apply(TypeApply(fn, _), List(body)) if fn.symbol == stubs.exprQuote =>
      logged(tree, "Expr.quote")(rewriteQuote(tree, fn, body))
    case Apply(TypeApply(fn, List(tpt)), List(expr)) if fn.symbol == stubs.exprSplice =>
      logged(tree, "Expr.splice")(rewriteSplice(tree, fn, tpt.tpe, expr))
    case TypeApply(fn, List(tpt)) if fn.symbol == stubs.typeOf =>
      logged(tree, "Type.of")(rewriteTypeOf(tree, fn, tpt.tpe))
    case TypeApply(fn, List(tpt)) if stubs.ctorEvidenceOf.exists && fn.symbol == stubs.ctorEvidenceOf =>
      logged(tree, "Type.Ctor.Of")(rewriteCtorEvidenceOf(tree, fn, tpt.tpe))
    case TypeApply(fn, targs) if stubs.ctorOf.contains(fn.symbol) =>
      logged(tree, "Type.Ctor.of")(
        rewriteCtorOf(tree, fn, stubs.ctorOf(fn.symbol), targs.map(_.tpe))
      )
    case definition: ValOrDefDef if definition.symbol.isOneOf(GivenOrImplicit) =>
      val saved = definedImplicits
      definedImplicits = saved + definition.symbol
      try transformDefinition(definition)
      finally definedImplicits = saved
    case definition: DefDef =>
      transformDefinition(definition)
    case _ =>
      super.transform(tree)
  }

  private def transformDefinition(definition: ValOrDefDef)(using Context): Tree = {
    val result = super.transform(definition)
    val sym = definition.symbol
    // Calls of an inline method are expanded from the body the typer stored in an annotation, not from the `rhs`.
    if sym.isInlineMethod then sym.getAnnotation(defn.BodyAnnot).foreach { annotation =>
      val body = annotation.tree
      val newBody = inContext(ctx.withOwner(sym))(transform(body))
      if newBody ne body then sym.updateAnnotation(new ConcreteBodyAnnotation(newBody))
    }
    result
  }

  private def logged(tree: Tree, name: String)(result: Tree)(using Context): Tree = {
    rewrittenAny = true
    log(
      s"""Cross-quotes $name expansion:
         |From: ${tree.show}
         |To: ${result.show}""".stripMargin,
      tree.sourcePos
    )
    result
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Rewrites
  // ---------------------------------------------------------------------------------------------------------------

  private def rewriteQuote(app: Tree, fn: Tree, body: Tree)(using Context): Tree = {
    val commons = commonsOf(fn, app)
    val definedInBody = body.filterSubTrees(_.isDef).map(_.symbol).toSet
    val outerDefinitions = quotedDefinitions
    val outerTagged = enclosingTagged
    val freeTypes = collectFreeTypes(List(body), Nil, outerDefinitions ++ definedInBody)
    level += 1
    quotedDefinitions = outerDefinitions ++ definedInBody
    enclosingTagged = outerTagged ++ freeTypes
    val newBody =
      try transform(body)
      finally {
        level -= 1
        quotedDefinitions = outerDefinitions
        enclosingTagged = outerTagged
      }
    // Like the typer infers `T` of a native `'{ body }`: the widened type of the body, not the (maybe wider) expected
    // type - an anonymous class overriding `def a: Option[T]` needs the body to stay `Option[String]`, not `Any`.
    // An ascription instead of `withBodyType` would make a `TypeTree` that Staging may heal into an applied type, which
    // the quote unpickler then cannot read back as a path.
    val quotedType = newBody.tpe.widen
    withTagsAndQuotes(commons, freeTypes, app.span) { quotes =>
      untpd.Quote(newBody, Nil).withBodyType(quotedType).select(nme.apply).appliedTo(quotes).cast(app.tpe)
    }
  }

  /** A native quote (or `scala.quoted.Type.of`) made by the untyped rewriting, preceded by the `scala.quoted.Type`
    * givens of the type constructors it uses that have no given yet (and of the `AnyK1`/`AnyK2` labels) but a type
    * constructor evidence in scope.
    */
  private def withEvidencesOfFreeConstructors(app: Tree, bodies: List[Tree], types: List[Type])(using
      Context
  ): Tree = {
    val commons = enclosingMacroCommons
    val definedInBodies = bodies.flatMap(_.filterSubTrees(_.isDef).map(_.symbol)).toSet
    val outerDefinitions = quotedDefinitions
    val outerTagged = enclosingTagged
    val freeConstructors =
      if !commons.exists then Nil
      else
        collectFreeTypes(bodies, types, outerDefinitions ++ definedInBodies).filter { tpe =>
          // With the given that the untyped rewriting makes from a `Type.Ctor2[AnyK2]`, Staging keeps the label class
          // in the quote instead of the constructor, so a label always gets a given of its own (an inner one, so it wins).
          tpe.typeSymbol.isConstructorLabel || (tpe.typeParams.nonEmpty && !hasQuotedTypeGiven(tpe, app.span))
        }
    quotedDefinitions = outerDefinitions ++ definedInBodies
    enclosingTagged = outerTagged ++ freeConstructors
    val transformed =
      try super.transform(app)
      finally {
        quotedDefinitions = outerDefinitions
        enclosingTagged = outerTagged
      }
    if freeConstructors.isEmpty then transformed
    else {
      counter += 1
      val tags = freeConstructors.flatMap(typeTag(commons, _, app.span))
      if tags.isEmpty then transformed
      else logged(app, "type constructor evidences")(Block(tags, transformed).withSpan(app.span))
    }
  }

  // Without a given, the implicit search synthesizes a `scala.quoted.Type.of[T]`, which Staging then cannot heal.
  private def hasQuotedTypeGiven(tpe: Type, span: Span)(using Context): Boolean =
    summonEvidence(defn.QuotedTypeClass.typeRef.appliedTo(tpe), span).exists {
      case Apply(TypeApply(fn, _), _) => fn.symbol != defn.QuotedTypeModule_of
      case _                          => true
    }

  /** `this` of the innermost enclosing class that is (or has the self-type of) a `MacroCommons`. */
  private def enclosingMacroCommons(using Context): Type =
    ctx.owner.ownersIterator
      .collectFirst {
        case cls if cls.isClass && cls.thisType <:< stubs.macroCommons.typeRef => cls.thisType
      }
      .getOrElse(NoType)

  private def rewriteSplice(app: Tree, fn: Tree, tpe: Type, expr: Tree)(using Context): Tree =
    if level <= 0 then {
      report.error("Expr.splice can only be used inside Expr.quote", app.srcPos)
      super.transform(app)
    } else {
      val commons = commonsOf(fn, app)
      val quotedExpr = defn.QuotedExprClass.typeRef.appliedTo(tpe)
      val closureType =
        ContextualMethodType(List(termName("quotes")))(_ => List(defn.QuotesClass.typeRef), _ => quotedExpr)
      val closure = Lambda(
        closureType,
        params => {
          val quotes = params.head.symbol
          val outerSpliceQuotes = spliceQuotes
          level -= 1
          spliceQuotes = quotes :: outerSpliceQuotes
          val newExpr =
            try transform(expr)
            finally {
              level += 1
              spliceQuotes = outerSpliceQuotes
            }
          crossQuotes(commons)
            .select(termName("nestedCtx"))
            .appliedToType(quotedExpr)
            .appliedTo(ref(quotes))
            .appliedTo(newExpr.cast(quotedExpr))
        }
      )
      tpd.Splice(closure, tpe).withSpan(app.span)
    }

  private def rewriteTypeOf(app: Tree, fn: Tree, tpe: Type)(using Context): Tree = {
    val commons = commonsOf(fn, app)
    val freeTypes = collectFreeTypes(Nil, List(tpe), quotedDefinitions)
    withTagsAndQuotes(commons, freeTypes, app.span) { quotes =>
      quotedTypeOf(tpe, quotes).cast(app.tpe)
    }
  }

  private def rewriteCtorOf(app: Tree, fn: Tree, stub: CtorStub, targs: List[Type])(using Context): Tree = {
    val commons = commonsOf(fn, app)
    val ctorRef = fn.tpe.asInstanceOf[TermRef].prefix
    def ctorModuleRef(ctorModule: Symbol): Type = {
      // `Bounded.of`/`UpperBounded.of` are selected from a module nested in the `CtorN` module.
      def loop(tp: Type): Type = tp match {
        case ref: TermRef if ref.symbol == ctorModule         => ref
        case tt: ThisType if tt.cls == ctorModule.moduleClass => tt
        case ref: TermRef                                     => loop(ref.prefix)
        case _                                                => NoType
      }
      loop(ctorRef)
    }
    def boundedImplOf(ctorModule: Symbol): Type = {
      val bounded = ctorModule.moduleClass.info.decl(termName("Bounded")).symbol
      val implClass = bounded.moduleClass.info.decl(typeName("Impl")).symbol
      ctorModuleRef(ctorModule).select(bounded).select(implClass)
    }
    val nothing = defn.NothingType
    val any = defn.AnyType
    val (implType, implTargs) = stub match {
      case CtorStub.Plain(arity, ctorModule) =>
        boundedImplOf(ctorModule) -> (List.fill(arity)(List(nothing, any)).flatten :+ targs.last)
      case CtorStub.UpperBounded(_, ctorModule) =>
        boundedImplOf(ctorModule) -> (targs.init.flatMap(upper => List(nothing, upper)) :+ targs.last)
      case CtorStub.Bounded(_, ctorModule) =>
        boundedImplOf(ctorModule) -> targs
      case CtorStub.K1(ctorK1Module) =>
        val implClass = ctorK1Module.moduleClass.info.decl(typeName("Impl")).symbol
        ctorModuleRef(ctorK1Module).select(implClass) -> targs
    }
    val freeTypes = collectFreeTypes(Nil, implTargs, quotedDefinitions)
    withTagsAndQuotes(commons, freeTypes, app.span) { quotes =>
      val constructor = implType.typeSymbol.primaryConstructor
      val newImpl = New(implType).select(implType.select(constructor).asInstanceOf[TermRef]).appliedToTypes(implTargs)
      // The `Impl` takes `scala.quoted.Type` evidences of all its type arguments (in a `using` clause after `()`).
      def applyEvidences(fun: Tree): Tree = fun.tpe.widen match {
        case mt: MethodType =>
          applyEvidences(fun.appliedToArgs(mt.paramInfos.map { paramType =>
            paramType.baseType(defn.QuotedTypeClass).argInfos match {
              case List(evidenceOf) => quotedTypeOf(evidenceOf, quotes)
              case _                =>
                report.error(s"Unexpected parameter of ${implType.show}: ${paramType.show}", app.srcPos)
                EmptyTree
            }
          }))
        case _ => fun
      }
      applyEvidences(newImpl).cast(app.tpe)
    }
  }

  /** `Type.Ctor.Of.materialize[C]` (summoned for `Type.Ctor.Of[C]`) ~> `Type.Ctor.Of.fromQuoted[C](Type.of[HKT])`,
    * where `HKT` is the last type argument of the evidence type `C`.
    */
  private def rewriteCtorEvidenceOf(app: Tree, fn: Tree, evidence: Type)(using Context): Tree = {
    val shown = evidence.show
    def fail(reason: String): Tree = {
      report.error(s"Type.Ctor.Of[$shown]: $reason", app.srcPos)
      app
    }
    val lastTypeArgument = evidence.dealias match {
      case AppliedType(_, args) => args.lastOption
      case _                    => None
    }
    if !evidence.classSymbols.exists(isCtorEvidenceClass) then fail(
      s"$shown does not extend Type.Ctor, so it is not a type constructor evidence"
    )
    else
      lastTypeArgument match {
        case None =>
          fail(
            s"$shown has no type arguments, while by convention the constructor is the last type argument of a Type.Ctor"
          )
        case Some(hkt) if hkt.typeParams.isEmpty =>
          fail(
            s"the last type argument of $shown (${hkt.show}) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor"
          )
        case Some(hkt) if {
              val sym = hkt.typeSymbol
              sym.isAbstractOrParamType && sym.is(Param) && sym.owner.is(Method) &&
              typeTag(commonsOf(fn, app), hkt, app.span).isEmpty
            } =>
          val sym = hkt.typeSymbol
          fail(
            s"`${sym.name.show}` is a type parameter of `${sym.owner.name.show}`, so the type constructor it stands for is unknown here - take its evidence as an implicit parameter of `${sym.owner.name.show}` instead"
          )
        case Some(hkt) =>
          val commons = commonsOf(fn, app)
          val freeTypes = collectFreeTypes(Nil, List(hkt), quotedDefinitions)
          withTagsAndQuotes(commons, freeTypes, app.span) { quotes =>
            fn match {
              case Select(ofModule, _) =>
                ofModule.select(termName("fromQuoted")).appliedToType(evidence).appliedTo(quotedTypeOf(hkt, quotes))
              case _ =>
                report.error(s"Type.Ctor.Of[$shown]: unexpected tree of the implicit: ${fn.show}", app.srcPos)
                EmptyTree
            }
          }
      }
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Quotes and Type tags
  // ---------------------------------------------------------------------------------------------------------------

  /** The `MacroCommons` instance (`this` of the macro bundle, usually) whose `Expr`/`Type` the stub was selected from.
    */
  private def commonsOf(fn: Tree, app: Tree)(using Context): Type = {
    def isModuleVal(sym: Symbol) = sym.exists && (sym == stubs.exprModuleVal || sym == stubs.typeModuleVal ||
      sym.allOverriddenSymbols.exists(overridden =>
        overridden == stubs.exprModuleVal || overridden == stubs.typeModuleVal
      ))
    def loop(tp: Type): Type = tp match {
      case ref: TermRef if isModuleVal(ref.symbol)                         => ref.prefix
      case ref: TermRef                                                    => loop(ref.prefix)
      case tt: ThisType if isModuleVal(tt.cls.sourceModule)                => tt.cls.owner.thisType
      case tt: ThisType if tt.cls.is(ModuleClass) && !tt.cls.isStaticOwner => loop(tt.cls.owner.thisType)
      case _                                                               => NoType
    }
    val found = fn.tpe match {
      case ref: TermRef => loop(ref.prefix)
      case _            => NoType
    }
    if !found.exists then report.error("Cross-quotes could not find the MacroCommons instance of this call", app.srcPos)
    found
  }

  private def crossQuotes(commons: Type)(using Context): Tree =
    ref(commons.select(termName("CrossQuotes")).asInstanceOf[TermRef])

  private def quotedTypeOf(tpe: Type, quotes: Tree)(using Context): Tree =
    ref(defn.QuotedTypeModule_of.termRef).appliedToType(tpe).appliedTo(quotes)

  /** Wraps `build` in a block that defines the `scala.quoted.Type` givens Staging needs to heal `freeTypes`, and the
    * `Quotes` to quote with (the enclosing splice's own, or the current Cross-Quotes context).
    */
  private def withTagsAndQuotes(commons: Type, freeTypes: List[Type], span: Span)(build: Tree => Tree)(using
      Context
  ): Tree =
    if !commons.exists then EmptyTree
    else {
      counter += 1
      val tags = freeTypes.flatMap(typeTag(commons, _, span))
      val (quotesDefs, quotesRef) = spliceQuotes match {
        case quotes :: _ => (Nil, ref(quotes))
        case Nil         =>
          val quotes = newSymbol(
            ctx.owner,
            termName(s"quotes$$macro$$$counter"),
            Synthetic,
            defn.QuotesClass.typeRef,
            coord = span
          )
          val value = crossQuotes(commons).select(termName("ctx")).appliedToType(defn.QuotesClass.typeRef)
          (List(ValDef(quotes.asTerm, value)), ref(quotes))
      }
      val result = build(quotesRef)
      val stats = tags ++ localTypeImplicitsReferences(span) ++ quotesDefs
      if stats.isEmpty then result.withSpan(span) else Block(stats, result).withSpan(span)
    }

  /** `hearth.fp.ignore(...)` of the local implicit `Type`/`Type.CtorN` values visible here.
    *
    * The untyped rewriting gives every quote a `given` for each implicit `Type` in scope, so such values (often written
    * only for Scala 2, e.g. `implicit val IntType: Type[Int] = Type.of[Int]`) count as used. Here concrete types are
    * quoted without them, so without these references the same code would fail on `-Wunused:locals`.
    */
  private def localTypeImplicitsReferences(span: Span)(using Context): List[Tree] =
    if !stubs.ignore.exists then Nil
    else {
      def isTypeEvidence(tpe: Type): Boolean = {
        val widened = tpe.widen
        val sym = widened.typeSymbol
        // `Type#derivesFrom` got a defaulted parameter in Scala 3.9, so it is not called directly.
        def derivesFromEvidence = widened.classSymbols.exists { cls =>
          cls.derivesFrom(defn.QuotedTypeClass) || isCtorEvidenceClass(cls)
        }
        (sym.name == typeName("Type") && sym.isOwnedByMacroCommons) || derivesFromEvidence
      }
      val visible = ctx.outersIterator
        .map(_.scope)
        .filter(_ != null)
        .distinct
        .flatMap(_.toList)
        .filter { sym =>
          sym.isTerm && sym.isOneOf(GivenOrImplicit) && !sym.is(Param) && sym.owner.isTerm &&
          !sym.info.isInstanceOf[MethodOrPoly] &&
          !definedImplicits(sym) && !referencedTypeImplicits(sym) && !quotedDefinitions(sym) &&
          sym.span.exists && sym.span.end <= span.start && isTypeEvidence(sym.info.finalResultType)
        }
        .toList
      if visible.isEmpty then Nil
      else {
        referencedTypeImplicits ++= visible
        visible.foreach(exemptFromUnusedWarnings)
        List(ref(stubs.ignore).appliedTo(repeated(visible.map(ref(_)), TypeTree(defn.AnyType))))
      }
    }

  /** Marks `sym` as `@scala.annotation.unused`.
    *
    * `-Wunused` starts collecting references right after the typer, before this phase adds its own, and references from
    * the generated `ignore(...)` are not always counted (e.g. not with coverage instrumentation enabled). The
    * annotation is checked when the warning is reported, so it works whatever the order of phases.
    */
  private def exemptFromUnusedWarnings(sym: Symbol)(using Context): Unit = {
    val unusedAnnotation = getClassIfDefined("scala.annotation.unused")
    // `Annotation.apply` returns a different type since Scala 3.9, so a plugin built on 3.3 calls the constructor.
    if unusedAnnotation.isClass && !sym.hasAnnotation(unusedAnnotation) then sym.addAnnotation(
      new ConcreteAnnotation(New(unusedAnnotation.typeRef, List(Literal(Constant("")))))
    )
  }

  // `Type.CtorN`, `Type.CtorK1` and the constructors of other kinds defined by users all extend `Type.Ctor`.
  private def isCtorEvidenceClass(cls: Symbol)(using Context): Boolean =
    if stubs.ctorMarker.exists then cls.derivesFrom(stubs.ctorMarker) else stubs.ctorTraits.exists(cls.derivesFrom)

  /** The constructor of a type constructor evidence: by convention the last type argument of its type. */
  private def ctorOfEvidence(evidence: Type)(using Context): Option[Type] =
    if !evidence.classSymbols.exists(isCtorEvidenceClass) then None
    else
      evidence.dealias match {
        case AppliedType(_, args) => args.lastOption
        case _                    => None
      }

  /** An implicit value in scope that is an evidence of a type constructor (see `ctorOfEvidence`). */
  final private case class CtorEvidenceRef(ref: TermRef, name: String, builtIn: Boolean)

  /** The evidences of the type constructor `tpe` visible here (implicit values and parameters of enclosing methods and
    * classes, imported implicits), without the ones shadowed by an inner implicit of the same name, the one being
    * defined and the ones defined after `span`. `builtInType` is the built-in evidence type (`Type.CtorN[tpe]`) if
    * there is one for the kind of `tpe`.
    */
  private def ctorEvidencesInScope(tpe: Type, builtInType: Type, span: Span)(using Context): List[CtorEvidenceRef] = {
    val found = scala.collection.mutable.ListBuffer.empty[CtorEvidenceRef]
    val seenNames = scala.collection.mutable.Set.empty[String]
    var implicits = ctx.implicits
    while implicits != null do {
      val level = implicits.refs.map(implicitRef => implicitRef.implicitName.show -> implicitRef.underlyingRef)
      level.foreach { case (name, ref) =>
        val sym = ref.symbol
        val evidence = ref.widen.finalResultType
        if !seenNames(name) && !ref.underlying.isInstanceOf[MethodOrPoly] && !definedImplicits(sym) &&
        !isForwardReference(sym, span) && !found.exists(_.ref.symbol == sym) &&
        ctorOfEvidence(evidence).exists(_ =:= tpe)
        then found += CtorEvidenceRef(ref, name, builtInType.exists && evidence =:= builtInType)
      }
      seenNames ++= level.map(_._1)
      implicits = implicits.outerImplicits
    }
    found.toList
  }

  private def isForwardReference(sym: Symbol, span: Span)(using Context): Boolean =
    sym.exists && sym.owner.isTerm && !sym.isOneOf(Method | Param | Lazy) && sym.span.exists &&
      sym.span.start > span.start

  /** The evidence of the type constructor `tpe` that a quote uses: the only built-in one (`Type.CtorN[tpe]`,
    * `Type.CtorK1[tpe]`) in scope, otherwise the only one; several of them are reported as ambiguous. Without any in
    * scope, the built-in one is summoned (from an implicit def or the implicit scope).
    */
  private def ctorEvidence(tpe: Type, builtInType: Type, span: Span)(using Context): Option[Tree] = {
    val inScope = ctorEvidencesInScope(tpe, builtInType, span)
    val builtIns = inScope.filter(_.builtIn)
    def ambiguous(evidences: List[CtorEvidenceRef]): Option[Tree] = {
      val name = tpe.typeSymbol.name.show
      report.error(
        s"Cross-Quotes: several type constructor evidences of $name are in implicit scope (${evidences.map(_.name).sorted.mkString(", ")}), so it is ambiguous which constructor $name stands for - keep only one of them",
        ctx.source.atSpan(span)
      )
      None
    }
    if builtIns.size == 1 then Some(ref(builtIns.head.ref))
    else if builtIns.size > 1 then ambiguous(builtIns)
    else if inScope.size == 1 then Some(ref(inScope.head.ref))
    else if inScope.size > 1 then ambiguous(inScope)
    else if builtInType.exists then summonEvidence(builtInType, span)
    else None
  }

  /** `given casted$T: scala.quoted.Type[T] = <Hearth evidence of T>`, if there is one in the implicit scope. */
  private def typeTag(commons: Type, tpe: Type, span: Span)(using Context): Option[Tree] = {
    val quotedType = defn.QuotedTypeClass.typeRef.appliedTo(tpe)
    val typeModule = commons.select(termName("Type"))
    val hkParams = tpe.typeParams
    val (evidenceType, isHigherKinded) =
      if hkParams.isEmpty then (commons.select(typeName("Type")).appliedTo(tpe), false)
      else if hkParams.size <= 22 && hkParams.forall(_.paramInfo.hiBound.typeParams.isEmpty) then (
        typeModule.select(typeName(s"Ctor${hkParams.size}")).appliedTo(tpe),
        true
      )
      else if hkParams.size == 1 && hkParams.head.paramInfo.hiBound.typeParams.forall(
        _.paramInfo.hiBound.typeParams.isEmpty
      ) then (typeModule.select(typeName("CtorK1")).appliedTo(tpe), true)
      else (NoType, true)
    val evidence =
      if !isHigherKinded then summonEvidence(evidenceType, span)
      else ctorEvidence(tpe, evidenceType, span)
    evidence.flatMap { found =>
      // In a Scala 3-only bundle `Type` is `scala.quoted.Type`, and Staging finds the evidence on its own.
      if found.tpe <:< quotedType then None
      else {
        val value =
          if isHigherKinded then crossQuotes(commons)
            .select(termName("untypedToQuotedType"))
            .appliedTo(found.select(termName("asUntyped")))
            .cast(quotedType)
          else found.cast(quotedType)
        val name = tpe.typeSymbol.name.show.filter(_.isLetterOrDigit)
        val tag =
          newSymbol(ctx.owner, termName(s"casted$name$$$counter"), Given | Synthetic, quotedType, coord = span)
        exemptFromUnusedWarnings(tag)
        Some(ValDef(tag.asTerm, value))
      }
    }
  }

  private def summonEvidence(evidenceType: Type, span: Span)(using Context): Option[Tree] = {
    // MiniPhase transforms run with `ctx.phase` set to the next phase, where implicit search is no longer allowed.
    val found = atPhase(phase)(CrossQuotesTypedCompat.inferImplicitArg(evidenceType, span, definedImplicits))
    if found.tpe.isInstanceOf[SearchFailureType] then None
    else if found.existsSubTree(t => definedImplicits.contains(t.symbol) || isForwardReference(t.symbol, span))
    then None
    else Some(found)
  }

  /** Abstract types and type parameters used in `trees`/`types` (outside of their splices) that Staging will have to
    * heal with a `scala.quoted.Type` given.
    */
  private def collectFreeTypes(trees: List[Tree], types: List[Type], excluded: Set[Symbol])(using
      Context
  ): List[Type] = {
    val found = scala.collection.mutable.ListBuffer.empty[Type]
    val collector = new TypeTraverser {
      def traverse(tp: Type): Unit = tp match {
        case ref: TypeRef =>
          val sym = ref.symbol
          if sym.isConstructorLabel then {
            if !found.exists(_ =:= ref) && !enclosingTagged.exists(_ =:= ref) then found += ref
            traverseChildren(ref)
          } else if sym.isClass || sym == defn.QuotedType_splice then traverseChildren(ref)
          else
            ref.info match {
              case TypeAlias(alias) => traverse(alias)
              case _                =>
                if sym.isAbstractOrParamType && !excluded(sym) && !sym.isOwnedByMacroCommons &&
                !found.exists(_ =:= ref) && !enclosingTagged.exists(_ =:= ref)
                then found += ref
                traverseChildren(ref)
            }
        case _ => traverseChildren(tp)
      }
    }
    def loop(tree: Tree): Unit = tree match {
      case splice: Splice                                                      => collector.traverse(splice.tpe)
      case Apply(TypeApply(fn, List(tpt)), _) if fn.symbol == stubs.exprSplice => collector.traverse(tpt.tpe)
      case _                                                                   =>
        if tree.hasType then collector.traverse(tree.tpe)
        tree.productIterator.foreach {
          case sub: Tree     => loop(sub)
          case subs: List[?] =>
            subs.foreach {
              case sub: Tree     => loop(sub)
              case subs: List[?] => subs.foreach { case sub: Tree => loop(sub); case _ => }
              case _             =>
            }
          case _ =>
        }
    }
    trees.foreach(loop)
    types.foreach(collector.traverse)
    found.toList
  }
}

private object CrossQuotesTypedCompat {

  // Scala 3.9 added an `ignored: Set[Symbol]` parameter, so a direct call compiled against 3.3 fails on later
  // compilers - using reflection to keep one plugin jar for all of them.
  private lazy val inferImplicitArgMethod: java.lang.reflect.Method =
    classOf[Typer].getMethods.find(m => m.getName == "inferImplicitArg").get

  def inferImplicitArg(formal: Type, span: Span, ignored: Set[Symbol])(using ctx: Context): Tree = {
    val method = inferImplicitArgMethod
    val args: Seq[AnyRef] =
      if method.getParameterCount == 4 then Seq(formal, java.lang.Long.valueOf(span.coords), ignored, ctx)
      else Seq(formal, java.lang.Long.valueOf(span.coords), ctx)
    method.invoke(ctx.typer, args*).asInstanceOf[Tree]
  }
}
