package hearth
package cq

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.ast.untpd.*
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Names.*
import dotty.tools.dotc.core.StdNames.nme
import dotty.tools.dotc.parsing.Parser
import dotty.tools.dotc.plugins.PluginPhase
import dotty.tools.dotc.report
import dotty.tools.dotc.reporting.Diagnostic
import dotty.tools.dotc.util.SourcePosition
import dotty.tools.dotc.util.Spans.Span
import java.io.File as JFile
import scala.jdk.OptionConverters.*

/** Generates the macro implementations of entry points written as `MacroAdapters.forward[Bundle]("method")` in
  * objects/classes/traits annotated with `@MacroAdapters` (the Scala 3 counterpart of the Scala 2 macro annotation).
  *
  * {{{
  * @MacroAdapters object Api {
  *   inline def derived[A](prefix: String): Show[A] = MacroAdapters.forward[ShowMacros]("deriveShow")
  * }
  * }}}
  *
  * becomes
  *
  * {{{
  * @MacroAdapters object Api {
  *   inline def derived[A](prefix: String): Show[A] = ${ derived$macroAdapter[A]('prefix) }
  *   private def derived$macroAdapter[A](prefix: scala.quoted.Expr[String])(using
  *       A$macroAdapterType: scala.quoted.Type[A], quotes$macroAdapter: scala.quoted.Quotes
  *   ): scala.quoted.Expr[Show[A]] = {
  *     val bundle$macroAdapter = new ShowMacros(quotes$macroAdapter)
  *     bundle$macroAdapter.deriveShow[A](prefix)
  *   }
  * }
  * }}}
  *
  * It runs before the typer, so the generated implementation is type-checked like hand-written code: a wrong method
  * name, arity or argument type is reported when the macro library is compiled. It runs in both the typed and the
  * untyped Cross-Quotes modes, and the code it generates uses native quotes only.
  */
final class MacroAdaptersPhase(loggingEnabled: (Option[JFile], Int, Int) => Boolean) extends PluginPhase {
  override def runsAfter: Set[String] = Set(Parser.name)
  override def runsBefore: Set[String] = Set("typer")
  override def phaseName: String = "hearth:macro-adapters"

  override def changesMembers: Boolean = true

  override def run(using Context): Unit = {
    val unit = ctx.compilationUnit
    // Most files never mention the annotation, and checking the text is much cheaper than traversing the tree.
    if new String(unit.source.content).contains(MacroAdaptersTreeMap.annotationName) then {
      val treeMap = new MacroAdaptersTreeMap(loggingEnabled)
      unit.untpdTree = treeMap.transform(unit.untpdTree)
      treeMap.reportStrayMarkers(unit.untpdTree)
    }
    super.run
  }
}

private object MacroAdaptersTreeMap {
  val annotationName = "MacroAdapters"
  val markerName = "forward"
}

final private class MacroAdaptersTreeMap(loggingEnabled: (Option[JFile], Int, Int) => Boolean)(using Context)
    extends UntypedTreeMap {
  import MacroAdaptersTreeMap.*

  private def log(message: => String, src: SourcePosition): Unit =
    if loggingEnabled(src.source.jfile.toScala, src.startLine + 1, src.startColumn + 1) then ctx.reporter.report(
      new Diagnostic.Info(message, src)
    )

  // Entry points that `generate` already reported problems for.
  private val alreadyReported = scala.collection.mutable.Set.empty[DefDef]

  private def error(message: String, tree: Tree): Unit = report.error(s"@MacroAdapters: $message", tree.srcPos)

  private object Marker {
    def unapply(tree: Tree): Option[(Tree, Tree)] = tree match {
      // `whitebox = ...` only matters on Scala 2: on Scala 3 a `transparent inline def` is what makes a macro whitebox.
      case Apply(TypeApply(Select(qualifier, name), List(bundle)), method :: (Nil | List(_)))
          if name.toString == markerName && isAnnotationName(qualifier) =>
        Some((bundle, method))
      case Parens(inner)     => unapply(inner)
      case Block(Nil, inner) => unapply(inner)
      case _                 => None
    }
  }

  private def whiteboxArgument(tree: Tree): Option[Tree] = tree match {
    case Apply(_, List(_, whitebox)) => Some(whitebox)
    case Parens(inner)               => whiteboxArgument(inner)
    case Block(Nil, inner)           => whiteboxArgument(inner)
    case _                           => None
  }

  private def isBooleanLiteral(tree: Tree): Boolean = tree match {
    case Literal(Constant(_: Boolean)) => true
    case NamedArg(name, value)         => name.toString == "whitebox" && isBooleanLiteral(value)
    case _                             => false
  }

  private def isAnnotationName(tree: Tree): Boolean = tree match {
    case Ident(name)     => name.toString == annotationName
    case Select(_, name) => name.toString == annotationName
    case _               => false
  }

  private def isAnnotation(annotation: Tree): Boolean = annotation match {
    case Apply(fun, _)                                     => isAnnotation(fun)
    case Select(New(tpt), name) if name == nme.CONSTRUCTOR => isAnnotationName(tpt)
    case New(tpt)                                          => isAnnotationName(tpt)
    case _                                                 => false
  }

  private def isHolder(tree: Tree): Boolean = tree match {
    case module: ModuleDef              => module.mods.annotations.exists(isAnnotation)
    case cls: TypeDef if cls.isClassDef => cls.mods.annotations.exists(isAnnotation)
    case _                              => false
  }

  override def transform(tree: Tree)(using Context): Tree = tree match {
    case pkg: PackageDef => cpy.PackageDef(pkg)(pkg.pid, transformStats(pkg.stats.map(transform(_))))
    case tpl: Template   => cpy.Template(tpl)(body = transformStats(tpl.body.map(transform(_))))
    case _               => super.transform(tree)
  }

  /** Rewrites the holders among `stats`; a class/trait keeps the implementations in its companion object, because macro
    * implementations have to be static.
    */
  private def transformStats(stats: List[Tree]): List[Tree] =
    if !stats.exists(isHolder) then stats
    else {
      val companionImpls = scala.collection.mutable.LinkedHashMap.empty[TermName, List[Tree]]
      val rewritten = stats.map {
        case module: ModuleDef if isHolder(module) =>
          val tpl = module.impl
          val (body, impls) = rewriteBody(tpl.body, implOwner = None)
          untpd.cpy.ModuleDef(module)(module.name, cpy.Template(tpl)(body = body ++ impls))
        case cls: TypeDef if isHolder(cls) =>
          val tpl = cls.rhs.asInstanceOf[Template]
          val (body, impls) = rewriteBody(tpl.body, implOwner = Some(cls.name.toTermName))
          companionImpls(cls.name.toTermName) = impls
          cpy.TypeDef(cls)(cls.name, cpy.Template(tpl)(body = body))
        case other => other
      }
      val withCompanions = rewritten.map {
        case module: ModuleDef if companionImpls.contains(module.name) =>
          val impls = companionImpls.remove(module.name).get
          untpd.cpy.ModuleDef(module)(module.name, cpy.Template(module.impl)(body = module.impl.body ++ impls))
        case other => other
      }
      withCompanions ++ companionImpls.toList.map { case (name, impls) =>
        ModuleDef(name, Template(emptyConstructor, Nil, Nil, EmptyValDef, impls))
      }
    }

  private def rewriteBody(body: List[Tree], implOwner: Option[TermName]): (List[Tree], List[Tree]) = {
    val forwards = body.collect { case dd @ DefDef(_, _, _, Marker(_, _)) => dd }
    val overloaded = forwards.groupBy(_.name).collect { case (name, defs) if defs.size > 1 => name }.toSet
    val overloadIndex = scala.collection.mutable.Map.empty[TermName, Int]
    var anonymous = 0
    val generated = forwards.map { dd =>
      val baseName =
        if dd.name.isEmpty then {
          anonymous += 1
          s"given$$$anonymous"
        } else dd.name.toString
      val implName =
        if overloaded(dd.name) then {
          val index = overloadIndex.getOrElse(dd.name, 0) + 1
          overloadIndex(dd.name) = index
          termName(s"$baseName$$macroAdapter$$$index")
        } else termName(s"$baseName$$macroAdapter")
      dd -> generate(dd, implName, implOwner)
    }.toMap
    val newBody = body.map {
      case dd: DefDef if generated.contains(dd) => generated(dd).fold(identity, _._1)
      case other                                => other
    }
    (newBody, generated.values.toList.flatMap(_.toOption.map(_._2)))
  }

  private def scalaQuoted(name: String): Tree =
    Select(Select(Select(Ident(nme.ROOTPKG), termName("scala")), termName("quoted")), typeName(name))

  private def typeParamsOf(dd: DefDef): List[TypeDef] = dd.paramss.flatMap {
    case clause @ ((_: TypeDef) :: _) => clause.asInstanceOf[List[TypeDef]]
    case _                            => Nil
  }
  private def valueParamsOf(dd: DefDef): List[ValDef] = dd.paramss.flatMap {
    case clause @ ((_: ValDef) :: _) => clause.asInstanceOf[List[ValDef]]
    case _                           => Nil
  }

  private def holesOf(tparam: TypeDef): List[TypeDef] = tparam.rhs match {
    case LambdaTypeTree(holes, _) => holes
    case _                        => Nil
  }

  private def hasContextBounds(tparam: TypeDef): Boolean = tparam.rhs match {
    case LambdaTypeTree(_, body) => body.productPrefix == "ContextBounds"
    case rhs                     => rhs.productPrefix == "ContextBounds"
  }

  private def hasBoundedHoles(tparam: TypeDef): Boolean = holesOf(tparam).exists { hole =>
    hole.rhs match {
      case TypeBoundsTree(lo, hi, _) => !lo.isEmpty || !hi.isEmpty
      case _                         => false
    }
  }

  private def ctorName(tparam: TypeDef): Option[String] = holesOf(tparam) match {
    case Nil                                                                               => None
    case holes if holes.forall(holesOf(_).isEmpty)                                         => Some(s"Ctor${holes.size}")
    case List(hole) if holesOf(hole).forall(holesOf(_).isEmpty) && holesOf(hole).size == 1 => Some("CtorK1")
    case _                                                                                 => Some("")
  }

  private def isRepeated(tpt: Tree): Boolean = tpt match {
    case PostfixOp(_, op) => op.name == nme.raw.STAR
    case _                => false
  }

  private def withoutByName(tpt: Tree): Tree = tpt match {
    case ByNameTypeTree(result) => result
    case other                  => other
  }

  /** Returns either the entry point unchanged (after reporting why it cannot be generated) or the rewritten entry point
    * and its implementation.
    */
  private def generate(dd: DefDef, implName: TermName, implOwner: Option[TermName]): Either[DefDef, (DefDef, DefDef)] =
    dd.rhs match {
      case Marker(bundle, methodTree) =>
        val name = if dd.name.isEmpty then "this given" else dd.name.toString
        val tparams = typeParamsOf(dd)
        val vparams = valueParamsOf(dd)
        val problems = List(
          Option.when(!dd.mods.is(Flags.Inline))(s"$name has to be an inline def (or inline given) on Scala 3" -> dd),
          Option.when(dd.tpt.isEmpty)(s"$name needs an explicit result type" -> dd),
          methodTree match {
            case Literal(Constant(_: String)) => None
            case _                            =>
              Some(s"the method name passed to MacroAdapters.forward in $name has to be a string literal" -> methodTree)
          },
          whiteboxArgument(dd.rhs).filterNot(isBooleanLiteral).map { tree =>
            s"whitebox passed to MacroAdapters.forward in $name has to be a Boolean literal" -> tree
          }
        ).flatten ++ vparams.collect {
          case param if isRepeated(param.tpt) =>
            s"varargs parameter ${param.name} of $name is not supported, write this adapter by hand" -> param
        } ++ tparams.collect {
          case tparam if hasContextBounds(tparam) =>
            s"context bounds of $name are not supported, use an explicit using parameter list instead" -> tparam
          case tparam if hasBoundedHoles(tparam) =>
            s"type parameter ${tparam.name} of $name has bounded holes, which are not supported" -> tparam
          case tparam if ctorName(tparam).contains("") =>
            s"the kind of type parameter ${tparam.name} of $name is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])" -> tparam
        }
        if problems.nonEmpty then {
          alreadyReported += dd
          problems.foreach { case (message, tree) => error(message, tree) }
          Left(dd)
        } else {
          val method = methodTree match {
            case Literal(Constant(method: String)) => method
            case _                                 => ""
          }
          val result = build(dd, bundle, termName(method), implName, implOwner, tparams, vparams)
          log(
            s"""MacroAdapters expansion:
               |${result._1.show}
               |${result._2.show}""".stripMargin,
            dd.sourcePos
          )
          Right(result)
        }
      case _ => Left(dd)
    }

  private def build(
      dd: DefDef,
      bundle: Tree,
      method: TermName,
      implName: TermName,
      implOwner: Option[TermName],
      tparams: List[TypeDef],
      vparams: List[ValDef]
  ): (DefDef, DefDef) = {
    val span = dd.rhs.span
    val quotesName = termName("quotes$macroAdapter")
    val bundleName = termName("bundle$macroAdapter")

    val implTypeParams = tparams.map { tparam =>
      TypeDef(tparam.name, copy(tparam.rhs)).withFlags(Flags.Param)
    }
    val implValueParams = vparams.map { param =>
      ValDef(param.name, AppliedTypeTree(scalaQuoted("Expr"), List(copy(withoutByName(param.tpt)))), EmptyTree)
        .withFlags(Flags.Param)
    }
    val usingParams = tparams.map { tparam =>
      ValDef(
        termName(s"${tparam.name}$$macroAdapterType"),
        AppliedTypeTree(scalaQuoted("Type"), List(Ident(tparam.name))),
        EmptyTree
      ).withFlags(Flags.Param | Flags.Given)
    } :+ ValDef(quotesName, scalaQuoted("Quotes"), EmptyTree).withFlags(Flags.Param | Flags.Given)

    val ctors = tparams.flatMap { tparam =>
      ctorName(tparam).map { ctor =>
        val ctorType = AppliedTypeTree(
          Select(Select(Ident(bundleName), termName("Type")), typeName(ctor)),
          List(Ident(tparam.name))
        )
        val untyped = TypeApply(
          Select(
            TypeApply(
              Select(Select(Select(Ident(quotesName), termName("reflect")), termName("TypeRepr")), termName("of")),
              List(Ident(tparam.name))
            ),
            nme.asInstanceOf_
          ),
          List(Select(Ident(bundleName), typeName("UntypedType")))
        )
        val rhs = Apply(
          TypeApply(
            Select(Select(Select(Ident(bundleName), termName("Type")), termName(ctor)), termName("fromUntyped")),
            List(Ident(tparam.name))
          ),
          List(untyped)
        )
        ValDef(termName(s"${tparam.name}$$macroAdapterCtor"), ctorType, rhs).withFlags(Flags.Implicit)
      }
    }
    val call = {
      val select = Select(Ident(bundleName), method)
      val withTypes = if tparams.isEmpty then select else TypeApply(select, tparams.map(t => Ident(t.name)))
      if vparams.isEmpty then withTypes else Apply(withTypes, vparams.map(p => Ident(p.name)))
    }
    val body = Block(
      ValDef(bundleName, TypeTree(), New(copy(bundle), List(List(Ident(quotesName))))) :: ctors,
      call
    )
    val impl = DefDef(
      implName,
      ((if implTypeParams.isEmpty then Nil else List(implTypeParams)) ++
        (if implValueParams.isEmpty then Nil else List(implValueParams)) :+ usingParams)
        .asInstanceOf[List[ParamClause]],
      AppliedTypeTree(scalaQuoted("Expr"), List(copy(dd.tpt))),
      body
    )
    // An inline def can only call a private implementation of its own object: a class or a trait calls the one in
    // its companion through an inline accessor, which a macro call does not accept, so that one has to be public.
    val implWithAccess = if implOwner.isEmpty then impl.withFlags(Flags.Private) else impl

    val implRef = implOwner match {
      case Some(owner) => Select(Ident(owner), implName)
      case None        => Ident(implName)
    }
    val splice = Splice {
      val withTypes = if tparams.isEmpty then implRef else TypeApply(implRef, tparams.map(t => Ident(t.name)))
      if vparams.isEmpty then withTypes else Apply(withTypes, vparams.map(p => Quote(Ident(p.name), Nil)))
    }
    (
      cpy.DefDef(dd)(rhs = positioned(splice, span)),
      positioned(implWithAccess, span.toSynthetic)
    )
  }

  /** A deep copy: the typer attaches symbols to untyped trees, so a tree cannot be shared by two definitions. */
  private def copy(tree: Tree): Tree = Copier.transform(tree)
  private object Copier extends UntypedTreeMap {
    override def transform(tree: Tree)(using Context): Tree = {
      val transformed = super.transform(tree)
      if (transformed eq tree) && !tree.isEmpty then tree.cloneIn(tree.source).asInstanceOf[Tree] else transformed
    }
  }

  private def positioned[T <: Tree](tree: T, span: Span): T = {
    new UntypedTreeTraverser {
      override def traverse(tree: Tree)(using Context): Unit = {
        if !tree.isEmpty && !tree.span.exists then tree.span = span
        traverseChildren(tree)
      }
    }.traverse(tree)
    tree
  }

  /** Reports the markers left behind: they are outside an annotated holder (or in an unsupported place inside one). */
  def reportStrayMarkers(tree: Tree): Unit = new UntypedTreeTraverser {
    override def traverse(tree: Tree)(using Context): Unit = tree match {
      case dd: DefDef if alreadyReported.contains(dd) => ()
      case Marker(_, _)                               =>
        error(
          "MacroAdapters.forward[Bundle](\"method\") can only be the body of an inline def in an object, a class or a trait annotated with @MacroAdapters (extension methods are not supported)",
          tree
        )
      case _ => traverseChildren(tree)
    }
  }.traverse(tree)
}
