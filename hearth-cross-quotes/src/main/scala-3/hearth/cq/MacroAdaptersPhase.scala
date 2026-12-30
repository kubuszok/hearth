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
      case Apply(TypeApply(Select(qualifier, name), List(bundle)), List(method))
          if name.toString == markerName && isAnnotationName(qualifier) =>
        Some((bundle, method))
      case Parens(inner)     => unapply(inner)
      case Block(Nil, inner) => unapply(inner)
      case _                 => None
    }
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

  /** Options have no effect on Scala 3 (`Whitebox` is expressed by `transparent inline def`), but they are validated as
    * on Scala 2, because the annotation is removed before the typer, which would otherwise never look at them.
    */
  private def checkOptions(holder: MemberDef): Unit = {
    def arguments(annotation: Tree): List[Tree] = annotation match {
      case Apply(fun, args) => arguments(fun) ++ args
      case _                => Nil
    }
    def segments(tree: Tree): Option[List[String]] = tree match {
      case Ident(name)             => Some(List(name.toString))
      case Select(qualifier, name) => segments(qualifier).map(_ :+ name.toString)
      case _                       => None
    }
    def argument(tree: Tree): MacroAdaptersOptions.Argument = {
      val source =
        if tree.span.exists then new String(tree.source.content.slice(tree.span.start, tree.span.end)) else tree.show
      segments(tree).fold[MacroAdaptersOptions.Argument](MacroAdaptersOptions.Argument.Unreadable(source))(
        MacroAdaptersOptions.Argument.Reference(_, source)
      )
    }
    holder.mods.annotations.filter(isAnnotation).foreach { annotation =>
      MacroAdaptersOptions.parse(arguments(annotation).map(argument)).left.foreach { errors =>
        error(errors.mkString("\n"), annotation)
      }
    }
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
          checkOptions(module)
          val tpl = module.impl
          val (body, impls) = rewriteBody(tpl.body, implOwner = None, holderTypeParams = Nil)
          withoutAnnotation(untpd.cpy.ModuleDef(module)(module.name, cpy.Template(tpl)(body = body ++ impls)))
        case cls: TypeDef if isHolder(cls) =>
          checkOptions(cls)
          val tpl = cls.rhs.asInstanceOf[Template]
          val (body, impls) = rewriteBody(tpl.body, implOwner = Some(cls.name.toTermName), typeParamsOf(tpl.constr))
          companionImpls(cls.name.toTermName) = impls
          withoutAnnotation(cpy.TypeDef(cls)(cls.name, cpy.Template(tpl)(body = body)))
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

  /** Where an entry point is defined: directly in the annotated holder (whose type parameters, for a class or a trait,
    * come first), or in an extension, whose type parameters come first and whose single parameter is the receiver.
    */
  private case class Enclosing(outerTypeParams: List[TypeDef], receiver: Option[ValDef])

  private def isForward(tree: Tree): Boolean = tree match {
    case DefDef(_, _, _, Marker(_, _)) => true
    case _                             => false
  }

  /** The annotation has done its job once the holder is rewritten. Left in place, the typer would have to resolve it,
    * which is a cyclic reference when the holder is a trait mixed into its own package's package object (the lookup of
    * `hearth` in `@hearth.MacroAdapters` goes through the package object's members).
    */
  private def withoutAnnotation[T <: MemberDef](holder: T): T =
    holder.withMods(holder.mods.withAnnotations(holder.mods.annotations.filterNot(isAnnotation))).asInstanceOf[T]

  private def rewriteBody(
      body: List[Tree],
      implOwner: Option[TermName],
      holderTypeParams: List[TypeDef]
  ): (List[Tree], List[Tree]) = {
    val forwards: List[(DefDef, Enclosing)] = body.flatMap {
      case dd: DefDef if isForward(dd)                      => List(dd -> Enclosing(holderTypeParams, None))
      case ext: ExtMethods if ext.methods.exists(isForward) =>
        extensionEnclosing(ext).fold(
          _ => Nil,
          enclosing => ext.methods.collect { case dd: DefDef if isForward(dd) => dd -> enclosing }
        )
      case _ => Nil
    }
    val overloaded = forwards.groupBy(_._1.name).collect { case (name, defs) if defs.size > 1 => name }.toSet
    val overloadIndex = scala.collection.mutable.Map.empty[TermName, Int]
    var anonymous = 0
    val generated = forwards.map { case (dd, enclosing) =>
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
      dd -> generate(dd, implName, implOwner, enclosing)
    }.toMap
    def rewritten(dd: DefDef): DefDef = generated.get(dd).fold(dd)(_.fold(identity, _._1))
    val newBody = body.map {
      case dd: DefDef                                       => rewritten(dd)
      case ext: ExtMethods if ext.methods.exists(isForward) =>
        untpd.cpy.ExtMethods(ext)(
          ext.paramss,
          ext.methods.map {
            case dd: DefDef => rewritten(dd)
            case other      => other
          }
        )
      case other => other
    }
    (newBody, forwards.flatMap { case (dd, _) => generated(dd).toOption.map(_._2) })
  }

  /** The receiver and the type parameters of an extension, or an error (reported) if it takes using parameters or more
    * than one parameter.
    */
  private def extensionEnclosing(ext: ExtMethods): Either[Unit, Enclosing] = {
    val typeParams = ext.paramss.flatMap {
      case clause @ ((_: TypeDef) :: _) => clause.asInstanceOf[List[TypeDef]]
      case _                            => Nil
    }
    val valueClauses = ext.paramss.collect { case clause @ ((_: ValDef) :: _) => clause.asInstanceOf[List[ValDef]] }
    valueClauses match {
      case List(List(receiver)) if !receiver.mods.isOneOf(Flags.GivenOrImplicit) =>
        Right(Enclosing(typeParams, Some(receiver)))
      case _ =>
        val name = ext.methods.collectFirst { case dd: DefDef if isForward(dd) => dd.name.toString }.getOrElse("")
        ext.methods.foreach {
          case dd: DefDef if isForward(dd) => alreadyReported += dd
          case _                           => ()
        }
        error(
          s"the extension of $name has to take exactly one parameter (and no using parameters) to have MacroAdapters.forward entry points",
          ext
        )
        Left(())
    }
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
  private def generate(
      dd: DefDef,
      implName: TermName,
      implOwner: Option[TermName],
      enclosing: Enclosing
  ): Either[DefDef, (DefDef, DefDef)] =
    dd.rhs match {
      case Marker(bundle, methodTree) =>
        val name = if dd.name.isEmpty then "this given" else dd.name.toString
        val tparams = enclosing.outerTypeParams ++ typeParamsOf(dd)
        val vparams = enclosing.receiver.toList ++ valueParamsOf(dd)
        val call = methodTree match {
          case Literal(Constant(text: String)) => MacroAdaptersCall.parse(text)
          case _ => Left(s"the method name passed to MacroAdapters.forward in $name has to be a string literal")
        }
        val problems = List(
          Option.when(!dd.mods.is(Flags.Inline))(s"$name has to be an inline def (or inline given) on Scala 3" -> dd),
          Option.when(dd.tpt.isEmpty)(s"$name needs an explicit result type" -> dd),
          call.left.toOption.map(_ -> methodTree)
        ).flatten ++ tparams.collect {
          case tparam if hasContextBounds(tparam) =>
            s"context bounds of $name are not supported, use an explicit using parameter list instead" -> tparam
          case tparam if hasBoundedHoles(tparam) =>
            s"type parameter ${tparam.name} of $name has bounded holes, which are not supported" -> tparam
          case tparam if ctorName(tparam).contains("") =>
            s"the kind of type parameter ${tparam.name} of $name is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])" -> tparam
        } ++ call.toOption
          .map(_.unknownNames(name, tparams.map(_.name.toString), vparams.map(_.name.toString)))
          .filter(_.nonEmpty)
          .map(_.mkString("\n") -> methodTree)
        (call, problems) match {
          case (Right(call), Nil) =>
            val result = build(dd, bundle, call, implName, implOwner, tparams, vparams)
            log(
              s"""MacroAdapters expansion:
                 |${result._1.show}
                 |${result._2.show}""".stripMargin,
              dd.sourcePos
            )
            Right(result)
          case _ =>
            alreadyReported += dd
            problems.foreach { case (message, tree) => error(message, tree) }
            Left(dd)
        }
      case _ => Left(dd)
    }

  private def build(
      dd: DefDef,
      bundle: Tree,
      call: MacroAdaptersCall,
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
    // An explicit call may leave out parameters: like a hand-written adapter, the implementation does not take them.
    val passedParams = call.explicit.fold(vparams) { explicit =>
      val referenced = explicit.argLists.flatten.toSet
      vparams.filter(param => referenced(param.name.toString))
    }
    val implValueParams = passedParams.map { param =>
      val tpe = param.tpt match {
        case PostfixOp(elem, _) if isRepeated(param.tpt) =>
          AppliedTypeTree(
            Select(
              Select(
                Select(Select(Ident(nme.ROOTPKG), termName("scala")), termName("collection")),
                termName("immutable")
              ),
              typeName("Seq")
            ),
            List(copy(elem))
          )
        case other => copy(withoutByName(other))
      }
      ValDef(param.name, AppliedTypeTree(scalaQuoted("Expr"), List(tpe)), EmptyTree).withFlags(Flags.Param)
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
    val (targs, argLists) = call.explicit match {
      case None                                              => (tparams.map(_.name), List(vparams.map(_.name)))
      case Some(MacroAdaptersCall.Explicit(types, lists, _)) =>
        (
          types.getOrElse(Nil).map(name => tparams.find(_.name.toString == name).get.name),
          lists.map(_.map(name => vparams.find(_.name.toString == name).get.name))
        )
    }
    val callTree = {
      val select = Select(Ident(bundleName), termName(call.method))
      val withTypes = if targs.isEmpty then select else TypeApply(select, targs.map(Ident(_)))
      argLists
        .filter(_.nonEmpty || call.explicit.isDefined)
        .foldLeft(withTypes: Tree)((fun, args) => Apply(fun, args.map(Ident(_))))
    }
    val body = Block(
      ValDef(bundleName, TypeTree(), New(copy(bundle), List(List(Ident(quotesName))))) :: ctors,
      callTree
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
      if passedParams.isEmpty then withTypes else Apply(withTypes, passedParams.map(p => Quote(Ident(p.name), Nil)))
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
          "MacroAdapters.forward[Bundle](\"method\") can only be the body of an inline def in an object, a class or a trait annotated with @MacroAdapters, or in an extension in one",
          tree
        )
      case _ => traverseChildren(tree)
    }
  }.traverse(tree)
}
