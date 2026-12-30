package hearth
package cq

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.ast.Trees.ApplyKind
import dotty.tools.dotc.ast.untpd.*
import dotty.tools.dotc.core.Contexts.*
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

/** Generates the Scala 3 side of `@CrossMacroBundle` traits and `@CrossMacro` entry points (the counterpart of the
  * Scala 2 macro annotations), before the typer:
  *
  * {{{
  * @CrossMacroBundle trait ShowMacros { this: MacroCommons => def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] }
  * object Shows {
  *   @CrossMacro def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
  * }
  * }}}
  *
  * becomes
  *
  * {{{
  * trait ShowMacros { this: MacroCommons => ... }
  * object ShowMacros { final class Bundle(quotes$crossMacro: Quotes) extends MacroCommonsScala3(using quotes$crossMacro), ShowMacros }
  * object Shows {
  *   inline def derived[A](using inline config: ShowConfig): Show[A] = ${ derived$crossMacro[A]('config) }
  *   private def derived$crossMacro[A](config: Expr[ShowConfig])(using A$crossMacroType: Type[A], quotes$crossMacro: Quotes): Expr[Show[A]] = {
  *     val bundle$crossMacro = new ShowMacros.Bundle(quotes$crossMacro)
  *     bundle$crossMacro.deriveShow[A](config)
  *   }
  * }
  * }}}
  *
  * The implementation is the user's selection with the bundle in place of the lambda's parameter, so it is type-checked
  * like hand-written code, with the user's positions. It runs in both the typed and the untyped Cross-Quotes modes, and
  * the code it generates uses native quotes only.
  */
final class CrossMacroPhase(loggingEnabled: (Option[JFile], Int, Int) => Boolean) extends PluginPhase {
  override def runsAfter: Set[String] = Set(Parser.name)
  override def runsBefore: Set[String] = Set("typer")
  override def phaseName: String = "hearth:cross-macro"

  override def changesMembers: Boolean = true

  override def run(using Context): Unit = {
    val unit = ctx.compilationUnit
    // Most files never mention the annotations, and checking the text is much cheaper than traversing the tree.
    if new String(unit.source.content).contains(CrossMacroRules.entryPointAnnotation) then unit.untpdTree =
      new CrossMacroTreeMap(loggingEnabled).transform(unit.untpdTree)
    super.run
  }
}

final private class CrossMacroTreeMap(loggingEnabled: (Option[JFile], Int, Int) => Boolean)(using Context)
    extends UntypedTreeMap {
  import CrossMacroRules.*

  private def log(message: => String, src: SourcePosition): Unit =
    if loggingEnabled(src.source.jfile.toScala, src.startLine + 1, src.startColumn + 1) then ctx.reporter.report(
      new Diagnostic.Info(message, src)
    )

  private def error(message: String, tree: Tree): Unit = report.error(s"@$entryPointAnnotation: $message", tree.srcPos)

  private def isNamed(tree: Tree, name: String): Boolean = tree match {
    case Ident(n)     => n.toString == name
    case Select(_, n) => n.toString == name
    case _            => false
  }

  private def isAnnotation(annotation: Tree, name: String): Boolean = annotation match {
    case Apply(fun, _)                               => isAnnotation(fun, name)
    case Select(New(tpt), n) if n == nme.CONSTRUCTOR => isNamed(tpt, name)
    case New(tpt)                                    => isNamed(tpt, name)
    case _                                           => false
  }

  private def annotated(mods: Modifiers, name: String): Boolean = mods.annotations.exists(isAnnotation(_, name))

  /** The annotations have done their job once the trees are rewritten. Left in place, the typer would have to resolve
    * them, which is a cyclic reference when the holder is a trait mixed into its own package's package object.
    */
  private def withoutAnnotation[T <: MemberDef](tree: T, name: String): T =
    tree.withMods(tree.mods.withAnnotations(tree.mods.annotations.filterNot(isAnnotation(_, name)))).asInstanceOf[T]

  private def isEntryPoint(tree: Tree): Boolean = tree match {
    case dd: DefDef => annotated(dd.mods, entryPointAnnotation)
    case _          => false
  }

  private def isImplicitClassWithEntryPoints(tree: Tree): Boolean = tree match {
    case td: TypeDef if td.isClassDef && td.mods.is(Flags.Implicit) =>
      td.rhs.asInstanceOf[Template].body.exists(isEntryPoint)
    case _ => false
  }

  override def transform(tree: Tree)(using Context): Tree = tree match {
    case pkg: PackageDef => cpy.PackageDef(pkg)(pkg.pid, transformStats(pkg.stats.map(transform(_))))
    case tpl: Template   => cpy.Template(tpl)(body = transformStats(tpl.body.map(transform(_))))
    case _               => super.transform(tree)
  }

  private def scalaQuoted(name: String): Tree =
    Select(Select(Select(Ident(nme.ROOTPKG), termName("scala")), termName("quoted")), typeName(name))
  private def hearthType(name: String): Tree = Select(Select(Ident(nme.ROOTPKG), termName("hearth")), typeName(name))

  /** Rewrites bundle traits and holders among `stats`. The generated members of a class/trait go into its companion
    * object (created if missing), because a bundle class and a macro implementation have to be static.
    */
  private def transformStats(stats: List[Tree]): List[Tree] = {
    val companionMembers = scala.collection.mutable.LinkedHashMap.empty[TermName, List[Tree]]
    def addToCompanion(name: TermName, members: List[Tree]): Unit =
      if members.nonEmpty then companionMembers(name) = companionMembers.getOrElse(name, Nil) ++ members
    val rewritten = stats.map {
      case td: TypeDef if td.isClassDef && annotated(td.mods, bundleAnnotation) =>
        bundleClassFor(td).foreach(cls => addToCompanion(td.name.toTermName, List(cls)))
        rewriteHolder(withoutAnnotation(td, bundleAnnotation), addToCompanion)
      case td: TypeDef if td.isClassDef && !td.mods.is(Flags.Implicit) => rewriteHolder(td, addToCompanion)
      case md: ModuleDef                                               => rewriteHolder(md, addToCompanion)
      case other                                                       => other
    }
    if companionMembers.isEmpty then rewritten
    else {
      val merged = rewritten.map {
        case md: ModuleDef if companionMembers.contains(md.name) =>
          val members = companionMembers.remove(md.name).get
          members.foreach {
            case cls: TypeDef =>
              md.impl.body.collectFirst { case member: MemberDef if member.name == cls.name => member }.foreach {
                member =>
                  report.error(
                    s"@$bundleAnnotation: the companion object of ${md.name} cannot define ${cls.name}, it is generated",
                    member.srcPos
                  )
              }
            case _ => ()
          }
          untpd.cpy.ModuleDef(md)(md.name, cpy.Template(md.impl)(body = md.impl.body ++ members))
        case other => other
      }
      merged ++ companionMembers.toList.map { case (name, members) =>
        val access = stats.collectFirst {
          case td: TypeDef if td.name.toTermName == name && !td.mods.privateWithin.isEmpty => td.mods.privateWithin
        }
        val module = ModuleDef(name, Template(emptyConstructor, Nil, Nil, EmptyValDef, members))
        access.fold(module)(within => module.withMods(Modifiers(privateWithin = within)))
      }
    }
  }

  private val hearthCake = Set("MacroCommons", "MacroCommonsScala3", "StdExtensions")

  private def selfTypeComponents(tree: Tree): List[Tree] = tree match {
    case InfixOp(left, op, right) if op.name.toString == "&" || op.name.toString == "with" =>
      selfTypeComponents(left) ++ selfTypeComponents(right)
    // `A with B`, which shared sources write, is parsed into an application of `&`.
    case AppliedTypeTree(and: TypeTree, List(left, right)) if and.typeOpt.typeSymbol.name.toString == "&" =>
      selfTypeComponents(left) ++ selfTypeComponents(right)
    case Parens(inner)          => selfTypeComponents(inner)
    case other if other.isEmpty => Nil
    case other                  => List(other)
  }

  private def lastName(tree: Tree): Option[String] = tree match {
    case Ident(name)     => Some(name.toString)
    case Select(_, name) => Some(name.toString)
    case _               => None
  }

  private def bundleClassFor(td: TypeDef): Option[TypeDef] = {
    val tpl = td.rhs.asInstanceOf[Template]
    if !td.mods.is(Flags.Trait) then {
      report.error(s"@$bundleAnnotation can only annotate a trait", td.srcPos)
      None
    } else if Set(bundleClass, whiteboxBundleClass)(td.name.toString) then {
      report.error(reservedName(td.name.toString), td.srcPos)
      None
    } else if typeParamsOf(tpl.constr).nonEmpty then {
      report.error(s"@$bundleAnnotation: ${td.name} cannot have type parameters", td.srcPos)
      None
    } else {
      val q = termName("quotes$crossMacro")
      val qParam =
        ValDef(q, scalaQuoted("Quotes"), EmptyTree).withFlags(Flags.Param | Flags.ParamAccessor | Flags.PrivateLocal)
      val ctor = DefDef(nme.CONSTRUCTOR, List(List(qParam)), TypeTree(), EmptyTree)
      val cake =
        Apply(Select(New(hearthType("MacroCommonsScala3")), nme.CONSTRUCTOR), List(Ident(q)))
          .setApplyKind(ApplyKind.Using)
      val selfTypes = selfTypeComponents(tpl.self.tpt).filterNot(tree => lastName(tree).exists(hearthCake)).map(copy)
      val template = Template(ctor, cake :: Ident(td.name) :: selfTypes, Nil, EmptyValDef, Nil)
      val cls = TypeDef(typeName(bundleClass), template).withMods(Modifiers(Flags.Final, td.mods.privateWithin))
      Some(positioned(cls, td.span.toSynthetic))
    }
  }

  /** Where an entry point is defined: directly in the holder (whose type parameters, for a class or a trait, come
    * first), or in an implicit class of the holder, whose type parameters come next and whose parameter is the
    * receiver.
    */
  private case class Enclosing(
      holderTypeParams: List[TypeDef],
      receiverTypeParams: List[TypeDef],
      receiver: Option[ValDef]
  )

  private def rewriteHolder[T <: MemberDef](holder: T, addToCompanion: (TermName, List[Tree]) => Unit): T = {
    val tpl = holder match {
      case md: ModuleDef => md.impl
      case td: TypeDef   => td.rhs.asInstanceOf[Template]
    }
    if !tpl.body.exists(tree => isEntryPoint(tree) || isImplicitClassWithEntryPoints(tree)) then holder
    else {
      val implOwner: Option[TermName] = holder match {
        case _: ModuleDef => None
        case td: TypeDef  => Some(td.name.toTermName)
      }
      val holderTypeParams = holder match {
        case _: ModuleDef => Nil
        case _: TypeDef   => typeParamsOf(tpl.constr)
      }
      val entries: List[(DefDef, Enclosing)] = tpl.body.flatMap {
        case dd: DefDef if isEntryPoint(dd)                      => List(dd -> Enclosing(holderTypeParams, Nil, None))
        case cls: TypeDef if isImplicitClassWithEntryPoints(cls) =>
          val classTpl = cls.rhs.asInstanceOf[Template]
          receiverOf(cls).fold(
            _ => Nil,
            receiver => {
              val enclosing = Enclosing(holderTypeParams, typeParamsOf(classTpl.constr), Some(receiver))
              classTpl.body.collect { case dd: DefDef if isEntryPoint(dd) => dd -> enclosing }
            }
          )
        case _ => Nil
      }
      val overloaded = entries.groupBy(_._1.name).collect { case (name, defs) if defs.size > 1 => name }.toSet
      val overloadIndex = scala.collection.mutable.Map.empty[TermName, Int]
      val generated: Map[DefDef, Either[DefDef, (Tree, DefDef)]] = entries.map { case (dd, enclosing) =>
        val base = implementation(dd.name.toString)
        val implName =
          if overloaded(dd.name) then {
            val index = overloadIndex.getOrElse(dd.name, 0) + 1
            overloadIndex(dd.name) = index
            termName(s"$base$$$index")
          } else termName(base)
        dd -> generate(dd, implName, implOwner, enclosing)
      }.toMap
      val extensions = scala.collection.mutable.ListBuffer.empty[Tree]
      val body = tpl.body.map {
        case dd: DefDef if generated.contains(dd)                => generated(dd).fold(identity, _._1)
        case cls: TypeDef if isImplicitClassWithEntryPoints(cls) =>
          // Scala 3 counterpart of a Scala 2 macro in an implicit class: an extension method, which gets the receiver
          // as a parameter, next to the class (which keeps its other members).
          val classTpl = cls.rhs.asInstanceOf[Template]
          val kept = classTpl.body.flatMap {
            case dd: DefDef if generated.contains(dd) =>
              generated(dd) match {
                case Right((extension, _)) => extensions += extension; Nil
                case Left(failed)          => List(failed)
              }
            case other => List(other)
          }
          // The receiver may be used only by the entry points that moved out.
          val unused = Apply(
            Select(
              New(
                Select(
                  Select(Select(Ident(nme.ROOTPKG), termName("scala")), termName("annotation")),
                  typeName("unused")
                )
              ),
              nme.CONSTRUCTOR
            ),
            Nil
          )
          val constr = cpy.DefDef(classTpl.constr)(paramss =
            classTpl.constr.paramss
              .map(_.map {
                case receiver: ValDef =>
                  receiver.withMods(receiver.mods.withAddedAnnotation(positioned(unused, receiver.span)))
                case other => other
              })
              .asInstanceOf[List[ParamClause]]
          )
          cpy.TypeDef(cls)(cls.name, cpy.Template(classTpl)(constr = constr, body = kept))
        case other => other
      } ++ extensions.toList
      val impls = entries.flatMap { case (dd, _) => generated(dd).toOption.map(_._2) }
      holder match {
        case md: ModuleDef =>
          untpd.cpy.ModuleDef(md)(md.name, cpy.Template(tpl)(body = body ++ impls)).asInstanceOf[T]
        case td: TypeDef =>
          addToCompanion(td.name.toTermName, impls)
          cpy.TypeDef(td)(td.name, cpy.Template(tpl)(body = body)).asInstanceOf[T]
      }
    }
  }

  private def receiverOf(cls: TypeDef): Either[Unit, ValDef] = {
    val tpl = cls.rhs.asInstanceOf[Template]
    tpl.constr.paramss.collect { case clause @ ((_: ValDef) :: _) => clause.asInstanceOf[List[ValDef]] } match {
      case List(List(receiver)) if !receiver.mods.isOneOf(Flags.GivenOrImplicit) => Right(receiver)
      case _                                                                     =>
        error(
          s"implicit class ${cls.name} has to take exactly one parameter (and no implicit ones) to have entry points",
          cls
        )
        Left(())
    }
  }

  private def typeParamsOf(dd: DefDef): List[TypeDef] = dd.paramss.flatMap {
    case clause @ ((_: TypeDef) :: _) => clause.asInstanceOf[List[TypeDef]]
    case _                            => Nil
  }
  private def valueListsOf(dd: DefDef): List[List[ValDef]] = dd.paramss.collect { case clause @ ((_: ValDef) :: _) =>
    clause.asInstanceOf[List[ValDef]]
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

  /** `CrossMacroBundle[B](select)` or `CrossMacroBundle[B].option1.option2(select)`. */
  private object Marker {
    def unapply(tree: Tree): Option[(Tree, List[(String, Tree)], Tree)] = tree match {
      case Apply(builder, List(select)) =>
        steps(builder, Nil).map { case (bundle, options) => (bundle, options, select) }
      case Parens(inner)     => unapply(inner)
      case Block(Nil, inner) => unapply(inner)
      case _                 => None
    }
    private def steps(tree: Tree, options: List[(String, Tree)]): Option[(Tree, List[(String, Tree)])] = tree match {
      case TypeApply(fun, List(bundle)) if isNamed(fun, bundleAnnotation) => Some((bundle, options))
      case Select(qualifier, name) => steps(qualifier, (name.toString, tree) :: options)
      case _                       => None
    }
  }

  final private class Invalid(val tree: Tree, val message: String) extends Exception(message)
  private def invalid(tree: Tree, message: String): Nothing = throw new Invalid(tree, message)

  /** Returns either the entry point with a body that cannot cause other errors (after reporting why it cannot be
    * generated) or the rewritten entry point and its implementation.
    */
  private def generate(
      dd: DefDef,
      implName: TermName,
      implOwner: Option[TermName],
      enclosing: Enclosing
  ): Either[DefDef, (Tree, DefDef)] =
    try {
      val result = build(dd, implName, implOwner, enclosing)
      log(
        s"""CrossMacro expansion:
           |${result._1.show}
           |${result._2.show}""".stripMargin,
        dd.sourcePos
      )
      Right(result)
    } catch {
      case invalidEntry: Invalid =>
        error(invalidEntry.message, invalidEntry.tree)
        val unimplemented = Select(Select(Ident(nme.scala), termName("Predef")), termName("???"))
        Left(withoutAnnotation(cpy.DefDef(dd)(rhs = positioned(unimplemented, dd.rhs.span)), entryPointAnnotation))
    }

  private def build(
      dd: DefDef,
      implName: TermName,
      implOwner: Option[TermName],
      enclosing: Enclosing
  ): (Tree, DefDef) = {
    val name = dd.name.toString
    if dd.tpt.isEmpty then invalid(dd, s"$name needs an explicit result type")
    if dd.mods.is(Flags.Inline) then invalid(dd, s"$name is already inline")
    val tparams = enclosing.holderTypeParams ++ enclosing.receiverTypeParams ++ typeParamsOf(dd)
    tparams.foreach { tparam =>
      if hasContextBounds(tparam) then invalid(
        tparam,
        s"context bounds of $name are not supported, write an implicit parameter list instead"
      )
      if hasBoundedHoles(tparam) then invalid(
        tparam,
        s"type parameter ${tparam.name} of $name has bounded holes, which are not supported"
      )
      if ctorName(tparam).contains("") then invalid(
        tparam,
        s"the kind of type parameter ${tparam.name} of $name is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])"
      )
    }
    val (bundleTpt, steps, selectFn) = dd.rhs match {
      case Marker(bundle, options, select) => (bundle, options, select)
      case other => invalid(other, s"the body of $name has to be CrossMacroBundle[Bundle](_.method(...))")
    }
    val options = parseOptions(steps.map(_._1)).fold(errors => invalid(steps.head._2, errors.mkString("\n")), identity)
    val (lambdaParam, call) = selectFn match {
      case Function(List(p: ValDef), body)         => (p.name, body)
      case Function(List(Ident(n)), body)          => (n.toTermName, body)
      case Parens(Function(List(p: ValDef), body)) => (p.name, body)
      case other => invalid(other, "expected a lambda selecting a method of the bundle, like _.method[A](a)")
    }
    def peel(tree: Tree, acc: List[List[Tree]]): (Tree, List[List[Tree]]) = tree match {
      case Apply(fun, args) => peel(fun, args :: acc)
      case other            => (other, acc)
    }
    val (core, argss) = peel(call, Nil)
    val method = core match {
      case TypeApply(Select(Ident(`lambdaParam`), m), _) => m.toString
      case Select(Ident(`lambdaParam`), m)               => m.toString
      case other => invalid(other, "expected a call of a method of the bundle, like _.method[A](a)")
    }
    val vparamss = valueListsOf(dd)
    val arguments = argss.map(_.map {
      case Ident(n)           => Argument.Name(n.toString)
      case Typed(Ident(n), _) => Argument.Name(n.toString)
      case other              => Argument.Other(other.show)
    })
    val usesReceiver = matchArguments(
      name,
      method,
      vparamss.map(_.map(_.name.toString)),
      enclosing.receiver.map(_.name.toString),
      arguments
    ).fold(invalid(call, _), identity)
    val passedParams = (if usesReceiver then enclosing.receiver.toList else Nil) ++ vparamss.flatten

    val span = dd.rhs.span
    val quotesName = termName("quotes$crossMacro")
    val bundleName = termName("bundle$crossMacro")

    val implTypeParams = tparams.map(tparam => TypeDef(tparam.name, copy(tparam.rhs)).withFlags(Flags.Param))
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
        termName(s"${tparam.name}$$crossMacroType"),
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
        ValDef(termName(s"${tparam.name}$$crossMacroCtor"), ctorType, rhs).withFlags(Flags.Given)
      }
    }
    // The user's call, with the bundle in place of the lambda's parameter, keeps the user's positions, so errors (and
    // SemanticDB occurrences) point at what they wrote.
    val passedArguments = argss.flatten.toSet
    val bundleCall = new UntypedTreeMap {
      override def transform(tree: Tree)(using Context): Tree = tree match {
        case Ident(n) if n == lambdaParam           => cpy.Ident(tree)(bundleName)
        case Typed(arg, _) if passedArguments(tree) => transform(arg) // `xs: _*`: VarArgs is an Expr[Seq[A]]
        case _                                      => super.transform(tree)
      }
    }.transform(call)
    val bundleModule = bundleTpt match {
      case Ident(n)     => Ident(n.toTermName)
      case Select(q, n) => Select(copy(q), n.toTermName)
      case other        => invalid(other, s"${other.show} has to be a reference to a @$bundleAnnotation trait")
    }
    val newBundle = New(Select(bundleModule, typeName(bundleClass)), List(List(Ident(quotesName))))
    val body = Block(ValDef(bundleName, TypeTree(), newBundle) :: ctors, bundleCall)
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
    // Shared sources have to write `implicit` (Scala 2.13 cannot parse `using` in a definition); every parameter is
    // `inline`, so that the macro sees the arguments as written, as a Scala 2 macro does.
    def asInline(param: ValDef): ValDef = {
      val mods = if param.mods.is(Flags.Implicit) then (param.mods &~ Flags.Implicit) | Flags.Given else param.mods
      param.withMods(mods | Flags.Inline)
    }
    val paramss = dd.paramss
      .map {
        case clause @ ((_: ValDef) :: _) =>
          clause.map {
            case p: ValDef => asInline(p)
            case other     => other
          }
        case clause => clause
      }
      .asInstanceOf[List[ParamClause]]
    val flags = if options.whitebox then Flags.Inline | Flags.Transparent else Flags.Inline
    val rewritten =
      withoutAnnotation(cpy.DefDef(dd)(paramss = paramss, rhs = positioned(splice, span)), entryPointAnnotation)
    val entry = rewritten.withMods(rewritten.mods | flags)
    val entryTree: Tree = enclosing.receiver match {
      case None           => entry
      case Some(receiver) =>
        val extensionTypeParams =
          enclosing.receiverTypeParams.map(t => TypeDef(t.name, copy(t.rhs)).withFlags(Flags.Param))
        val receiverParam = ValDef(receiver.name, copy(receiver.tpt), EmptyTree).withFlags(Flags.Param | Flags.Inline)
        val clauses = (if extensionTypeParams.isEmpty then Nil else List(extensionTypeParams)) :+ List(receiverParam)
        positioned(ExtMethods(clauses.asInstanceOf[List[ParamClause]], List(entry)), dd.span)
    }
    (entryTree, positioned(implWithAccess, span.toSynthetic))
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
}
