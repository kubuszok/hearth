package hearth
package cq

import dotty.tools.dotc.ast.untpd
import dotty.tools.dotc.ast.untpd.*
import dotty.tools.dotc.core.Constants.Constant
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Flags
import dotty.tools.dotc.core.Names.*
import dotty.tools.dotc.core.StdNames.{nme, tpnme}
import dotty.tools.dotc.parsing.Parser
import dotty.tools.dotc.plugins.PluginPhase
import dotty.tools.dotc.report
import dotty.tools.dotc.reporting.Diagnostic
import dotty.tools.dotc.util.SourcePosition
import dotty.tools.dotc.util.Spans.Span
import java.io.File as JFile
import scala.jdk.OptionConverters.*

/** Generates the implementation of user-defined type constructors annotated with `@GenerateCtor` (the Scala 3
  * counterpart of the Scala 2 macro annotation, generating the same code):
  *
  * {{{
  * @GenerateCtor trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
  *   def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
  *   def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)]
  * }
  * }}}
  *
  * becomes
  *
  * {{{
  * trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
  *   def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]] =
  *     Type.Ctor.applyTypeArgs[HKT[F, A]](this)(F.asUntyped, UntypedType.fromTyped[A])
  *   def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)] =
  *     Type.Ctor.unapplyTypeArgs(this, X).map((args: List[UntypedType]) =>
  *       (Type.Ctor1.fromUntyped[AnyK1](args(0)), UntypedType.toTyped[Any](args(1)).as_??))
  * }
  * object CtorK2 {
  *   def of[HKT[_[_], _]](implicit ctorOf: Type.Ctor.Of[CtorK2[HKT]]): CtorK2[HKT] = fromUntyped[HKT](ctorOf.asUntyped)
  *   def fromUntyped[HKT[_[_], _]](untyped: UntypedType): CtorK2[HKT] =
  *     new CtorK2[HKT] { val asUntyped: UntypedType = untyped }
  * }
  * }}}
  *
  * It runs before the typer, so the generated code is type-checked like hand-written code. It runs in both the typed
  * and the untyped Cross-Quotes modes.
  */
final class GenerateCtorPhase(loggingEnabled: (Option[JFile], Int, Int) => Boolean) extends PluginPhase {
  override def runsAfter: Set[String] = Set(Parser.name)
  override def runsBefore: Set[String] = Set("typer")
  override def phaseName: String = "hearth:generate-ctor"

  override def changesMembers: Boolean = true

  override def run(using Context): Unit = {
    val unit = ctx.compilationUnit
    // Most files never mention the annotation, and checking the text is much cheaper than traversing the tree.
    if new String(unit.source.content).contains(GenerateCtorTreeMap.annotationName) then unit.untpdTree =
      new GenerateCtorTreeMap(loggingEnabled).transform(unit.untpdTree)
    // No `super.run`: it would transform the unit's typed tree, which a unit suspended by a macro call (compiled again in a
    // later run) still has from the earlier run, and bring that run's symbols into the new one, where the typer then
    // finds its own definitions "already defined".
  }
}

private object GenerateCtorTreeMap {
  val annotationName = "GenerateCtor"
}

final private class GenerateCtorTreeMap(loggingEnabled: (Option[JFile], Int, Int) => Boolean)(using Context)
    extends UntypedTreeMap {
  import GenerateCtorTreeMap.*

  private def log(message: => String, src: SourcePosition): Unit =
    if loggingEnabled(src.source.jfile.toScala, src.startLine + 1, src.startColumn + 1) then ctx.reporter.report(
      new Diagnostic.Info(message, src)
    )

  final private class Failed extends Exception
  private def fail(message: String, tree: Tree): Nothing = {
    report.error(s"@GenerateCtor: $message", tree.srcPos)
    throw new Failed
  }

  private def isAnnotationName(tree: Tree): Boolean = lastName(tree).contains(annotationName)

  private def isAnnotation(annotation: Tree): Boolean = annotation match {
    case Apply(fun, _)                                     => isAnnotation(fun)
    case Select(New(tpt), name) if name == nme.CONSTRUCTOR => isAnnotationName(tpt)
    case New(tpt)                                          => isAnnotationName(tpt)
    case _                                                 => false
  }

  private def lastName(tree: Tree): Option[String] = tree match {
    case Ident(name)             => Some(name.toString)
    case Select(_, name)         => Some(name.toString)
    case AppliedTypeTree(fun, _) => lastName(fun)
    case _                       => None
  }

  private def isAnnotated(tree: Tree): Boolean = tree match {
    case module: ModuleDef => module.mods.annotations.exists(isAnnotation)
    case td: TypeDef       => td.mods.annotations.exists(isAnnotation)
    case dd: DefDef        => dd.mods.annotations.exists(isAnnotation)
    case vd: ValDef        => vd.mods.annotations.exists(isAnnotation)
    case _                 => false
  }

  override def transform(tree: Tree)(using Context): Tree = tree match {
    case pkg: PackageDef => cpy.PackageDef(pkg)(pkg.pid, transformStats(pkg.stats.map(transform(_))))
    case tpl: Template   => cpy.Template(tpl)(body = transformStats(tpl.body.map(transform(_))))
    case _               => super.transform(tree)
  }

  private def transformStats(stats: List[Tree]): List[Tree] =
    if !stats.exists(isAnnotated) then stats
    else {
      val companions = scala.collection.mutable.LinkedHashMap.empty[TermName, List[Tree]]
      val rewritten = stats.map { stat =>
        try
          stat match {
            case td: TypeDef if td.isClassDef && td.mods.is(Flags.Trait) && isAnnotated(td) =>
              val (newTrait, companionMembers) = generate(td, stats)
              companions(td.name.toTermName) = companionMembers
              newTrait
            case td: TypeDef if isAnnotated(td) =>
              fail(s"can only annotate a trait, and ${td.name} is ${if td.isClassDef then "a class" else "a type"}", td)
            case module: ModuleDef if isAnnotated(module) =>
              fail(s"can only annotate a trait, and ${module.name} is an object", module)
            case other if isAnnotated(other) => fail("can only annotate a trait", other)
            case other                       => other
          }
        catch { case _: Failed => withoutAnnotation(stat) }
      }
      val withCompanions = rewritten.map {
        case module: ModuleDef if companions.contains(module.name) =>
          val members = companions.remove(module.name).get
          untpd.cpy.ModuleDef(module)(module.name, cpy.Template(module.impl)(body = module.impl.body ++ members))
        case other => other
      }
      withCompanions ++ companions.toList.collect {
        case (name, members) if members.nonEmpty =>
          ModuleDef(name, Template(emptyConstructor, Nil, Nil, EmptyValDef, members))
      }
    }

  private def withoutAnnotation(tree: Tree): Tree = tree match {
    case td: TypeDef =>
      cpy.TypeDef(td)(td.name, td.rhs).withMods(td.mods.withAnnotations(td.mods.annotations.filterNot(isAnnotation)))
    case module: ModuleDef =>
      untpd.cpy
        .ModuleDef(module)(module.name, module.impl)
        .withMods(module.mods.withAnnotations(module.mods.annotations.filterNot(isAnnotation)))
    case other => other
  }

  private def holesOf(tparam: TypeDef): List[TypeDef] = tparam.rhs match {
    case LambdaTypeTree(holes, _) => holes
    case _                        => Nil
  }
  private def kindShape(tparam: TypeDef): List[Any] = holesOf(tparam).map(kindShape)

  private def typeParamsOf(dd: DefDef): List[TypeDef] = dd.paramss.flatMap {
    case clause @ ((_: TypeDef) :: _) => clause.asInstanceOf[List[TypeDef]]
    case _                            => Nil
  }
  private def valueClausesOf(dd: DefDef): List[List[ValDef]] = dd.paramss.collect { case clause @ ((_: ValDef) :: _) =>
    clause.asInstanceOf[List[ValDef]]
  }

  private def typeSelect(path: String*)(name: String): Tree =
    Select(path.tail.foldLeft[Tree](Ident(termName(path.head)))((qual, n) => Select(qual, termName(n))), typeName(name))
  private def termSelect(path: String*): Tree =
    path.tail.foldLeft[Tree](Ident(termName(path.head)))((qual, n) => Select(qual, termName(n)))
  private def rootScala(name: String): Tree = Select(Select(Ident(nme.ROOTPKG), termName("scala")), typeName(name))

  // `Type.Ctor1` as a type -> `Type.Ctor1` as a term, to call its companion's `fromUntyped`.
  private def companionOf(fun: Tree): Option[Tree] = fun match {
    case Ident(name: TypeName)        => Some(Ident(name.toTermName))
    case Select(qual, name: TypeName) => Some(Select(copy(qual), name.toTermName))
    case _                            => None
  }

  private def generateApply(owner: String, hkt: TypeDef, dd: DefDef): DefDef = {
    val name = s"apply of $owner"
    val tparams = typeParamsOf(dd)
    val holes = holesOf(hkt)
    if tparams.size != holes.size then fail(
      s"$name has to take one type parameter per parameter of ${hkt.name} (${holes.size}), but takes ${tparams.size}",
      dd
    )
    tparams.zip(holes).zipWithIndex.foreach { case ((tparam, hole), index) =>
      if kindShape(tparam) != kindShape(hole) then fail(
        s"type parameter ${tparam.name} of $name does not have the kind of the parameter ${index + 1} of ${hkt.name}",
        tparam
      )
    }
    def wrongEvidences =
      fail(s"$name has to take exactly one implicit evidence per type parameter, in one parameter list", dd)
    val evidences = valueClausesOf(dd) match {
      case List(params) if params.forall(_.mods.isOneOf(Flags.GivenOrImplicit)) => params
      case Nil if tparams.isEmpty                                               => Nil
      case _                                                                    => wrongEvidences
    }
    if evidences.size != tparams.size then wrongEvidences
    val arguments = evidences.zip(tparams).map { case (evidence, tparam) =>
      val evidenceOf = evidence.tpt match {
        case AppliedTypeTree(_, args) => args.lastOption
        case _                        => None
      }
      if !evidenceOf.exists { case Ident(n) => n == tparam.name; case _ => false } then fail(
        s"the evidence ${evidence.name} of $name has to be the evidence of its type parameter ${tparam.name} (its last type argument)",
        evidence
      )
      val isType = evidence.tpt match {
        case AppliedTypeTree(fun, _) => lastName(fun).contains("Type")
        case _                       => false
      }
      if holesOf(tparam).isEmpty && !isType then fail(
        s"the evidence ${evidence.name} of $name has to be a Type[${tparam.name}]",
        evidence
      )
      if holesOf(tparam).nonEmpty && isType then fail(
        s"the evidence ${evidence.name} of $name has to be a type constructor evidence (e.g. Type.Ctor1[${tparam.name}])",
        evidence
      )
      if isType then TypeApply(termSelect("UntypedType", "fromTyped"), List(Ident(tparam.name)))
      else Select(Ident(evidence.name), termName("asUntyped"))
    }
    val result = dd.tpt match {
      case AppliedTypeTree(fun, List(result)) if lastName(fun).contains("Type") => result
      case _ => fail(s"$name has to return Type[${hkt.name}[...]]", dd)
    }
    val rhs = Apply(
      Apply(
        TypeApply(termSelect("Type", "Ctor", "applyTypeArgs"), List(copy(result))),
        List(This(Ident(tpnme.EMPTY)))
      ),
      arguments
    )
    cpy.DefDef(dd)(rhs = positioned(rhs, dd.span))
  }

  private def generateUnapply(owner: String, hkt: TypeDef, dd: DefDef): DefDef = {
    val name = s"unapply of $owner"
    def wrongSignature = fail(s"$name has to have the signature unapply[X](X: Type[X]): Option[...]", dd)
    val param = valueClausesOf(dd) match {
      case List(List(param)) if typeParamsOf(dd).size == 1 => param
      case _                                               => wrongSignature
    }
    val holes = holesOf(hkt)
    val elements = dd.tpt match {
      case AppliedTypeTree(fun, List(inner)) if lastName(fun).contains("Option") =>
        inner match {
          case Tuple(elements) => elements
          case Parens(single)  => List(single)
          case single          => List(single)
        }
      case _ => fail(s"$name has to return Option[...] of one value per parameter of ${hkt.name}", dd)
    }
    if elements.size != holes.size then fail(
      s"$name has to return one value per parameter of ${hkt.name} (${holes.size}), but returns ${elements.size}",
      dd
    )
    val args = termName("args")
    val converted = elements.zipWithIndex.map { case (element, index) =>
      val arg = Apply(Ident(args), List(Literal(Constant(index))))
      element match {
        case Ident(n) if n.toString == "??" =>
          Select(
            Apply(TypeApply(termSelect("UntypedType", "toTyped"), List(rootScala("Any"))), List(arg)),
            termName("as_??")
          )
        case Ident(n) if n.toString == "UntypedType"                         => arg
        case AppliedTypeTree(fun, List(label)) if companionOf(fun).isDefined =>
          Apply(TypeApply(Select(companionOf(fun).get, termName("fromUntyped")), List(copy(label))), List(arg))
        case other =>
          fail(
            s"$name cannot return ${other.show}: each value has to be ??, UntypedType or an evidence of a type constructor (e.g. Type.Ctor1[AnyK1])",
            other
          )
      }
    }
    val tuple = if converted.size == 1 then converted.head else Tuple(converted)
    val lambda = Function(
      List(
        ValDef(args, AppliedTypeTree(rootScala("List"), List(Ident(typeName("UntypedType")))), EmptyTree)
          .withFlags(Flags.Param)
      ),
      tuple
    )
    val rhs = Apply(
      Select(
        Apply(termSelect("Type", "Ctor", "unapplyTypeArgs"), List(This(Ident(tpnme.EMPTY)), Ident(param.name))),
        termName("map")
      ),
      List(lambda)
    )
    cpy.DefDef(dd)(rhs = positioned(rhs, dd.span))
  }

  /** The trait with generated bodies, and the members to add to its companion. */
  private def generate(td: TypeDef, stats: List[Tree]): (TypeDef, List[Tree]) = {
    val owner = td.name.toString
    val tpl = td.rhs.asInstanceOf[Template]
    val tparams = tpl.constr.leadingTypeParams
    val hkt = tparams.lastOption.getOrElse(
      fail(s"$owner has to take the type constructor as its last type parameter (e.g. trait $owner[HKT[_[_], _]])", td)
    )
    if holesOf(hkt).isEmpty then fail(
      s"the last type parameter of $owner (${hkt.name}) has to be a type constructor",
      hkt
    )
    if !tpl.parents.exists(parent => lastName(parent).contains("Ctor")) then fail(s"$owner has to extend Type.Ctor", td)
    val body = tpl.body.map {
      case dd: DefDef if dd.name.toString == "apply" && dd.rhs.isEmpty   => generateApply(owner, hkt, dd)
      case dd: DefDef if dd.name.toString == "unapply" && dd.rhs.isEmpty => generateUnapply(owner, hkt, dd)
      case other                                                         => other
    }
    val abstractMembers = body.collect {
      case dd: DefDef if dd.rhs.isEmpty && dd.name.toString != "asUntyped" => dd.name.toString
      case vd: ValDef if vd.rhs.isEmpty && vd.name.toString != "asUntyped" => vd.name.toString
    }
    if abstractMembers.nonEmpty then fail(
      s"$owner has abstract members that cannot be generated: ${abstractMembers.mkString(", ")}",
      td
    )

    val companion = stats.collectFirst { case module: ModuleDef if module.name == td.name.toTermName => module }
    companion
      .flatMap(_.impl.body.collectFirst {
        case dd: DefDef if dd.name.toString == "of" || dd.name.toString == "fromUntyped" => dd
      })
      .foreach { conflict =>
        fail(s"the companion of $owner already defines ${conflict.name}, which @GenerateCtor generates", conflict)
      }

    // Variance of the trait's own parameters is not allowed on a method's type parameters.
    def methodTypeParams = tparams.map(t => TypeDef(t.name, copy(t.rhs)).withFlags(Flags.Param))
    def evidenceType = AppliedTypeTree(Ident(td.name), tparams.map(t => Ident(t.name)))
    val untyped = termName("untyped")
    val ctorOf = termName("ctorOf")
    val of = DefDef(
      termName("of"),
      List(
        methodTypeParams,
        List(
          ValDef(ctorOf, AppliedTypeTree(typeSelect("Type", "Ctor")("Of"), List(evidenceType)), EmptyTree)
            .withFlags(Flags.Param | Flags.Implicit)
        )
      ).asInstanceOf[List[ParamClause]],
      evidenceType,
      Apply(
        TypeApply(Ident(termName("fromUntyped")), tparams.map(t => Ident(t.name))),
        List(Select(Ident(ctorOf), termName("asUntyped")))
      )
    )
    val fromUntyped = DefDef(
      termName("fromUntyped"),
      List(
        methodTypeParams,
        List(ValDef(untyped, Ident(typeName("UntypedType")), EmptyTree).withFlags(Flags.Param))
      ).asInstanceOf[List[ParamClause]],
      evidenceType,
      New(
        Template(
          emptyConstructor,
          List(evidenceType),
          Nil,
          EmptyValDef,
          List(ValDef(termName("asUntyped"), Ident(typeName("UntypedType")), Ident(untyped)))
        )
      )
    )
    val newTrait = withoutAnnotation(cpy.TypeDef(td)(td.name, cpy.Template(tpl)(body = body))).asInstanceOf[TypeDef]
    val members = List(of, fromUntyped).map(positioned(_, td.span.toSynthetic))
    log(
      s"""GenerateCtor expansion:
         |${newTrait.show}
         |${members.map(_.show).mkString("\n")}""".stripMargin,
      td.sourcePos
    )
    (newTrait, members)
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
