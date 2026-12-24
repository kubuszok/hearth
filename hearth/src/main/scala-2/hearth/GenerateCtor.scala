package hearth

import scala.annotation.{compileTimeOnly, StaticAnnotation}
import scala.language.experimental.macros
import scala.reflect.macros.whitebox

/** Generates the implementation of a user-defined type constructor (see `Type.Ctor`) from its signature.
  *
  * {{{
  * @GenerateCtor
  * trait CtorK2[HKT[_[_], _]] extends Type.Ctor {
  *   def apply[F[_], A](implicit F: Type.Ctor1[F], A: Type[A]): Type[HKT[F, A]]
  *   def unapply[X](X: Type[X]): Option[(Type.Ctor1[AnyK1], ??)]
  * }
  * }}}
  *
  * gets the bodies of `apply` and `unapply` and a companion with `of` and `fromUntyped` - exactly the code that can be
  * written by hand with `Type.Ctor.applyArguments`, `Type.Ctor.unapplyArguments` and `Type.Ctor.Of`, which stays fully
  * supported: the annotation only saves the boilerplate.
  *
  * On Scala 2 it is a macro annotation, so the module that declares annotated constructors (not the modules that use
  * them) needs the `-Ymacro-annotations` compiler option. On Scala 3 the same annotation is handled by the
  * `hearth-cross-quotes` compiler plugin.
  *
  * @see
  *   [[https://scala-hearth.readthedocs.io/en/latest/cross-quotes/#user-defined-type-constructors]]
  *
  * @since 0.4.8
  */
@compileTimeOnly(
  "@GenerateCtor needs the -Ymacro-annotations compiler option on Scala 2 (in the module that declares the type constructor)"
)
final class GenerateCtor extends StaticAnnotation {
  def macroTransform(annottees: Any*): Any = macro GenerateCtorMacros.transform
}

final private[hearth] class GenerateCtorMacros(val c: whitebox.Context) {
  import c.universe.*

  private def fail(pos: Position, message: String): Nothing = c.abort(pos, s"@GenerateCtor: $message")

  private def kindShape(tparam: TypeDef): List[Any] = tparam.tparams.map(kindShape)

  // The parser marks a member without a body as abstract (and a trait with only such members as an interface, which
  // gets no reference to its outer instance), which a generated body does not undo.
  private def without(mods: Modifiers, flag: FlagSet): Modifiers = Modifiers(
    (mods.flags.asInstanceOf[Long] & ~flag.asInstanceOf[Long]).asInstanceOf[FlagSet],
    mods.privateWithin,
    mods.annotations
  )
  private def concrete(mods: Modifiers): Modifiers = without(mods, Flag.DEFERRED)

  private def lastName(tree: Tree): Option[String] = tree match {
    case Ident(name)             => Some(name.decodedName.toString)
    case Select(_, name)         => Some(name.decodedName.toString)
    case AppliedTypeTree(fun, _) => lastName(fun)
    case _                       => None
  }

  // `Type.Ctor1` as a type -> `Type.Ctor1` as a term, to call its companion's `fromUntyped`.
  private def companionOf(fun: Tree): Option[Tree] = fun match {
    case Ident(name: TypeName)        => Some(Ident(name.toTermName))
    case Select(qual, name: TypeName) => Some(Select(qual.duplicate, name.toTermName))
    case _                            => None
  }

  private def generateApply(owner: String, hkt: TypeDef, dd: DefDef): DefDef = {
    val name = s"apply of $owner"
    if (dd.tparams.size != hkt.tparams.size)
      fail(
        dd.pos,
        s"$name has to take one type parameter per parameter of ${hkt.name} (${hkt.tparams.size}), but takes ${dd.tparams.size}"
      )
    dd.tparams.zip(hkt.tparams).zipWithIndex.foreach { case ((tparam, hole), index) =>
      if (kindShape(tparam) != kindShape(hole))
        fail(
          tparam.pos,
          s"type parameter ${tparam.name} of $name does not have the kind of the parameter ${index + 1} of ${hkt.name}"
        )
    }
    val evidences = dd.vparamss match {
      case List(params) if params.nonEmpty && params.forall(_.mods.hasFlag(Flag.IMPLICIT)) => params
      case Nil if dd.tparams.isEmpty                                                       => Nil
      case _                                                                               =>
        fail(dd.pos, s"$name has to take exactly one implicit evidence per type parameter, in one parameter list")
    }
    if (evidences.size != dd.tparams.size)
      fail(dd.pos, s"$name has to take exactly one implicit evidence per type parameter, in one parameter list")
    val arguments = evidences.zip(dd.tparams).map { case (evidence, tparam) =>
      val evidenceOf = evidence.tpt match {
        case AppliedTypeTree(_, args) => args.lastOption
        case _                        => None
      }
      if (!evidenceOf.exists { case Ident(n) => n == tparam.name; case _ => false })
        fail(
          evidence.pos,
          s"the evidence ${evidence.name} of $name has to be the evidence of its type parameter ${tparam.name} (its last type argument)"
        )
      val isType = evidence.tpt match {
        case AppliedTypeTree(fun, _) => lastName(fun).contains("Type")
        case _                       => false
      }
      if (tparam.tparams.isEmpty && !isType)
        fail(evidence.pos, s"the evidence ${evidence.name} of $name has to be a Type[${tparam.name}]")
      if (tparam.tparams.nonEmpty && isType)
        fail(
          evidence.pos,
          s"the evidence ${evidence.name} of $name has to be a type constructor evidence (e.g. Type.Ctor1[${tparam.name}])"
        )
      if (isType) q"UntypedType.fromTyped[${Ident(tparam.name)}]"
      else q"${Ident(evidence.name)}.asUntyped"
    }
    val result = dd.tpt match {
      case AppliedTypeTree(fun, List(result)) if lastName(fun).contains("Type") => result
      case _ => fail(dd.pos, s"$name has to return Type[${hkt.name}[...]]")
    }
    treeCopy.DefDef(
      dd,
      concrete(dd.mods),
      dd.name,
      dd.tparams,
      dd.vparamss,
      dd.tpt,
      q"Type.Ctor.applyArguments[${result.duplicate}](this)(..$arguments)"
    )
  }

  private def generateUnapply(owner: String, hkt: TypeDef, dd: DefDef): DefDef = {
    val name = s"unapply of $owner"
    val param = dd.vparamss match {
      case List(List(param)) if dd.tparams.size == 1 => param
      case _ => fail(dd.pos, s"$name has to have the signature unapply[X](X: Type[X]): Option[...]")
    }
    val elements = dd.tpt match {
      case AppliedTypeTree(fun, List(inner)) if lastName(fun).contains("Option") =>
        inner match {
          case AppliedTypeTree(tuple, elements) if lastName(tuple).exists(_.matches("Tuple\\d+")) => elements
          case single                                                                             => List(single)
        }
      case _ => fail(dd.pos, s"$name has to return Option[...] of one value per parameter of ${hkt.name}")
    }
    if (elements.size != hkt.tparams.size)
      fail(
        dd.pos,
        s"$name has to return one value per parameter of ${hkt.name} (${hkt.tparams.size}), but returns ${elements.size}"
      )
    val args = TermName("args")
    val converted = elements.zipWithIndex.map { case (element, index) =>
      val arg = q"$args($index)"
      element match {
        case Ident(n) if n.decodedName.toString == "??"          => q"UntypedType.toTyped[_root_.scala.Any]($arg).as_??"
        case Ident(n) if n.decodedName.toString == "UntypedType" => arg
        case AppliedTypeTree(fun, List(label)) if companionOf(fun).isDefined =>
          q"${companionOf(fun).get}.fromUntyped[${label.duplicate}]($arg)"
        case other =>
          fail(
            other.pos,
            s"$name cannot return ${showCode(other)}: each value has to be ??, UntypedType or an evidence of a type constructor (e.g. Type.Ctor1[AnyK1])"
          )
      }
    }
    val tuple = if (converted.size == 1) converted.head else q"(..$converted)"
    treeCopy.DefDef(
      dd,
      concrete(dd.mods),
      dd.name,
      dd.tparams,
      dd.vparamss,
      dd.tpt,
      q"Type.Ctor.unapplyArguments(this, ${Ident(param.name)}).map(($args: _root_.scala.List[UntypedType]) => $tuple)"
    )
  }

  def transform(annottees: Tree*): Tree = {
    val (trait0, companion) = annottees.toList match {
      case (cls: ClassDef) :: rest if cls.mods.hasFlag(Flag.TRAIT) =>
        (cls, rest.collectFirst { case module: ModuleDef => module })
      case (cls: ClassDef) :: _     => fail(cls.pos, s"can only annotate a trait, and ${cls.name} is a class")
      case (module: ModuleDef) :: _ => fail(module.pos, s"can only annotate a trait, and ${module.name} is an object")
      case other :: _               => fail(other.pos, "can only annotate a trait")
      case Nil                      => fail(c.enclosingPosition, "can only annotate a trait")
    }
    val owner = trait0.name.decodedName.toString
    val hkt = trait0.tparams.lastOption.getOrElse(
      fail(
        trait0.pos,
        s"$owner has to take the type constructor as its last type parameter (e.g. trait $owner[HKT[_[_], _]])"
      )
    )
    if (hkt.tparams.isEmpty)
      fail(hkt.pos, s"the last type parameter of $owner (${hkt.name}) has to be a type constructor")
    if (!trait0.impl.parents.exists(parent => lastName(parent).contains("Ctor")))
      fail(trait0.pos, s"$owner has to extend Type.Ctor")
    val body = trait0.impl.body.map {
      case dd: DefDef if dd.name == TermName("apply") && dd.rhs.isEmpty   => generateApply(owner, hkt, dd)
      case dd: DefDef if dd.name == TermName("unapply") && dd.rhs.isEmpty => generateUnapply(owner, hkt, dd)
      case other                                                          => other
    }
    val abstractMembers = body.collect {
      case dd: DefDef if dd.rhs.isEmpty && dd.name != TermName("asUntyped") && dd.name != termNames.CONSTRUCTOR =>
        dd.name.decodedName.toString
      case vd: ValDef if vd.rhs.isEmpty && vd.name != TermName("asUntyped") => vd.name.decodedName.toString
    }
    if (abstractMembers.nonEmpty)
      fail(trait0.pos, s"$owner has abstract members that cannot be generated: ${abstractMembers.mkString(", ")}")

    val tparamRefs = trait0.tparams.map(t => Ident(t.name))
    // Variance of the trait's own parameters is not allowed on a method's type parameters.
    def methodTypeParams =
      trait0.tparams.map(t => TypeDef(Modifiers(Flag.PARAM), t.name, t.tparams.map(_.duplicate), t.rhs.duplicate))
    val evidenceType = tq"${trait0.name}[..$tparamRefs]"
    val of =
      q"""def of[..$methodTypeParams](implicit ctorOf: Type.Ctor.Of[$evidenceType]): $evidenceType =
            fromUntyped[..$tparamRefs](ctorOf.asUntyped)"""
    val fromUntyped =
      q"""def fromUntyped[..$methodTypeParams](untyped: UntypedType): $evidenceType =
            new ${trait0.name}[..$tparamRefs] { val asUntyped: UntypedType = untyped }"""
    val newCompanion = companion match {
      case Some(module) =>
        module.impl.body.collectFirst {
          case dd: DefDef if dd.name == TermName("of") || dd.name == TermName("fromUntyped") => dd
        } match {
          case Some(conflict) =>
            fail(
              conflict.pos,
              s"the companion of $owner already defines ${conflict.name}, which @GenerateCtor generates"
            )
          case None =>
            treeCopy.ModuleDef(
              module,
              module.mods,
              module.name,
              treeCopy.Template(
                module.impl,
                module.impl.parents,
                module.impl.self,
                module.impl.body ++ List(of, fromUntyped)
              )
            )
        }
      case None => q"object ${trait0.name.toTermName} { $of; $fromUntyped }"
    }
    val newTrait = treeCopy.ClassDef(
      trait0,
      without(trait0.mods, Flag.INTERFACE),
      trait0.name,
      trait0.tparams,
      treeCopy.Template(trait0.impl, trait0.impl.parents, trait0.impl.self, body)
    )
    q"..${List(newTrait, newCompanion)}"
  }
}
