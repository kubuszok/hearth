package smoke

import hearth.*

trait Show[A] { def show(value: A): String }

final case class ShowConfig(separator: String)

@CrossMacroBundle
trait SmokeMacros { this: MacroCommons =>

  private val optionCtor = Type.Ctor1.of[Option]
  private val eitherCtor = Type.Ctor2.of[Either]

  def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = {
    val name = Expr(Type[A].shortName)
    Expr.quote {
      new Show[A] {
        def show(value: A): String = Expr.splice(name) + Expr.splice(config).separator + value.toString
      }
    }
  }

  def describe[A: Type]: Expr[String] = Type[A] match {
    case optionCtor(inner) =>
      import inner.Underlying as Inner
      Expr(s"Option of ${Type[Inner].plainPrint}")
    case eitherCtor(left, right) =>
      import left.Underlying as L
      import right.Underlying as R
      Expr(s"Either of ${Type[L].plainPrint} and ${Type[R].plainPrint}")
    case _ => Expr(Type[A].plainPrint)
  }

  def wrapInOption[A: Type](a: Expr[A]): Expr[Option[A]] = {
    implicit val optionOfA: Type[Option[A]] = optionCtor[A]
    Expr.quote(Option(Expr.splice(a)))
  }

  def fields[A: Type]: Expr[String] = CaseClass.unapply(Type[A]) match {
    case Some(cc) => Expr(cc.primaryConstructor.parameters.flatten.map(_._1).mkString(","))
    case None     => Expr("not a case class")
  }

  def listOf[A: Type](a: Expr[A]): Expr[List[A]] = Expr.quote(List(Expr.splice(a), Expr.splice(a)))
}

object Smoke {

  @CrossMacro
  def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[SmokeMacros](_.deriveShow[A](config))

  @CrossMacro
  def describe[A]: String = CrossMacroBundle[SmokeMacros](_.describe[A])

  @CrossMacro
  def wrapInOption[A](a: A): Option[A] = CrossMacroBundle[SmokeMacros](_.wrapInOption[A](a))

  @CrossMacro
  def fields[A]: String = CrossMacroBundle[SmokeMacros](_.fields[A])

  @CrossMacro
  def listOf[A](a: A): List[A] = CrossMacroBundle[SmokeMacros](_.listOf[A](a))
}
