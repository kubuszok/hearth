package hearth
package unusednowarn

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Cross-quotes written as users write them - each of them compiled with `-Wunused:nowarn`. */
trait UnusedNowarnFixturesImpl { this: MacroCommons =>

  // An implicit `Type` defined with `Type.of` of its own type: `-Xlint:implicit-recursion` warns in the expansion.
  implicit private lazy val StringType: Type[String] = Type.of[String]

  def wrap[A: Type](a: Expr[A]): Expr[Option[A]] = Expr.quote(_root_.scala.Some(Expr.splice(a)))

  // The type parameter's `Type` is injected into the quote by a generated method whose evidence `-Wunused:params`
  // would report.
  def mapIdentity[A: Type](list: Expr[List[A]]): Expr[List[A]] = Expr.quote(Expr.splice(list).map(a => a))

  def describe[A: Type]: Expr[String] = {
    val name = Expr(Type.plainPrint[A])
    Expr.quote("type: " + Expr.splice(name))
  }

  // The tag of a literal type is materialized with a mirror that it does not use: `-Wunused:locals` warns.
  def literalType: Expr[String] = Expr(Type.of["literal"].plainPrint)

  def optionOfInt: Expr[String] = {
    val option = Type.Ctor1.of[Option]
    Expr(option.apply[Int](using Type.of[Int]).plainPrint)
  }
}

final private class UnusedNowarnFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with UnusedNowarnFixturesImpl {

  def wrapImpl[A: c.WeakTypeTag](a: c.Expr[A]): c.Expr[Option[A]] = wrap[A](a)

  def mapIdentityImpl[A: c.WeakTypeTag](list: c.Expr[List[A]]): c.Expr[List[A]] = mapIdentity[A](list)

  def describeImpl[A: c.WeakTypeTag]: c.Expr[String] = describe[A]

  def literalTypeImpl: c.Expr[String] = literalType

  def optionOfIntImpl: c.Expr[String] = optionOfInt
}

object UnusedNowarnFixtures {

  def wrap[A](a: A): Option[A] = macro UnusedNowarnFixtures.wrapImpl[A]

  def mapIdentity[A](list: List[A]): List[A] = macro UnusedNowarnFixtures.mapIdentityImpl[A]

  def describe[A]: String = macro UnusedNowarnFixtures.describeImpl[A]

  def literalType: String = macro UnusedNowarnFixtures.literalTypeImpl

  def optionOfInt: String = macro UnusedNowarnFixtures.optionOfIntImpl
}
