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

  // Every `Type` of the enclosing method is a candidate for the generated method, also those the quote does not use.
  def wrapIgnoring[A: Type, B: Type](a: Expr[A]): Expr[Option[A]] = Expr.quote(_root_.scala.Option(Expr.splice(a)))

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

  // A quote is printed and parsed again - with its splices (the macro's own code) and the quotes nested in them - and
  // its `_` lambda parameters must stay unreported by `-Wunused:params` and must not turn into unchecked type tests.
  private def constantOne[A: Type]: Expr[A => Int] =
    Expr.quote { (value: A) =>
      Expr.splice {
        List(Expr.quote(value)).map(_ => Expr.quote(value.toString.length)).head
      }
    }

  def wildcardInSplice[A: Type](a: Expr[A]): Expr[Int] = Expr.quote(Expr.splice(constantOne[A]).apply(Expr.splice(a)))

  def wildcardsInSpliceAndQuote[A: Type](list: Expr[List[A]]): Expr[Int] = Expr.quote {
    Expr.splice(list).foldLeft(0)((count, _) => count + 1) + Expr.splice {
      List(Expr(20), Expr(30)).foldLeft(Expr(10))((first, _) => first)
    }
  }

  def wildcardInNestedQuote[A: Type](list: Expr[List[A]]): Expr[List[String]] = Expr.quote {
    Expr.splice {
      List(list).map(_ => Expr.quote(Expr.splice(list).map(_ => "x"))).head
    }
  }

  def discardedValues[A: Type](a: Expr[A]): Expr[Int] = Expr.quote {
    val _ = Expr.splice(a)
    Expr.splice {
      val _ = a
      Expr(1)
    }
  }
}

final private class UnusedNowarnFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with UnusedNowarnFixturesImpl {

  def wrapImpl[A: c.WeakTypeTag](a: c.Expr[A]): c.Expr[Option[A]] = wrap[A](a)

  def mapIdentityImpl[A: c.WeakTypeTag](list: c.Expr[List[A]]): c.Expr[List[A]] = mapIdentity[A](list)

  def wrapIgnoringImpl[A: c.WeakTypeTag, B: c.WeakTypeTag](a: c.Expr[A]): c.Expr[Option[A]] = wrapIgnoring[A, B](a)

  def describeImpl[A: c.WeakTypeTag]: c.Expr[String] = describe[A]

  def literalTypeImpl: c.Expr[String] = literalType

  def optionOfIntImpl: c.Expr[String] = optionOfInt

  def wildcardInSpliceImpl[A: c.WeakTypeTag](a: c.Expr[A]): c.Expr[Int] = wildcardInSplice[A](a)

  def wildcardsInSpliceAndQuoteImpl[A: c.WeakTypeTag](list: c.Expr[List[A]]): c.Expr[Int] =
    wildcardsInSpliceAndQuote[A](list)

  def wildcardInNestedQuoteImpl[A: c.WeakTypeTag](list: c.Expr[List[A]]): c.Expr[List[String]] =
    wildcardInNestedQuote[A](list)

  def discardedValuesImpl[A: c.WeakTypeTag](a: c.Expr[A]): c.Expr[Int] = discardedValues[A](a)
}

object UnusedNowarnFixtures {

  def wrap[A](a: A): Option[A] = macro UnusedNowarnFixtures.wrapImpl[A]

  def mapIdentity[A](list: List[A]): List[A] = macro UnusedNowarnFixtures.mapIdentityImpl[A]

  def wrapIgnoring[A, B](a: A): Option[A] = macro UnusedNowarnFixtures.wrapIgnoringImpl[A, B]

  def describe[A]: String = macro UnusedNowarnFixtures.describeImpl[A]

  def literalType: String = macro UnusedNowarnFixtures.literalTypeImpl

  def optionOfInt: String = macro UnusedNowarnFixtures.optionOfIntImpl

  def wildcardInSplice[A](a: A): Int = macro UnusedNowarnFixtures.wildcardInSpliceImpl[A]

  def wildcardsInSpliceAndQuote[A](list: List[A]): Int = macro UnusedNowarnFixtures.wildcardsInSpliceAndQuoteImpl[A]

  def wildcardInNestedQuote[A](list: List[A]): List[String] = macro UnusedNowarnFixtures.wildcardInNestedQuoteImpl[A]

  def discardedValues[A](a: A): Int = macro UnusedNowarnFixtures.discardedValuesImpl[A]
}
