package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class CrossQuotesTypedFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      CrossQuotesTypedFixturesImpl

object CrossQuotesTypedFixtures {

  inline def testLookalikes[A](inline value: A): Data = ${ testLookalikesImpl[A]('value) }
  private def testLookalikesImpl[A: Type](value: Expr[A])(using q: Quotes): Expr[Data] =
    new CrossQuotesTypedFixtures(q).testLookalikes[A](value)
}
