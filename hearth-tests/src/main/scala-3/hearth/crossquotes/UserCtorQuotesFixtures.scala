package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class UserCtorQuotesFixtures(q: Quotes) extends MacroCommonsScala3(using q), UserCtorQuotesFixturesImpl

final private class GeneratedCtorQuotesFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      GeneratedCtorQuotesFixturesImpl

object UserCtorQuotesFixtures {

  inline def testHandWrittenCtorsInQuotes: Data = ${ testHandWrittenCtorsInQuotesImpl }
  private def testHandWrittenCtorsInQuotesImpl(using q: Quotes): Expr[Data] =
    new UserCtorQuotesFixtures(q).testUserCtorsInQuotes

  inline def testGeneratedCtorsInQuotes: Data = ${ testGeneratedCtorsInQuotesImpl }
  private def testGeneratedCtorsInQuotesImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorQuotesFixtures(q).testUserCtorsInQuotes
}
