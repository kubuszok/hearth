package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class UserCtorQuotesFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with UserCtorQuotesFixturesImpl {

  def testUserCtorsInQuotesImpl: c.Expr[Data] = testUserCtorsInQuotes
}

final private class GeneratedCtorQuotesFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with GeneratedCtorQuotesFixturesImpl {

  def testUserCtorsInQuotesImpl: c.Expr[Data] = testUserCtorsInQuotes
}

object UserCtorQuotesFixtures {

  def testHandWrittenCtorsInQuotes: Data = macro UserCtorQuotesFixtures.testUserCtorsInQuotesImpl

  def testGeneratedCtorsInQuotes: Data = macro GeneratedCtorQuotesFixtures.testUserCtorsInQuotesImpl
}
