package hearth
package crossquotes

import hearth.data.Data

object UserCtorQuotesFixtures {

  @CrossMacro
  def testHandWrittenCtorsInQuotes: Data = CrossMacroBundle[UserCtorQuotesFixturesImpl](_.testUserCtorsInQuotes)

  @CrossMacro
  def testGeneratedCtorsInQuotes: Data = CrossMacroBundle[GeneratedCtorQuotesFixturesImpl](_.testUserCtorsInQuotes)
}
