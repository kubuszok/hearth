package hearth
package crossquotes

import hearth.data.Data

object CrossQuotesHygieneFixtures {

  @CrossMacro
  def testQuoteHygiene[A](value: A): Data =
    CrossMacroBundle[CrossQuotesHygieneFixturesImpl](_.testQuoteHygiene[A](value))
}
