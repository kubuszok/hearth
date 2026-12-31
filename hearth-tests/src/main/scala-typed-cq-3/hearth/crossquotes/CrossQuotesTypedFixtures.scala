package hearth
package crossquotes

import hearth.data.Data

object CrossQuotesTypedFixtures {

  @CrossMacro
  def testLookalikes[A](value: A): Data = CrossMacroBundle[CrossQuotesTypedFixturesImpl](_.testLookalikes[A](value))
}
