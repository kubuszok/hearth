package hearth
package crossquotes

object CrossUnitQuoteFixtures {

  @CrossMacro
  def testCrossUnitQuote(value: String): String =
    CrossMacroBundle[CrossUnitQuoteFixturesImpl](_.testCrossUnitQuote(value))
}
