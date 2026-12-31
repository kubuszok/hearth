package hearth
package crossquotes

import hearth.data.Data

object CrossQuotesEdgeCasesScala3Fixtures {

  @CrossMacro
  def testOpaqueTypes: Data = CrossMacroBundle[CrossQuotesEdgeCasesScala3FixturesImpl](_.testOpaqueTypes)

  @CrossMacro
  def testQuoteSpliceTypes[A](value: A): Data =
    CrossMacroBundle[CrossQuotesEdgeCasesScala3FixturesImpl](_.testQuoteSpliceTypes[A](value))
}
