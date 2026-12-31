package hearth
package treeprinter

object RuntimeAwareTypePrinterFixtures {

  @CrossMacro
  def testPlainPrint[A]: String = CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testPlainPrint[A])

  @CrossMacro
  def testNoOverride[A]: String = CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testNoOverride[A])

  @CrossMacro
  def testWithOverride[A]: String = CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testWithOverride[A])

  @CrossMacro
  def testPrettyWithOverride[A]: String =
    CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testPrettyWithOverride[A])

  @CrossMacro
  def testShortWithOverride[A]: String =
    CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testShortWithOverride[A])

  // Called with union types, so only by Scala 3 tests.
  @CrossMacro
  def testNoOverrideUnion[A]: String = CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testNoOverride[A])

  @CrossMacro
  def testWithOverrideUnion[A]: String = CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testWithOverride[A])

  @CrossMacro
  def testShortWithOverrideUnion[A]: String =
    CrossMacroBundle[RuntimeAwareTypePrinterFixturesImpl](_.testShortWithOverride[A])
}
