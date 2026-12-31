import hearth.{CrossMacro, CrossMacroBundle}

object EmptyPackageFixtures {

  @CrossMacro
  def testTypeOfInEmptyPackage[A]: String = CrossMacroBundle[EmptyPackageFixturesImpl](_.testTypeOfInEmptyPackage[A])

  @CrossMacro
  def testExprQuoteInEmptyPackage[A]: String =
    CrossMacroBundle[EmptyPackageFixturesImpl](_.testExprQuoteInEmptyPackage[A])
}
