package hearth
package typed

object KebsPortingFixtures {

  @CrossMacro
  def testChildTypesOf[A]: String = CrossMacroBundle[KebsPortingFixturesImpl](_.testChildTypesOf[A])

  @CrossMacro
  def testCasesOf[A]: List[A] = CrossMacroBundle[KebsPortingFixturesImpl](_.testCasesOf[A])

  @CrossMacro
  def testChildrenNamesOf[A]: String = CrossMacroBundle[KebsPortingFixturesImpl](_.testChildrenNamesOf[A])
}
