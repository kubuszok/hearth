package hearth
package crossquotes

object CrossByNameSpliceFixtures {

  @CrossMacro
  def testDefaultsWithoutUpcastIntoByName[A]: List[Any] =
    CrossMacroBundle[CrossByNameSpliceFixturesImpl](_.testDefaultsWithoutUpcastIntoByName[A])

  @CrossMacro
  def testDefaultsSplicedIntoStrict[A]: List[Any] =
    CrossMacroBundle[CrossByNameSpliceFixturesImpl](_.testDefaultsSplicedIntoStrict[A])

  @CrossMacro
  def testUpcastLiteralSplicedIntoByName: List[Any] =
    CrossMacroBundle[CrossByNameSpliceFixturesImpl](_.testUpcastLiteralSplicedIntoByName)

  @CrossMacro
  def testDefaultsSplicedIntoByName[A]: List[Any] =
    CrossMacroBundle[CrossByNameSpliceFixturesImpl](_.testDefaultsSplicedIntoByName[A])
}
