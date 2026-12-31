package hearth
package crossquotes

import hearth.data.Data

object GeneratedCtorFixtures {

  @CrossMacro
  def testUserCtorsOfEveryKind: Data = CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsOfEveryKind)

  @CrossMacro
  def testUserCtorsOfAliasesAndVariance: Data =
    CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsOfAliasesAndVariance)

  @CrossMacro
  def testUserCtorsComposed: Data = CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsComposed)

  @CrossMacro
  def testUserCtorsMisused: Data = CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsMisused)

  @CrossMacro
  def testUserCtorsOnDecomposedConstructors: Data =
    CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsOnDecomposedConstructors)

  @CrossMacro
  def testUserCtorOnType[A, Sub]: Data = CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorOnType[A, Sub])

  @CrossMacro
  def testUserCtorsBounds: Data = CrossMacroBundle[GeneratedCtorFixturesImpl](_.testUserCtorsBounds)
}
