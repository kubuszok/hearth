package hearth
package crossquotes

import hearth.data.Data

object UserCtorFixtures {

  @CrossMacro
  def testUserCtorsOfEveryKind: Data = CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsOfEveryKind)

  @CrossMacro
  def testUserCtorsOfAliasesAndVariance: Data =
    CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsOfAliasesAndVariance)

  @CrossMacro
  def testUserCtorsComposed: Data = CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsComposed)

  @CrossMacro
  def testUserCtorsMisused: Data = CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsMisused)

  @CrossMacro
  def testUserCtorsOnDecomposedConstructors: Data =
    CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsOnDecomposedConstructors)

  @CrossMacro
  def testUserCtorOnType[A, Sub]: Data = CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorOnType[A, Sub])

  @CrossMacro
  def testUserCtorsBounds: Data = CrossMacroBundle[UserCtorFixturesImpl](_.testUserCtorsBounds)
}
