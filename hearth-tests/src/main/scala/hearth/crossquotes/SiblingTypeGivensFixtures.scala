package hearth
package crossquotes

import hearth.data.Data

object SiblingTypeGivensFixtures {

  @CrossMacro
  def testSiblingImplicitTypes: Data = CrossMacroBundle[SiblingTypeGivensFixturesImpl](_.testSiblingImplicitTypes)
}
