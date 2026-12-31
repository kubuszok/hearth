package hearth
package crossquotes

import hearth.data.Data

object CtorEvidenceRulesFixtures {

  @CrossMacro
  def testEvidencesOutsideOfTheMethod: Data =
    CrossMacroBundle[CtorEvidenceRulesFixturesImpl](_.testEvidencesOutsideOfTheMethod)

  @CrossMacro
  def testBuiltInEvidenceWins: Data = CrossMacroBundle[CtorEvidenceRulesFixturesImpl](_.testBuiltInEvidenceWins)

  @CrossMacro
  def testInnerEvidenceShadowsOuter: Data =
    CrossMacroBundle[CtorEvidenceRulesFixturesImpl](_.testInnerEvidenceShadowsOuter)

  @CrossMacro
  def testBoundedEvidences: Data = CrossMacroBundle[CtorEvidenceRulesFixturesImpl](_.testBoundedEvidences)
}
