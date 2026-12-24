package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class CtorEvidenceRulesFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with CtorEvidenceRulesFixturesImpl {

  def testEvidencesOutsideOfTheMethodImpl: c.Expr[Data] = testEvidencesOutsideOfTheMethod

  def testBuiltInEvidenceWinsImpl: c.Expr[Data] = testBuiltInEvidenceWins

  def testInnerEvidenceShadowsOuterImpl: c.Expr[Data] = testInnerEvidenceShadowsOuter

  def testBoundedEvidencesImpl: c.Expr[Data] = testBoundedEvidences
}

object CtorEvidenceRulesFixtures {

  def testEvidencesOutsideOfTheMethod: Data = macro CtorEvidenceRulesFixtures.testEvidencesOutsideOfTheMethodImpl

  def testBuiltInEvidenceWins: Data = macro CtorEvidenceRulesFixtures.testBuiltInEvidenceWinsImpl

  def testInnerEvidenceShadowsOuter: Data = macro CtorEvidenceRulesFixtures.testInnerEvidenceShadowsOuterImpl

  def testBoundedEvidences: Data = macro CtorEvidenceRulesFixtures.testBoundedEvidencesImpl
}
