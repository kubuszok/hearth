package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class CtorEvidenceRulesFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      CtorEvidenceRulesFixturesImpl

object CtorEvidenceRulesFixtures {

  inline def testEvidencesOutsideOfTheMethod: Data = ${ testEvidencesOutsideOfTheMethodImpl }
  private def testEvidencesOutsideOfTheMethodImpl(using q: Quotes): Expr[Data] =
    new CtorEvidenceRulesFixtures(q).testEvidencesOutsideOfTheMethod

  inline def testBuiltInEvidenceWins: Data = ${ testBuiltInEvidenceWinsImpl }
  private def testBuiltInEvidenceWinsImpl(using q: Quotes): Expr[Data] =
    new CtorEvidenceRulesFixtures(q).testBuiltInEvidenceWins

  inline def testInnerEvidenceShadowsOuter: Data = ${ testInnerEvidenceShadowsOuterImpl }
  private def testInnerEvidenceShadowsOuterImpl(using q: Quotes): Expr[Data] =
    new CtorEvidenceRulesFixtures(q).testInnerEvidenceShadowsOuter

  inline def testBoundedEvidences: Data = ${ testBoundedEvidencesImpl }
  private def testBoundedEvidencesImpl(using q: Quotes): Expr[Data] =
    new CtorEvidenceRulesFixtures(q).testBoundedEvidences
}
