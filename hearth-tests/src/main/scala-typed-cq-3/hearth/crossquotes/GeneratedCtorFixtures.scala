package hearth
package crossquotes

import hearth.data.Data

import scala.quoted.*

final private class GeneratedCtorFixtures(q: Quotes) extends MacroCommonsScala3(using q), GeneratedCtorFixturesImpl

object GeneratedCtorFixtures {

  inline def testUserCtorsOfEveryKind: Data = ${ testUserCtorsOfEveryKindImpl }
  private def testUserCtorsOfEveryKindImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsOfEveryKind

  inline def testUserCtorsOfAliasesAndVariance: Data = ${ testUserCtorsOfAliasesAndVarianceImpl }
  private def testUserCtorsOfAliasesAndVarianceImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsOfAliasesAndVariance

  inline def testUserCtorsComposed: Data = ${ testUserCtorsComposedImpl }
  private def testUserCtorsComposedImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsComposed

  inline def testUserCtorsMisused: Data = ${ testUserCtorsMisusedImpl }
  private def testUserCtorsMisusedImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsMisused

  inline def testUserCtorsBounds: Data = ${ testUserCtorsBoundsImpl }
  private def testUserCtorsBoundsImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsBounds

  inline def testUserCtorsInQuotes: Data = ${ testUserCtorsInQuotesImpl }
  private def testUserCtorsInQuotesImpl(using q: Quotes): Expr[Data] =
    new GeneratedCtorFixtures(q).testUserCtorsInQuotes
}
