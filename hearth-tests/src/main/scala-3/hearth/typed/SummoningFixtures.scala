package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class SummoningFixtures(q: Quotes) extends MacroCommonsScala3(using q), SummoningFixturesImpl

object SummoningFixtures {

  inline def testSummoningReason[A]: Data = ${ testSummoningReasonImpl[A] }
  private def testSummoningReasonImpl[A: Type](using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummoningReason[A]

  inline def testSummoningReasonText[A]: String = ${ testSummoningReasonTextImpl[A] }
  private def testSummoningReasonTextImpl[A: Type](using q: Quotes): Expr[String] =
    new SummoningFixtures(q).testSummoningReasonText[A]

  inline def testCandidateMacroFailure[A]: String = ${ testCandidateMacroFailureImpl[A] }
  private def testCandidateMacroFailureImpl[A: Type](using q: Quotes): Expr[String] =
    new SummoningFixtures(q).testCandidateMacroFailure[A]

  inline def testCandidateMacroFailureOf(inline reason: String): String = ${ testCandidateMacroFailureOfImpl('reason) }
  private def testCandidateMacroFailureOfImpl(reason: Expr[String])(using q: Quotes): Expr[String] =
    new SummoningFixtures(q).testCandidateMacroFailureOf(reason)

  inline def testSummonImplicitWith1[A, G1]: Data = ${ testSummonImplicitWith1Impl[A, G1] }
  private def testSummonImplicitWith1Impl[A: Type, G1: Type](using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummonImplicitWith1[A, G1]

  inline def testSummonImplicitWith2[A, G1, G2]: Data = ${ testSummonImplicitWith2Impl[A, G1, G2] }
  private def testSummonImplicitWith2Impl[A: Type, G1: Type, G2: Type](using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummonImplicitWith2[A, G1, G2]

  inline def testSummonImplicitWithExcluded[A, G1, Companion](inline excludedName: String): Data =
    ${ testSummonImplicitWithExcludedImpl[A, G1, Companion]('excludedName) }
  private def testSummonImplicitWithExcludedImpl[A: Type, G1: Type, Companion: Type](excludedName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummonImplicitWithExcluded[A, G1, Companion](excludedName)

  inline def summonWithGiven[A, G](inline value: G): A = ${ summonWithGivenImpl[A, G]('value) }
  private def summonWithGivenImpl[A: Type, G: Type](value: Expr[G])(using q: Quotes): Expr[A] =
    new SummoningFixtures(q).summonWithGiven[A, G](value)

  inline def testSummonImplicitIgnoring[A, Companion](inline excludedName: String): Data =
    ${ testSummonImplicitIgnoringImpl[A, Companion]('excludedName) }
  private def testSummonImplicitIgnoringImpl[A: Type, Companion: Type](excludedName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummonImplicitIgnoring[A, Companion](excludedName)

  inline def testSummonImplicitIgnoringOnlyCandidates[A, Companion](inline excludedName: String): Data =
    ${ testSummonImplicitIgnoringOnlyCandidatesImpl[A, Companion]('excludedName) }
  private def testSummonImplicitIgnoringOnlyCandidatesImpl[A: Type, Companion: Type](excludedName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummonImplicitIgnoringOnlyCandidates[A, Companion](excludedName)

  inline def summonWithGivenExcluding[A, G, Companion](inline excludedName: String)(inline value: G): A =
    ${ summonWithGivenExcludingImpl[A, G, Companion]('excludedName, 'value) }
  private def summonWithGivenExcludingImpl[A: Type, G: Type, Companion: Type](
      excludedName: Expr[String],
      value: Expr[G]
  )(using q: Quotes): Expr[A] =
    new SummoningFixtures(q).summonWithGivenExcluding[A, G, Companion](excludedName, value)

  def deriveDescribeImpl[A: Type](using q: Quotes): Expr[hearth.examples.summoning.Describe[A]] =
    new SummoningFixtures(q).deriveDescribe[A]

  def deriveDescribeConstantImpl[A: Type](using
      q: Quotes
  ): Expr[hearth.examples.summoning.Describe[A]] =
    new SummoningFixtures(q).deriveDescribeConstant[A]
}

/** Auto-derivations meant to be imported, so that they are candidates of the nested implicit searches too. */
object DescribeAuto {

  implicit inline def derived[A]: hearth.examples.summoning.Describe[A] = ${ SummoningFixtures.deriveDescribeImpl[A] }
}
object DescribeConstantAuto {

  implicit inline def derived[A]: hearth.examples.summoning.Describe[A] =
    ${ SummoningFixtures.deriveDescribeConstantImpl[A] }
}
