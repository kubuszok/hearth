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

  inline def testSummoning[A]: Data = ${ testSummoningImpl[A] }
  private def testSummoningImpl[A: Type](using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummoning[A]

  inline def summoningResolved[A]: A = ${ summoningResolvedImpl[A] }
  private def summoningResolvedImpl[A: Type](using q: Quotes): Expr[A] =
    new SummoningFixtures(q).summoningResolved[A]

  inline def testSummoningIgnoring[A, Companion](inline excludedName: String, inline hiding: Boolean): Data =
    ${ testSummoningIgnoringImpl[A, Companion]('excludedName, 'hiding) }
  private def testSummoningIgnoringImpl[A: Type, Companion: Type](excludedName: Expr[String], hiding: Expr[Boolean])(
      using q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummoningIgnoring[A, Companion](excludedName, hiding)

  inline def testSummoningUsing[A, Companion](inline excludedName: String, inline hiding: Boolean): Data =
    ${ testSummoningUsingImpl[A, Companion]('excludedName, 'hiding) }
  private def testSummoningUsingImpl[A: Type, Companion: Type](excludedName: Expr[String], hiding: Expr[Boolean])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummoningUsing[A, Companion](excludedName, hiding)

  inline def testSummoningConfigReused[A, B, Companion](inline excludedName: String): Data =
    ${ testSummoningConfigReusedImpl[A, B, Companion]('excludedName) }
  private def testSummoningConfigReusedImpl[A: Type, B: Type, Companion: Type](excludedName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummoningConfigReused[A, B, Companion](excludedName)

  inline def testSummoningWithGivens[A, G1, Companion](inline excludedName: String, inline hiding: Boolean): Data =
    ${ testSummoningWithGivensImpl[A, G1, Companion]('excludedName, 'hiding) }
  private def testSummoningWithGivensImpl[A: Type, G1: Type, Companion: Type](
      excludedName: Expr[String],
      hiding: Expr[Boolean]
  )(using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummoningWithGivens[A, G1, Companion](excludedName, hiding)

  inline def testSummoningWithGivensTerminals[A, G1, G2]: Data = ${ testSummoningWithGivensTerminalsImpl[A, G1, G2] }
  private def testSummoningWithGivensTerminalsImpl[A: Type, G1: Type, G2: Type](using q: Quotes): Expr[Data] =
    new SummoningFixtures(q).testSummoningWithGivensTerminals[A, G1, G2]

  inline def summoningWithGiven[A, G, Companion](inline excludedName: String, inline hiding: Boolean)(
      inline value: G
  ): A =
    ${ summoningWithGivenImpl[A, G, Companion]('excludedName, 'hiding, 'value) }
  private def summoningWithGivenImpl[A: Type, G: Type, Companion: Type](
      excludedName: Expr[String],
      hiding: Expr[Boolean],
      value: Expr[G]
  )(using q: Quotes): Expr[A] =
    new SummoningFixtures(q).summoningWithGiven[A, G, Companion](excludedName, hiding, value)

  inline def testSummoningConfig[Companion](inline firstName: String, inline secondName: String): Data =
    ${ testSummoningConfigImpl[Companion]('firstName, 'secondName) }
  private def testSummoningConfigImpl[Companion: Type](firstName: Expr[String], secondName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new SummoningFixtures(q).testSummoningConfig[Companion](firstName, secondName)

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
