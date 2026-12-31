package hearth
package typed

import hearth.data.Data

object SummoningFixtures {

  @CrossMacro
  def testSummoningReason[A]: Data = CrossMacroBundle[SummoningFixturesImpl](_.testSummoningReason[A])

  @CrossMacro
  def testSummoningReasonText[A]: String = CrossMacroBundle[SummoningFixturesImpl](_.testSummoningReasonText[A])

  @CrossMacro
  def testCandidateMacroFailure[A]: String = CrossMacroBundle[SummoningFixturesImpl](_.testCandidateMacroFailure[A])

  @CrossMacro
  def testCandidateMacroFailureOf(reason: String): String =
    CrossMacroBundle[SummoningFixturesImpl](_.testCandidateMacroFailureOf(reason))

  @CrossMacro
  def testSummonImplicitWith1[A, G1]: Data = CrossMacroBundle[SummoningFixturesImpl](_.testSummonImplicitWith1[A, G1])

  @CrossMacro
  def testSummonImplicitWith2[A, G1, G2]: Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummonImplicitWith2[A, G1, G2])

  @CrossMacro
  def testSummonImplicitWithExcluded[A, G1, Companion](excludedName: String): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummonImplicitWithExcluded[A, G1, Companion](excludedName))

  @CrossMacro
  def summonWithGiven[A, G](value: G): A = CrossMacroBundle[SummoningFixturesImpl](_.summonWithGiven[A, G](value))

  @CrossMacro
  def testSummonImplicitIgnoring[A, Companion](excludedName: String): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummonImplicitIgnoring[A, Companion](excludedName))

  @CrossMacro
  def testSummoning[A]: Data = CrossMacroBundle[SummoningFixturesImpl](_.testSummoning[A])

  @CrossMacro
  def summoningResolved[A]: A = CrossMacroBundle[SummoningFixturesImpl](_.summoningResolved[A])

  @CrossMacro
  def testSummoningIgnoring[A, Companion](excludedName: String, hiding: Boolean): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningIgnoring[A, Companion](excludedName, hiding))

  @CrossMacro
  def testSummoningUsing[A, Companion](excludedName: String, hiding: Boolean): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningUsing[A, Companion](excludedName, hiding))

  @CrossMacro
  def testSummoningConfigReused[A, B, Companion](excludedName: String): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningConfigReused[A, B, Companion](excludedName))

  @CrossMacro
  def testSummoningWithGivens[A, G1, Companion](excludedName: String, hiding: Boolean): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningWithGivens[A, G1, Companion](excludedName, hiding))

  @CrossMacro
  def testSummoningWithGivensTerminals[A, G1, G2]: Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningWithGivensTerminals[A, G1, G2])

  @CrossMacro
  def summoningWithGiven[A, G, Companion](excludedName: String, hiding: Boolean)(value: G): A =
    CrossMacroBundle[SummoningFixturesImpl](_.summoningWithGiven[A, G, Companion](excludedName, hiding)(value))

  @CrossMacro
  def testSummoningConfig[Companion](firstName: String, secondName: String): Data =
    CrossMacroBundle[SummoningFixturesImpl](_.testSummoningConfig[Companion](firstName, secondName))

  @CrossMacro
  def summonWithGivenExcluding[A, G, Companion](excludedName: String)(value: G): A =
    CrossMacroBundle[SummoningFixturesImpl](_.summonWithGivenExcluding[A, G, Companion](excludedName)(value))
}

/** Auto-derivations meant to be imported, so that they are candidates of the nested implicit searches too. */
object DescribeAuto {

  @CrossMacro
  implicit def derived[A]: hearth.examples.summoning.Describe[A] =
    CrossMacroBundle[SummoningFixturesImpl](_.deriveDescribe[A])
}
object DescribeConstantAuto {

  @CrossMacro
  implicit def derived[A]: hearth.examples.summoning.Describe[A] =
    CrossMacroBundle[SummoningFixturesImpl](_.deriveDescribeConstant[A])
}
