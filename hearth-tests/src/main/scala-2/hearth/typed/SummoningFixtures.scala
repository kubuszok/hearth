package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class SummoningFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with SummoningFixturesImpl {

  def testSummoningReasonImpl[A: c.WeakTypeTag]: c.Expr[Data] = testSummoningReason[A]

  def testSummoningReasonTextImpl[A: c.WeakTypeTag]: c.Expr[String] = testSummoningReasonText[A]

  def testCandidateMacroFailureImpl[A: c.WeakTypeTag]: c.Expr[String] = testCandidateMacroFailure[A]

  def testCandidateMacroFailureOfImpl(reason: c.Expr[String]): c.Expr[String] = testCandidateMacroFailureOf(reason)

  def testSummonImplicitWith1Impl[A: c.WeakTypeTag, G1: c.WeakTypeTag]: c.Expr[Data] = testSummonImplicitWith1[A, G1]

  def testSummonImplicitWith2Impl[A: c.WeakTypeTag, G1: c.WeakTypeTag, G2: c.WeakTypeTag]: c.Expr[Data] =
    testSummonImplicitWith2[A, G1, G2]

  def testSummonImplicitWithExcludedImpl[A: c.WeakTypeTag, G1: c.WeakTypeTag, Companion: c.WeakTypeTag](
      excludedName: c.Expr[String]
  ): c.Expr[Data] = testSummonImplicitWithExcluded[A, G1, Companion](excludedName)

  def summonWithGivenImpl[A: c.WeakTypeTag, G: c.WeakTypeTag](value: c.Expr[G]): c.Expr[A] =
    summonWithGiven[A, G](value)

  def testSummonImplicitIgnoringImpl[A: c.WeakTypeTag, Companion: c.WeakTypeTag](
      excludedName: c.Expr[String]
  ): c.Expr[Data] = testSummonImplicitIgnoring[A, Companion](excludedName)

  def testSummonImplicitIgnoringOnlyCandidatesImpl[A: c.WeakTypeTag, Companion: c.WeakTypeTag](
      excludedName: c.Expr[String]
  ): c.Expr[Data] = testSummonImplicitIgnoringOnlyCandidates[A, Companion](excludedName)

  def summonWithGivenExcludingImpl[A: c.WeakTypeTag, G: c.WeakTypeTag, Companion: c.WeakTypeTag](
      excludedName: c.Expr[String]
  )(value: c.Expr[G]): c.Expr[A] = summonWithGivenExcluding[A, G, Companion](excludedName, value)

  def deriveDescribeImpl[A: c.WeakTypeTag]: c.Expr[hearth.examples.summoning.Describe[A]] = deriveDescribe[A]

  def deriveDescribeConstantImpl[A: c.WeakTypeTag]: c.Expr[hearth.examples.summoning.Describe[A]] =
    deriveDescribeConstant[A]
}

/** Auto-derivations meant to be imported, so that they are candidates of the nested implicit searches too. */
object DescribeAuto {

  implicit def derived[A]: hearth.examples.summoning.Describe[A] = macro SummoningFixtures.deriveDescribeImpl[A]
}
object DescribeConstantAuto {

  implicit def derived[A]: hearth.examples.summoning.Describe[A] =
    macro SummoningFixtures.deriveDescribeConstantImpl[A]
}

object SummoningFixtures {

  def testSummoningReason[A]: Data = macro SummoningFixtures.testSummoningReasonImpl[A]

  def testSummoningReasonText[A]: String = macro SummoningFixtures.testSummoningReasonTextImpl[A]

  def testCandidateMacroFailure[A]: String = macro SummoningFixtures.testCandidateMacroFailureImpl[A]

  def testCandidateMacroFailureOf(reason: String): String = macro SummoningFixtures.testCandidateMacroFailureOfImpl

  def testSummonImplicitWith1[A, G1]: Data = macro SummoningFixtures.testSummonImplicitWith1Impl[A, G1]

  def testSummonImplicitWith2[A, G1, G2]: Data = macro SummoningFixtures.testSummonImplicitWith2Impl[A, G1, G2]

  def testSummonImplicitWithExcluded[A, G1, Companion](excludedName: String): Data =
    macro SummoningFixtures.testSummonImplicitWithExcludedImpl[A, G1, Companion]

  def summonWithGiven[A, G](value: G): A = macro SummoningFixtures.summonWithGivenImpl[A, G]

  def testSummonImplicitIgnoring[A, Companion](excludedName: String): Data =
    macro SummoningFixtures.testSummonImplicitIgnoringImpl[A, Companion]
  def testSummonImplicitIgnoringOnlyCandidates[A, Companion](excludedName: String): Data =
    macro SummoningFixtures.testSummonImplicitIgnoringOnlyCandidatesImpl[A, Companion]

  def summonWithGivenExcluding[A, G, Companion](excludedName: String)(value: G): A =
    macro SummoningFixtures.summonWithGivenExcludingImpl[A, G, Companion]
}
