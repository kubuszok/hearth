package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]]. Excluding implicits needs Scala 3.7.0+. */
final class SummoningNewestScala3Spec extends MacroSuite {

  group("Excluded implicits imported at the expansion site (Scala 3)") {
    import SummoningFixtures.*

    test("Expr.summonImplicitIgnoringOnlyCandidates uses one for a dependency of a candidate, as the compiler does") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummonImplicitIgnoringOnlyCandidates[Describe[Page[Item]], DescribeConstantAuto.type]("derived") <==> Data
        .map(
          "found" -> Data(true)
        )
    }

    test("Expr.summonImplicitIgnoring still uses one for a dependency of a candidate") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummonImplicitIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived") <==> Data.map(
        "found" -> Data(true)
      )
    }

    test("Expr.summonImplicitWith still prefers the excluded implicit over the given for a dependency") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummonImplicitWithExcluded[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type](
        "derived"
      ) <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list()
      )
    }

    test("an auto-derivation that excludes itself is expanded again in a nested search, which ends") {
      import DescribeAuto.derived
      derived[Item].describe(Item(1)) <==> "derived, and a user's instance for a page was found"
    }
  }
}
