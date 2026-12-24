package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]]. Excluding implicits needs Scala 3.7.0+. */
final class SummoningNewestScala3Spec extends MacroSuite {

  group("Excluded implicits imported at the expansion site (Scala 3)") {
    import SummoningFixtures.*

    test("Expr.summoning uses one for a dependency of a candidate, whether hiding them or not") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummoningIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived", true) <==> Data.map(
        "found" -> Data(true)
      )
      testSummoningIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived", false) <==> Data.map(
        "found" -> Data(true)
      )
    }

    test("Expr.summoning withGivens prefers the ignored implicit over the given, whether hiding them or not") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      val expected = Data.map("found" -> Data(true), "usedGivens" -> Data.list())
      testSummoningWithGivens[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived", true) <==>
        expected
      testSummoningWithGivens[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived", false) <==>
        expected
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
