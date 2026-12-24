package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]]. Excluding implicits needs Scala 2.13.17+. */
final class SummoningNewestScala2Spec extends MacroSuite {

  group("Excluded implicits imported at the expansion site (Scala 2)") {
    import SummoningFixtures.*

    test("Expr.summoning hiding them does not use one for a dependency of a candidate either") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummoningIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived", true) <==> Data.map(
        "found" -> Data(false)
      )
    }

    test("Expr.summoning not hiding them uses one for a dependency of a candidate, as the compiler does") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummoningIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived", false) <==> Data.map(
        "found" -> Data(true)
      )
    }

    test("Expr.summoning withGivens hiding them uses the given rather than the ignored implicit for a dependency") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummoningWithGivens[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived", true) <==>
        Data.map(
          "found" -> Data(true),
          "usedGivens" -> Data.list(Data("hearth.examples.summoning.Describe[hearth.examples.summoning.Item]"))
        )
      val itemDescribe = Describe.const[Item]("supplied")
      summoningWithGiven[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived", true)(
        itemDescribe
      ).describe(Page(List(Item(1)))) <==> "Page(supplied)"
    }

    test(
      "Expr.summoning withGivens not hiding them prefers the ignored implicit over the given, as the compiler does"
    ) {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummoningWithGivens[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived", false) <==>
        Data.map(
          "found" -> Data(true),
          "usedGivens" -> Data.list()
        )
    }

    test("Expr.summonImplicitIgnoring does not use one for a dependency of a candidate either") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummonImplicitIgnoring[Describe[Page[Item]], DescribeConstantAuto.type]("derived") <==> Data.map(
        "found" -> Data(false)
      )
    }

    test("Expr.summonImplicitWith uses the given rather than the excluded implicit for a dependency") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      testSummonImplicitWithExcluded[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type](
        "derived"
      ) <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data("hearth.examples.summoning.Describe[hearth.examples.summoning.Item]"))
      )
    }

    test("the instance built by Expr.summonImplicitWith uses the supplied given, not the excluded implicit") {
      import DescribeConstantAuto.derived
      val _ = derived[Item]
      val itemDescribe = Describe.const[Item]("supplied")
      summonWithGivenExcluding[Describe[Page[Item]], Describe[Item], DescribeConstantAuto.type]("derived")(
        itemDescribe
      ).describe(Page(List(Item(1)))) <==> "Page(supplied)"
    }

    test("an auto-derivation that excludes itself does not expand itself again in a nested search") {
      import DescribeAuto.derived
      derived[Item].describe(Item(1)) <==> "derived"
    }
  }
}
