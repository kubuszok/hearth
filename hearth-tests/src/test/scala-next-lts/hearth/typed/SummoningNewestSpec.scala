package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]]. Excluding implicits needs Scala 3.7.0+ on Scala 3. */
final class SummoningNewestSpec extends MacroSuite {

  group("Expr.summonImplicitWith with excluded implicits") {
    import SummoningFixtures.*

    test("does not use an excluded candidate") {
      testSummonImplicitWithExcluded[Encoder[Page[Item]], Encoder[Item], Page.type]("encoder") <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(false)
      )
    }

    test("still finds the instance when an unrelated candidate is excluded") {
      testSummonImplicitWithExcluded[Encoder[Page[Item]], Encoder[Item], Page.type]("decoder") <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data("hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"))
      )
    }
  }

  group("Expr.summoning with ignored implicits") {
    import SummoningFixtures.*

    test("ignoring does not use an ignored candidate") {
      testSummoningIgnoring[Encoder[Page[Int]], Page.type]("encoder", true) <==> Data.map("found" -> Data(false))
      testSummoningIgnoring[Encoder[Page[Int]], Page.type]("encoder", false) <==> Data.map("found" -> Data(false))
    }

    test("ignoring an unrelated candidate still finds the instance") {
      testSummoningIgnoring[Encoder[Page[Int]], Page.type]("decoder", true) <==> Data.map("found" -> Data(true))
      testSummoningIgnoring[Encoder[Page[Int]], Page.type]("decoder", false) <==> Data.map("found" -> Data(true))
    }

    test("using takes the settings of a config") {
      testSummoningUsing[Encoder[Page[Int]], Page.type]("encoder", true) <==> Data.map(
        "found" -> Data(false),
        "builder.config == config" -> Data(true)
      )
      testSummoningUsing[Encoder[Page[Int]], Page.type]("decoder", false) <==> Data.map(
        "found" -> Data(true),
        "builder.config == config" -> Data(true)
      )
    }

    test("one config is reused for searches of different types") {
      testSummoningConfigReused[Encoder[Page[Int]], Encoder[Page[List[Int]]], Page.type]("encoder") <==> Data.map(
        "A" -> Data(false),
        "B" -> Data(false)
      )
      testSummoningConfigReused[Encoder[Page[Int]], Encoder[Page[List[Int]]], Page.type]("decoder") <==> Data.map(
        "A" -> Data(true),
        "B" -> Data(true)
      )
    }

    test("withGivens does not use an ignored candidate") {
      testSummoningWithGivens[Encoder[Page[Item]], Encoder[Item], Page.type]("encoder", true) <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(false)
      )
    }

    test("withGivens with an unrelated candidate ignored finds and builds the instance") {
      testSummoningWithGivens[Encoder[Page[Item]], Encoder[Item], Page.type]("decoder", true) <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data("hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"))
      )
      val itemEncoder: Encoder[Item] = new Encoder[Item] {
        def encode(value: Item): String = s"item:${value.n}"
      }
      summoningWithGiven[Encoder[Page[Item]], Encoder[Item], Page.type]("decoder", true)(itemEncoder).encode(
        Page(List(Item(1)))
      ) <==> "Page(item:1)"
    }
  }
}
