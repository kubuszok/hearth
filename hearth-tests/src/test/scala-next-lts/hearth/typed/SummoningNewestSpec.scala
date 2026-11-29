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
}
