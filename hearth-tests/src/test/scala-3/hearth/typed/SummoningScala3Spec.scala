package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]] */
final class SummoningScala3Spec extends MacroSuite {

  private val itemEncoder: Encoder[Item] = new Encoder[Item] {
    def encode(value: Item): String = s"item:${value.n}"
  }

  group("SummoningResult.reason (Scala 3)") {
    import SummoningFixtures.*

    test("is the explanation of the failed implicit search, naming the missing nested instance") {
      testSummoningReasonText[Encoder[Page[Item]]] <==>
        "no implicit values were found that match type hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"
    }

    test("tells a candidate whose macro threw an exception from a candidate that does not apply") {
      testSummoningReason[Crashing[Int]] <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(true)
      )
    }
  }

  group("SummoningResult.candidateMacroFailure (Scala 3)") {
    import SummoningFixtures.*

    test("is the exception that the candidate's macro threw, with its message") {
      testCandidateMacroFailure[Crashing[Int]] <==>
        "Exception occurred while executing macro expansion. java.lang.IllegalStateException: the candidate's macro crashed"
    }
  }

  group("Expr.summonImplicitWith (Scala 3)") {
    import SummoningFixtures.*

    test("uses the given for a candidate defined as a given with a using clause") {
      testSummonImplicitWith1[Encoder[Boxed[Item]], Encoder[Item]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data("hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"))
      )
      summonWithGiven[Encoder[Boxed[Item]], Encoder[Item]](itemEncoder).encode(Boxed(Item(3))) <==> "Boxed(item:3)"
    }

    test("reports a crashed candidate's macro") {
      testSummonImplicitWith1[Crashing[Page[Item]], Encoder[Item]] <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(true)
      )
    }
  }
}
