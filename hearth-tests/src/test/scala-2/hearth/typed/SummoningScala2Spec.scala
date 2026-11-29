package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]] */
final class SummoningScala2Spec extends MacroSuite {

  group("SummoningResult.reason (Scala 2)") {
    import SummoningFixtures.*

    test("is the message of a non-silent implicitly[A]") {
      testSummoningReasonText[Encoder[Item]] <==>
        "could not find implicit value for parameter e: hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"
    }

    test("a candidate whose macro throws is found, since the compiler reports the exception where it is used") {
      testSummoningReason[Crashing[Int]] <==> Data.map(
        "found" -> Data(true),
        "hasReason" -> Data(false),
        "isCandidateMacroFailure" -> Data(false)
      )
    }
  }
}
