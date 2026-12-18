package hearth
package typed

import hearth.data.Data
import hearth.examples.summoning.*

/** Macro implementation is in [[SummoningFixturesImpl]] */
final class SummoningSpec extends MacroSuite {

  private val itemEncoderType = "hearth.examples.summoning.Encoder[hearth.examples.summoning.Item]"
  private val unrelatedEncoderType = "hearth.examples.summoning.Encoder[hearth.examples.summoning.Unrelated]"

  private val itemEncoder: Encoder[Item] = new Encoder[Item] {
    def encode(value: Item): String = s"item:${value.n}"
  }

  group("SummoningResult.reason") {
    import SummoningFixtures.*

    test("is the compiler's explanation of a failed search") {
      testSummoningReason[Encoder[Item]] <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(false)
      )
    }

    test("is empty for a found instance") {
      testSummoningReason[Encoder[Int]] <==> Data.map(
        "found" -> Data(true),
        "hasReason" -> Data(false),
        "isCandidateMacroFailure" -> Data(false)
      )
    }
  }

  group("SummoningResult.candidateMacroFailure") {
    import SummoningFixtures.*

    test("is empty when the search did not fail because a candidate's macro threw") {
      testCandidateMacroFailure[Encoder[Item]] <==> "<none>"
      testCandidateMacroFailure[Encoder[Int]] <==> "<none>"
    }

    test("keeps the exception and its message, without the stack trace") {
      testCandidateMacroFailureOf(
        "Exception occurred while executing macro expansion.\njava.lang.IllegalStateException: boom\n\tat example.Macros$.impl(Macros.scala:14)\n\tat example.Macros$.inline$impl(Macros.scala:10)\n"
      ) <==> "Exception occurred while executing macro expansion. java.lang.IllegalStateException: boom"
    }

    test("keeps a message of several lines") {
      testCandidateMacroFailureOf(
        "Exception occurred while executing macro expansion.\njava.lang.RuntimeException: first line\nsecond line\n\tat example.Macros$.impl(Macros.scala:1)\n"
      ) <==> "Exception occurred while executing macro expansion. java.lang.RuntimeException: first line second line"
    }

    test("starts at the failure of a Scala 2 explanation, and skips what precedes it") {
      testCandidateMacroFailureOf(
        "Some context\nexception during macro expansion:\njava.lang.IllegalStateException: boom\n\tat example.Macros$.impl(Macros.scala:14)\n"
      ) <==> "exception during macro expansion: java.lang.IllegalStateException: boom"
    }
  }

  group("Expr.summonImplicitWith") {
    import SummoningFixtures.*

    test("finds a generic instance that needs one of the givens, and reports it as used") {
      testSummonImplicitWith1[Encoder[Page[Item]], Encoder[Item]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data(itemEncoderType))
      )
    }

    test("builds the instance with the supplied value of the given") {
      summonWithGiven[Encoder[Page[Item]], Encoder[Item]](itemEncoder).encode(Page(List(Item(1), Item(2)))) <==>
        "Page(item:1,item:2)"
    }

    test("uses the given for a type mentioned deeper in the searched type") {
      testSummonImplicitWith1[Encoder[List[Page[Item]]], Encoder[Item]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data(itemEncoderType))
      )
      summonWithGiven[Encoder[List[Page[Item]]], Encoder[Item]](itemEncoder).encode(List(Page(List(Item(1))))) <==>
        "[Page(item:1)]"
    }

    test("reports only the givens that the found instance uses") {
      testSummonImplicitWith2[Encoder[Page[Item]], Encoder[Item], Encoder[Unrelated]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data(itemEncoderType))
      )
      testSummonImplicitWith2[Encoder[Pair[Item, Unrelated]], Encoder[Item], Encoder[Unrelated]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data(itemEncoderType), Data(unrelatedEncoderType))
      )
    }

    test("reports no used givens for an instance that does not need them") {
      testSummonImplicitWith1[Encoder[List[Int]], Encoder[Item]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list()
      )
    }

    test("uses the given of a covariant type class") {
      testSummonImplicitWith1[Decoder[Page[Item]], Decoder[Item]] <==> Data.map(
        "found" -> Data(true),
        "usedGivens" -> Data.list(Data("hearth.examples.summoning.Decoder[hearth.examples.summoning.Item]"))
      )
      val itemDecoder: Decoder[Item] = new Decoder[Item] {
        def decode(value: String): Item = Item(value.toInt)
      }
      summonWithGiven[Decoder[Page[Item]], Decoder[Item]](itemDecoder).decode("1,2") ==> Page(List(Item(1), Item(2)))
    }

    test("fails with a reason when the givens do not help") {
      testSummonImplicitWith1[Encoder[Page[Unrelated]], Encoder[Item]] <==> Data.map(
        "found" -> Data(false),
        "hasReason" -> Data(true),
        "isCandidateMacroFailure" -> Data(false)
      )
    }
  }
}
