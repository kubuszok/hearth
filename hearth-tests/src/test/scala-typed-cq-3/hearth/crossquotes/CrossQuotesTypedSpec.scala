package hearth
package crossquotes

import hearth.data.Data

/** Calls that look like Cross-Quotes but are not Hearth's, outside of any macro code. */
object CrossQuotesTypedLookalikes {

  object Expr {
    def quote(i: Int): Int = i * 10
    def splice(s: String): String = s.reverse
  }

  object Type {
    def of[A]: String = "not a type"
  }

  def evaluate: Data = Data.map(
    "Expr.quote" -> Data(Expr.quote(4)),
    "Expr.splice" -> Data(Expr.splice("cba")),
    "Type.of" -> Data(Type.of[Int])
  )
}

/** Fixtures are in [[CrossQuotesTypedFixturesImpl]]. */
final class CrossQuotesTypedSpec extends MacroSuite {

  group("Typed (symbol-aware) Cross-Quotes on Scala 3") {

    test("should leave Expr.quote/Expr.splice/Type.of lookalikes in macro code alone") {
      CrossQuotesTypedFixtures.testLookalikes(42) <==> Data.map(
        "lookalike Expr.quote/Expr.splice" -> Data(21),
        "lookalike Type.of" -> Data("lookalike Type.of"),
        "Cross-Quotes next to them" -> Data("42!")
      )
    }

    test("should leave Expr.quote/Expr.splice/Type.of lookalikes outside macro code alone") {
      CrossQuotesTypedLookalikes.evaluate <==> Data.map(
        "Expr.quote" -> Data(40),
        "Expr.splice" -> Data("abc"),
        "Type.of" -> Data("not a type")
      )
    }
  }
}
