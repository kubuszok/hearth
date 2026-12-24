package hearth
package crossquotes

import hearth.data.Data

final class CtorMarkerSpec extends MacroSuite {

  group("Cross-Quotes: implicit values extending Type.Ctor are evidences of their last type argument") {

    test(
      "for a kind without a built-in constructor (F[_[_], _]) in Type.of, Expr.quote, nested quotes, lambdas, anonymous classes"
    ) {
      CtorMarkerFixtures.testEvidenceOfUnsupportedKind <==> Data.map(
        "Type.of" -> Data(
          "scala.Option[hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]]"
        ),
        "Expr.quote" -> Data(true),
        "lambda" -> Data(true),
        "anonymous class" -> Data("anonymous class"),
        "nested" -> Data("hearth.examples.kinds.HigherKindedWithExtra[scala.Some, scala.Long] true")
      )
    }

    test("for a kind with a built-in constructor (F[_, _]) when the evidence has another type") {
      CtorMarkerFixtures.testEvidenceOfOtherTypeForSupportedKind <==> Data.map(
        "Type.of" -> Data("hearth.examples.kinds.Arity2[scala.Boolean, scala.Char]"),
        "Expr.quote" -> Data(true)
      )
    }
  }
}
