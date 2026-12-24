package hearth
package crossquotes

import hearth.data.Data

final class CtorEvidenceRulesSpec extends MacroSuite {

  private val alg = Data.map(
    "Type.of" -> Data("hearth.examples.userctors.Alg[scala.Option, scala.Int]"),
    "Expr.quote" -> Data(true)
  )

  group("Cross-Quotes: type constructor evidences") {

    test("are found in enclosing classes and traits, and among imported implicits") {
      CtorEvidenceRulesFixtures.testEvidencesOutsideOfTheMethod <==> Data.map(
        "class member" -> alg,
        "trait member" -> alg,
        "named import" -> alg,
        "wildcard import" -> alg
      )
    }

    test("the built-in one (Type.CtorN) wins over other evidences of the same constructor") {
      CtorEvidenceRulesFixtures.testBuiltInEvidenceWins <==> Data("scala.util.Either[scala.Boolean, scala.Char]")
    }

    test("an inner evidence with the same name shadows the outer one") {
      CtorEvidenceRulesFixtures.testInnerEvidenceShadowsOuter <==> Data(
        "hearth.examples.userctors.OtherAlg[scala.Option, scala.Int]"
      )
    }

    test("bounded ones (Type.CtorN.UpperBounded, Type.CtorN.Bounded, user-defined) are used by quotes") {
      CtorEvidenceRulesFixtures.testBoundedEvidences <==> Data.map(
        "upper-bounded built-in" -> Data.map(
          "Type.of" -> Data("hearth.crossquotes.BoundedCtors.F1[hearth.crossquotes.BoundedCtors.SubMarker]"),
          "Expr.quote" -> Data(true)
        ),
        "bounded built-in" -> Data.map(
          "Type.of" -> Data("hearth.crossquotes.BoundedCtors.G1[hearth.crossquotes.BoundedCtors.Marker]"),
          "Expr.quote" -> Data(true)
        ),
        "bounded user-defined" -> Data.map(
          "Type.of" -> Data("hearth.examples.userctors.ValBox[scala.Long, scala.Option]"),
          "Expr.quote" -> Data(true)
        )
      )
    }
  }
}
