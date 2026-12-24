package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[ExprsFixturesImpl]] and [[ExprsEdgeCasesFixturesImpl]] */
final class ExprsSemiEvalSameRunScala2Spec extends MacroSuite {

  group("method Expr.semiEval of definitions compiled together with the expansion (Scala 2)") {
    import ExprsFixtures.testSemiEval

    test("evaluates vals, implicits and default values from the typed trees of a file type-checked earlier") {
      import ExprsEdgeCasesFixtures.{testSemiEvalApply, testSemiEvalDefaultValues}
      testSemiEval(AaaSemiEvalTypedEarlier.derived) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("43"),
        "class" -> Data("java.lang.Integer")
      )
      testSemiEvalApply(AaaSemiEvalTypedEarlier.transform, "abc") <==> Data("ABC (java.lang.String)")
      testSemiEvalDefaultValues[AaaSemiEvalTypedEarlier.WithDefaults] <==> Data.map(
        "option" -> Data("Some(3) (scala.Some)"),
        "size" -> Data("4 (java.lang.Integer)")
      )
    }

    test("refuses vals whose definitions refer to each other") {
      testSemiEval(AaaSemiEvalTypedEarlier.ping) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(Data("Cannot semi-evaluate ping: its definition refers to itself"))
      )
    }

    test("refuses a val of an object in a file that is still being type-checked") {
      testSemiEval(SemiEvalSameModule.answer) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data(
            "Cannot semi-evaluate answer: hearth.typed.SemiEvalSameModule is compiled together with the code " +
              "expanding the macro, so it cannot be loaded at compile time (its right-hand side is used instead " +
              "when its file was type-checked earlier in the same run)"
          )
        )
      )
    }
  }
}
