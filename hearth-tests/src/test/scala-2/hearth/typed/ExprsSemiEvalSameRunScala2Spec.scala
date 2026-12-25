package hearth
package typed

import hearth.data.Data

/** Type-checked before the spec below, in the same file. */
object SemiEvalEarlierInTheSameFile {
  val ascribed: String = "^(emu)[a-z]{3}$"
  val ascribedComputed: String = List("emu", "owl").mkString("|")
}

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

    test("evaluates a literal val after the expansion in the same file when its type is inferred from it") {
      testSemiEval(SemiEvalLaterInTheSameFile.inferred) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("^(owl)[a-z]{3}$"),
        "class" -> Data("java.lang.String")
      )
    }

    test("refuses a val after the expansion in the same file with a type ascription or a computed right-hand side") {
      testSemiEval(SemiEvalLaterInTheSameFile.ascribed) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data(
            "Cannot semi-evaluate ascribed: hearth.typed.SemiEvalLaterInTheSameFile is compiled together with the " +
              "code expanding the macro, so it cannot be loaded at compile time (its right-hand side is used instead " +
              "when its file was type-checked earlier in the same run)"
          )
        )
      )
      testSemiEval(SemiEvalLaterInTheSameFile.inferredComputed) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data(
            "Cannot semi-evaluate inferredComputed: hearth.typed.SemiEvalLaterInTheSameFile is compiled together with the " +
              "code expanding the macro, so it cannot be loaded at compile time (its right-hand side is used instead " +
              "when its file was type-checked earlier in the same run)"
          )
        )
      )
    }

    test("evaluates a literal val type-checked before the expansion in the same file, but not a computed one") {
      testSemiEval(SemiEvalEarlierInTheSameFile.ascribed) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("^(emu)[a-z]{3}$"),
        "class" -> Data("java.lang.String")
      )
      testSemiEval(SemiEvalEarlierInTheSameFile.ascribedComputed) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data(
            "Cannot semi-evaluate ascribedComputed: hearth.typed.SemiEvalEarlierInTheSameFile is compiled together with the " +
              "code expanding the macro, so it cannot be loaded at compile time (its right-hand side is used instead " +
              "when its file was type-checked earlier in the same run)"
          )
        )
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

/** Type-checked after the spec above, in the same file. */
object SemiEvalLaterInTheSameFile {
  val inferred = "^(owl)[a-z]{3}$"
  val inferredComputed = List("emu", "owl").mkString("|")
  val ascribed: String = "^(emu)[a-z]{3}$"
}
