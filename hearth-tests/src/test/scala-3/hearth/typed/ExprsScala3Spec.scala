package hearth
package typed

import hearth.data.Data

/** Scala 3-only tests for [[passQuotes]] and [[withQuotes]] utilities.
  *
  * These tests verify that [[LambdaBuilder]] and [[ValDefBuilder]] work correctly when using native Scala 3 quoting
  * syntax (`'{...}` / `${...}`) with explicit [[passQuotes]]/[[withQuotes]] calls, as opposed to the cross-quotes
  * ([[Expr.quote]]/[[Expr.splice]]) approach tested in [[ExprsSpec]].
  *
  * Macro implementation is in [[ExprsScala3Fixtures]].
  */
final class ExprsScala3Spec extends MacroSuite {

  group("regression: enum-case dispatch") {

    // LOWERCASE parameterless enum cases are prone to miscompiling in a `matchOn` (scala/scala3#20350): every case
    // collapses to the first (`team`/`school` -> `solo`).
    test("matchOn dispatches lowercase parameterless enum cases to the correct target") {
      import ExprsFixtures.testEnumDispatch
      import examples.{LowerEnum1, LowerEnum2}
      assertEquals(testEnumDispatch[LowerEnum1, LowerEnum2](LowerEnum1.solo).toString, "solo")
      assertEquals(testEnumDispatch[LowerEnum1, LowerEnum2](LowerEnum1.team).toString, "team")
      assertEquals(testEnumDispatch[LowerEnum1, LowerEnum2](LowerEnum1.school).toString, "school")
    }
  }

  group("methods: Expr.semiEval on Scala 3") {
    import ExprsFixtures.testSemiEval
    import ExprsScala3Spec.semiEvalOfArgument

    test("follows an immutable local val to its right-hand side") {
      val local = examples.exprsedge.NamedArgsConfig(size = 3)
      testSemiEval(local) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("NamedArgsConfig(false,3)"),
        "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
      )
    }

    test("follows the proxy val binding a non-inline argument of an inline method") {
      semiEvalOfArgument(examples.exprsedge.NamedArgsConfig(flag = true)) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("NamedArgsConfig(true,1)"),
        "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
      )
    }

    test("does not throw when the class of the object owning a default argument cannot be reflected on") {
      examples.brokenaccessors.Holder.semiEvalOfDefaults(size = 3) <==> Data.map("thrown" -> Data("<nothing>"))
    }

    test("does not follow a local var") {
      var local = 1
      local += 1
      testSemiEval(local) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data("Cannot semi-evaluate local: it is a var, and its value at compile time is not its value at runtime")
        )
      )
    }

    test("follows a local lazy val and a local given alias to their right-hand sides") {
      lazy val lazyLocal: examples.exprsedge.NamedArgsConfig = examples.exprsedge.NamedArgsConfig(size = 4)
      given givenLocal: examples.exprsedge.NamedArgsConfig = examples.exprsedge.NamedArgsConfig(flag = true)
      testSemiEval(lazyLocal) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("NamedArgsConfig(false,4)"),
        "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
      )
      testSemiEval(givenLocal) <==> Data.map(
        "status" -> Data("success"),
        "value" -> Data("NamedArgsConfig(true,1)"),
        "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
      )
    }

    // Without `-Yretain-trees` (which the user guide's snippets cover) Scala 3 keeps no trees of object members.
    test("refuses a val of an object compiled together whose tree is not retained, saying how to retain it") {
      testSemiEval(SemiEvalSameModule.answer) <==> Data.map(
        "status" -> Data("failure"),
        "errors" -> Data.list(
          Data(
            "Cannot semi-evaluate answer: hearth.typed.SemiEvalSameModule is compiled together with the code " +
              "expanding the macro, so it cannot be loaded at compile time (its right-hand side is used instead " +
              "when the compiler keeps its tree, e.g. with -Yretain-trees)"
          )
        )
      )
    }

    test("evaluates the receiver of an inline extension method, also while the enclosing val's type is inferred") {
      import ExprsScala3Fixtures.semiEvalParts
      semiEvalParts"abc" <==> Data("abc")
      semiEvalParts"a${1}b" <==> Data("a|b")
      Data.list(
        ExprsScala3Spec
          .typeCheckErrorsOf("""
        import hearth.typed.ExprsScala3Fixtures.semiEvalParts
        val inferred = semiEvalParts"abc"
      """).map(Data(_))*
      ) <==> Data.list()
    }
  }

  group("methods: Expr.value on Scala 3") {

    test("sees through the proxy val binding the receiver of an inline extension method") {
      import ExprsScala3Fixtures.valueParts
      valueParts"abc" <==> Data("abc")
      valueParts"a${1}b" <==> Data("a|b")
    }
  }

  group("trait typed.Exprs (Scala 3, passQuotes/withQuotes)") {

    group("type LambdaBuilder scope issue") {

      test("method LambdaBuilder.of1 should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testLambdaBuilderOf1ScopeIssue

        testLambdaBuilderOf1ScopeIssue ==> Data(2 + 1)
      }

      test("method LambdaBuilder.of2 should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testLambdaBuilderOf2ScopeIssue

        testLambdaBuilderOf2ScopeIssue ==> Data(2 * 3 + 1)
      }

      test("method LambdaBuilder.of3 should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testLambdaBuilderOf3ScopeIssue

        testLambdaBuilderOf3ScopeIssue ==> Data(2 * 3 * 5 + 1)
      }
    }

    group("type ValDefBuilder scope issue") {

      test("method ValDefBuilder.ofVal should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testValDefBuilderOfValScopeIssue

        testValDefBuilderOfValScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofVar should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testValDefBuilderOfVarScopeIssue

        @scala.annotation.nowarn // suppress "local var v$macro$N in value <local ExprsScala3Spec> is never updated" error
        val result = testValDefBuilderOfVarScopeIssue
        result ==> Data(42)
      }

      test("method ValDefBuilder.ofLazy should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testValDefBuilderOfLazyScopeIssue

        testValDefBuilderOfLazyScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofDef0 should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testValDefBuilderOfDef0ScopeIssue

        testValDefBuilderOfDef0ScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofDef1 should handle body Expr from different scope") {
        import ExprsScala3Fixtures.testValDefBuilderOfDef1ScopeIssue

        testValDefBuilderOfDef1ScopeIssue ==> Data(2 + 1)
      }
    }

    group("type ExprCodec") {

      test(
        "methods ExprCodec.{toExpr, fromExpr} should allow converting between expressions and values for IArray (Scala 3 only)"
      ) {
        import ExprsFixtures.testIArrayOneWayCodecs

        testIArrayOneWayCodecs <==> Data.map(
          "IArray[Int]" -> Data.map(
            "encoded" -> Data("scala.IArray$package.IArray.unsafeFromArray[scala.Int](scala.Array.apply(1, ))")
          )
        )
      }
    }

    group("type MatchCase for Scala 3 enums") {

      test("method MatchCase.typeMatch should work with Scala 3 enum") {
        import ExprsFixtures.testMatchCaseTypeMatch

        def expand(example: examples.ExampleEnum): Data = testMatchCaseTypeMatch(example)

        expand(examples.ExampleEnum.ExampleEnumClass(1)).toString.contains("ExampleEnumClass") ==> true
        expand(examples.ExampleEnum.ExampleEnumValue).toString.contains("ExampleEnumValue") ==> true
      }

      test("method MatchCase.eqValueSingleton should work with Scala 3 enum parameterless case") {
        import ExprsFixtures.testMatchCaseEqValueSingleton

        @scala.annotation.nowarn
        def run = testMatchCaseEqValueSingleton[examples.ExampleEnum.ExampleEnumValue.type] <==> Data.map(
          "singletonOf" -> Data("found"),
          "matched" -> Data("matched")
        )
        run
      }

      test("method Expr.singletonOf should work for Scala 3 enum children via directChildren") {
        import ExprsFixtures.testChildrenSingletonOf

        testChildrenSingletonOf[examples.ExampleEnum] <==> Data.map(
          "ExampleEnumClass" -> Data("none"),
          "ExampleEnumValue" -> Data("found")
        )
      }
    }

    group("method Expr.semiEval — asInstanceOf/isInstanceOf/ValueOf") {

      test("isInstanceOf should return true when type matches") {
        ExprsScala3Fixtures.testSemiEvalIsInstanceOfTrue <==> Data.map(
          "status" -> Data("success"),
          "value" -> Data("true"),
          "class" -> Data("java.lang.Boolean")
        )
      }

      test("isInstanceOf should return false when type does not match") {
        ExprsScala3Fixtures.testSemiEvalIsInstanceOfFalse <==> Data.map(
          "status" -> Data("success"),
          "value" -> Data("false"),
          "class" -> Data("java.lang.Boolean")
        )
      }

      test("isInstanceOf should return true for supertype") {
        ExprsScala3Fixtures.testSemiEvalIsInstanceOfSupertype <==> Data.map(
          "status" -> Data("success"),
          "value" -> Data("true"),
          "class" -> Data("java.lang.Boolean")
        )
      }

      test("asInstanceOf should pass through value") {
        ExprsScala3Fixtures.testSemiEvalAsInstanceOf <==> Data.map(
          "status" -> Data("success"),
          "value" -> Data("42"),
          "class" -> Data("java.lang.Integer")
        )
      }

      test("should evaluate ValueOf constructor successfully") {
        val result = ExprsScala3Fixtures.testSemiEvalValueOf
        assert(result.get("status").contains(Data("success")), s"Expected status=success, got: $result")
        assert(result.get("class").contains(Data("scala.ValueOf")), s"Expected class=scala.ValueOf, got: $result")
      }
    }
  }
}

object ExprsScala3Spec {

  // `typeCheckErrors` called through an inline method types the code as the body of that method, while the type of
  // a `val` without an ascription in the code is still being inferred.
  inline def typeCheckErrorsOf(inline code: String): List[String] =
    scala.compiletime.testing.typeCheckErrors(code).map(_.message)

  inline def semiEvalOfArgument(config: examples.exprsedge.NamedArgsConfig): Data =
    ExprsFixtures.testSemiEval(config)
}
