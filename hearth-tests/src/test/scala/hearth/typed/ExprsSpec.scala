package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[ExprsFixturesImpl]] */
final class ExprsSpec extends MacroSuite {

  group("trait typed.Exprs") {

    group("type Expr") {

      group("methods: Expr.{plainPrint, prettyPrint, plainAST, prettyAST}, expected behavior") {
        import ExprsFixtures.testExprPrinters

        test("should print expression") {
          testExprPrinters("test value") <==> Data.map(
            "Expr.plainPrint" -> Data("\"test value\""),
            "Expr.prettyPrint" -> Data("\"test value\""),
            "Expr.plainAST" -> Data(
              if (LanguageVersion.byHearth.isScala3) """Inlined(
                                                      |  None,
                                                      |  Nil,
                                                      |  Literal(
                                                      |    StringConstant(
                                                      |      "test value"
                                                      |    )
                                                      |  )
                                                      |)""".stripMargin
              else """Literal(
                    |  Constant("test value")
                    |)""".stripMargin
            ),
            "Expr.prettyAST" -> Data(
              if (LanguageVersion.byHearth.isScala3) """Inlined(
                                                      |  None,
                                                      |  Nil,
                                                      |  Literal(
                                                      |    StringConstant(
                                                      |      "test value"
                                                      |    )
                                                      |  )
                                                      |)""".stripMargin
              else """Literal(
                    |  Constant("test value")
                    |)""".stripMargin
            )
          )
        }
      }

      group("methods: Expr.summonImplicit, expected behavior") {
        import ExprsFixtures.testExprSummoning

        test("should summon implicit of available") {
          testExprSummoning[List[Int]] <==> Data.map(
            "Expr.summonImplicit" -> Data(
              "<failed to summon: No implicit value of type scala.collection.immutable.List[scala.Int] found>"
            )
          )
          testExprSummoning[DummyImplicit] <==> Data.map(
            "Expr.summonImplicit" -> Data("scala.DummyImplicit.dummyImplicit")
          )
        }
      }

      group("methods: Expr.upcast, expected behavior") {
        import ExprsFixtures.testExprUpcasting

        test("should upcast expression in compile time if it's possible") {
          testExprUpcasting[Any, String]("string") <==> Data.map("Expr.upcast" -> Data("<failed to upcast>"))
          testExprUpcasting[List[Int], Seq[Any]](List(1, 2, 3)) <==> Data.map(
            "Expr.upcast" -> Data(
              if (LanguageVersion.byHearth.isScala3) "scala.List.apply[scala.Int](1, 2, 3)"
              else "(scala.List.apply[scala.Int](1, 2, 3): scala.Seq[scala.Any])"
            )
          )
        }
      }

      group("methods: Expr.suppressUnused, expected behavior") {
        import ExprsFixtures.testSuppressUnused

        test("should suppress unused expression") {
          val expr = 1

          testSuppressUnused(expr)
        }
      }

      group("methods: Expr.summonImplicit via UntypedType roundtrip") {
        import ExprsFixtures.testSummonViaUntypedRoundtrip

        test("summonImplicit finds implicit via direct Type and via UntypedType.toTyped roundtrip") {
          @scala.annotation.nowarn
          implicit val pref: examples.expr_codecs.Preference[examples.expr_codecs.ServerConfig] =
            examples.expr_codecs.Preference[examples.expr_codecs.ServerConfig]

          testSummonViaUntypedRoundtrip[examples.expr_codecs.ServerConfig] <==> Data.map(
            "direct" -> Data(true),
            "fromTyped" -> Data(true),
            "fromClass" -> Data(true),
            "summonByType" -> Data(true)
          )
        }
      }

      group("methods: Expr.semiEval, expected behavior") {
        import ExprsFixtures.testSemiEval

        test("should evaluate Int literal") {
          testSemiEval(42) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("42"),
            "class" -> Data("java.lang.Integer")
          )
        }

        // asInstanceOf/isInstanceOf are compiler intrinsics, not real JVM methods — semiEval must not try to invoke
        // them reflectively.
        test("should evaluate asInstanceOf as an intrinsic (pass value through)") {
          testSemiEval(("hello": Any).asInstanceOf[String].length) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("5"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate isInstanceOf via runtime class check") {
          testSemiEval(("hello": Any).isInstanceOf[String]) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("true"),
            "class" -> Data("java.lang.Boolean")
          )
          testSemiEval((42: Any).isInstanceOf[String]) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("false"),
            "class" -> Data("java.lang.Boolean")
          )
        }

        test("should evaluate String literal") {
          testSemiEval("hello") <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("hello"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate Boolean literal") {
          testSemiEval(true) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("true"),
            "class" -> Data("java.lang.Boolean")
          )
        }

        test("should evaluate Long literal") {
          testSemiEval(42L) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("42"),
            "class" -> Data("java.lang.Long")
          )
        }

        test("should evaluate Double literal") {
          testSemiEval(3.14) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3.14"),
            "class" -> Data("java.lang.Double")
          )
        }

        test("should evaluate singleton object None") {
          testSemiEval(None) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("None"),
            "class" -> Data("scala.None$")
          )
        }

        test("should evaluate ValueOf of a literal Int singleton") {
          testSemiEval(implicitly[ValueOf[3]].value) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate ValueOf of a literal String singleton") {
          testSemiEval(implicitly[ValueOf["hi"]].value) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("hi"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate ValueOf of an object singleton") {
          testSemiEval(implicitly[ValueOf[None.type]].value) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("None"),
            "class" -> Data("scala.None$")
          )
        }

        test("should evaluate companion apply: Some(42)") {
          testSemiEval(Some(42)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("Some(42)"),
            "class" -> Data("scala.Some")
          )
        }

        test("should evaluate nested expressions: Some(Some(1))") {
          testSemiEval(Some(Some(1))) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("Some(Some(1))"),
            "class" -> Data("scala.Some")
          )
        }

        test("should evaluate List(1, 2, 3)") {
          testSemiEval(List(1, 2, 3)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("List(1, 2, 3)"),
            "class" -> Data(
              if (LanguageVersion.byHearth.isScala3) "scala.collection.immutable.$colon$colon"
              else "scala.collection.immutable.$colon$colon"
            )
          )
        }

        test("should evaluate a vararg factory with a single element: List(1)") {
          testSemiEval(List(1)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("List(1)"),
            "class" -> Data("scala.collection.immutable.$colon$colon")
          )
        }

        test("should evaluate a vararg factory with a single element: Vector(\"a\")") {
          testSemiEval(Vector("a")) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("Vector(a)"),
            "class" -> Data("scala.collection.immutable.Vector1")
          )
        }

        test("should evaluate a vararg factory with a single element: Map(\"a\" -> 1)") {
          testSemiEval(Map("a" -> 1)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("Map(a -> 1)"),
            "class" -> Data("scala.collection.immutable.Map$Map1")
          )
        }

        test("should evaluate method call: \"hello\".toUpperCase") {
          testSemiEval("hello".toUpperCase) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("HELLO"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate method call with args: \"hello\".substring(1, 3)") {
          testSemiEval("hello".substring(1, 3)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("el"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate arithmetic: 1 + 1") {
          testSemiEval(1 + 1) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("2"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate arithmetic: 2 * 3") {
          testSemiEval(2 * 3) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("6"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate arithmetic: 10 / 3") {
          testSemiEval(10 / 3) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate arithmetic: 10 % 2") {
          testSemiEval(10 % 2) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("0"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate comparison: 5 > 3") {
          testSemiEval(5 > 3) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("true"),
            "class" -> Data("java.lang.Boolean")
          )
        }

        test("should evaluate mixed arithmetic: (2 + 3) * 4") {
          testSemiEval((2 + 3) * 4) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("20"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate Long arithmetic: 1000000000L * 3L") {
          testSemiEval(1000000000L * 3L) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3000000000"),
            "class" -> Data("java.lang.Long")
          )
        }

        test("should evaluate Double arithmetic: 3.14 * 2.0") {
          testSemiEval(3.14 * 2.0) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("6.28"),
            "class" -> Data("java.lang.Double")
          )
        }

        test("should evaluate String concatenation: \"hello\" + \" world\"") {
          testSemiEval("hello" + " world") <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("hello world"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate block with String concatenation") {
          testSemiEval { val a = "hello"; a + " world" } <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("hello world"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate mixed: 2 + \"foo\".length") {
          testSemiEval(2 + "foo".length) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("5"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate unary negation: -42") {
          testSemiEval(-42) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("-42"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate block with val definitions") {
          testSemiEval { val x = 1; x + 2 } <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate companion object val: SemiEvalConfig.default") {
          testSemiEval(SemiEvalConfig.default) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("SemiEvalConfig(0,default)"),
            "class" -> Data("hearth.typed.SemiEvalConfig")
          )
        }

        test("should evaluate chained access on companion val: SemiEvalConfig.default.value") {
          testSemiEval(SemiEvalConfig.default.value) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("0"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("should evaluate companion object def call: SemiEvalConfig.create(42)") {
          testSemiEval(SemiEvalConfig.create(42)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("SemiEvalConfig(42,created)"),
            "class" -> Data("hearth.typed.SemiEvalConfig")
          )
        }

        test("should evaluate companion object method call with args: SemiEvalConfig.transform(\"hello\")") {
          testSemiEval(SemiEvalConfig.transform("hello")) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("HELLO"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate eta-expanded method passed as function arg: default.withMapper(transform)") {
          testSemiEval(SemiEvalConfig.default.withMapper(SemiEvalConfig.transform)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("DEFAULT"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate a call with named and default arguments") {
          testSemiEval(examples.exprsedge.NamedArgsConfig(size = 2)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("NamedArgsConfig(false,2)"),
            "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
          )
        }

        test("should refuse a var, whose value at compile time is not its value at runtime") {
          testSemiEval(examples.exprsedge.SemiEvalVars.mutable + 1) <==> Data.map(
            "status" -> Data("failure"),
            "errors" -> Data.list(
              Data(
                "Cannot semi-evaluate mutable: it is a var, and its value at compile time is not its value at runtime"
              )
            )
          )
        }

        test("should refuse methods of classes compiled together with the macro expansion") {
          testSemiEval(SemiEvalSameModule.suffix("abc")) <==> Data.map(
            "status" -> Data("failure"),
            "errors" -> Data.list(
              Data(
                "Cannot semi-evaluate suffix: hearth.typed.SemiEvalSameModule is compiled together with the code " +
                  "expanding the macro, so it cannot be loaded at compile time"
              )
            )
          )
        }

        test("should evaluate a constant val of a module compiled together with the macro expansion") {
          testSemiEval(SemiEvalSameModule.pattern) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("^(cat)[a-z]{3}$"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should evaluate ValueOf of a constant val of a module compiled together with the macro expansion") {
          testSemiEval(implicitly[ValueOf[SemiEvalSameModule.pattern.type]].value) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("^(cat)[a-z]{3}$"),
            "class" -> Data("java.lang.String")
          )
        }

        test("should refuse a lambda whose body it cannot evaluate when the function is applied") {
          testSemiEval((o: Option[Int]) => o match { case Some(i) => i; case None => 0 }) <==> Data.map(
            "status" -> Data("failure"),
            "errors" -> Data.list(
              Data("Cannot semi-evaluate a lambda whose body uses a match with an extractor pattern")
            )
          )
        }

        test("should follow local vals, lazy vals and implicits defined outside of the evaluated expression") {
          val base: Int = 40
          lazy val lazyLocal: Int = base + 2
          implicit val implicitLocal: examples.exprsedge.NamedArgsConfig = examples.exprsedge.NamedArgsConfig(size = 3)
          val _ = (lazyLocal, implicitLocal) // the macro reads them at compile time, Scala 2 does not see that use
          testSemiEval(lazyLocal) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("42"),
            "class" -> Data("java.lang.Integer")
          )
          testSemiEval(implicitly[examples.exprsedge.NamedArgsConfig]) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("NamedArgsConfig(false,3)"),
            "class" -> Data("hearth.examples.exprsedge.NamedArgsConfig")
          )
        }

        test("should refuse local lazy vals whose definitions refer to each other") {
          lazy val ping: Int = pong + 1
          lazy val pong: Int = ping + 1
          testSemiEval(ping) <==> Data.map(
            "status" -> Data("failure"),
            "errors" -> Data.list(Data("Cannot semi-evaluate ping: its definition refers to itself"))
          )
        }

        test("should fail with Left for a reference to a runtime-only value") {
          def run(runtimeValue: String) =
            testSemiEval(runtimeValue) <==> Data.map(
              "status" -> Data("failure"),
              "errors" -> Data.list(
                Data(
                  "Cannot semi-evaluate runtimeValue: it is a parameter of run, so its value is only known at runtime"
                )
              )
            )
          run("only known at runtime")
        }

        test("should aggregate multiple independent errors in a NonEmptyVector") {
          def run(first: String, second: String) =
            testSemiEval(List(first, second)) <==> Data.map(
              "status" -> Data("failure"),
              "errors" -> Data.list(
                Data("Cannot semi-evaluate first: it is a parameter of run, so its value is only known at runtime"),
                Data("Cannot semi-evaluate second: it is a parameter of run, so its value is only known at runtime")
              )
            )
          run("first runtime value", "second runtime value")
        }
      }

    }

    group("type VarArgs") {

      test("methods: VarArgs.toIterableOption gives the literal elements, and None for a splatted Seq") {
        import ExprsFixtures.testVarArgsElements
        val more = Seq(2, 3)
        val _ = more
        testVarArgsElements(1, 2) <==> Data.list(Data("1"), Data("2"))
        testVarArgsElements[Int]() <==> Data.list()
        testVarArgsElements(more*) <==> Data("<splat>")
        testVarArgsElements(Seq(1, 2)*) <==> Data("<splat>")
      }

      test("methods: VarArgs.{apply, from} should create VarArgs from iterable") {
        import ExprsFixtures.testVarArgs

        testVarArgs(1, 2, 3) <==> Data.map(
          "VarArgs.apply" -> Data.list(Data("value: 1"), Data("value: 2"), Data("value: 3")),
          "VarArgs.from" -> Data.list(Data("value: 1"), Data("value: 2"), Data("value: 3"))
        )
      }
    }

    group("type MatchCase") {

      test("method MatchCase.matchType should allow pattern-matching by the type") {
        import ExprsFixtures.testMatchCaseTypeMatch

        def expand(example: examples.enums.ExampleSealedTrait): Data = testMatchCaseTypeMatch(example)

        expand(examples.enums.ExampleSealedTrait.ExampleSealedTraitClass(1)) <==> Data.map(
          "name" -> Data("ExampleSealedTraitClass"),
          "type" -> Data("hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitClass"),
          "matchCase" -> Data("examplesealedtraitclass")
        )
        expand(examples.enums.ExampleSealedTrait.ExampleSealedTraitObject) <==> Data.map(
          "name" -> Data("ExampleSealedTraitObject"),
          "type" -> Data("hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type"),
          "matchCase" -> Data("examplesealedtraitobject")
        )
      }

      test("matchOn with case bodies built from nested Expr.quote with splices (regression for 68e1781)") {
        import ExprsFixtures.testMatchOnWithNestedQuote

        val suffix = List(" (handled)").mkString // a local val, so on Scala 3 it arrives as an Inlined argument

        def expand(example: examples.enums.ExampleSealedTrait): String =
          testMatchOnWithNestedQuote(example, suffix)

        expand(examples.enums.ExampleSealedTrait.ExampleSealedTraitClass(1)) <==>
          "ExampleSealedTraitClass: ExampleSealedTraitClass(1) (handled)"
        expand(examples.enums.ExampleSealedTrait.ExampleSealedTraitObject) <==>
          "ExampleSealedTraitObject: ExampleSealedTraitObject (handled)"
      }

      test("method MatchCase.eqValue should allow pattern-matching by value equality") {
        import ExprsFixtures.testMatchCaseEqValue

        @scala.annotation.nowarn // suppress "unreachable code" - eqValue always matches the same value
        def run = testMatchCaseEqValue[Int](42) <==> Data.map(
          "matched" -> Data("matched")
        )
        run
      }

      test("method MatchCase.eqValue should work with singletons (case objects)") {
        import ExprsFixtures.testMatchCaseEqValueSingleton

        @scala.annotation.nowarn // suppress "unreachable code"
        def runObject =
          testMatchCaseEqValueSingleton[
            examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type
          ] <==> Data.map(
            "singletonOf" -> Data("found"),
            "matched" -> Data("matched")
          )
        runObject

        testMatchCaseEqValueSingleton[Int] <==> Data.map(
          "singletonOf" -> Data("none")
        )
      }

      test("method MatchCase.eqValue should work with singletons (Enumeration values)") {
        import ExprsFixtures.testMatchCaseEqValueSingleton

        @scala.annotation.nowarn // suppress "unreachable code"
        def runEnumValue =
          testMatchCaseEqValueSingleton[
            examples.enums.WeekDay.Mon.type
          ] <==> Data.map(
            "singletonOf" -> Data("found"),
            "matched" -> Data("matched")
          )
        runEnumValue
      }

      test("method Expr.singletonOf should work for Enumeration children via directChildren") {
        import ExprsFixtures.testChildrenSingletonOf

        // Tests the actual derivation workflow: directChildren → singletonOf for each child
        testChildrenSingletonOf[examples.enums.WeekDay.Value] <==> Data.map(
          "Fri" -> Data("found"),
          "Mon" -> Data("found"),
          "Sat" -> Data("found"),
          "Sun" -> Data("found"),
          "Thu" -> Data("found"),
          "Tue" -> Data("found"),
          "Wed" -> Data("found")
        )
      }

      test("method Expr.singletonOf should type the reference with the singleton type, not the declared type") {
        import ExprsFixtures.testSingletonOfTypes
        import examples.enums.{ExampleSealedTrait, WeekDay}
        import examples.StableValues

        def typedWith(tpe: String) = {
          val typed = Data.map("type" -> Data(tpe), "isSingletonType" -> Data(true))
          Data.map("Expr.singletonOf" -> typed, "SingletonValue.parse" -> typed)
        }

        testSingletonOfTypes[WeekDay.Mon.type] <==> typedWith("hearth.examples.enums.WeekDay.Mon.type")
        testSingletonOfTypes[ExampleSealedTrait.ExampleSealedTraitObject.type] <==> typedWith(
          "hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type"
        )
        testSingletonOfTypes[StableValues.text.type] <==> typedWith("hearth.examples.StableValues.text.type")
        testSingletonOfTypes[1024] <==> Data.map(
          "Expr.singletonOf" -> Data("none"),
          "SingletonValue.parse" -> Data("none")
        )
      }

      test("method Expr.singletonOf should type the references to children with their singleton types") {
        import ExprsFixtures.testChildrenSingletonOfTypes
        import examples.enums.{ExampleJavaEnum, ExampleSealedTrait, WeekDay}

        def typedWith(tpe: String) = Data.map(
          "type" -> Data(tpe),
          "childType" -> Data(tpe),
          "=:=" -> Data(true),
          "<:<" -> Data(true),
          ">:>" -> Data(true)
        )

        testChildrenSingletonOfTypes[WeekDay.Value] <==> Data.map(
          "Fri" -> typedWith("hearth.examples.enums.WeekDay.Fri.type"),
          "Mon" -> typedWith("hearth.examples.enums.WeekDay.Mon.type"),
          "Sat" -> typedWith("hearth.examples.enums.WeekDay.Sat.type"),
          "Sun" -> typedWith("hearth.examples.enums.WeekDay.Sun.type"),
          "Thu" -> typedWith("hearth.examples.enums.WeekDay.Thu.type"),
          "Tue" -> typedWith("hearth.examples.enums.WeekDay.Tue.type"),
          "Wed" -> typedWith("hearth.examples.enums.WeekDay.Wed.type")
        )
        testChildrenSingletonOfTypes[ExampleSealedTrait] <==> Data.map(
          "ExampleSealedTraitClass" -> Data("none"),
          "ExampleSealedTraitObject" -> typedWith(
            "hearth.examples.enums.ExampleSealedTrait.ExampleSealedTraitObject.type"
          )
        )
        testChildrenSingletonOfTypes[ExampleJavaEnum] <==> Data.map(
          "VALUE1" -> typedWith("hearth.examples.enums.ExampleJavaEnum.VALUE1.type"),
          "VALUE2" -> typedWith("hearth.examples.enums.ExampleJavaEnum.VALUE2.type")
        )
      }

      test("method Expr.singletonOf should be assignable to a val of the singleton type") {
        import ExprsFixtures.testSingletonOfExpr
        import examples.enums.{ExampleSealedTrait, WeekDay}
        import examples.StableValues

        val enumerationValue: WeekDay.Mon.type = testSingletonOfExpr[WeekDay.Mon.type]
        val obj: ExampleSealedTrait.ExampleSealedTraitObject.type =
          testSingletonOfExpr[ExampleSealedTrait.ExampleSealedTraitObject.type]
        val stableVal: StableValues.text.type = testSingletonOfExpr[StableValues.text.type]

        Data.map(
          "enumerationValue" -> Data(enumerationValue.toString),
          "obj" -> Data(obj.toString),
          "stableVal" -> Data(stableVal)
        ) <==> Data.map(
          "enumerationValue" -> Data("Mon"),
          "obj" -> Data("ExampleSealedTraitObject"),
          "stableVal" -> Data("stable")
        )
      }

      test("method MatchCase.eqValue should work with partition") {
        import ExprsFixtures.testMatchCaseEqValuePartition

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCaseEqValuePartition[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("method MatchCase.eqValue should work with directStyle") {
        import ExprsFixtures.testMatchCaseEqValueDirectStyle

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCaseEqValueDirectStyle[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("method MatchCase.partition should allow branching MatchCase in a macro") {
        import ExprsFixtures.testMatchCasePartition

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCasePartition[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("method MatchCase.traverse should allow traversing MatchCase in a macro") {
        import ExprsFixtures.testMatchCaseTraverse

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCaseTraverse[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("method MatchCase.directStyle should allow using direct style with MatchCase in a macro") {
        import ExprsFixtures.testMatchCaseDirectStyle

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCaseDirectStyle[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("DirectStyle.scope should allow using direct style with MatchCase in a macro") {
        import ExprsFixtures.testMatchCaseDirectStyleScope

        @scala.annotation.nowarn // suppress "unreachable code" error
        def run = testMatchCaseDirectStyleScope[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
        run
      }

      test("DirectStyle.scope should extract values used in Expr.splice inside Expr.quote") {
        ExprsFixtures.testDirectStyleScopeInsideSplice(42) <==> Data("spliced 42")
      }
    }

    group("lazy val holders: ValDefs.use moves the cached lazy vals of a scope to holder objects") {

      // the sum of `count` cached lazy vals, as the fixture computes it: lazy_i = 2i, +1 on top of lazy_{i-1} for i = 7, 14, ...
      def expected(count: Int, start: Int = 1000): Int = {
        val lazyVals = (0 until count).foldLeft(Vector.empty[Int]) { (acc, i) =>
          acc :+ (if (i % 7 == 0 && i > 0) acc(i - 1) + 1 else i * 2)
        }
        start + lazyVals.sum
      }

      test("below the threshold the lazy vals stay in the block") {
        ExprsFixtures.testLazyValHolders10 ==> Data(expected(10))
      }

      test("above the threshold they work as before") {
        ExprsFixtures.testLazyValHolders40 ==> Data(expected(40))
      }

      test("more than the 254 parameters of a JVM method, all of them read by one def") {
        ExprsFixtures.testLazyValHolders300 ==> Data(expected(300))
      }

      test("strict vals between the lazy vals stay where they were, nothing is moved over them") {
        def aroundStrictVals(count: Int): Int = {
          val lazyVals = scala.collection.mutable.ArrayBuffer.empty[Int]
          var latestStrict = Option.empty[Int]
          (0 until count).foreach { i =>
            if (i % 20 == 10) latestStrict = Some(lazyVals(i - 1) + 100)
            lazyVals += (
              if (i % 20 == 15 && latestStrict.isDefined) latestStrict.get + 1
              else if (i % 7 == 0 && i > 0) lazyVals(i - 1) + 1
              else i * 2
            )
          }
          1000 + lazyVals.sum
        }
        ExprsFixtures.testLazyValHoldersAroundStrictVals40 ==> Data(aroundStrictVals(40))
        ExprsFixtures.testLazyValHoldersAroundStrictVals300 ==> Data(aroundStrictVals(300))
      }

      test("a member of the enclosing class read by the moved lazy vals still refers to that class") {
        class Owner {
          val field = 7
          def run: Data = ExprsFixtures.testLazyValHoldersReading40(this.field)
          def runLocal: Data = ExprsFixtures.testLazyValHoldersReading40(field)
        }
        val expected = (0 until 40).map(_ + 7).sum
        new Owner().run ==> Data(expected)
        new Owner().runLocal ==> Data(expected)
      }

      test("the expansion works as a val, a def, a class member and an implicit def with a type parameter") {
        val asVal = ExprsFixtures.testLazyValHolders300
        def asDef = ExprsFixtures.testLazyValHolders40
        object asObjectMember { val member: Data = ExprsFixtures.testLazyValHolders40 }
        class AsClassMember { lazy val member: Data = ExprsFixtures.testLazyValHolders300 }
        implicit def asImplicit[A]: Data = ExprsFixtures.testLazyValHolders40
        asVal ==> Data(expected(300))
        asDef ==> Data(expected(40))
        asObjectMember.member ==> Data(expected(40))
        new AsClassMember().member ==> Data(expected(300))
        implicitly[Data] ==> Data(expected(40))
        asImplicit[String] ==> Data(expected(40))
      }
    }

    group("type ValDefs") {

      test(
        "methods ValDefs.{createVal, createVar, createLazy, createDef, use} should create a scoped block with a definition, and allow using it"
      ) {
        import ExprsFixtures.testValDefsCreateAndUse

        testValDefsCreateAndUse ==> Data.map(
          "val" -> Data(1 + 1),
          "var" -> Data((1 + 1) * 10),
          "lazy" -> Data((1 + 2) * 100),
          "def" -> Data((1 + 3) * 1000)
        )
      }

      test("lambdas from Expr.quote and LambdaBuilder keep a literal result type") {
        import ExprsFixtures.testLambdasReturningType

        testLambdasReturningType[2](2) <==> Data.map("quoted" -> Data("2"), "built" -> Data("2"))
        testLambdasReturningType["VVV"]("VVV") <==> Data.map("quoted" -> Data("VVV"), "built" -> Data("VVV"))
      }

      test("ValDefs.createVar accepts a literal type created by a TypeCodec") {
        import ExprsFixtures.testVarOfLiteralTypeFromCodec

        testVarOfLiteralTypeFromCodec <==> Data(2)
      }

      test("methods ValDefs.{createVal, createVar, createLazy, createDef} should accept literal types") {
        import ExprsFixtures.testValDefsOfType

        val expected = Data.map("val" -> Data("2"), "var" -> Data("2"), "lazy" -> Data("2"), "def" -> Data("2"))
        def runtimeInt(): Int = 2
        def runtimeString(): String = "2"
        testValDefsOfType[2, Int](2, runtimeInt()) <==> expected
        testValDefsOfType["2", String]("2", runtimeString()) <==> expected
      }

      test("ValDefs vals created in MatchCase bodies inside the splice of a quoted lambda are owned by the lambda") {
        import ExprsFixtures.testMatchCaseChainInsideSpliceOfQuotedLambda

        testMatchCaseChainInsideSpliceOfQuotedLambda <==> Data("Right(21)")
      }

      test("ValDefs vals created inside the splice of a quoted lambda are owned by the lambda") {
        import ExprsFixtures.testValDefsInsideSpliceOfQuotedLambda

        testValDefsInsideSpliceOfQuotedLambda <==> Data(10)
      }

      test("ValDefs vals inside the splice of a quoted lambda in a LambdaBuilder body are owned by the quoted lambda") {
        import ExprsFixtures.testQuotedLambdaWithValDefsInsideLambdaBuilder

        testQuotedLambdaWithValDefsInsideLambdaBuilder <==> Data(11)
      }

      test("ValDefs vals inside a LambdaBuilder body in the splice of a quoted lambda are owned by the built lambda") {
        import ExprsFixtures.testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda

        testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda <==> Data(10)
      }

      test(
        "ValDefs vals next to vals defined by a quote inside the splice of a quoted lambda are owned by the lambda"
      ) {
        import ExprsFixtures.testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda

        testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda <==> Data("10,11")
      }

      test("ValDefs vals created inside splices of a quote in a LambdaBuilder body are owned by the lambda") {
        import ExprsFixtures.testNestedValDefsInsideLambdaBuilder

        testNestedValDefsInsideLambdaBuilder <==> Data(16)
      }

      test("ValDefs vals next to vals defined by a quote in a LambdaBuilder body are owned by the lambda") {
        import ExprsFixtures.testValDefsNextToQuotedValsInsideLambdaBuilder

        testValDefsNextToQuotedValsInsideLambdaBuilder <==> Data("10,11")
      }

      test("a LambdaBuilder lambda spliced into a local val of a quoted lambda is owned by that val") {
        import ExprsFixtures.testLambdaInsideValInsideQuotedLambda

        testLambdaInsideValInsideQuotedLambda <==> Data.map("result" -> Data("VALUE 21"))
      }

      test("ValDefs.createVal inside a native quoted lambda owns the fresh val by the lambda (Scala 3 owner hygiene)") {
        import ExprsFixtures.testValDefsInsideQuotedLambda

        testValDefsInsideQuotedLambda ==> Data.map("result" -> Data(21 * 2))
      }

      test("ValDefs.createVar vars accessible in while loop with spliced dispatch") {
        import ExprsFixtures.testValDefsVarInWhileLoop

        testValDefsVarInWhileLoop ==> Data.map(
          "simpleLoop" -> Data(5),
          "dispatchResult" -> Data(3)
        )
      }

      test("methods ValDefs.{partition, close} should allow branching and closing a scoped block") {
        import ExprsFixtures.testValDefsPartitionAndClose

        testValDefsPartitionAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }

      test("methods ValDefs.{traverse, close} should allow traversing and closing a scoped block") {
        import ExprsFixtures.testValDefsTraverseAndClose

        testValDefsTraverseAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }

      test("methods ValDefs.{directStyle, close} should allow using direct style with ValDefs in a macro") {
        import ExprsFixtures.testValDefsDirectStyleAndClose

        testValDefsDirectStyleAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }

      test("ValDefs.map2 should evaluate its by-name argument exactly once (no double-created definitions)") {
        import ExprsFixtures.testValDefsMap2DoesNotDoubleCreate

        testValDefsMap2DoesNotDoubleCreate ==> Data.map(
          "summed" -> Data(10 + 20 + 30)
        )
      }
    }

    group("type ValDefBuilder") {

      test(
        "methods ValDefBuilder.{ofVal, ofVar, ofLazy, ofDef0, ofDef1, ..., ofDef22, buildWith, build} should create a scoped block with a definition, and allow using it"
      ) {
        import ExprsFixtures.testValDefBuilderCreateAndUse

        @scala.annotation.nowarn // suppress "local var varExample$macro$1 in value <local ExprsSpec> is never updated" error
        val result = testValDefBuilderCreateAndUse
        result ==> Data.map(
          "val" -> Data(1),
          "var" -> Data(2),
          "lazy" -> Data(3),
          "def0" -> Data(0),
          "def1" -> Data(1 * 10),
          "def2" -> Data((1 + 2) * 10),
          "def3" -> Data((1 + 2 + 3) * 10),
          "def4" -> Data((1 + 2 + 3 + 4) * 10),
          "def5" -> Data((1 + 2 + 3 + 4 + 5) * 10),
          "def6" -> Data((1 + 2 + 3 + 4 + 5 + 6) * 10),
          "def7" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7) * 10),
          "def8" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8) * 10),
          "def9" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9) * 10),
          "def10" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10) * 10),
          "def11" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11) * 10),
          "def12" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12) * 10),
          "def13" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13) * 10),
          "def14" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14) * 10),
          "def15" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15) * 10),
          "def16" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16) * 10),
          "def17" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17) * 10),
          "def18" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18) * 10),
          "def19" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19) * 10),
          "def20" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20) * 10
          ),
          "def21" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20 + 21) * 10
          ),
          "def22" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20 + 21 + 22) * 10
          )
        )
      }

      test("methods ValDefs.{partition, build} should allow branching and closing a scoped block") {
        import ExprsFixtures.testValDefBuilderPartitionAndClose

        testValDefBuilderPartitionAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }

      test("methods ValDefs.{traverse, build} should allow traversing and closing a scoped block") {
        import ExprsFixtures.testValDefBuilderTraverseAndClose

        testValDefBuilderTraverseAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }

      test("methods ValDefBuilder.{directStyle, build} should allow using direct style with ValDefBuilder in a macro") {
        import ExprsFixtures.testValDefBuilderDirectStyleAndClose

        testValDefBuilderDirectStyleAndClose[Seq[Int], List[Int]](List(1, 2, 3)) ==> List(1, 2, 3)
      }
    }

    group("type ValDefsCache") {

      test(
        "methods ValDefBuilder.buildCached should create cache entries for ofVal, ofVar, ofLazy, and all ofDef methods"
      ) {
        import ExprsFixtures.testValDefBuilderBuildCachedAndUse

        @scala.annotation.nowarn // suppress "local var varExample$macro$1 in value <local ExprsSpec> is never updated" error
        val result = testValDefBuilderBuildCachedAndUse
        result ==> Data.map(
          "val" -> Data(1),
          "var" -> Data(2),
          "lazy" -> Data(3),
          "def0" -> Data(0),
          "def1" -> Data(1 * 10),
          "def2" -> Data((1 + 2) * 10),
          "def3" -> Data((1 + 2 + 3) * 10),
          "def4" -> Data((1 + 2 + 3 + 4) * 10),
          "def5" -> Data((1 + 2 + 3 + 4 + 5) * 10),
          "def6" -> Data((1 + 2 + 3 + 4 + 5 + 6) * 10),
          "def7" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7) * 10),
          "def8" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8) * 10),
          "def9" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9) * 10),
          "def10" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10) * 10),
          "def11" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11) * 10),
          "def12" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12) * 10),
          "def13" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13) * 10),
          "def14" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14) * 10),
          "def15" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15) * 10),
          "def16" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16) * 10),
          "def17" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17) * 10),
          "def18" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18) * 10),
          "def19" -> Data((1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19) * 10),
          "def20" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20) * 10
          ),
          "def21" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20 + 21) * 10
          ),
          "def22" -> Data(
            (1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20 + 21 + 22) * 10
          )
        )
      }

      test("methods ValDefBuilder.buildCached should create both getter and setter for vars") {
        import ExprsFixtures.testValDefBuilderBuildCachedVarGetterSetter

        @scala.annotation.nowarn // suppress "local var varExample$macro$1 in value <local ExprsSpec> is never updated" error
        val result = testValDefBuilderBuildCachedVarGetterSetter
        result ==> Data.map(
          "getterValue" -> Data(100),
          "getterExists" -> Data(true),
          "setterExists" -> Data(true)
        )
      }

    }

    group("type LambdaBuilder") {

      test("methods LambdaBuilder.{of1, of2, ..., of21, of22, build} should allow building a lambda") {
        import ExprsFixtures.testLambdaBuilderOfNAndBuild

        testLambdaBuilderOfNAndBuild ==> Data.map(
          "of1" -> Data(2 + 1),
          "of2" -> Data(2 * 3 + 1),
          "of3" -> Data(2 * 3 * 5 + 1),
          "of4" -> Data(2 * 3 * 5 * 7 + 1),
          "of5" -> Data(2 * 3 * 5 * 7 * 11 + 1),
          "of6" -> Data(2 * 3 * 5 * 7 * 11 * 13 + 1),
          "of7" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 + 1),
          "of8" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 + 1),
          "of9" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 + 1),
          "of10" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 + 1),
          "of11" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 + 1),
          "of12" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 + 1),
          "of13" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 + 1),
          "of14" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 + 1),
          "of15" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 + 1),
          "of16" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 + 1),
          "of17" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 + 1),
          "of18" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 + 1),
          "of19" -> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 + 1),
          "of20" -> Data(
            2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 + 1
          ),
          "of21" -> Data(
            2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 + 1
          ),
          "of22" -> Data(
            2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 * 79 + 1
          )
        )
      }

      test("methods LambdaBuilder.buildWith should allow building a lambda") {
        import ExprsFixtures.testLambdaBuilderBuildWith

        testLambdaBuilderBuildWith ==> Data(2 + 1)
      }

      test("methods LambdaBuilder.partition should allow branching LambdaBuilder in a macro") {
        import ExprsFixtures.testLambdaBuilderPartition

        testLambdaBuilderPartition[Int](5) ==> Data(5 + 2)
      }

      test("methods LambdaBuilder.traverse should allow traversing LambdaBuilder in a macro") {
        import ExprsFixtures.testLambdaBuilderTraverse

        testLambdaBuilderTraverse[Int](5) ==> Data(5 + 2)
      }

      test("methods LambdaBuilder.directStyle should allow using direct style with LambdaBuilder in a macro") {
        import ExprsFixtures.testLambdaBuilderDirectStyle

        testLambdaBuilderDirectStyle[Int](5) ==> Data(5 + 2)
      }
    }

    group("type LambdaBuilder scope issue") {

      test("method LambdaBuilder.of1 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf1ScopeIssue

        testLambdaBuilderOf1ScopeIssue ==> Data(2 + 1)
      }

      test("method LambdaBuilder.of2 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf2ScopeIssue

        testLambdaBuilderOf2ScopeIssue ==> Data(2 * 3 + 1)
      }

      test("method LambdaBuilder.of3 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf3ScopeIssue

        testLambdaBuilderOf3ScopeIssue ==> Data(2 * 3 * 5 + 1)
      }

      test("method LambdaBuilder.of4 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf4ScopeIssue

        testLambdaBuilderOf4ScopeIssue ==> Data(2 * 3 * 5 * 7 + 1)
      }

      test("method LambdaBuilder.of5 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf5ScopeIssue

        testLambdaBuilderOf5ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 + 1)
      }

      test("method LambdaBuilder.of6 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf6ScopeIssue

        testLambdaBuilderOf6ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 + 1)
      }

      test("method LambdaBuilder.of7 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf7ScopeIssue

        testLambdaBuilderOf7ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 + 1)
      }

      test("method LambdaBuilder.of8 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf8ScopeIssue

        testLambdaBuilderOf8ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 + 1)
      }

      test("method LambdaBuilder.of9 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf9ScopeIssue

        testLambdaBuilderOf9ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 + 1)
      }

      test("method LambdaBuilder.of10 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf10ScopeIssue

        testLambdaBuilderOf10ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 + 1)
      }

      test("method LambdaBuilder.of11 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf11ScopeIssue

        testLambdaBuilderOf11ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 + 1)
      }

      test("method LambdaBuilder.of12 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf12ScopeIssue

        testLambdaBuilderOf12ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 + 1)
      }

      test("method LambdaBuilder.of13 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf13ScopeIssue

        testLambdaBuilderOf13ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 + 1)
      }

      test("method LambdaBuilder.of14 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf14ScopeIssue

        testLambdaBuilderOf14ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 + 1)
      }

      test("method LambdaBuilder.of15 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf15ScopeIssue

        testLambdaBuilderOf15ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 + 1
        )
      }

      test("method LambdaBuilder.of16 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf16ScopeIssue

        testLambdaBuilderOf16ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 + 1
        )
      }

      test("method LambdaBuilder.of17 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf17ScopeIssue

        testLambdaBuilderOf17ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 + 1
        )
      }

      test("method LambdaBuilder.of18 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf18ScopeIssue

        testLambdaBuilderOf18ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 + 1
        )
      }

      test("method LambdaBuilder.of19 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf19ScopeIssue

        testLambdaBuilderOf19ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 + 1
        )
      }

      test("method LambdaBuilder.of20 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf20ScopeIssue

        testLambdaBuilderOf20ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 + 1
        )
      }

      test("method LambdaBuilder.of21 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf21ScopeIssue

        testLambdaBuilderOf21ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 + 1
        )
      }

      test("method LambdaBuilder.of22 should handle body Expr from different scope") {
        import ExprsFixtures.testLambdaBuilderOf22ScopeIssue

        testLambdaBuilderOf22ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 * 79 + 1
        )
      }
    }

    group("type ValDefBuilder scope issue") {

      test("method ValDefBuilder.ofVal should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfValScopeIssue

        testValDefBuilderOfValScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofVar should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfVarScopeIssue

        @scala.annotation.nowarn // suppress "local var v$macro$N in value <local ExprsSpec> is never updated" error
        val result = testValDefBuilderOfVarScopeIssue
        result ==> Data(42)
      }

      test("method ValDefBuilder.ofLazy should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfLazyScopeIssue

        testValDefBuilderOfLazyScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofDef0 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef0ScopeIssue

        testValDefBuilderOfDef0ScopeIssue ==> Data(42)
      }

      test("method ValDefBuilder.ofDef1 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef1ScopeIssue

        testValDefBuilderOfDef1ScopeIssue ==> Data(2 + 1)
      }

      test("method ValDefBuilder.ofDef2 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef2ScopeIssue

        testValDefBuilderOfDef2ScopeIssue ==> Data(2 * 3 + 1)
      }

      test("method ValDefBuilder.ofDef3 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef3ScopeIssue

        testValDefBuilderOfDef3ScopeIssue ==> Data(2 * 3 * 5 + 1)
      }

      test("method ValDefBuilder.ofDef4 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef4ScopeIssue

        testValDefBuilderOfDef4ScopeIssue ==> Data(2 * 3 * 5 * 7 + 1)
      }

      test("method ValDefBuilder.ofDef5 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef5ScopeIssue

        testValDefBuilderOfDef5ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 + 1)
      }

      test("method ValDefBuilder.ofDef6 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef6ScopeIssue

        testValDefBuilderOfDef6ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 + 1)
      }

      test("method ValDefBuilder.ofDef7 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef7ScopeIssue

        testValDefBuilderOfDef7ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 + 1)
      }

      test("method ValDefBuilder.ofDef8 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef8ScopeIssue

        testValDefBuilderOfDef8ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 + 1)
      }

      test("method ValDefBuilder.ofDef9 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef9ScopeIssue

        testValDefBuilderOfDef9ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 + 1)
      }

      test("method ValDefBuilder.ofDef10 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef10ScopeIssue

        testValDefBuilderOfDef10ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 + 1)
      }

      test("method ValDefBuilder.ofDef11 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef11ScopeIssue

        testValDefBuilderOfDef11ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 + 1)
      }

      test("method ValDefBuilder.ofDef12 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef12ScopeIssue

        testValDefBuilderOfDef12ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 + 1)
      }

      test("method ValDefBuilder.ofDef13 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef13ScopeIssue

        testValDefBuilderOfDef13ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 + 1)
      }

      test("method ValDefBuilder.ofDef14 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef14ScopeIssue

        testValDefBuilderOfDef14ScopeIssue ==> Data(2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 + 1)
      }

      test("method ValDefBuilder.ofDef15 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef15ScopeIssue

        testValDefBuilderOfDef15ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 + 1
        )
      }

      test("method ValDefBuilder.ofDef16 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef16ScopeIssue

        testValDefBuilderOfDef16ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 + 1
        )
      }

      test("method ValDefBuilder.ofDef17 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef17ScopeIssue

        testValDefBuilderOfDef17ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 + 1
        )
      }

      test("method ValDefBuilder.ofDef18 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef18ScopeIssue

        testValDefBuilderOfDef18ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 + 1
        )
      }

      test("method ValDefBuilder.ofDef19 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef19ScopeIssue

        testValDefBuilderOfDef19ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 + 1
        )
      }

      test("method ValDefBuilder.ofDef20 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef20ScopeIssue

        testValDefBuilderOfDef20ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 + 1
        )
      }

      test("method ValDefBuilder.ofDef21 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef21ScopeIssue

        testValDefBuilderOfDef21ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 + 1
        )
      }

      test("method ValDefBuilder.ofDef22 should handle body Expr from different scope") {
        import ExprsFixtures.testValDefBuilderOfDef22ScopeIssue

        testValDefBuilderOfDef22ScopeIssue ==> Data(
          2 * 3 * 5 * 7 * 11 * 13 * 17 * 19 * 23 * 29 * 31 * 37 * 41 * 43 * 47 * 53 * 59 * 61 * 67 * 71 * 73 * 79 + 1
        )
      }
    }

    group("type ExprCodec") {

      test(
        "methods ExprCodec.{toExpr, fromExpr} should allow converting between expressions and values for expressions supporting bidirectional transformation"
      ) {
        import ExprsFixtures.testBidirectionalCodecs

        testBidirectionalCodecs <==> Data.map(
          "null" -> Data.map(
            "encoded" -> Data("null"),
            "decoded" -> Data("null")
          ),
          "unit" -> Data.map(
            "encoded" -> Data("()"),
            "decoded" -> Data("()")
          ),
          "boolean" -> Data.map(
            "encoded" -> Data("true"),
            "decoded" -> Data("true")
          ),
          "byte" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "short" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "int" -> Data.map(
            "encoded" -> Data("1"),
            "decoded" -> Data("1")
          ),
          "long" -> Data.map(
            "encoded" -> Data("1L"),
            "decoded" -> Data("1")
          ),
          "float" -> Data.map(
            "encoded" -> Data("1.0f"),
            "decoded" -> Data("1.0")
          ),
          "double" -> Data.map(
            "encoded" -> Data("1.0"),
            "decoded" -> Data("1.0")
          ),
          "char" -> Data.map(
            "encoded" -> Data("\'a\'"),
            "decoded" -> Data("a")
          ),
          "string" -> Data.map(
            "encoded" -> Data("\"a\""),
            "decoded" -> Data("a")
          ),
          "Class" -> Data.map(
            // Emitted as a class LITERAL (renders as plain `classOf[fqcn]`), identical on both platforms, so the
            // encoding survives a downstream `c.untypecheck` + re-typecheck.
            "encoded" -> Data("classOf[scala.Int]"),
            "decoded" -> Data("int")
          ),
          "ClassTag" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.reflect.classTag[scala.Int]"
              else "scala.reflect.ClassTag.apply[scala.Int](scala.Predef.classOf[scala.Int])"
            ),
            "decoded" -> Data("Int")
          ),
          "BigInt" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.math.BigInt(\"42\")"
              else "scala.BigInt.apply(\"42\")"
            ),
            "decoded" -> Data("42")
          ),
          "BigDecimal" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.math.BigDecimal(\"3.14\")"
              else "scala.BigDecimal.apply(\"3.14\")"
            ),
            "decoded" -> Data("3.14")
          ),
          "StringContext" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.StringContext(\"hello \", \" world\")"
              else "scala.StringContext.apply(\"hello \", \" world\")"
            ),
            "decoded" -> Data("StringContext(List(hello ,  world))")
          ),
          "Array[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.Array(1)" else "scala.Array.apply(1, )"
            ),
            "decoded" -> Data("Array(1)")
          ),
          "Seq[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.Seq(1)"
              else "scala.Seq.apply[scala.Int](1)"
            ),
            "decoded" -> Data("List(1)")
          ),
          "List[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.List(1)"
              else "scala.List.apply[scala.Int](1)"
            ),
            "decoded" -> Data("List(1)")
          ),
          "Nil" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.Nil" else "scala.Nil"
            ),
            "decoded" -> Data("List()")
          ),
          "Vector[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.Vector(1)"
              else "scala.Vector.apply[scala.Int](1)"
            ),
            "decoded" -> Data("Vector(1)")
          ),
          "Map[Int, Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.Map(scala.Tuple2(1, 1))"
              else "scala.Predef.Map.apply[scala.Int, scala.Int](scala.Tuple2.apply[scala.Int, scala.Int](1, 1))"
            ),
            "decoded" -> Data("Map(1 -> 1)")
          ),
          "Set[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.collection.immutable.Set(1)"
              else "scala.Predef.Set.apply[scala.Int](1)"
            ),
            "decoded" -> Data("Set(1)")
          ),
          "Option[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.Some(1)" else "scala.Some.apply[scala.Int](1)"
            ),
            "decoded" -> Data("Some(1)")
          ),
          "Some[Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.Some(1)" else "scala.Some.apply[scala.Int](1)"
            ),
            "decoded" -> Data("Some(1)")
          ),
          "None" -> Data.map(
            "encoded" -> Data(if (LanguageVersion.byHearth.isScala2_13) "scala.None" else "scala.None"),
            "decoded" -> Data("None")
          ),
          "Either[Int, Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.util.Left(1)"
              else "scala.Left.apply[scala.Int, scala.Int](1)"
            ),
            "decoded" -> Data("Left(1)")
          ),
          "Left[Int, Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.util.Left(1)"
              else "scala.Left.apply[scala.Int, scala.Int](1)"
            ),
            "decoded" -> Data("Left(1)")
          ),
          "Right[Int, Int]" -> Data.map(
            "encoded" -> Data(
              if (LanguageVersion.byHearth.isScala2_13) "scala.util.Right(1)"
              else "scala.Right.apply[scala.Int, scala.Int](1)"
            ),
            "decoded" -> Data("Right(1)")
          )
        )
      }

      test("semiEval on case class with function fields succeeds") {
        import ExprsFixtures.testSemiEval

        val result = testSemiEval(examples.expr_codecs.ConfigWithFunctions())
        val map = result.asMap.get
        assert(map("status").asString.get == "success", s"should succeed, got: $result")
        assert(map("class").asString.get == "hearth.examples.expr_codecs.ConfigWithFunctions")
      }

      test(
        "methods ExprCodec.{toExpr, fromExpr} should allow roundtripping version types (LanguageVersion, Platform, JDKVersion, ScalaVersion, HearthVersion)"
      ) {
        import ExprsFixtures.testVersionCodecsRoundtrip

        testVersionCodecsRoundtrip <==> Data.map(
          "LanguageVersion" -> Data("Scala 3"),
          "Platform" -> Data("Jvm"),
          "JDKVersion" -> Data("JDK 1.17"),
          "ScalaVersion" -> Data("Scala 3.3.0"),
          "HearthVersion" -> Data("Hearth 0.1.0 (Scala 3, Jvm)")
        )
      }
    }
  }
}

object SemiEvalSameModule {
  val answer: Int = 42
  final val pattern = "^(cat)[a-z]{3}$"
  def suffix(n: String): String = n + "_x"
}
