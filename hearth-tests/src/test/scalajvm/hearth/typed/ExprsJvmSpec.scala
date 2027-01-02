package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[ExprsFixturesImpl]] */
final class ExprsJvmSpec extends MacroSuite {

  group("typed.Exprs") {

    group("type Expr") {

      test("method Expr.singletonOf should work for Java enum children via directChildren") {
        import ExprsFixtures.testChildrenSingletonOf

        // Tests the actual derivation workflow: directChildren → singletonOf for each child
        testChildrenSingletonOf[examples.enums.ExampleJavaEnum] <==> Data.map(
          "VALUE1" -> Data("found"),
          "VALUE2" -> Data("found")
        )
        testChildrenSingletonOf[examples.enums.ExampleJavaEnumWithMethods] <==> Data.map(
          "VALUE1" -> Data("found"),
          "VALUE2" -> Data("found")
        )
        testChildrenSingletonOf[examples.enums.ExampleJavaEnumWithConstantBodies] <==> Data.map(
          "VALUE1" -> Data("found"),
          "VALUE2" -> Data("found")
        )
      }

      group("method Expr.semiEval of Java static members") {
        import ExprsFixtures.testSemiEval

        test("evaluates a qualified Java enum constant") {
          testSemiEval(java.math.RoundingMode.FLOOR) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("FLOOR"),
            "class" -> Data("java.math.RoundingMode")
          )
          testSemiEval(examples.enums.ExampleJavaEnum.VALUE2) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("VALUE2"),
            "class" -> Data("hearth.examples.enums.ExampleJavaEnum")
          )
        }

        test("evaluates a qualified Java enum constant nested in another expression") {
          testSemiEval(List(java.math.RoundingMode.FLOOR, java.math.RoundingMode.CEILING)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("List(FLOOR, CEILING)"),
            "class" -> Data("scala.collection.immutable.$colon$colon")
          )
        }

        test("evaluates a Java enum constant imported by name") {
          import java.math.RoundingMode.HALF_UP
          testSemiEval(HALF_UP) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("HALF_UP"),
            "class" -> Data("java.math.RoundingMode")
          )
        }

        test("evaluates a qualified Java static field") {
          testSemiEval(java.io.File.separator) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data(java.io.File.separator),
            "class" -> Data("java.lang.String")
          )
        }
      }

      group("method Expr.semiEval of methods of JDK-internal classes") {
        import ExprsFixtures.testSemiEval

        test("calls a method that a package-private JDK class implements for a public interface") {
          testSemiEval("abc".chars().count()) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("3"),
            "class" -> Data("java.lang.Long")
          )
        }

        test("calls an interface method on an instance of a JDK-internal class") {
          testSemiEval(java.util.List.of("a", "b").size()) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("2"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("calls a method that a non-public JDK superclass implements for a public interface") {
          testSemiEval(java.util.Collections.unmodifiableList(java.util.List.of("a", "b")).contains("b")) <==> Data
            .map(
              "status" -> Data("success"),
              "value" -> Data("true"),
              "class" -> Data("java.lang.Boolean")
            )
        }

        test("calls a method returning a value of a JDK-internal class") {
          testSemiEval(java.util.Map.of("k", "v").keySet().iterator().next()) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("k"),
            "class" -> Data("java.lang.String")
          )
        }
      }

      group("method Expr.semiEval of Java static methods") {
        import ExprsFixtures.testSemiEval

        test("calls a qualified Java static method") {
          testSemiEval(java.lang.Integer.toHexString(255)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("ff"),
            "class" -> Data("java.lang.String")
          )
        }

        test("calls a Java static method imported by name") {
          import java.lang.String.valueOf
          testSemiEval(valueOf(true)) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("true"),
            "class" -> Data("java.lang.String")
          )
        }

        test("calls a Java static method with varargs") {
          testSemiEval(java.util.Arrays.asList("a", "b").size()) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("2"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("reports the exception thrown by a Java static method") {
          testSemiEval(java.lang.Integer.parseInt("x")) <==> Data.map(
            "status" -> Data("failure"),
            "errors" -> Data.list(Data("Method 'parseInt' threw: For input string: \"x\""))
          )
        }

        test("calls a Java static method with varargs of a primitive type") {
          testSemiEval(java.util.stream.IntStream.of(1, 2, 3).sum()) <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("6"),
            "class" -> Data("java.lang.Integer")
          )
        }

        test("calls a Java static method with varargs passed as a sequence") {
          val formatted = testSemiEval(String.format("%s-%s", Seq("a", "b")*))
          formatted <==> Data.map(
            "status" -> Data("success"),
            "value" -> Data("a-b"),
            "class" -> Data("java.lang.String")
          )
        }
      }
    }
  }
}
