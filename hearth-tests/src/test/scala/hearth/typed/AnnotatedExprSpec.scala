package hearth
package typed

import hearth.data.Data

/** Cross-platform tests for `Expr.annotated` — Scala and Java annotations, with and without arguments. */
final class AnnotatedExprSpec extends MacroSuite {

  group("Expr.annotated") {

    test("@nowarn (parameterless) round-trips at runtime") {
      AnnotatedExprFixtures.testNowarn(42) ==> 42
      AnnotatedExprFixtures.testNowarn("hello") ==> "hello"
    }

    test("@nowarn(\"msg\") round-trips at runtime") {
      AnnotatedExprFixtures.testNowarnMsg(42) ==> 42
    }

    test("@SuppressWarnings(Array(...)) round-trips at runtime (a Java annotation)") {
      AnnotatedExprFixtures.testSuppressWarnings(42) ==> 42
      AnnotatedExprFixtures.testSuppressWarnings(List(1, 2, 3)) ==> List(1, 2, 3)
    }

    test("the annotated expression keeps a singleton or a literal type") {
      import examples.enums.{ExampleSealedTrait, WeekDay}

      val literal: 1024 = AnnotatedExprFixtures.testNowarn[1024](1024)
      val enumerationValue: WeekDay.Mon.type = AnnotatedExprFixtures.testNowarn[WeekDay.Mon.type](WeekDay.Mon)
      val obj: ExampleSealedTrait.ExampleSealedTraitObject.type =
        AnnotatedExprFixtures.testNowarn[ExampleSealedTrait.ExampleSealedTraitObject.type](
          ExampleSealedTrait.ExampleSealedTraitObject
        )

      Data.map(
        "literal" -> Data(literal),
        "enumerationValue" -> Data(enumerationValue.toString),
        "obj" -> Data(obj.toString)
      ) <==> Data.map(
        "literal" -> Data(1024),
        "enumerationValue" -> Data("Mon"),
        "obj" -> Data("ExampleSealedTraitObject")
      )
    }

    test("the annotation is attached to the generated code") {
      val rendered = AnnotatedExprFixtures.testNowarnMsgRendered(42)
      assert(rendered.contains("nowarn"), s"expected the rendered code to mention `nowarn`, but was:\n$rendered")
    }
  }
}
