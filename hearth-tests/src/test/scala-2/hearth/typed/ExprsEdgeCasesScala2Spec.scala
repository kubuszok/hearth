package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[ExprsEdgeCasesFixturesImpl]] */
final class ExprsEdgeCasesScala2Spec extends MacroSuite {

  group("trait typed.Exprs edge cases (Scala 2)") {

    // Scala 2 has no source syntax for a Java enum value's singleton type (`JEnum.VALUE.type` is `JEnum`), so such a
    // type comes only from the enum's children, as a constant type of the value.
    test("Expr.singletonOf of a Java enum child is typed with the child's type") {
      import ExprsFixtures.testChildrenSingletonOfTypes

      testChildrenSingletonOfTypes[hearth.examples.enums.ExampleJavaEnum] <==> Data.map(
        "VALUE1" -> Data(true),
        "VALUE2" -> Data(true)
      )
    }

    test("VarArgs of a splatted Seq give a single Seq-typed expression, which toIterableOption reports as None") {
      import ExprsEdgeCasesFixtures.testVarArgsConversions

      val more = Seq(1, 2)
      val _ = more
      testVarArgsConversions(more*) <==> Data.map(
        "toIterable" -> Data(1),
        "toSeq" -> Data(1),
        "toList" -> Data(1),
        "toVector" -> Data(1),
        "to(List)" -> Data(1),
        "toIterableOption" -> Data("<None>")
      )
    }

    // The compiler's silent implicit search returns the same empty tree for "not found" and "diverging".
    test("Expr.summonImplicit reports a diverging implicit search as NotFound, since Scala 2 cannot tell them apart") {
      import ExprsEdgeCasesFixtures.testSummoningOutcome

      testSummoningOutcome[hearth.examples.exprsedge.DivergingEvidence[Int]] <==> Data.map(
        "outcome" -> Data("notFound"),
        "isDefined" -> Data(false),
        "isEmpty" -> Data(true),
        "nonEmpty" -> Data(false),
        "toOption" -> Data(false),
        "get" -> Data("NoSuchElementException")
      )
    }

    test("MatchCase.typeTestMatch always fails on Scala 2, which has no TypeTest") {
      import ExprsEdgeCasesFixtures.testMatchCaseTypeTestMatch

      testMatchCaseTypeTestMatch[Any, String]("abc") <==> "<AssertionError>"
    }
  }
}
