package hearth
package typed

import hearth.data.Data

final class DestructuredExprsArrowAssocSpec extends MacroSuite {

  group("typed.DestructuredExpr (a -> b)") {
    import DestructuredExprsFixtures.*

    // From Scala 3.10 on, the standard library's `ArrowAssoc` and its `->` are inlined, so all that is left in the
    // tree is the tuple they build.
    test("a -> b is inlined to the tuple literal (a, b)") {
      testParseDetailed((a: Int) => a -> "x") <==> testParseDetailed((a: Int) => (a, "x"))
      testParseDetailed((a: Int) => a -> "x") <==> Data.map(
        "nodeType" -> Data("Lambda"),
        "params" -> Data.list(Data.map("name" -> Data("a"), "type" -> Data("scala.Int"))),
        "body" -> Data.map(
          "nodeType" -> Data("MethodCall"),
          "methodName" -> Data("apply"),
          "returnType" -> Data("scala.Tuple2[scala.Int, java.lang.String]"),
          "applied" -> Data.list(
            Data.map(
              "kind" -> Data("Instance"),
              "value" -> Data.map("nodeType" -> Data("Singleton"), "name" -> Data("Tuple2"))
            ),
            Data.map("kind" -> Data("Types"), "typeArgs" -> Data.list(Data("scala.Int"), Data("java.lang.String"))),
            Data.map(
              "kind" -> Data("Values"),
              "args" -> Data.list(
                Data.map("nodeType" -> Data("ParamRef"), "paramName" -> Data("a")),
                Data.map("nodeType" -> Data("Literal"), "value" -> Data("\"x\""))
              )
            )
          )
        )
      )
    }
  }
}
