package hearth
package typed

import hearth.data.Data

final class DestructuredExprsArrowAssocSpec extends MacroSuite {

  group("typed.DestructuredExpr (a -> b)") {
    import DestructuredExprsFixtures.*

    test("a -> b is -> on the ArrowAssoc wrapper, whose receiver is a") {
      testParseDetailed((a: Int) => a -> "x") <==> Data.map(
        "nodeType" -> Data("Lambda"),
        "params" -> Data.list(Data.map("name" -> Data("a"), "type" -> Data("scala.Int"))),
        "body" -> Data.map(
          "nodeType" -> Data("MethodCall"),
          "methodName" -> Data("->"),
          "returnType" -> Data("scala.Tuple2[scala.Int, java.lang.String]"),
          "applied" -> Data.list(
            Data.map(
              "kind" -> Data("Instance"),
              "value" -> Data.map(
                "nodeType" -> Data("MethodCall"),
                "methodName" -> Data("ArrowAssoc"),
                "returnType" -> Data("scala.Predef.ArrowAssoc[scala.Int]"),
                "applied" -> Data.list(
                  Data.map(
                    "kind" -> Data("Instance"),
                    "value" -> Data.map("nodeType" -> Data("Singleton"), "name" -> Data("Predef"))
                  ),
                  Data.map("kind" -> Data("Types"), "typeArgs" -> Data.list(Data("scala.Int"))),
                  Data.map(
                    "kind" -> Data("Values"),
                    "args" -> Data.list(Data.map("nodeType" -> Data("ParamRef"), "paramName" -> Data("a")))
                  )
                )
              )
            ),
            Data.map("kind" -> Data("Types"), "typeArgs" -> Data.list(Data("java.lang.String"))),
            Data.map(
              "kind" -> Data("Values"),
              "args" -> Data.list(Data.map("nodeType" -> Data("Literal"), "value" -> Data("\"x\"")))
            )
          )
        )
      )
      testReceiver((a: Int) => a -> "x") <==> Data.map(
        "method" -> Data("->"),
        "receiver" -> Data.map("node" -> Data("ParamRef"), "plainPrint" -> Data("a"))
      )
    }
  }
}
