package hearth
package typed

import hearth.data.Data

final class DestructuredExprsNamedTupleSpec extends MacroSuite {

  group("typed.DestructuredExpr (named tuples)") {
    import DestructuredExprsFixtures.*

    test("a named tuple literal is the inlined NamedTuple.build: a Block whose result is the plain tuple") {
      val plainTuple = Data.map(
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
              Data.map("nodeType" -> Data("Literal"), "value" -> Data("\"s\""))
            )
          )
        )
      )
      testParseDetailed((a: Int) => (x = a, y = "s")) <==> Data.map(
        "nodeType" -> Data("Lambda"),
        "params" -> Data.list(Data.map("name" -> Data("a"), "type" -> Data("scala.Int"))),
        "body" -> Data.map(
          "nodeType" -> Data("Block"),
          "statements" -> Data.list(
            Data.map(
              "nodeType" -> Data("ValDefinition"),
              "name" -> Data("$proxy1"),
              "rhs" -> Data.map("nodeType" -> Data("Singleton"), "name" -> Data("NamedTuple"))
            ),
            Data.map(
              "nodeType" -> Data("ValDefinition"),
              "name" -> Data("NamedTuple$_this"),
              "rhs" -> Data.map("nodeType" -> Data("LocalReference"), "name" -> Data("$proxy1"))
            ),
            Data.map("nodeType" -> Data("ValDefinition"), "name" -> Data("x$proxy1"), "rhs" -> plainTuple)
          ),
          "result" -> Data.map("nodeType" -> Data("LocalReference"), "name" -> Data("x$proxy1"))
        )
      )
    }
  }
}
