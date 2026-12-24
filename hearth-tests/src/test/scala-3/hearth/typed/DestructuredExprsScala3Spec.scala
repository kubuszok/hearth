package hearth
package typed

import hearth.data.Data

final class DestructuredExprsScala3Spec extends MacroSuite {

  group("typed.DestructuredExpr (Scala 3, context functions)") {

    import DestructuredExprsFixtures.testOutermostMethodCall
    import examples.parsed_exprs.dslContextFunctions.*

    test(".eachCF has Instance, Types (extension type params), and Values (given evidence) applied") {
      testOutermostMethodCall((c: examples.parsed_exprs.Container) => c.items.eachCF) <==> Data.map(
        "methodName" -> Data("eachCF"),
        "appliedKinds" -> Data.list(Data("Instance"), Data("Types"), Data("Values"))
      )
    }

    test(".whenCF[Subtype] has Instance and Types applied (extension type params + explicit type arg)") {
      testOutermostMethodCall((h: examples.parsed_exprs.AnimalHolder) =>
        h.animal.whenCF[examples.parsed_exprs.Dog]
      ) <==> Data.map(
        "methodName" -> Data("whenCF"),
        "appliedKinds" -> Data.list(Data("Instance"), Data("Types"), Data("Types"))
      )
    }

    test("MethodCall.receiver reads extension methods with the same code as implicit classes") {
      import DestructuredExprsFixtures.testReceiverChain
      testReceiverChain((c: examples.parsed_exprs.Container) => c.items.eachCF.length) <==> Data.list(
        Data("items"),
        Data("eachCF"),
        Data("length")
      )
    }

    test("skipContextualWrappers peels the contextual lambda of a context-function argument") {
      import DestructuredExprsFixtures.testSkipContextualWrappersOfSelector
      testSkipContextualWrappersOfSelector(_.name) <==> Data.map(
        "parsed" -> Data
          .map("node" -> Data("Lambda"), "contextual" -> Data(true), "params" -> Data.list(Data("<contextual>"))),
        "skipped" -> Data.map("node" -> Data("Lambda"), "contextual" -> Data(false), "params" -> Data.list(Data("_$1")))
      )
    }

    test("bindings of an inlined call are kept as a Block") {
      import DestructuredExprsFixtures.testParseBindings
      val proxy = Data.map(
        "node" -> Data("LocalReference"),
        "binding" -> Data(0),
        "name" -> Data("x$proxy1"),
        "external" -> Data(false)
      )
      testParseBindings(examples.parsed_exprs.inlining.twice(scala.util.Random.nextInt())) <==> Data.map(
        "node" -> Data("Block"),
        "statements" -> Data.list(
          Data.map(
            "node" -> Data("ValDefinition"),
            "binding" -> Data(0),
            "name" -> Data("x$proxy1"),
            "type" -> Data("scala.Int"),
            "flags" -> Data.list(),
            "hasPosition" -> Data(true),
            "rhs" -> Data.map(
              "node" -> Data("MethodCall"),
              "name" -> Data("nextInt"),
              "receiver" -> Data.map("node" -> Data("Other"), "plainPrint" -> Data("Random")),
              "args" -> Data.list()
            )
          )
        ),
        "result" -> Data.map(
          "node" -> Data("MethodCall"),
          "name" -> Data("+"),
          "receiver" -> proxy,
          "args" -> Data.list(proxy)
        )
      )
    }

    test("plainPrint marks contextual lambdas and given import selectors") {
      import DestructuredExprsFixtures.{testParseGeneral, testStatements}
      testParseGeneral((c: examples.parsed_exprs.Ctx) ?=> c.toString) <==> Data.map(
        "nodeType" -> Data("Lambda"),
        "plainPrint" -> Data("(c: hearth.examples.parsed_exprs.Ctx) ?=> c.toString()")
      )
      // the import is deliberately unused
      @scala.annotation.nowarn
      def result = testStatements {
        import scala.math.Ordering.Implicits.given
        val value = 1
        value
      }
      result <==> Data.list(
        Data.map(
          "plainPrint" -> Data("import Ordering.Implicits.given"),
          "hasPosition" -> Data(true),
          "rebuiltAsUnit" -> Data(true)
        ),
        Data.map("plainPrint" -> Data("val value = 1"), "hasPosition" -> Data(true), "rebuiltAsUnit" -> Data(true))
      )
    }
  }

  group("typed.DestructuredExpr (Scala 3 specifics)") {

    test("a named given alias in a block is a lazy implicit LocalBinding") {
      import DestructuredExprsFixtures.testLocalBindings
      testLocalBindings {
        given ctx: examples.parsed_exprs.Ctx = examples.parsed_exprs.Ctx.instance
        ctx.toString
      } <==> Data.list(
        Data.map(
          "name" -> Data("ctx"),
          "type" -> Data("hearth.examples.parsed_exprs.Ctx"),
          "flags" -> Data.list(Data("lazy"), Data("implicit")),
          "hasPosition" -> Data(true)
        )
      )
    }

    test("a parameterless Scala 3 enum case is a Singleton named by its module path") {
      import DestructuredExprsFixtures.testParseDetailed
      testParseDetailed(examples.ExampleEnum.ExampleEnumValue) <==> Data.map(
        "nodeType" -> Data("Singleton"),
        "name" -> Data("ExampleEnum.ExampleEnumValue")
      )
    }

    test("a singleton-typed lambda parameter keeps its singleton type in both type and declaredType") {
      import DestructuredExprsFixtures.testParseLambda
      testParseLambda((x: examples.destructurededge.Marker.type) => x) <==> Data.map(
        "params" -> Data.list(
          Data.map(
            "name" -> Data("x"),
            "type" -> Data("hearth.examples.destructurededge.Marker.type"),
            "declaredType" -> Data("hearth.examples.destructurededge.Marker.type")
          )
        ),
        "body" -> Data.map("nodeType" -> Data("ParamRef"), "plainPrint" -> Data("x"), "paramName" -> Data("x"))
      )
    }
  }

  group("typed.DestructuredExpr (Scala 3 inline proxies)") {

    test("LocalBinding.rhs of the proxy of an inline method's this is the instance it was called on") {
      new DestructuredExprsScala3Spec.StreetBuilder(examples.parsed_exprs.Address("Main", "City")).streetRhs <==>
        Data.map(
          "StreetBuilder_this" -> Data.map(
            "node" -> Data("MethodCall"),
            "plainPrint" -> Data(
              "new hearth.typed.DestructuredExprsScala3Spec.StreetBuilder(Address.apply(\"Main\", \"City\"))"
            )
          )
        )
    }

    test("the proxy of an inline method's this is an external inline proxy binding") {
      new DestructuredExprsScala3Spec.StreetBuilder(examples.parsed_exprs.Address("Main", "City")).streetBindings <==>
        Data.list(
          Data.map(
            "name" -> Data("StreetBuilder_this"),
            "type" -> Data("hearth.typed.DestructuredExprsScala3Spec.StreetBuilder"),
            "flags" -> Data.list(Data("external"), Data("inlineProxy")),
            "hasPosition" -> Data(true)
          )
        )
    }

    test("a local val of the enclosing method is not an inline proxy") {
      def enclosing(): Data = {
        val address = examples.parsed_exprs.Address("Main", "City")
        DestructuredExprsFixtures.testLocalBindings(address.street)
      }
      enclosing() <==> Data.list(
        Data.map(
          "name" -> Data("address"),
          "type" -> Data("hearth.examples.parsed_exprs.Address"),
          "flags" -> Data.list(Data("external")),
          "hasPosition" -> Data(true)
        )
      )
    }
  }

  group("typed.DestructuredExpr (Scala 3 tuples)") {
    import DestructuredExprsFixtures.*

    test("EmptyTuple is a Singleton") {
      testParseDetailed(EmptyTuple) <==> Data.map("nodeType" -> Data("Singleton"), "name" -> Data("EmptyTuple"))
    }

    test("a tuple of more than 22 elements is TupleXXL.apply with the elements as Varargs, typed as the tuple") {
      val elements = (2 to 23).toList.map(i => Data.map("nodeType" -> Data("Literal"), "value" -> Data(i.toString)))
      val tupleType =
        List.fill(23)("scala.Int").foldRight("scala.Tuple$package.EmptyTuple")((h, t) => s"scala.*:[$h, $t]")
      testParseDetailed((a: Int) =>
        (a, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
      ) <==> Data.map(
        "nodeType" -> Data("Lambda"),
        "params" -> Data.list(Data.map("name" -> Data("a"), "type" -> Data("scala.Int"))),
        "body" -> Data.map(
          "nodeType" -> Data("MethodCall"),
          "methodName" -> Data("apply"),
          "returnType" -> Data(tupleType),
          "applied" -> Data.list(
            Data.map(
              "kind" -> Data("Instance"),
              "value" -> Data.map("nodeType" -> Data("Singleton"), "name" -> Data("TupleXXL"))
            ),
            Data.map(
              "kind" -> Data("Values"),
              "args" -> Data.list(
                Data.map(
                  "nodeType" -> Data("Varargs"),
                  "type" -> Data("scala.collection.immutable.Seq[scala.Any]"),
                  "elements" -> Data(Data.map("nodeType" -> Data("ParamRef"), "paramName" -> Data("a")) :: elements)
                )
              )
            )
          )
        )
      )
    }

    test("*: is an inline method, so its inlined body (scala.runtime.Tuples.cons) is parsed") {
      testCollectMethodCalls((a: Int) => a *: "a" *: EmptyTuple) <==> Data.list(
        Data("asInstanceOf"),
        Data("cons"),
        Data("asInstanceOf"),
        Data("cons")
      )
    }
  }
}
object DestructuredExprsScala3Spec {

  final class StreetBuilder(val address: examples.parsed_exprs.Address) {
    inline def streetRhs: Data = DestructuredExprsFixtures.testBindingRhs(this.address.street)
    inline def streetBindings: Data = DestructuredExprsFixtures.testLocalBindings(this.address.street)
  }
}
