package hearth
package typed

import hearth.data.Data

/** Polymorphic functions are represented differently before and since Scala 3.10, so every expectation here has to hold
  * on all of the tested Scala 3 versions.
  *
  * Macro implementations are in [[TypesFixturesImpl]] and [[DestructuredExprsFixturesImpl]].
  */
final class PolymorphicFunctionsSpec extends MacroSuite {

  private def methodTypeParam(name: String, lowerBound: String = "scala.Nothing", upperBound: String = "scala.Any") =
    Data.map("name" -> Data(name), "lowerBound" -> Data(lowerBound), "upperBound" -> Data(upperBound))

  private def polyFunctionType(plainPrint: String, applyExpectations: Data*): Data = Data.map(
    "isPolyFunction" -> Data(true),
    "isFunction" -> Data(false),
    "Type.shortName" -> Data("PolyFunction"),
    "Type.fqcn" -> Data("scala.PolyFunction"),
    "Type.plainPrint" -> Data(plainPrint),
    "Type.prettyPrint" -> Data(plainPrint),
    "apply" -> Data.map(
      "expectations" -> Data.list(applyExpectations*),
      "isAvailable(Everywhere)" -> Data(true)
    )
  )

  group("typed.Types: polymorphic function types") {
    import TypesFixtures.{testPolyFunctionApplyAtInt, testPolyFunctionType}

    test("are printed as in sources, and their apply has the type and value parameters") {
      testPolyFunctionType[[A] => A => List[A]] <==> polyFunctionType(
        "[A] => A => scala.collection.immutable.List[A]",
        Data("Instance"),
        Data.map("Types" -> Data.list(methodTypeParam("A"))),
        Data.map("Values" -> Data.list(Data("x$1: A")))
      )
    }

    test("print only the declared bounds, and several value parameters in parentheses") {
      testPolyFunctionType[[A <: AnyVal, B >: A] => (A, B) => List[B]] <==> polyFunctionType(
        "[A <: scala.AnyVal, B >: A] => (A, B) => scala.collection.immutable.List[B]",
        Data("Instance"),
        Data.map(
          "Types" -> Data
            .list(methodTypeParam("A", upperBound = "scala.AnyVal"), methodTypeParam("B", lowerBound = "A"))
        ),
        Data.map("Values" -> Data.list(Data("x$1: A"), Data("x$2: B")))
      )
    }

    test("without value parameters are printed with empty parentheses") {
      testPolyFunctionType[[A] => () => List[A]] <==> polyFunctionType(
        "[A] => () => scala.collection.immutable.List[A]",
        Data("Instance"),
        Data.map("Types" -> Data.list(methodTypeParam("A"))),
        Data.map("Values" -> Data.list())
      )
    }

    test("with higher-kinded type parameters are printed as in sources") {
      testPolyFunctionType[[F[_]] => F[Int] => F[String]] <==> polyFunctionType(
        "[F[_]] => F[scala.Int] => F[java.lang.String]",
        Data("Instance"),
        Data.map("Types" -> Data.list(methodTypeParam("F", upperBound = "[_$1] =>> scala.Any"))),
        Data.map("Values" -> Data.list(Data("x$1: F[scala.Int]")))
      )
    }

    test("of context functions are printed with ?=>") {
      testPolyFunctionType[[A] => A ?=> List[A]] <==> polyFunctionType(
        "[A] => A ?=> scala.collection.immutable.List[A]",
        Data("Instance"),
        Data.map("Types" -> Data.list(methodTypeParam("A"))),
        Data.map("Values" -> Data.list(Data("x$1: A")))
      )
    }

    test("nested in other types are printed as in sources") {
      testPolyFunctionType[Either[[A] => A => A, Int]] <==> Data.map(
        "isPolyFunction" -> Data(false),
        "isFunction" -> Data(false),
        "Type.shortName" -> Data("Either"),
        "Type.fqcn" -> Data("scala.util.Either"),
        "Type.plainPrint" -> Data("scala.util.Either[[A] => A => A, scala.Int]"),
        "Type.prettyPrint" -> Data("scala.util.Either[[A] => A => A, scala.Int]"),
        "apply" -> Data("<none>")
      )
    }

    test("is not reported for function types") {
      testPolyFunctionType[Int => Int] <==> Data.map(
        "isPolyFunction" -> Data(false),
        "isFunction" -> Data(true),
        "Type.shortName" -> Data("Function1"),
        "Type.fqcn" -> Data("scala.Function1"),
        "Type.plainPrint" -> Data("scala.Function1[scala.Int, scala.Int]"),
        "Type.prettyPrint" -> Data("scala.Function1[scala.Int, scala.Int]"),
        "apply" -> Data.map(
          "expectations" -> Data.list(Data("Instance"), Data.map("Values" -> Data.list(Data("v1: scala.Int")))),
          "isAvailable(Everywhere)" -> Data(true)
        )
      )
    }

    test("can be called with the Method API") {
      val f: [A] => A => List[A] = [A] => (a: A) => List(a)
      testPolyFunctionApplyAtInt(f, 1) ==> List(1)
    }
  }

  group("typed.DestructuredExpr: polymorphic lambdas and their calls") {
    import DestructuredExprsFixtures.testParsePolymorphic

    def lambdaTypeParam(name: String, plainPrint: String, upperBound: String = "scala.Any") = Data.map(
      "name" -> Data(name),
      "lowerBound" -> Data("scala.Nothing"),
      "upperBound" -> Data(upperBound),
      "plainPrint" -> Data(plainPrint)
    )
    def paramRef(name: String, tpe: String) =
      Data.map("node" -> Data("ParamRef"), "name" -> Data(name), "type" -> Data(tpe))
    val listModule = Data.map("node" -> Data("Singleton"), "plainPrint" -> Data("List"))

    test("a polymorphic lambda is a Lambda with type parameters, which its body refers to") {
      testParsePolymorphic([A] => (a: A) => List(a)) <==> Data.map(
        "node" -> Data("Lambda"),
        "type" -> Data("[A] => A => scala.collection.immutable.List[A]"),
        "isPolymorphic" -> Data(true),
        "typeParams" -> Data.list(lambdaTypeParam("A", "A")),
        "params" -> Data.list(Data.map("name" -> Data("a"), "type" -> Data("<type parameter A>"))),
        "contextual" -> Data(false),
        "body" -> Data.map(
          "node" -> Data("MethodCall"),
          "name" -> Data("apply"),
          "type" -> Data("scala.collection.immutable.List[A]"),
          "applied" -> Data.list(
            Data.map("Instance" -> listModule),
            Data.map("Types" -> Data.list(Data("<type parameter A>"))),
            Data.map(
              "Values" -> Data.list(
                Data.map("node" -> Data("Varargs"), "elements" -> Data.list(paramRef("a", "<type parameter A>")))
              )
            )
          ),
          "receiver" -> listModule
        )
      )
    }

    test("a polymorphic lambda with several (bounded) type and value parameters") {
      val optionOfB = Data.map(
        "node" -> Data("MethodCall"),
        "name" -> Data("apply"),
        "type" -> Data("scala.Option[B]"),
        "applied" -> Data.list(
          Data.map("Instance" -> Data.map("node" -> Data("Singleton"), "plainPrint" -> Data("Option"))),
          Data.map("Types" -> Data.list(Data("<type parameter B>"))),
          Data.map("Values" -> Data.list(paramRef("b", "<type parameter B>")))
        ),
        "receiver" -> Data.map("node" -> Data("Singleton"), "plainPrint" -> Data("Option"))
      )
      testParsePolymorphic([A, B <: AnyVal] => (a: A, b: B) => Option(b).toRight(a)) <==> Data.map(
        "node" -> Data("Lambda"),
        "type" -> Data("[A, B <: scala.AnyVal] => (A, B) => scala.util.Either[A, B]"),
        "isPolymorphic" -> Data(true),
        "typeParams" -> Data.list(
          lambdaTypeParam("A", "A"),
          lambdaTypeParam("B", "B <: scala.AnyVal", upperBound = "scala.AnyVal")
        ),
        "params" -> Data.list(
          Data.map("name" -> Data("a"), "type" -> Data("<type parameter A>")),
          Data.map("name" -> Data("b"), "type" -> Data("<type parameter B>"))
        ),
        "contextual" -> Data(false),
        "body" -> Data.map(
          "node" -> Data("MethodCall"),
          "name" -> Data("toRight"),
          "type" -> Data("scala.util.Either[A, B]"),
          "applied" -> Data.list(
            Data.map("Instance" -> optionOfB),
            Data.map("Types" -> Data.list(Data("<type parameter A>"))),
            Data.map("Values" -> Data.list(paramRef("a", "<type parameter A>")))
          ),
          "receiver" -> optionOfB
        )
      )
    }

    def callOnPolyFunction(typeArg: String, value: Data, result: String) = Data.map(
      "node" -> Data("Lambda"),
      "type" -> Data(s"scala.Function1[[A] => A => scala.collection.immutable.List[A], $result]"),
      "isPolymorphic" -> Data(false),
      "typeParams" -> Data.list(),
      "params" -> Data.list(
        Data.map("name" -> Data("f"), "type" -> Data("[A] => A => scala.collection.immutable.List[A]"))
      ),
      "contextual" -> Data(false),
      "body" -> Data.map(
        "node" -> Data("MethodCall"),
        "name" -> Data("apply"),
        "type" -> Data(result),
        "applied" -> Data.list(
          Data.map("Instance" -> paramRef("f", "[A] => A => scala.collection.immutable.List[A]")),
          Data.map("Types" -> Data.list(Data(typeArg))),
          Data.map("Values" -> Data.list(value))
        ),
        "receiver" -> paramRef("f", "[A] => A => scala.collection.immutable.List[A]")
      )
    )

    test("a call of a polymorphic function with explicit type arguments is a MethodCall of its apply") {
      testParsePolymorphic((f: [A] => A => List[A]) => f[Int](1)) <==> callOnPolyFunction(
        "scala.Int",
        Data.map("node" -> Data("Literal"), "plainPrint" -> Data("1")),
        "scala.collection.immutable.List[scala.Int]"
      )
    }

    test("a call of a polymorphic function with inferred type arguments is a MethodCall of its apply") {
      testParsePolymorphic((f: [A] => A => List[A]) => f("a")) <==> callOnPolyFunction(
        "java.lang.String",
        Data.map("node" -> Data("Literal"), "plainPrint" -> Data("\"a\"")),
        "scala.collection.immutable.List[java.lang.String]"
      )
    }

    test("a monomorphic lambda has no type parameters") {
      testParsePolymorphic((x: Int) => x) <==> Data.map(
        "node" -> Data("Lambda"),
        "type" -> Data("scala.Function1[scala.Int, scala.Int]"),
        "isPolymorphic" -> Data(false),
        "typeParams" -> Data.list(),
        "params" -> Data.list(Data.map("name" -> Data("x"), "type" -> Data("scala.Int"))),
        "contextual" -> Data(false),
        "body" -> paramRef("x", "scala.Int")
      )
    }
  }
}
