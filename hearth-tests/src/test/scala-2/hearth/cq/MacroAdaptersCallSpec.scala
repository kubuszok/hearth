package hearth
package cq

import hearth.data.Data

/** The parser is shared by the Scala 2 macro annotation and the Scala 3 plugin phase; it is tested here, where the
  * cross-quotes module is on the classpath.
  */
final class MacroAdaptersCallSpec extends Suite {

  private def parsed(text: String): Data = MacroAdaptersCall.parse(text) match {
    case Left(error)                                  => Data.map("error" -> Data(error))
    case Right(MacroAdaptersCall(method, None))       => Data.map("method" -> Data(method))
    case Right(MacroAdaptersCall(method, Some(call))) =>
      Data.map(
        "method" -> Data(method),
        "typeArgs" -> call.typeArgs.fold(Data("none"))(types => Data.list(types.map(Data(_))*)),
        "argLists" -> Data.list(call.argLists.map(args => Data.list(args.map(Data(_))*))*)
      )
  }

  private def unknownNames(text: String, typeParams: List[String], params: List[String]): Data =
    Data.list(
      MacroAdaptersCall.parse(text).toOption.get.unknownNames("entryPoint", typeParams, params).map(Data(_))*
    )

  group("MacroAdaptersCall.parse") {

    test("reads a bare method name as a call with every type parameter and parameter") {
      parsed("deriveShow") <==> Data.map("method" -> Data("deriveShow"))
      parsed("  deriveShow ") <==> Data.map("method" -> Data("deriveShow"))
    }

    test("reads type arguments and argument lists of an explicit call") {
      parsed("refine[T, P](t, v)") <==> Data.map(
        "method" -> Data("refine"),
        "typeArgs" -> Data.list(Data("T"), Data("P")),
        "argLists" -> Data.list(Data.list(Data("t"), Data("v")))
      )
      parsed("curried (a) ( b , c )") <==> Data.map(
        "method" -> Data("curried"),
        "typeArgs" -> Data("none"),
        "argLists" -> Data.list(Data.list(Data("a")), Data.list(Data("b"), Data("c")))
      )
    }

    test("distinguishes no argument list (m[A]) from an empty one (m[A]())") {
      parsed("phantom[A]") <==> Data.map(
        "method" -> Data("phantom"),
        "typeArgs" -> Data.list(Data("A")),
        "argLists" -> Data.list()
      )
      parsed("phantom[A]()") <==> Data.map(
        "method" -> Data("phantom"),
        "typeArgs" -> Data.list(Data("A")),
        "argLists" -> Data.list(Data.list())
      )
    }

    test("reads backquoted and $-containing names") {
      parsed("`type`[A$1](`val`)") <==> Data.map(
        "method" -> Data("type"),
        "typeArgs" -> Data.list(Data("A$1")),
        "argLists" -> Data.list(Data.list(Data("val")))
      )
    }

    test("rejects anything that is not a method name with type parameter and parameter names") {
      val expected =
        """expected "method" or "method[TypeParameter, ...](parameter, ...)""""
      List("", "m[]", "m[A", "m(a,)", "m(a b)", "m(a)[A]", "m(f(a))", "m[List[A]]", "m(a + b)", "1m", "a.b").foreach {
        text =>
          parsed(text) <==> Data.map(
            "error" -> Data(s"""cannot read "$text" passed to MacroAdapters.forward: $expected""")
          )
      }
    }
  }

  group("MacroAdaptersCall.unknownNames") {

    test("accepts a bare method name and explicit calls using only the entry point's names") {
      unknownNames("m", List("A"), List("a")) <==> Data.list()
      unknownNames("m[B, A](b, a)(a)", List("A", "B"), List("a", "b")) <==> Data.list()
    }

    test("lists every type argument and argument that is not a parameter of the entry point") {
      unknownNames("m[A, C](a, x)", List("A", "B"), List("a")) <==> Data.list(
        Data("""C in "m[A, C](a, x)" is not a type parameter of entryPoint (type parameters: A, B)"""),
        Data("""x in "m[A, C](a, x)" is not a parameter of entryPoint (parameters: a)""")
      )
      unknownNames("m[A](a)", Nil, Nil) <==> Data.list(
        Data("""A in "m[A](a)" is not a type parameter of entryPoint (type parameters: none)"""),
        Data("""a in "m[A](a)" is not a parameter of entryPoint (parameters: none)""")
      )
    }
  }
}
