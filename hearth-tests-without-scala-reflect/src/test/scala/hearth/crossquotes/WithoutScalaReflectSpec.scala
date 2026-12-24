package hearth
package crossquotes

import hearth.data.Data

/** Macros from hearth-tests expanded where scala-reflect is not on the classpath - like in a project using a macro
  * library, which has scala-reflect only as a dependency of the library's compilation.
  */
final class WithoutScalaReflectSpec extends MacroSuite {

  group("Type.of in a method with type parameters") {

    test("keeps a wildcard argument as a wildcard") {
      CtorEngineFixtures.testWildcardTypeOfInGenericMethod[String] <==> Data.map(
        "trailing wildcard accepts any argument" -> Data(true),
        "trailing wildcard is not Any" -> Data(true),
        "trailing wildcard as in a method without type parameters" -> Data(true),
        "leading wildcard accepts any argument" -> Data(true),
        "leading wildcard is not Any" -> Data(true)
      )
    }

    test("keeps wildcards of type aliases, their bounds, nested wildcards and intersections") {
      CtorEngineFixtures.testWildcardTypeOfAliasesAndBoundsInGenericMethod[String] <==> Data.map(
        "scala.Either alias: wildcard accepts any argument" -> Data(true),
        "scala.Either alias: as in a method without type parameters" -> Data(true),
        "own alias: wildcard accepts any argument" -> Data(true),
        "own alias: wildcard is not Any" -> Data(true),
        "upper bound: accepts the bound" -> Data(true),
        "upper bound: rejects a supertype of the bound" -> Data(true),
        "lower bound: accepts a supertype of the bound" -> Data(true),
        "lower bound: rejects Nothing" -> Data(true),
        "nested: wildcard accepts any argument" -> Data(true),
        "nested: as in a method without type parameters" -> Data(true),
        "intersection: subtype of both parts" -> Data(true),
        "intersection: not Nothing" -> Data(true)
      )
    }

    test("uses the constructor of a Type.Ctor2[AnyK2] evidence declared in a match case or in a lambda") {
      CtorEngineFixtures.testAnyKLabelInLambda[Map[Boolean, Long]] <==> Data.map(
        "in a match" -> Data("hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]"),
        "in a lambda" -> Data("hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]")
      )
    }
  }

  group("Expr.quote") {

    test("a lambda with an underscore parameter is not reported as an unused parameter") {
      CrossQuotesEdgeCasesFixtures.testUnderscoreLambdaParameterInQuote.mkString(", ") <==> "a, a"
    }

    test("a macro reading its arguments gets the spliced argument, not a placeholder") {
      CrossQuotesEdgeCasesFixtures.testMacroReadingSplicedArgumentInQuote("abc") <==> "config: abc"
    }

    test("a macro defined in the module of the quote expands where the quote is spliced") {
      CrossQuotesEdgeCasesFixtures.testMacroOfTheSameModuleInQuote[List[Int]] <==> "concrete config: literal"
    }
  }
}
