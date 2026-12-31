package hearth
package unusednowarn

/** The macros of [[UnusedNowarnFixturesImpl]] compiled with `-Wunused:nowarn` (and the warnings that their expansions
  * would trigger without suppression) - their compilation is the test, the specs check that they still work.
  */
final class UnusedNowarnSpec extends MacroSuite {

  group("Cross-quotes compiled with -Wunused:nowarn") {

    test("Expr.quote with Expr.splice") {
      UnusedNowarnFixtures.wrap(1) ==> Some(1)
    }

    test("Expr.quote with a lambda, in a method with a type parameter") {
      UnusedNowarnFixtures.mapIdentity(List("a", "b")) ==> List("a", "b")
    }

    test("Expr.quote in a method with a type parameter that the quote does not use") {
      UnusedNowarnFixtures.wrapIgnoring[Int, String](1) ==> Some(1)
    }

    test("Expr.quote with a spliced value") {
      UnusedNowarnFixtures.describe[Int] <==> "type: scala.Int"
    }

    test("Type.of of a literal type") {
      UnusedNowarnFixtures.literalType <==> "\"literal\""
    }

    test("Type.Ctor1.of") {
      UnusedNowarnFixtures.optionOfInt <==> "scala.Option[scala.Int]"
    }

    test("_ lambda parameter in Expr.splice") {
      UnusedNowarnFixtures.wildcardInSplice("a") ==> 1
    }

    test("_ parameters of 2-parameter lambdas in Expr.quote and in Expr.splice") {
      UnusedNowarnFixtures.wildcardsInSpliceAndQuote(List("a", "b", "c")) ==> 13
    }

    test("_ lambda parameters in Expr.quote nested in Expr.splice") {
      UnusedNowarnFixtures.wildcardInNestedQuote(List(1, 2)) ==> List("x", "x")
    }

    test("val _ = in Expr.quote and in Expr.splice") {
      UnusedNowarnFixtures.discardedValues("a") ==> 1
    }
  }
}
