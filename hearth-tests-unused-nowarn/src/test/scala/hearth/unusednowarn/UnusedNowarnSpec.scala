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

    test("Expr.quote with a spliced value") {
      UnusedNowarnFixtures.describe[Int] <==> "type: scala.Int"
    }

    test("Type.of of a literal type") {
      UnusedNowarnFixtures.literalType <==> "\"literal\""
    }

    test("Type.Ctor1.of") {
      UnusedNowarnFixtures.optionOfInt <==> "scala.Option[scala.Int]"
    }
  }
}
