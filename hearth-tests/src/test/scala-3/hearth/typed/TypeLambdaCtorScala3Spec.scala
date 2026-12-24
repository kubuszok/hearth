package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeLambdaCtorScala3Spec extends MacroSuite {

  group("Type.CtorK1.of on the macro's own type parameter, written as a type lambda") {

    test("keeps the type arguments the lambda fixes") {
      TypesFixtures.testCtorK1OfOwnTypeParameter[[F[_]] =>> examples.kinds.HigherKindedWithExtra[F, String]] <==>
        "hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]"
    }

    test("Expr.quote using the lambda as a type argument keeps the fixed type arguments") {
      TypesFixtures.testQuoteWithCtorK1OfOwnTypeParameter[
        [F[_]] =>> examples.kinds.HigherKindedWithExtra[F, String]
      ] <==> "constructed"
    }

    test("Expr.quote applying the lambda to a constructor") {
      TypesFixtures.testQuoteApplyingCtorK1OfOwnTypeParameter[
        [F[_]] =>> examples.kinds.HigherKindedWithExtra[F, String]
      ] <==> "applied"
    }
  }

  group("Type.CtorN.of on the macro's own type parameter, written as a type lambda") {
    import TypesFixtures.{testCtor1ArgumentOrder, testCtor2ArgumentOrder}
    import examples.kinds.Arity2

    test("a placeholder lambda fixing one argument") {
      testCtor1ArgumentOrder[Arity2[Unit, _], Arity2[Unit, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Long"))
      )
      testCtor1ArgumentOrder[Arity2[Unit, _], Arity2[Int, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
        "unapplied" -> Data("<none>")
      )
    }

    test("Expr.quote applying a lambda") {
      TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameter[Arity2[Unit, _]] <==> "applied 0"
      TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameter[[a] =>> Arity2[a, a]] <==> "applied 0"
    }

    test("a lambda swapping its parameters") {
      testCtor2ArgumentOrder[[a, b] =>> Arity2[b, a], Arity2[String, Int]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Int"), Data("java.lang.String"))
      )
    }

    test("a lambda using its parameter twice") {
      testCtor1ArgumentOrder[[a] =>> Arity2[a, a], Arity2[Long, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Long"))
      )
      testCtor1ArgumentOrder[[a] =>> Arity2[a, a], Arity2[Int, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
        "unapplied" -> Data("<none>")
      )
    }
  }
}
