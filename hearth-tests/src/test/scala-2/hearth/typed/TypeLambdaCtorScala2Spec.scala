package hearth
package typed

import hearth.data.Data

/** Macro implementation is in [[TypesFixturesImpl]] */
final class TypeLambdaCtorScala2Spec extends MacroSuite {

  // scalafmt rewrites the `F[_]` binder of kind-projector's `Lambda` to `F[?]`, which kind-projector does not read as
  // a higher-kinded type parameter.
  // format: off
  group("Type.CtorK1.of on the macro's own type parameter, written as a kind-projector type lambda") {
    import TypesFixtures.testCtorK1OfOwnTypeParameter

    test("Expr.quote using the lambda as a type argument keeps the fixed type arguments") {
      TypesFixtures.testQuoteWithCtorK1OfOwnTypeParameter[
        Lambda[F[_] => examples.kinds.HigherKindedWithExtra[F, String]]
      ] <==> "constructed"
    }

    test("keeps the type arguments the lambda fixes") {
      testCtorK1OfOwnTypeParameter[Lambda[F[_] => examples.kinds.HigherKindedWithExtra[F, String]]] <==>
        "hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]"
    }

    test("a higher-kinded placeholder lambda keeps the type arguments it fixes") {
      testCtorK1OfOwnTypeParameter[examples.kinds.HigherKindedWithExtra[*[_], String]] <==>
        "hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]"
      TypesFixtures.testQuoteWithCtorK1OfOwnTypeParameter[
        examples.kinds.HigherKindedWithExtra[*[_], String]
      ] <==> "constructed"
    }

    test("Expr.quote applying the lambda to a constructor") {
      TypesFixtures.testQuoteApplyingCtorK1OfOwnTypeParameter[
        Lambda[F[_] => examples.kinds.HigherKindedWithExtra[F, String]]
      ] <==> "applied"
      TypesFixtures.testQuoteApplyingCtorK1OfOwnTypeParameter[
        examples.kinds.HigherKindedWithExtra[*[_], String]
      ] <==> "applied"
    }
  }

  group("Type.CtorN.of on the macro's own type parameter, written as a kind-projector type lambda") {
    import TypesFixtures.{testCtor1ArgumentOrder, testCtor2ArgumentOrder}
    import examples.kinds.Arity2

    test("a placeholder lambda fixing one argument") {
      testCtor1ArgumentOrder[Arity2[Unit, *], Arity2[Unit, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Long"))
      )
      testCtor1ArgumentOrder[Arity2[Unit, *], Arity2[Int, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Unit, scala.Int]"),
        "unapplied" -> Data("<none>")
      )
    }

    test("Expr.quote applying a lambda") {
      TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameter[Arity2[Unit, *]] <==> "applied 0"
      TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameter[Lambda[a => Arity2[a, a]]] <==> "applied 0"
    }

    test("a lambda swapping its parameters") {
      testCtor2ArgumentOrder[Lambda[(a, b) => Arity2[b, a]], Arity2[String, Int]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Int"), Data("java.lang.String"))
      )
    }

    test("a lambda using its parameter twice") {
      testCtor1ArgumentOrder[Lambda[a => Arity2[a, a]], Arity2[Long, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
        "unapplied" -> Data.list(Data("scala.Long"))
      )
      testCtor1ArgumentOrder[Lambda[a => Arity2[a, a]], Arity2[Int, Long]] <==> Data.map(
        "applied" -> Data("hearth.examples.kinds.Arity2[scala.Int, scala.Int]"),
        "unapplied" -> Data("<none>")
      )
    }
  }
  // format: on
}
