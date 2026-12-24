package hearth
package crossquotes

import hearth.data.Data

final class CtorEngineSpec extends MacroSuite {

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
        "in a match" -> Data(
          "hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]"
        ),
        "in a lambda" -> Data(
          "hearth.examples.kinds.HigherKinded2[scala.collection.immutable.Map]"
        )
      )
    }
  }

  group("Type.CtorK1 and Type.CtorN.fromUntyped of aliases") {

    test("CtorK1 of an alias fixing a parameter reads the constructor and checks the fixed argument") {
      CtorEngineFixtures.testCtorK1OfAliasFixingAParameter <==> Data.map(
        "apply" -> Data("hearth.examples.kinds.HigherKindedWithExtra[scala.Option, java.lang.String]"),
        "of: unapply of the fixed argument" -> Data("scala.collection.immutable.List"),
        "of: unapply of another argument" -> Data("<none>"),
        "fromUntyped: unapply of the fixed argument" -> Data("scala.collection.immutable.List"),
        "fromUntyped: unapply of another argument" -> Data("<none>")
      )
    }

    test("Ctor2.fromUntyped of an alias swapping its parameters reads them in the alias' order") {
      CtorEngineFixtures.testCtor2FromUntypedOfSwappedAlias <==> Data.map(
        "apply" -> Data("hearth.examples.kinds.Arity2[java.lang.String, scala.Int]"),
        "unapply" -> Data("scala.Long, scala.Boolean")
      )
    }
  }

  group("CtorEngine") {

    test("reads the number of type parameters of any type constructor") {
      CtorEngineFixtures.testTypeConstructorArity <==> Data.map(
        "class" -> Data(2),
        "alias" -> Data(2),
        "alias fixing a parameter" -> Data(1),
        "higher-kinded class" -> Data(1),
        "proper type" -> Data(0)
      )
    }
  }

  group("Type.decompose1") {

    test("gives a constructor usable to summon a type class of it and inside Expr.quote") {
      CtorEngineFixtures.testDecomposedCtorInQuote[List[Int]] <==> Data.map(
        "type class" -> Data("MyTC[List]"),
        "via a type parameter" -> Data("scala.collection.immutable.List[scala.Int] 0"),
        "Type.of" -> Data("scala.Option[scala.collection.immutable.List[scala.Int]]"),
        "in the quote" -> Data(0)
      )
      CtorEngineFixtures.testDecomposedCtorInQuote[Option[String]] <==> Data.map(
        "type class" -> Data("MyTC[Option]"),
        "via a type parameter" -> Data("scala.Option[java.lang.String] 0"),
        "Type.of" -> Data("scala.Option[scala.Option[java.lang.String]]"),
        "in the quote" -> Data(0)
      )
    }
  }
}
