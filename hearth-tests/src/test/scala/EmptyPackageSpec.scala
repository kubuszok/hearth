final class EmptyPackageSpec extends hearth.MacroSuite {

  test("Type.of resolves generic types defined in the empty package") {
    EmptyPackageFixtures.testTypeOfInEmptyPackage[Int] <==>
      "InEmptyPackage[scala.Int], InEmptyPackage[scala.Option[scala.Int]], InEmptyPackage.Nested[scala.Int]"
  }

  test("Expr.quote can use generic types defined in the empty package") {
    EmptyPackageFixtures.testExprQuoteInEmptyPackage[Int] <==> "instance, List(), None"
  }
}
