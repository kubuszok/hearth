import scala.quoted.*

final private class EmptyPackageFixtures(q: Quotes) extends hearth.MacroCommonsScala3(using q), EmptyPackageFixturesImpl

object EmptyPackageFixtures {

  inline def testTypeOfInEmptyPackage[A]: String = ${ testTypeOfInEmptyPackageImpl[A] }
  private def testTypeOfInEmptyPackageImpl[A: Type](using q: Quotes): Expr[String] =
    new EmptyPackageFixtures(q).testTypeOfInEmptyPackage[A]

  inline def testExprQuoteInEmptyPackage[A]: String = ${ testExprQuoteInEmptyPackageImpl[A] }
  private def testExprQuoteInEmptyPackageImpl[A: Type](using q: Quotes): Expr[String] =
    new EmptyPackageFixtures(q).testExprQuoteInEmptyPackage[A]
}
