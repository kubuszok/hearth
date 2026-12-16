import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class EmptyPackageFixtures(val c: blackbox.Context)
    extends hearth.MacroCommonsScala2
    with EmptyPackageFixturesImpl {

  def testTypeOfInEmptyPackageImpl[A: c.WeakTypeTag]: c.Expr[String] = testTypeOfInEmptyPackage[A]

  def testExprQuoteInEmptyPackageImpl[A: c.WeakTypeTag]: c.Expr[String] = testExprQuoteInEmptyPackage[A]
}

object EmptyPackageFixtures {

  def testTypeOfInEmptyPackage[A]: String = macro EmptyPackageFixtures.testTypeOfInEmptyPackageImpl[A]

  def testExprQuoteInEmptyPackage[A]: String = macro EmptyPackageFixtures.testExprQuoteInEmptyPackageImpl[A]
}
