package hearth
package typed

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class KebsPortingFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with KebsPortingFixturesImpl {

  def testChildTypesOfImpl[A: c.WeakTypeTag]: c.Expr[String] = testChildTypesOf[A]
  def testCasesOfImpl[A: c.WeakTypeTag]: c.Expr[List[A]]       = testCasesOf[A]
  def testChildrenNamesOfImpl[A: c.WeakTypeTag]: c.Expr[String] = testChildrenNamesOf[A]
}

object KebsPortingFixtures {

  def testChildTypesOf[A]: String = macro KebsPortingFixtures.testChildTypesOfImpl[A]
  def testCasesOf[A]: List[A] = macro KebsPortingFixtures.testCasesOfImpl[A]
  def testChildrenNamesOf[A]: String = macro KebsPortingFixtures.testChildrenNamesOfImpl[A]
}
