package hearth
package typed

import scala.quoted.*

final private class KebsPortingFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      KebsPortingFixturesImpl

object KebsPortingFixtures {

  inline def testChildTypesOf[A]: String = ${ testChildTypesOfImpl[A] }
  inline def testCasesOf[A]: List[A] = ${ testCasesOfImpl[A] }
  inline def testChildrenNamesOf[A]: String = ${ testChildrenNamesOfImpl[A] }

  private def testChildTypesOfImpl[A: Type](using q: Quotes): Expr[String] =
    new KebsPortingFixtures(q).testChildTypesOf[A]
  private def testCasesOfImpl[A: Type](using q: Quotes): Expr[List[A]] =
    new KebsPortingFixtures(q).testCasesOf[A]
  private def testChildrenNamesOfImpl[A: Type](using q: Quotes): Expr[String] =
    new KebsPortingFixtures(q).testChildrenNamesOf[A]
}
