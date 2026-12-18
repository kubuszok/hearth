package hearth
package typed

import hearth.data.Data

/** An untyped `this` (`q"this.field"`) means "the innermost enclosing class": moving the definition into a holder
  * object would change it, so Scala 2 keeps the old block shape then.
  */
final class ExprsLazyValHoldersScala2Spec extends MacroSuite {

  group("ValDefs.closeScope with an untyped this in a cached lazy val") {

    test("keeps pointing at the class which contains the expansion") {
      class Owner {
        val field = 7
        def run: Data = ExprsFixtures.testLazyValHoldersUntypedThis40
      }
      new Owner().run ==> Data((0 until 40).map(_ + 7).sum)
    }
  }
}
