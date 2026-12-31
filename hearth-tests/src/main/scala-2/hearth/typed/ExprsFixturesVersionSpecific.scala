package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
private[typed] trait ExprsFixturesScala2Impl extends ExprsFixturesImpl {
  this: MacroCommons & ExprsFixturesScala2Platform =>

  protected def untypedThisField: Expr[Int]

  def testLazyValHoldersUntypedThis40: Expr[Data] = testLazyValHoldersReading(40, untypedThisField)
}

private[typed] trait ExprsFixturesScala2Platform extends ExprsFixturesScala2Impl { this: MacroCommonsScala2 =>

  override protected def untypedThisField: Expr[Int] =
    c.Expr[Int](c.universe.Select(c.universe.This(c.universe.typeNames.EMPTY), c.universe.TermName("field")))
}

trait ExprsFixturesVersionSpecific {

  @CrossMacro
  def testLazyValHoldersUntypedThis40: Data =
    CrossMacroBundle[ExprsFixturesScala2Impl](_.testLazyValHoldersUntypedThis40)
}
