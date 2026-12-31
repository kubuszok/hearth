package hearth
package macrowiring

/** A Scala 2-only `@CrossMacroBundle`, self-typed with the Scala 2 cake: its methods use the context's types (or
  * Hearth's, which are the same here), so it and its entry points are Scala 2 code, which does not cross-compile.
  */
@CrossMacroBundle
private[macrowiring] trait MacroWiringScala2OnlyFixturesImpl { this: MacroCommonsScala2 =>

  def describe[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] =
    c.Expr[String](c.universe.Literal(c.universe.Constant(s"${value.plainPrint} : ${Type[A].plainPrint}")))

  def describeWithHearthTypes[A: Type](value: Expr[A]): Expr[String] = describe[A](value)
}

object MacroWiringPlatformOnlyGenerated {

  @CrossMacro
  def describe[A](value: A): String = CrossMacroBundle[MacroWiringScala2OnlyFixturesImpl](_.describe[A](value))

  @CrossMacro
  def describeWithHearthTypes[A](value: A): String =
    CrossMacroBundle[MacroWiringScala2OnlyFixturesImpl](_.describeWithHearthTypes[A](value))
}
