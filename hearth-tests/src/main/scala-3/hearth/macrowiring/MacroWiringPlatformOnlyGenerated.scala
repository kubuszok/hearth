package hearth
package macrowiring

/** A Scala 3-only `@CrossMacroBundle`, self-typed with the Scala 3 cake: its methods use `scala.quoted`'s types (or
  * Hearth's, which are the same here), so it and its entry points are Scala 3 code, which does not cross-compile.
  */
@CrossMacroBundle
private[macrowiring] trait MacroWiringScala3OnlyFixturesImpl { this: MacroCommonsScala3 =>

  def describe[A: scala.quoted.Type](value: scala.quoted.Expr[A]): scala.quoted.Expr[String] = {
    given scala.quoted.Quotes = quotes
    scala.quoted.Expr(s"${value.plainPrint} : ${Type[A].plainPrint}")
  }

  def describeWithHearthTypes[A: Type](value: Expr[A]): Expr[String] = describe[A](value)
}

object MacroWiringPlatformOnlyGenerated {

  @CrossMacro
  def describe[A](value: A): String = CrossMacroBundle[MacroWiringScala3OnlyFixturesImpl](_.describe[A](value))

  @CrossMacro
  def describeWithHearthTypes[A](value: A): String =
    CrossMacroBundle[MacroWiringScala3OnlyFixturesImpl](_.describeWithHearthTypes[A](value))
}
