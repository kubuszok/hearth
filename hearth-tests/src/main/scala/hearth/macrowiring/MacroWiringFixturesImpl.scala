package hearth
package macrowiring

/** The macro logic that every supported way of wiring a macro entry point calls, so that all of them have to give the
  * same results.
  *
  * Hand-written bundles extend it as an ordinary trait, generated entry points select it through `@CrossMacroBundle`.
  */
@CrossMacroBundle
trait MacroWiringFixturesImpl { this: MacroCommons =>

  def describe[A: Type](value: Expr[A]): Expr[String] = Expr(s"${value.plainPrint} : ${Type[A].plainPrint}")

  def describeBuilder[A: Type](builder: Expr[WiringBuilder[A]], label: Expr[String]): Expr[String] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(Expr.splice(label) + " of " + Expr.splice(builder).name + " (" + Expr.splice(typeName) + ")")
  }

  def deriveShow[A: Type]: Expr[WiringShow[A]] = {
    val typeName = Expr(Type[A].plainPrint)
    Expr.quote(WiringShow.instance[A](value => value.toString + " shown as " + Expr.splice(typeName)))
  }
}
