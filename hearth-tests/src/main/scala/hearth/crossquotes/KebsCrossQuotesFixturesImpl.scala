package hearth
package crossquotes

@CrossMacroBundle
trait KebsCrossQuotesFixturesImpl { this: MacroCommons =>

  /** Issue: on Scala 2 cross-quotes, a type from the macro's own package is printed unqualified in the expansion, so it
    * does not resolve at a call site in another package.
    */
  def testSamePackageTypeInQuote: Expr[SamePackageBox] = Expr.quote(new SamePackageBox(42))

  /** Issue: on Scala 2 cross-quotes, the bounds of the macro's own type parameters are lost inside `Expr.quote`, so
    * `new Holder[V, E](Nil)` does not typecheck against `Holder`'s bounds.
    */
  def testBoundedTypeParamsInQuote[V: Type, E <: Entry[V]: Type]: Expr[Holder[V, E]] =
    Expr.quote(new Holder[V, E](Nil))

  /** Issue: on Scala 2 cross-quotes, an intersection bound of the macro's own type parameter is lost inside
    * `Expr.quote`, so `new LabelledHolder[V, E](...)` does not typecheck against `LabelledHolder`'s bounds.
    */
  def testIntersectionBoundedTypeParamsInQuote[V: Type, E <: IntersectionTypes.EntryWithLabel[V]: Type](
      entry: Expr[E]
  ): Expr[LabelledHolder[V, E]] =
    Expr.quote(new LabelledHolder[V, E](List(Expr.splice(entry))))
}
