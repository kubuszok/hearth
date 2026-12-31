package hearth

/** How Hearth renders types, expressions and methods as text (`Type.print`, `expr.print`, `expr.printAST`,
  * `method.print`, `Type.runtimePrint`).
  *
  * Plain data, independent of the macro context, so that one value can be shared by every rendering of a macro:
  *
  * {{{
  * Type.print[A](PrintOptions.plain)                  // for comparing, sorting, keys and messages without colors
  * expr.print(PrintOptions.pretty)                    // ANSI colors, for logs and compiler messages
  * Type.runtimePrint[A](PrintOptions.plain.withShortTypeNames(true))(overrideForType)
  * }}}
  *
  * Use [[PrintOptions.plain]] for anything compared, sorted or asserted on: never strip the colors off a
  * [[PrintOptions.pretty]] rendering to get a comparison key.
  *
  * New options (e.g. a maximal width, dealiasing, kind-projector syntax) are added as new `withX` methods, with
  * [[PrintOptions.plain]] and [[PrintOptions.pretty]] keeping the earlier rendering.
  *
  * @since 0.5.0
  */
final class PrintOptions private (
    val highlighted: Boolean,
    val shortTypeNames: Boolean
) {

  /** Whether the text has ANSI syntax highlighting. */
  def withHighlighting(highlighted: Boolean): PrintOptions = copy(highlighted = highlighted)

  /** Whether types are named by their simple names (`Option[Int]`) instead of their full names
    * (`scala.Option[scala.Int]`).
    */
  def withShortTypeNames(short: Boolean): PrintOptions = copy(shortTypeNames = short)

  private def copy(highlighted: Boolean = highlighted, shortTypeNames: Boolean = shortTypeNames): PrintOptions =
    new PrintOptions(highlighted, shortTypeNames)

  private def fields: (Boolean, Boolean) = (highlighted, shortTypeNames)

  override def equals(other: Any): Boolean = other match {
    case that: PrintOptions => fields == that.fields
    case _                  => false
  }
  override def hashCode: Int = fields.##
  override def toString: String = s"PrintOptions(highlighted = $highlighted, shortTypeNames = $shortTypeNames)"
}
object PrintOptions {

  /** No colors, full type names: the rendering of the 0.4 `plainPrint`. */
  val plain: PrintOptions = new PrintOptions(highlighted = false, shortTypeNames = false)

  /** ANSI colors, full type names: the rendering of the 0.4 `prettyPrint`. */
  val pretty: PrintOptions = new PrintOptions(highlighted = true, shortTypeNames = false)
}
