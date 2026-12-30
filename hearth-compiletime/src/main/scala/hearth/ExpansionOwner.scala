package hearth

/** The definition that a macro expansion is in (its owner, as the compiler calls it), as an opaque handle that can be
  * kept between expansions - see [[Environments.EnvironmentModule.currentExpansionOwner]].
  *
  * Two handles are equal when they are of the same definition. A handle is only meaningful during the compilation run
  * that created it.
  *
  * @since 0.4.8
  */
final class ExpansionOwner private[hearth] (private[hearth] val symbol: Any, ownerName: => String) {

  override def equals(other: Any): Boolean = other match {
    case that: ExpansionOwner => that.symbol == symbol
    case _                    => false
  }
  override def hashCode: Int = symbol.hashCode
  // `ownerName` is by-name: macros take a handle for every implicit search they start, and rarely print it.
  override def toString: String = s"ExpansionOwner($ownerName)"
}
