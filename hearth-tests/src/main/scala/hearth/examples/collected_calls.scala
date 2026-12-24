package hearth
package examples
package calls

/** Methods whose calls `Expr.collectCalls` looks for. */
object CallsDsl {
  def mark[A](key: String): Set[A] = { val _ = key; Set.empty[A] }
  def ordered[A](value: A)(implicit ordering: Ordering[A]): A = { val _ = ordering; value }
  def unrelated[A](key: String): Set[A] = { val _ = key; Set.empty[A] }
}
