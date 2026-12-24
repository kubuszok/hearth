package hearth
package examples
package calls

/** Methods whose calls `DestructuredExpr.findCalls` looks for. */
object CallsDsl {
  def mark[A](key: String): Set[A] = { val _ = key; Set.empty[A] }
  def ordered[A](value: A)(implicit ordering: Ordering[A]): A = { val _ = ordering; value }
  def unrelated[A](key: String): Set[A] = { val _ = key; Set.empty[A] }

  implicit class MarkOps(private val key: String) extends AnyVal {
    def marked: Set[String] = mark[String](key)
  }
}
