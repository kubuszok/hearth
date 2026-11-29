package hearth
package examples
package refined

trait WithTypeMember {
  type T
  def value: T
}
object WithTypeMember {
  type Aux[T0] = WithTypeMember { type T = T0 }
}

/** Scala 3 allows a polymorphic method in a refinement only when it refines a method of the parent. */
trait WithMembers {
  type T
  def pick[B <: AnyVal](b: B, i: Int): Seq[B]
  def size: AnyVal
  val label: CharSequence
}
