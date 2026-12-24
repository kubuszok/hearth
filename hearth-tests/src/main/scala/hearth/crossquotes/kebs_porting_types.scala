package hearth
package crossquotes

/** A type living in the same package as the cross-quotes macro fixtures (`hearth.crossquotes`): it needs no import in
  * the macro's own sources, so Scala 2 cross-quotes would print it unqualified in the expansion, where it does not
  * resolve.
  */
final class SamePackageBox(val value: Int)

trait Entry[V] { def value: V }
final class Holder[V, E <: Entry[V]](val entries: List[E])

trait LabelledEntry[V] { def label: String }
final class LabelledHolder[V, E <: IntersectionTypes.EntryWithLabel[V]](val entries: List[E]) {
  def labels: List[String] = entries.map(_.label)
}
