package hearth
package crossquotes

import hearth.examples.kinds.{Arity1, Arity2}

/** Intersection types used by the shared fixtures: Scala 3.10 does not accept `with` as a type operator, Scala 2 does
  * not have `&`.
  */
object IntersectionTypes {
  type EntryWithLabel[V] = Entry[V] with LabelledEntry[V]
  type Arity1AndArity2[A] = Arity1[A] with Arity2[A, Int]
}
