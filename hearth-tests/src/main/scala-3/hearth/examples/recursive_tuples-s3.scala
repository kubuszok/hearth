package hearth
package examples

object recursivetuples {

  type RecursiveTuple = (Int, Option[RecursiveTuple])

  type RecursiveChain = Int *: List[RecursiveChain] *: EmptyTuple
}
