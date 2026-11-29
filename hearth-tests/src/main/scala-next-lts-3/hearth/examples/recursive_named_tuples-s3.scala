package hearth
package examples

object recursivenamedtuples {

  type RecursiveNamedTuple = (value: Int, next: Option[RecursiveNamedTuple])
}
