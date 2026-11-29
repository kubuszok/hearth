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
