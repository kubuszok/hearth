package hearth
package examples
package adapters

final case class AdapterConfig(separator: String)

trait AdapterShow[A] {
  def show(value: A): String
}
trait AdapterShowImpl[A] extends AdapterShow[A]

trait AdapterAlgebra[F[_]] {
  def value: F[Int]
}

final case class AdapterSubject(name: String)
