package hearth
package examples
package implicitdefinitions

/** What the type classes below have in common, so the generated code can read any instance. */
trait HasValue {

  def value: String
}

/** A type class without instances of its own (but the fallback): the other ones are the implicit definitions generated
  * by the macro, which are preferred to the fallback as they are local.
  */
trait Found[A] extends HasValue
object Found {

  def instance[A](description: String): Found[A] = new Found[A] {

    def value: String = description
  }

  implicit def fallback[A]: Found[A] = instance("fallback")
}

/** [[Found]] for a type constructor. */
trait FoundK[F[_]] extends HasValue
object FoundK {

  def instance[F[_]](description: String): FoundK[F] = new FoundK[F] {

    def value: String = description
  }
}

/** [[Found]] for a type constructor taking a type constructor. */
trait FoundTK[Alg[_[_]]] extends HasValue
object FoundTK {

  def instance[Alg[_[_]]](description: String): FoundTK[Alg] = new FoundTK[Alg] {

    def value: String = description
  }
}

/** A type constructor taking a type constructor (as a tagless-final algebra). */
trait Service[F[_]] {

  def run: F[Int]
}

/** A type constructor with a bounded type parameter. */
trait Numbers[A <: AnyVal] {

  def all: List[A]
}

/** [[Found]] for a type constructor with a type parameter bounded by `AnyVal`. */
trait FoundKV[F[_ <: AnyVal]] extends HasValue
object FoundKV {

  def instance[F[_ <: AnyVal]](description: String): FoundKV[F] = new FoundKV[F] {

    def value: String = description
  }
}
