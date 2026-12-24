package hearth
package examples

package typeintrospection {

  trait Derivation {
    type Context
    type Result[A]
    type Bounded <: AnyRef
    class Inner
  }

  object StringDerivation extends Derivation {
    type Context = String
    type Result[A] = Either[String, A]
    type Bounded = List[Int]
  }

  class ParametrizedDerivation[In] extends Derivation {
    type Context = In
    type Result[A] = Map[In, A]
    type Bounded = Option[In]
  }

  object Refinements {
    type IntDerivation = Derivation { type Context = Int; type Result[A] = Vector[A] }
  }

  class TopLevel
  object Container {
    class Nested
    object NestedObject {
      class DeeplyNested
    }
    case object CaseObject
    type Alias = java.util.ArrayList[Int]
  }
  class Outer {
    class Inner
  }

  trait Left
  trait Right
  trait Third

  object Roundings extends Enumeration {
    type Rounding = Value
    val Up, Down, Ceiling, Floor = Value
  }
}
