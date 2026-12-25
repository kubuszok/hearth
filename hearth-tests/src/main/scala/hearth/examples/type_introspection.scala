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

  sealed trait WildcardParent
  final case class WildcardLeaf(value: Int) extends WildcardParent
  case object WildcardObject extends WildcardParent

  object SingletonValues {
    val intDerivation: Refinements.IntDerivation = new Derivation {
      type Context = Int
      type Result[A] = Vector[A]
      type Bounded = String
    }
    val leftAndRight: intersections.And[Left, Right] = new Left with Right {}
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

  object PrefixOuter {
    class Inner
    type F[X] = java.util.ArrayList[X]
    type G[X] <: AnyRef
    object Deep {
      class C
    }
  }
  trait PrefixNewtype[A] {
    type Type
  }
  object UserName extends PrefixNewtype[String]
  trait HasT {
    type T
  }
  object InheritsT extends HasT
  object PrefixAliases {
    type ToRounding = Roundings.Value
    type ToInner = PrefixOuter.Inner
    type ToUserName = UserName.Type
  }
}
