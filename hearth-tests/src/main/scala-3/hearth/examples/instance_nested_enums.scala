package hearth
package examples

/** Enums nested (through an object) in a class: their cases are reached through an instance of the class. */
class InstanceNestedEnums {
  object Scope {
    enum Mono {
      case A(n: Int)
    }
    enum Poly[+X] {
      case B(x: X)
    }
  }
}
