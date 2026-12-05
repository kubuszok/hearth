package hearth
package examples

/** A sealed hierarchy declared inside a trait, used through an object mixing the trait in. */
trait SealedCake {
  sealed trait Color
  case object Red   extends Color
  case object Green extends Color
}
object SealedCakeAll extends SealedCake

/** A Scala 2 `Enumeration` with its value type aliased through another alias in another object. */
object Planet extends Enumeration {
  type Planet = Value
  val Mercury, Venus = Value
}
object PlanetAliases { type P2 = Planet.Planet }
