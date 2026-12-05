package hearth
package examples

/** A Scala 3 `enum` declared inside a trait, used through an object mixing the trait in. */
trait EnumCake { enum Level { case A, B } }
object EnumCakeAll extends EnumCake
