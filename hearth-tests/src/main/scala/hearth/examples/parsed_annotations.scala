package hearth
package examples
package parsed_annotations

final class plain(val name: String, val weight: Int) extends scala.annotation.StaticAnnotation

final class withDefaults(val name: String = "default-name", val weight: Int = 10, val enabled: Boolean = true)
    extends scala.annotation.StaticAnnotation

final class twoLists(val first: String)(val second: Int = 2) extends scala.annotation.StaticAnnotation

final class withVarargs(val prefix: String, val names: String*) extends scala.annotation.StaticAnnotation

final class generic[T](val value: T, val fallback: Option[T] = None) extends scala.annotation.StaticAnnotation

class baseAnnotation extends scala.annotation.StaticAnnotation
final class derivedAnnotation(val id: Int, val label: String = "derived") extends baseAnnotation

final class secondary(val name: String, val weight: Int) extends scala.annotation.StaticAnnotation {
  def this(name: String) = this(name, 100)
  def this(weight: Int) = this("from-weight", weight)
}

// Scala 2 warns that named arguments make an annotation refer to its defaults by local values, which are not kept.
@scala.annotation.nowarn
@plain("type-level", 1)
final case class Annotated(
    @plain("a", 1) a: Int,
    @withDefaults b: Int,
    @withDefaults(weight = 30, name = "reordered") c: Int,
    @withDefaults("positional") d: Int,
    @withDefaults(enabled = false) e: Int,
    @withVarargs("p", "x", "y") f: Int,
    @withVarargs("p") g: Int,
    @generic(42) h: Int,
    @generic[String]("s", Some("t")) i: Int,
    @secondary("secondary") j: Int,
    @secondary(7) k: Int
)

// Scala 2 drops the arguments of every parameter list after the first one (with a warning).
@scala.annotation.nowarn
final case class AnnotatedWithSecondList(
    @twoLists("first")() a: Int,
    @twoLists("first")(3) b: Int
)

// A named argument that is not a literal is stored in a local value: Scala 3 keeps it, Scala 2 does not.
@scala.annotation.nowarn
final case class AnnotatedWithComputedNamedArgument(
    @withDefaults(weight = "abcd".length) a: Int
)

final case class AnnotatedWithDerivedAnnotation(
    @derivedAnnotation(5) a: Int
)
