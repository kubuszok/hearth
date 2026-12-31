package hearth
package macrowiring

/** A type class derived by implicit macros, which have to be found in the implicit scope of the derived type. */
trait WiringShow[A] {

  def show(value: A): String
}
object WiringShow {

  def instance[A](f: A => String): WiringShow[A] = new WiringShow[A] {
    def show(value: A): String = f(value)
  }
}

final case class HandWrittenSubject(value: Int)
object HandWrittenSubject extends HandWrittenShowDerivation

final case class GeneratedSubject(value: Int)
object GeneratedSubject extends GeneratedShowDerivation

/** A DSL builder, whose macros read the builder they are called on (`this`). */
final class WiringBuilder[A](val name: String) {

  @CrossMacro
  def describeThis(label: String): String =
    CrossMacroBundle[MacroWiringFixturesImpl](_.describeBuilder[A](this, label))
}
