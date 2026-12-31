package hearth
package macrowiring

import scala.quoted.*

// Thin Scala 3 adapters of the shared trait, written as the user guide shows them: a class mixing the shared trait into
// `MacroCommonsScala3`, instantiated by the methods that `inline def`s splice (a macro implementation has to be a
// method of a static object).

final private[macrowiring] class MacroWiringBundle(q: Quotes)
    extends MacroCommonsScala3(using q),
      MacroWiringFixturesImpl

private[macrowiring] object MacroWiringBundle {

  def describe[A: Type](value: Expr[A])(using q: Quotes): Expr[String] = new MacroWiringBundle(q).describe[A](value)

  // Without a named bundle class: the cake is instantiated anonymously in the macro implementation.
  def deriveShow[A: Type](using q: Quotes): Expr[WiringShow[A]] =
    new MacroCommonsScala3(using q) with MacroWiringFixturesImpl {}.deriveShow[A]
}

object MacroWiringHandWritten {

  inline def describe[A](inline value: A): String = ${ MacroWiringBundle.describe[A]('value) }

  transparent inline def describeNarrowed[A](inline value: A): Any = ${ MacroWiringBundle.describe[A]('value) }

  extension [A](inline value: A) {

    inline def describeReceiver: String = ${ MacroWiringBundle.describe[A]('value) }
  }
}

trait HandWrittenShowDerivation {

  implicit inline def derived[A]: WiringShow[A] = ${ MacroWiringBundle.deriveShow[A] }
}

trait MacroWiringMixedHandWritten {

  inline def handWritten[A](inline value: A): String = ${ MacroWiringBundle.describe[A]('value) }
}

object MacroWiringHandWrittenScala3 {

  inline given handWrittenGiven[A]: WiringShow[A] = ${ MacroWiringBundle.deriveShow[A] }
}

// A Scala 3-only macro, without a shared trait: `MacroCommonsScala3` used directly, with `quoted.Type` and `quoted.Expr`.

final private[macrowiring] class MacroWiringScala3OnlyBundle(q: Quotes) extends MacroCommonsScala3(using q) {

  def describe[A: Type](value: Expr[A]): Expr[String] = Expr(s"${value.plainPrint} : ${Type[A].plainPrint}")
}

private[macrowiring] object MacroWiringScala3OnlyBundle {

  def describe[A: Type](value: Expr[A])(using q: Quotes): Expr[String] =
    new MacroWiringScala3OnlyBundle(q).describe[A](value)
}

object MacroWiringPlatformOnly {

  inline def describe[A](inline value: A): String = ${ MacroWiringScala3OnlyBundle.describe[A]('value) }
}
