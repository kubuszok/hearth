package hearth
package macrowiring

import scala.language.experimental.macros
import scala.reflect.macros.{blackbox, whitebox}

// Thin Scala 2 adapters of the shared trait, written as the user guide shows them: a macro bundle class per context
// kind, whose methods turn `c.WeakTypeTag`s and `c.Expr`s into the shared trait's `Type`s and `Expr`s.

final private[macrowiring] class MacroWiringBlackboxBundle(val c: blackbox.Context)
    extends MacroCommonsScala2
    with MacroWiringFixturesImpl {

  def describeImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = describe[A](value)

  def describeReceiverImpl[A: c.WeakTypeTag]: c.Expr[String] = describe[A](Expr.macroReceiver[A])

  def deriveShowImpl[A: c.WeakTypeTag]: c.Expr[WiringShow[A]] = deriveShow[A]
}

final private[macrowiring] class MacroWiringWhiteboxBundle(val c: whitebox.Context)
    extends MacroCommonsScala2
    with MacroWiringFixturesImpl {

  def describeImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = describe[A](value)
}

object MacroWiringHandWritten {

  def describe[A](value: A): String = macro MacroWiringBlackboxBundle.describeImpl[A]

  def describeNarrowed[A](value: A): Any = macro MacroWiringWhiteboxBundle.describeImpl[A]

  implicit class DescribeReceiver[A](private val value: A) {

    def describeReceiver: String = macro MacroWiringBlackboxBundle.describeReceiverImpl[A]
  }
}

trait HandWrittenShowDerivation {

  implicit def derived[A]: WiringShow[A] = macro MacroWiringBlackboxBundle.deriveShowImpl[A]
}

trait MacroWiringMixedHandWritten {

  def handWritten[A](value: A): String = macro MacroWiringBlackboxBundle.describeImpl[A]
}

// A Scala 2-only macro, without a shared trait: `MacroCommonsScala2` used directly, with `c.WeakTypeTag` and `c.Expr`.

final private[macrowiring] class MacroWiringScala2OnlyBundle(val c: blackbox.Context) extends MacroCommonsScala2 {

  def describeImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = Expr(
    s"${value.plainPrint} : ${Type[A].plainPrint}"
  )
}

object MacroWiringPlatformOnly {

  def describe[A](value: A): String = macro MacroWiringScala2OnlyBundle.describeImpl[A]
}
