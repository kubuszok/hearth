package hearth
package macrowiring

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

/** Overrides the shared trait's member with Scala 2's API and adds a Scala 2-only method. */
@CrossMacroBundle
private[macrowiring] trait MacroWiringOverriddenBundle extends MacroWiringOverriddenFixturesImpl {
  this: MacroCommonsScala2 =>

  override protected def platformDescription[A: Type](value: Expr[A]): String =
    s"${value.plainPrint} : ${c.universe.weakTypeOf[A].typeSymbol.fullName}"

  def symbolFullName[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = {
    val _ = value
    c.Expr[String](c.universe.Literal(c.universe.Constant(c.universe.weakTypeOf[A].typeSymbol.fullName)))
  }
}

private[macrowiring] trait MacroWiringPlatformHelpers extends MacroWiringHelpers { this: MacroCommonsScala2 =>

  override def typeNameOf[A: Type]: String = c.universe.weakTypeOf[A].typeSymbol.fullName
}

@CrossMacroBundle
private[macrowiring] trait MacroWiringHelpedBundle
    extends MacroWiringHelpedFixturesImpl
    with MacroWiringPlatformHelpers {
  this: MacroCommonsScala2 =>
}

private[macrowiring] trait MacroWiringPlatformContext { this: MacroCommonsScala2 =>

  def isContextAvailable: Boolean = c.universe ne null
}

trait MacroWiringPlatformEntries {

  @CrossMacro
  def symbolFullName[A](value: A): String = CrossMacroBundle[MacroWiringOverriddenBundle](_.symbolFullName[A](value))
}

// The same bundle traits behind hand-written adapters.

final private[macrowiring] class MacroWiringPlatformPartsBundle(val c: blackbox.Context)
    extends MacroCommonsScala2
    with MacroWiringOverriddenBundle
    with MacroWiringHelpedBundle {

  def describeOnPlatformImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = describeOnPlatform[A](value)

  def describeWithHelpersImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = describeWithHelpers[A](value)

  def symbolFullNameImpl[A: c.WeakTypeTag](value: c.Expr[A]): c.Expr[String] = symbolFullName[A](value)
}

object MacroWiringPlatformPartsHandWritten {

  def describeOnPlatform[A](value: A): String = macro MacroWiringPlatformPartsBundle.describeOnPlatformImpl[A]

  def describeWithHelpers[A](value: A): String = macro MacroWiringPlatformPartsBundle.describeWithHelpersImpl[A]

  def symbolFullName[A](value: A): String = macro MacroWiringPlatformPartsBundle.symbolFullNameImpl[A]
}
