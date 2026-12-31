package hearth
package macrowiring

import scala.quoted.*

/** Overrides the shared trait's member with Scala 3's API and adds a Scala 3-only method. */
@CrossMacroBundle
private[macrowiring] trait MacroWiringOverriddenBundle extends MacroWiringOverriddenFixturesImpl {
  this: MacroCommonsScala3 =>

  override protected def platformDescription[A: Type](value: Expr[A]): String =
    s"${value.plainPrint} : ${quotes.reflect.TypeRepr.of[A].typeSymbol.fullName}"

  def symbolFullName[A: scala.quoted.Type](value: scala.quoted.Expr[A]): scala.quoted.Expr[String] = {
    given Quotes = quotes
    val _ = value
    scala.quoted.Expr(quotes.reflect.TypeRepr.of[A].typeSymbol.fullName)
  }
}

private[macrowiring] trait MacroWiringPlatformHelpers extends MacroWiringHelpers { this: MacroCommonsScala3 =>

  override def typeNameOf[A: Type]: String = quotes.reflect.TypeRepr.of[A].typeSymbol.fullName
}

@CrossMacroBundle
private[macrowiring] trait MacroWiringHelpedBundle
    extends MacroWiringHelpedFixturesImpl
    with MacroWiringPlatformHelpers {
  this: MacroCommonsScala3 =>
}

private[macrowiring] trait MacroWiringPlatformContext { this: MacroCommonsScala3 =>

  def isContextAvailable: Boolean = quotes ne null
}

trait MacroWiringPlatformEntries {

  @CrossMacro
  def symbolFullName[A](value: A): String = CrossMacroBundle[MacroWiringOverriddenBundle](_.symbolFullName[A](value))
}

// The same bundle traits behind hand-written adapters.

final private[macrowiring] class MacroWiringPlatformPartsBundle(q: Quotes)
    extends MacroCommonsScala3(using q),
      MacroWiringOverriddenBundle,
      MacroWiringHelpedBundle

private[macrowiring] object MacroWiringPlatformPartsBundle {

  def describeOnPlatform[A: Type](value: Expr[A])(using q: Quotes): Expr[String] =
    new MacroWiringPlatformPartsBundle(q).describeOnPlatform[A](value)

  def describeWithHelpers[A: Type](value: Expr[A])(using q: Quotes): Expr[String] =
    new MacroWiringPlatformPartsBundle(q).describeWithHelpers[A](value)

  def symbolFullName[A: Type](value: Expr[A])(using q: Quotes): Expr[String] =
    new MacroWiringPlatformPartsBundle(q).symbolFullName[A](value)
}

object MacroWiringPlatformPartsHandWritten {

  inline def describeOnPlatform[A](inline value: A): String = ${
    MacroWiringPlatformPartsBundle.describeOnPlatform[A]('value)
  }

  inline def describeWithHelpers[A](inline value: A): String = ${
    MacroWiringPlatformPartsBundle.describeWithHelpers[A]('value)
  }

  inline def symbolFullName[A](inline value: A): String = ${ MacroWiringPlatformPartsBundle.symbolFullName[A]('value) }
}
