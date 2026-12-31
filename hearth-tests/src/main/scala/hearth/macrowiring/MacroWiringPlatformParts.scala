package hearth
package macrowiring

/** Shared logic with a member that each platform implements, in a version-specific bundle trait extending this one
  * (`MacroWiringOverriddenBundle` in `scala-2/` and `scala-3/`).
  */
trait MacroWiringOverriddenFixturesImpl { this: MacroCommons =>

  protected def platformDescription[A: Type](value: Expr[A]): String

  def describeOnPlatform[A: Type](value: Expr[A]): Expr[String] = Expr(platformDescription[A](value))
}

/** A helper trait of the user's, with its members implemented per platform (`MacroWiringPlatformHelpers`). */
trait MacroWiringHelpers { this: MacroCommons =>

  def typeNameOf[A: Type]: String
}

/** Shared logic using the helper trait, combined with the helpers' implementation in a version-specific bundle trait
  * (`MacroWiringHelpedBundle`).
  */
trait MacroWiringHelpedFixturesImpl extends MacroWiringHelpers { this: MacroCommons =>

  def describeWithHelpers[A: Type](value: Expr[A]): Expr[String] = Expr(s"${value.plainPrint} : ${typeNameOf[A]}")
}

/** A shared bundle trait with a version-specific trait in its self-type, which the generated bundle classes mix in. */
@CrossMacroBundle
trait MacroWiringSelfTypeHelpersFixturesImpl { this: MacroCommons & MacroWiringPlatformContext =>

  def contextAvailable: Expr[Boolean] = Expr(isContextAvailable)
}

/** Generated entry points of shared and version-specific bundle traits; `MacroWiringPlatformEntries` adds the ones of a
  * method that the version-specific bundle trait declares.
  */
object MacroWiringPlatformParts extends MacroWiringPlatformEntries {

  @CrossMacro
  def describeOnPlatform[A](value: A): String =
    CrossMacroBundle[MacroWiringOverriddenBundle](_.describeOnPlatform[A](value))

  @CrossMacro
  def describeWithHelpers[A](value: A): String =
    CrossMacroBundle[MacroWiringHelpedBundle](_.describeWithHelpers[A](value))

  @CrossMacro
  def contextAvailable: Boolean = CrossMacroBundle[MacroWiringSelfTypeHelpersFixturesImpl](_.contextAvailable)
}
