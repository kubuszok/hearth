package hearth

@CrossMacroBundle
private[hearth] trait MioIntegrationsFixturesBundle extends MioIntegrationsFixturesImpl { this: MacroCommonsScala2 =>

  override protected def runAnotherExpansion(): String =
    new MioIntegrationsFixturesBundle.Bundle(c).runToExprOrFailOfAnotherExpansion
}
