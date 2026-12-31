package hearth

@CrossMacroBundle
private[hearth] trait MioIntegrationsFixturesBundle extends MioIntegrationsFixturesImpl { this: MacroCommonsScala3 =>

  override protected def runAnotherExpansion(): String =
    new MioIntegrationsFixturesBundle.Bundle(quotes).runToExprOrFailOfAnotherExpansion
}
