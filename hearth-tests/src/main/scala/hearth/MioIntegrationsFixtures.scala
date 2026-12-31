package hearth

import hearth.data.Data

object MioIntegrationsFixtures {

  @CrossMacro
  def testValDefBuilderBuildCachedWithMIO: Data =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testValDefBuilderBuildCachedWithMIO)

  @CrossMacro
  def testExtensionLoadingResultToMIO: Data =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testExtensionLoadingResultToMIO)

  @CrossMacro
  def testValDefsCacheParMap2SharesEntry: Data =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testValDefsCacheParMap2SharesEntry)

  @CrossMacro
  def testValDefsCacheParMap2DuplicateBuildError: Data =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testValDefsCacheParMap2DuplicateBuildError)

  @CrossMacro
  def testRunToExprOrFailRendersFailure: Int =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailRendersFailure)

  @CrossMacro
  def testRunToExprOrFailFailsOnErrorLog: Int =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailFailsOnErrorLog)

  @CrossMacro
  def testRunToExprOrFailIgnoresErrorLogByDefault: Int =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailIgnoresErrorLogByDefault)

  @CrossMacro
  def testRunToExprOrFailTimeout: Int = CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailTimeout)

  @CrossMacro
  def testRunToExprOrFailNested: Int = CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailNested)

  @CrossMacro
  def testRunToExprOrFailDefaultTimeoutSeconds: Int =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailDefaultTimeoutSeconds)

  @CrossMacro
  def testRunToExprOrFailStackOverflow: Int =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailStackOverflow)

  @CrossMacro
  def testRunToExprOrFailWithAnotherExpansionInside: Data =
    CrossMacroBundle[MioIntegrationsFixturesBundle](_.testRunToExprOrFailWithAnotherExpansionInside)

  @CrossMacro
  def testDirectChildrenNames[A]: String = CrossMacroBundle[MioIntegrationsFixturesBundle](_.testDirectChildrenNames[A])
}
