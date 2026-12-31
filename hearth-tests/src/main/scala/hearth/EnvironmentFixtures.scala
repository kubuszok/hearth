package hearth

import hearth.data.Data

object EnvironmentFixtures {

  @CrossMacro
  def testPosition: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testPosition)

  @CrossMacro
  def testEnvironment: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testEnvironment)

  @CrossMacro
  def testErrorAndAbort: Any = CrossMacroBundle[EnvironmentFixturesBundle](_.testErrorAndAbort)

  @CrossMacro
  def testReportInfoAtPosition[A]: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testReportInfoAtPosition[A])

  @CrossMacro
  def testReportErrorAtPosition: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testReportErrorAtPosition)

  @CrossMacro
  def testReportErrorAndAbortAtPosition: Any =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testReportErrorAndAbortAtPosition)

  @CrossMacro
  def testIsExpandedAt(position: String): Boolean =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testIsExpandedAt(position))

  @CrossMacro
  def testLoadingExtensions: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testLoadingExtensions)

  @CrossMacro
  def testLoadingExtensionsExcluding: Data =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testLoadingExtensionsExcluding)

  @CrossMacro
  def testLoadingExtensionsWhen: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testLoadingExtensionsWhen)

  @CrossMacro
  def testLoadingExtensionsTwice: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testLoadingExtensionsTwice)

  @CrossMacro
  def testPositionPrettyPrintLong: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testPositionPrettyPrintLong)

  @CrossMacro
  def testCompileTimeVersions: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testCompileTimeVersions)

  @CrossMacro
  def testTypedSettingsAccessors: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testTypedSettingsAccessors)

  @CrossMacro
  def testTypedSettingsFor: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testTypedSettingsFor)

  @CrossMacro
  def testSummonedNestingProbe[A]: List[String] =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testSummonedNestingProbe[A])

  @CrossMacro
  def testIsNestedInMacroExpansion: Boolean =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testIsNestedInMacroExpansion)

  @CrossMacro
  def testOwnerOfSummoningExpansion[A]: Data =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testOwnerOfSummoningExpansion[A])

  @CrossMacro
  def testRecordOwner: Unit = CrossMacroBundle[EnvironmentFixturesBundle](_.testRecordOwner)

  @CrossMacro
  def testMioBenchmarkFlameGraphDir: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testMioBenchmarkFlameGraphDir)

  @CrossMacro
  def testReportErrorTwice: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testReportErrorTwice)

  @CrossMacro
  def testReportErrorThenAbort: Any = CrossMacroBundle[EnvironmentFixturesBundle](_.testReportErrorThenAbort)

  @CrossMacro
  def testHandleMioTerminationReportsError: Any =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testHandleMioTerminationReportsError)

  @CrossMacro
  def testHandleMioTerminationPassesValue: Int =
    CrossMacroBundle[EnvironmentFixturesBundle](_.testHandleMioTerminationPassesValue)

  @CrossMacro
  def testWithMioTimeout: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testWithMioTimeout)

  @CrossMacro
  def testWithMioLoggingDisabled: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testWithMioLoggingDisabled)

  @CrossMacro
  def testPlatformCommonsExtractors: Data = CrossMacroBundle[EnvironmentFixturesBundle](_.testPlatformCommonsExtractors)
}
