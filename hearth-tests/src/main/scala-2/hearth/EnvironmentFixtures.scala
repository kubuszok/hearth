package hearth

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class EnvironmentFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with EnvironmentFixturesImpl {

  def testPositionImpl: c.Expr[Data] = testPosition

  def testTypedSettingsForImpl: c.Expr[Data] = testTypedSettingsFor
  def nestingProbeImpl[A: c.WeakTypeTag]: c.Expr[examples.nesting.NestingProbe[A]] = nestingProbe[A]
  def testSummonedNestingProbeImpl[A: c.WeakTypeTag]: c.Expr[List[String]] = testSummonedNestingProbe[A]
  def testIsNestedInMacroExpansionImpl: c.Expr[Boolean] = testIsNestedInMacroExpansion
  def testOwnerOfSummoningExpansionImpl[A: c.WeakTypeTag]: c.Expr[Data] = testOwnerOfSummoningExpansion[A]
  def testRecordOwnerImpl: c.Expr[Unit] = testRecordOwner

  def testEnvironmentImpl: c.Expr[Data] = testEnvironment

  def testErrorAndAbortImpl: c.Expr[Any] = testErrorAndAbort

  def testReportInfoAtPositionImpl[A: c.WeakTypeTag]: c.Expr[Data] = testReportInfoAtPosition[A]

  def testReportErrorAtPositionImpl: c.Expr[Data] = testReportErrorAtPosition

  def testReportErrorAndAbortAtPositionImpl: c.Expr[Any] = testReportErrorAndAbortAtPosition

  def testIsExpandedAtImpl(position: c.Expr[String]): c.Expr[Boolean] = testIsExpandedAt(position)

  def testLoadingExtensionsImpl: c.Expr[Data] = testLoadingExtensions

  def testLoadingExtensionsExcludingImpl: c.Expr[Data] = testLoadingExtensionsExcluding

  def testLoadingExtensionsWhenImpl: c.Expr[Data] = testLoadingExtensionsWhen

  def testLoadingExtensionsTwiceImpl: c.Expr[Data] = testLoadingExtensionsTwice

  def testPositionPrettyPrintLongImpl: c.Expr[Data] = testPositionPrettyPrintLong
  def testCompileTimeVersionsImpl: c.Expr[Data] = testCompileTimeVersions
  def testPlatformCommonsExtractorsImpl: c.Expr[Data] = {
    val commons: MacroCommons = this
    val notCommons: Any = "not a MacroCommons"
    def matches(result: Option[Any]): Data = Data(result.exists(_.asInstanceOf[AnyRef] eq commons))
    Expr(
      Data.map(
        "untyped" -> matches(MacroUntypedCommonsScala2.unapply(commons)),
        "typed" -> matches(MacroTypedCommonsScala2.unapply(commons)),
        "commons" -> (commons match {
          case MacroCommonsScala2(platformCommons) => Data(platformCommons.c.universe ne null)
          case _                                   => Data(false)
        }),
        "not commons" -> Data(MacroCommonsScala2.unapply(notCommons).isDefined),
        "std extensions" -> matches(std.StdExtensions.unapply(commons)),
        "nested in platform" -> (commons match {
          case MacroCommonsScala2(std.StdExtensions(withStd)) =>
            val typed: MacroCommons with MacroCommonsScala2 with std.StdExtensions = withStd
            Data(typed.IsCollection ne null)
          case _ => Data(false)
        }),
        "std extensions of not commons" -> Data(std.StdExtensions.unapply(notCommons).isDefined)
      )
    )
  }
  def testTypedSettingsAccessorsImpl: c.Expr[Data] = testTypedSettingsAccessors
  def testMioBenchmarkFlameGraphDirImpl: c.Expr[Data] = testMioBenchmarkFlameGraphDir
  def testReportErrorTwiceImpl: c.Expr[Data] = testReportErrorTwice
  def testReportErrorThenAbortImpl: c.Expr[Any] = testReportErrorThenAbort
  def testHandleMioTerminationReportsErrorImpl: c.Expr[Any] = testHandleMioTerminationReportsError
  def testHandleMioTerminationPassesValueImpl: c.Expr[Int] = testHandleMioTerminationPassesValue
  def testWithMioTimeoutImpl: c.Expr[Data] = testWithMioTimeout
  def testWithMioLoggingDisabledImpl: c.Expr[Data] = testWithMioLoggingDisabled
}

object EnvironmentFixtures {

  def testPosition: Data = macro EnvironmentFixtures.testPositionImpl
  def testEnvironment: Data = macro EnvironmentFixtures.testEnvironmentImpl
  def testErrorAndAbort: Any = macro EnvironmentFixtures.testErrorAndAbortImpl
  def testReportInfoAtPosition[A]: Data = macro EnvironmentFixtures.testReportInfoAtPositionImpl[A]
  def testReportErrorAtPosition: Data = macro EnvironmentFixtures.testReportErrorAtPositionImpl
  def testReportErrorAndAbortAtPosition: Any = macro EnvironmentFixtures.testReportErrorAndAbortAtPositionImpl
  def testIsExpandedAt(position: String): Boolean = macro EnvironmentFixtures.testIsExpandedAtImpl
  def testLoadingExtensions: Data = macro EnvironmentFixtures.testLoadingExtensionsImpl
  def testLoadingExtensionsExcluding: Data = macro EnvironmentFixtures.testLoadingExtensionsExcludingImpl
  def testLoadingExtensionsWhen: Data = macro EnvironmentFixtures.testLoadingExtensionsWhenImpl
  def testLoadingExtensionsTwice: Data = macro EnvironmentFixtures.testLoadingExtensionsTwiceImpl
  def testPositionPrettyPrintLong: Data = macro EnvironmentFixtures.testPositionPrettyPrintLongImpl
  def testCompileTimeVersions: Data = macro EnvironmentFixtures.testCompileTimeVersionsImpl
  def testPlatformCommonsExtractors: Data = macro EnvironmentFixtures.testPlatformCommonsExtractorsImpl
  def testTypedSettingsAccessors: Data = macro EnvironmentFixtures.testTypedSettingsAccessorsImpl
  def testTypedSettingsFor: Data = macro EnvironmentFixtures.testTypedSettingsForImpl
  def testSummonedNestingProbe[A]: List[String] = macro EnvironmentFixtures.testSummonedNestingProbeImpl[A]
  def testIsNestedInMacroExpansion: Boolean = macro EnvironmentFixtures.testIsNestedInMacroExpansionImpl
  def testOwnerOfSummoningExpansion[A]: Data = macro EnvironmentFixtures.testOwnerOfSummoningExpansionImpl[A]
  def testRecordOwner: Unit = macro EnvironmentFixtures.testRecordOwnerImpl
  def testMioBenchmarkFlameGraphDir: Data = macro EnvironmentFixtures.testMioBenchmarkFlameGraphDirImpl
  def testReportErrorTwice: Data = macro EnvironmentFixtures.testReportErrorTwiceImpl
  def testReportErrorThenAbort: Any = macro EnvironmentFixtures.testReportErrorThenAbortImpl
  def testHandleMioTerminationReportsError: Any = macro EnvironmentFixtures.testHandleMioTerminationReportsErrorImpl
  def testHandleMioTerminationPassesValue: Int = macro EnvironmentFixtures.testHandleMioTerminationPassesValueImpl
  def testWithMioTimeout: Data = macro EnvironmentFixtures.testWithMioTimeoutImpl
  def testWithMioLoggingDisabled: Data = macro EnvironmentFixtures.testWithMioLoggingDisabledImpl
}
