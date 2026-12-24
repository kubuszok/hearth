package hearth

import hearth.data.Data

import scala.quoted.*

final private class EnvironmentFixtures(q: Quotes) extends MacroCommonsScala3(using q), EnvironmentFixturesImpl {

  def testPlatformCommonsExtractors: Expr[Data] = {
    val commons: MacroCommons = this
    val notCommons: Any = "not a MacroCommons"
    def matches(result: Option[Any]): Data = Data(result.exists(_.asInstanceOf[AnyRef] eq commons))
    Expr(
      Data.map(
        "untyped" -> matches(MacroUntypedCommonsScala3.unapply(commons)),
        "typed" -> matches(MacroTypedCommonsScala3.unapply(commons)),
        "commons" -> (commons match {
          case MacroCommonsScala3(platformCommons) => Data(platformCommons.quotes.reflect ne null)
          case _                                   => Data(false)
        }),
        "not commons" -> Data(MacroCommonsScala3.unapply(notCommons).isDefined),
        "std extensions" -> matches(std.StdExtensions.unapply(commons)),
        "nested in platform" -> (commons match {
          case MacroCommonsScala3(std.StdExtensions(withStd)) =>
            val typed: MacroCommons & MacroCommonsScala3 & std.StdExtensions = withStd
            Data(typed.IsCollection ne null)
          case _ => Data(false)
        }),
        "std extensions of not commons" -> Data(std.StdExtensions.unapply(notCommons).isDefined)
      )
    )
  }
}

object EnvironmentFixtures {

  inline def testPosition: Data = ${ testPositionImpl }
  private def testPositionImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testPosition

  inline def testEnvironment: Data = ${ testEnvironmentImpl }
  private def testEnvironmentImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testEnvironment

  inline def testErrorAndAbort: Any = ${ testErrorAndAbortImpl }
  private def testErrorAndAbortImpl(using q: Quotes): Expr[Any] = new EnvironmentFixtures(q).testErrorAndAbort

  inline def testReportInfoAtPosition[A]: Data = ${ testReportInfoAtPositionImpl[A] }
  private def testReportInfoAtPositionImpl[A: Type](using q: Quotes): Expr[Data] =
    new EnvironmentFixtures(q).testReportInfoAtPosition[A]

  inline def testReportErrorAtPosition: Data = ${ testReportErrorAtPositionImpl }
  private def testReportErrorAtPositionImpl(using q: Quotes): Expr[Data] =
    new EnvironmentFixtures(q).testReportErrorAtPosition

  inline def testReportErrorAndAbortAtPosition: Any = ${ testReportErrorAndAbortAtPositionImpl }
  private def testReportErrorAndAbortAtPositionImpl(using q: Quotes): Expr[Any] =
    new EnvironmentFixtures(q).testReportErrorAndAbortAtPosition

  inline def testIsExpandedAt(inline position: String): Boolean = ${ testIsExpandedAtImpl('position) }
  private def testIsExpandedAtImpl(position: Expr[String])(using q: Quotes): Expr[Boolean] =
    new EnvironmentFixtures(q).testIsExpandedAt(position)

  inline def testLoadingExtensions: Data = ${ testLoadingExtensionsImpl }
  private def testLoadingExtensionsImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testLoadingExtensions

  inline def testLoadingExtensionsExcluding: Data = ${ testLoadingExtensionsExcludingImpl }
  private def testLoadingExtensionsExcludingImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testLoadingExtensionsExcluding

  inline def testLoadingExtensionsWhen: Data = ${ testLoadingExtensionsWhenImpl }
  private def testLoadingExtensionsWhenImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testLoadingExtensionsWhen

  inline def testLoadingExtensionsTwice: Data = ${ testLoadingExtensionsTwiceImpl }
  private def testLoadingExtensionsTwiceImpl(using q: Quotes): Expr[Data] =
    new EnvironmentFixtures(q).testLoadingExtensionsTwice

  inline def testPositionPrettyPrintLong: Data = ${ testPositionPrettyPrintLongImpl }
  private def testPositionPrettyPrintLongImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testPositionPrettyPrintLong

  inline def testPlatformCommonsExtractors: Data = ${ testPlatformCommonsExtractorsImpl }
  private def testPlatformCommonsExtractorsImpl(using q: Quotes): Expr[Data] =
    new EnvironmentFixtures(q).testPlatformCommonsExtractors

  inline def testCompileTimeVersions: Data = ${ testCompileTimeVersionsImpl }
  private def testCompileTimeVersionsImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testCompileTimeVersions

  inline def testTypedSettingsFor: Data = ${ testTypedSettingsForImpl }
  private def testTypedSettingsForImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testTypedSettingsFor

  def nestingProbeImpl[A: Type](using q: Quotes): Expr[examples.nesting.NestingProbe[A]] =
    new EnvironmentFixtures(q).nestingProbe[A]

  inline def testSummonedNestingProbe[A]: List[String] = ${ testSummonedNestingProbeImpl[A] }
  private def testSummonedNestingProbeImpl[A: Type](using q: Quotes): Expr[List[String]] =
    new EnvironmentFixtures(q).testSummonedNestingProbe[A]

  def ownerProbeImpl[A: Type](using q: Quotes): Expr[examples.owners.OwnerProbe[A]] =
    new EnvironmentFixtures(q).ownerProbe[A]

  inline def testOwnerOfSummoningExpansion[A]: Data = ${ testOwnerOfSummoningExpansionImpl[A] }
  private def testOwnerOfSummoningExpansionImpl[A: Type](using q: Quotes): Expr[Data] =
    new EnvironmentFixtures(q).testOwnerOfSummoningExpansion[A]

  inline def testRecordOwner: Unit = ${ testRecordOwnerImpl }
  private def testRecordOwnerImpl(using q: Quotes): Expr[Unit] = new EnvironmentFixtures(q).testRecordOwner

  inline def testIsNestedInMacroExpansion: Boolean = ${ testIsNestedInMacroExpansionImpl }
  private def testIsNestedInMacroExpansionImpl(using q: Quotes): Expr[Boolean] =
    new EnvironmentFixtures(q).testIsNestedInMacroExpansion

  inline def testTypedSettingsAccessors: Data = ${ testTypedSettingsAccessorsImpl }
  private def testTypedSettingsAccessorsImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testTypedSettingsAccessors

  inline def testMioBenchmarkFlameGraphDir: Data = ${ testMioBenchmarkFlameGraphDirImpl }
  private def testMioBenchmarkFlameGraphDirImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testMioBenchmarkFlameGraphDir

  inline def testReportErrorTwice: Data = ${ testReportErrorTwiceImpl }
  private def testReportErrorTwiceImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testReportErrorTwice

  inline def testReportErrorThenAbort: Any = ${ testReportErrorThenAbortImpl }
  private def testReportErrorThenAbortImpl(using q: Quotes): Expr[Any] = new EnvironmentFixtures(
    q
  ).testReportErrorThenAbort

  inline def testHandleMioTerminationReportsError: Any = ${ testHandleMioTerminationReportsErrorImpl }
  private def testHandleMioTerminationReportsErrorImpl(using q: Quotes): Expr[Any] = new EnvironmentFixtures(
    q
  ).testHandleMioTerminationReportsError

  inline def testHandleMioTerminationPassesValue: Int = ${ testHandleMioTerminationPassesValueImpl }
  private def testHandleMioTerminationPassesValueImpl(using q: Quotes): Expr[Int] = new EnvironmentFixtures(
    q
  ).testHandleMioTerminationPassesValue

  inline def testWithMioTimeout: Data = ${ testWithMioTimeoutImpl }
  private def testWithMioTimeoutImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(q).testWithMioTimeout

  inline def testWithMioLoggingDisabled: Data = ${ testWithMioLoggingDisabledImpl }
  private def testWithMioLoggingDisabledImpl(using q: Quotes): Expr[Data] = new EnvironmentFixtures(
    q
  ).testWithMioLoggingDisabled
}
