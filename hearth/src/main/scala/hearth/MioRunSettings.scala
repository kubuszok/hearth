package hearth

import hearth.fp.effect.{DontRender, Log, LogRendering, RenderFrom}

import scala.concurrent.duration.FiniteDuration

/** How the `MIO` program of a macro expansion is run by `io.runToExpr(macroName)`: how its logs are rendered, whether
  * error logs fail the expansion, and the timeout guarding against a looping derivation.
  *
  * Plain data, independent of the macro context, so that a library can build it once (e.g. from its own
  * `-Xmacro-settings` keys) and pass it to every run with `.using(settings)`:
  *
  * {{{
  * val settings = MioRunSettings.default.withInfoRendering(RenderFrom(Log.Level.Info)).withTimeout(30.seconds)
  * derive[A].runToExpr("MyMacro").using(settings).orFail(renderFailure)
  * }}}
  *
  * New settings are added as new `withX` methods, with the default keeping the earlier behaviour.
  *
  * @since 0.5.0
  */
final class MioRunSettings private (
    val infoRendering: LogRendering,
    val warnRendering: LogRendering,
    val errorRendering: LogRendering,
    val failsOnErrorLog: Boolean,
    val timeout: FiniteDuration
) {

  /** How info logs are rendered; with [[fp.effect.DontRender]] they are not reported. */
  def withInfoRendering(rendering: LogRendering): MioRunSettings = copy(infoRendering = rendering)

  /** How warn logs are rendered; with [[fp.effect.DontRender]] they are not reported. */
  def withWarnRendering(rendering: LogRendering): MioRunSettings = copy(warnRendering = rendering)

  /** How error logs are rendered; with [[fp.effect.DontRender]] they are not reported. */
  def withErrorRendering(rendering: LogRendering): MioRunSettings = copy(errorRendering = rendering)

  /** Whether an error log fails the expansion even if the program succeeded. */
  def withFailingOnErrorLog(fails: Boolean): MioRunSettings = copy(failsOnErrorLog = fails)

  /** The maximum time the program may run before it is terminated with a timeout error. It guards against a looping
    * derivation, it is not a performance budget: the time a large type legitimately takes on a loaded machine has to
    * fit in it.
    */
  def withTimeout(timeout: FiniteDuration): MioRunSettings = copy(timeout = timeout)

  private def copy(
      infoRendering: LogRendering = infoRendering,
      warnRendering: LogRendering = warnRendering,
      errorRendering: LogRendering = errorRendering,
      failsOnErrorLog: Boolean = failsOnErrorLog,
      timeout: FiniteDuration = timeout
  ): MioRunSettings = new MioRunSettings(infoRendering, warnRendering, errorRendering, failsOnErrorLog, timeout)

  private def fields: (LogRendering, LogRendering, LogRendering, Boolean, FiniteDuration) =
    (infoRendering, warnRendering, errorRendering, failsOnErrorLog, timeout)

  override def equals(other: Any): Boolean = other match {
    case that: MioRunSettings => fields == that.fields
    case _                    => false
  }
  override def hashCode: Int = fields.##
  override def toString: String =
    s"MioRunSettings(infoRendering = $infoRendering, warnRendering = $warnRendering, errorRendering = $errorRendering, failsOnErrorLog = $failsOnErrorLog, timeout = $timeout)"
}
object MioRunSettings {

  /** Info logs not rendered, warn and error logs rendered from their level, error logs do not fail the expansion, a
    * 10-second timeout: the defaults of `runToExprOrFail`.
    */
  val default: MioRunSettings = new MioRunSettings(
    infoRendering = DontRender,
    warnRendering = RenderFrom(Log.Level.Warn),
    errorRendering = RenderFrom(Log.Level.Error),
    failsOnErrorLog = false,
    timeout = FiniteDuration(10, java.util.concurrent.TimeUnit.SECONDS)
  )
}
