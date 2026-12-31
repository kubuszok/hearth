package hearth

import hearth.fp.data.{NonEmptyMap, NonEmptyVector}
import scala.collection.immutable.{ListMap, ListSet}
import scala.reflect.{classTag, ClassTag}

trait Environments extends EnvironmentCrossQuotesSupport { env: MacroCommons =>

  /** Platform-specific position representation (`c.universe.Position` in 2, `quotes.reflect.Position` in 3).
    *
    * @since 0.1.0
    */
  type Position

  val Position: PositionModule
  trait PositionModule { this: Position.type =>

    def current: Position

    def file(pos: Position): Option[java.nio.file.Path]
    def offset(pos: Position): Int
    def line(pos: Position): Int
    def column(pos: Position): Int

    /** Returns the original source text spanned by this [[Position]], if available.
      *
      * Useful for assert-style macros (expecty/munit/scalatest) that want to show the source of a (sub)expression in a
      * failure message. Returns [[None]] for synthetic positions that do not point at real source code.
      *
      * @since 0.4.0
      */
    def sourceCode(pos: Position): Option[String]

    final def fileName(pos: Position): Option[String] = pos.file.map(_.getFileName().toString)
    final def prettyPrint(pos: Position): String =
      fileName(pos).map(f => s"$f:${pos.line}:${pos.column}").getOrElse(s"<unknown>:${pos.line}:${pos.column}")
    final def prettyPrintLong(pos: Position): String =
      file(pos).map(f => s"$f:${pos.line}:${pos.column}").getOrElse(s"<unknown>:${pos.line}:${pos.column}")
  }
  implicit final class PositionMethods(private val position: Position) {

    def file: Option[java.nio.file.Path] = Position.file(position)
    def offset: Int = Position.offset(position)
    def line: Int = Position.line(position)
    def column: Int = Position.column(position)

    /** Returns the original source text spanned by this [[Position]], if available.
      *
      * @since 0.4.0
      */
    def sourceCode: Option[String] = Position.sourceCode(position)

    def fileName: Option[String] = Position.fileName(position)
    def prettyPrint: String = Position.prettyPrint(position)
    def prettyPrintLong: String = Position.prettyPrintLong(position)
  }

  implicit final lazy val PositionOrdering: Ordering[Position] =
    Ordering[String].on[Position](_.file.toString).orElseBy(_.offset)

  /** Provides some reporting and information about the current expansion: where is happens, what is the current Scala
    * version, macro settings, etc.
    *
    * @since 0.1.0
    */
  val Environment: EnvironmentModule
  trait EnvironmentModule { this: Environment.type =>

    // Identity-based: each extension is a singleton cached by the ServiceLoader, so its instance identifies it.
    private val appliedExtensions = new java.util.IdentityHashMap[Any, Unit]()

    final lazy val currentPosition: Position = Position.current

    /** The value parameters of the IMMEDIATELY-enclosing method, grouped by parameter clause (in declaration order,
      * including `implicit`/`using` clauses), each with a [[Enclosure.Parameter.ref]] usable in generated code.
      *
      * Only the closest method counts: lambdas between the expansion and the method are skipped (their parameters are
      * not included), and a class/object/package boundary ends the search - so a macro expanded in a class body (also
      * in a local class inside a method) sees `Nil`. Type parameters are not included; a method without parameter
      * clauses yields `Nil` and `def f()` yields `List(Nil)`.
      *
      * @since 0.4.4
      */
    def enclosingMethodParameters: List[List[Enclosure.Parameter]]

    /** The platform hook behind [[Enclosure.Class.uninferredMembers]] and [[Enclosure.Object.uninferredMembers]]. */
    private[hearth] def uninferredMembersOf(enclosure: Enclosure): List[Enclosure.UninferredMember]

    def currentScalaVersion: ScalaVersion

    final lazy val currentLanguageVersion: LanguageVersion = currentScalaVersion.toLanguageVersion
    final lazy val isScala2_13: Boolean = currentLanguageVersion.isScala2_13
    final lazy val isScala3: Boolean = currentLanguageVersion.isScala3

    final lazy val currentJDKVersion: JDKVersion = JDKVersion.runtimeJDKVersion

    final lazy val currentPlatform: Platform = Platform.byHearth
    final lazy val isJvm: Boolean = currentPlatform.isJvm
    final lazy val isJs: Boolean = currentPlatform.isJs
    final lazy val isNative: Boolean = currentPlatform.isNative

    /** The raw `-Xmacro-settings:` strings passed to the compiler.
      *
      * This is the source of every `hearth.mio*` flag that rides on [[MioExprOps.runToExprOrFail]], notably:
      *   - `hearth.mioBenchmarkScopes` — enable per-scope benchmarking / flame graphs (see
      *     [[configureMioBenchmarking]])
      *   - `hearth.mioBenchmarkFlameGraphDir` — directory to write speedscope flame graphs to (see
      *     [[mioBenchmarkFlameGraphDir]])
      *   - `hearth.mioTerminationShouldUseReportError` — how Ctrl+C termination is reported (see
      *     [[handleMioTerminationException]])
      *
      * For parsed, structured access to these use [[typedSettings]] instead of reading the raw strings.
      *
      * @see
      *   [[typedSettings]] for the parsed form
      *
      * @since 0.1.0
      *
      * @return
      *   the raw macro-settings strings
      */
    def XMacroSettings: List[String]

    /** Parses [[XMacroSettings]] into structured [[data.Data]] (or a [[scala.util.Left]] error message).
      *
      * All the settings are parsed together, so one malformed entry (e.g. two values for the same key, or a key that
      * has both a value and nested keys) makes the whole result a `Left`, also when it belongs to another library. A
      * library reading only its own settings should use [[typedSettingsFor]].
      *
      * @since 0.1.0
      */
    final def typedSettings: Either[String, data.Data] = data.Data.parseList(XMacroSettings)

    /** Parses only the [[XMacroSettings]] under `namespace` (`namespace=...` and `namespace.key=...`), and returns what
      * is under `namespace`: for `-Xmacro-settings:mylib.timeout=30s` and `-Xmacro-settings:mylib.debug=true`,
      * `typedSettingsFor("mylib")` is `Right(Data.map("timeout" -> Data("30s"), "debug" -> Data(true)))`.
      *
      * Entries of other namespaces are not parsed, so a malformed setting of another library does not make the result a
      * `Left` (unlike [[typedSettings]]). `namespace` can have several segments (`"mylib.codecs"`). Without any setting
      * under `namespace` the result is an empty map, `Right(Data.map())`.
      *
      * @since 0.4.8
      *
      * @param namespace
      *   the prefix of the settings to parse, without the trailing `.`
      * @return
      *   the parsed settings under `namespace`, or a [[scala.util.Left]] with the errors of the malformed ones
      */
    final def typedSettingsFor(namespace: String): Either[String, data.Data] = {
      val path = namespace.split('.').toList.filter(_.nonEmpty)
      val prefix = path.mkString(".")
      val ownSettings = XMacroSettings.filter { setting =>
        val key = setting.takeWhile(_ != '=')
        key == prefix || key.startsWith(prefix + ".")
      }
      data.Data.parseList(ownSettings).map { parsed =>
        path.foldLeft(Option(parsed))((current, segment) => current.flatMap(_.get(segment))).getOrElse(data.Data.map())
      }
    }

    /** The expansions of other macros that are in progress and that the current expansion is nested in, innermost
      * first: the current one belongs to the code they generate, e.g. a macro-provided implicit that another macro
      * summons, or a macro call in the code that another macro type checks.
      *
      * A macro expanded only because another one needs its result type is not nested: e.g. on Scala 2, typing the
      * right-hand side of a `val` without a type ascription, defined elsewhere, whose type the other macro reads. Plain
      * (non-macro) `inline` methods are not listed. The current expansion is not listed either.
      *
      * Libraries use it to tell a derivation started by the user from one nested in their own derivation:
      * {{{
      * if (Environment.enclosingMacroExpansions.exists(_.macroFullName.startsWith("com.example.mylib.")))
      *   Environment.reportErrorAndAbort("derived by the enclosing derivation instead")
      * }}}
      *
      * @since 0.4.8
      */
    def enclosingMacroExpansions: List[MacroExpansion]

    /** Whether the current expansion is nested in another macro's expansion - see [[enclosingMacroExpansions]].
      *
      * @since 0.4.8
      */
    final def isNestedInMacroExpansion: Boolean = enclosingMacroExpansions.nonEmpty

    /** The definition the current expansion is in (a `val`, `def`, class...), as a handle that can be kept after the
      * expansion ends.
      *
      * Together with [[isExpandedInside]] it tells whether a later expansion is nested in this one: a macro that starts
      * an implicit search records its owner (e.g. in a global map) and a macro expanded by that search finds it among
      * its own owners - unlike a macro expanded elsewhere. [[enclosingMacroExpansions]] tells which macros the current
      * expansion is nested in; this tells whether it is nested in one particular expansion that you keep state for.
      *
      * {{{
      * // the outer macro
      * MyLibState.searchingFrom = Some(Environment.currentExpansionOwner)
      * try Expr.summonImplicit[Codec[A]] finally MyLibState.searchingFrom = None
      * // a macro expanded by that search
      * if (MyLibState.searchingFrom.exists(Environment.isExpandedInside)) ...
      * }}}
      *
      * On Scala 2 only a whitebox implicit macro is expanded by the search itself; a blackbox one is expanded after the
      * search has chosen it, when the code that uses the result is type-checked.
      *
      * @since 0.4.8
      */
    def currentExpansionOwner: ExpansionOwner

    /** Whether the current expansion is in the definition that `owner` is the handle of, or in a definition nested in
      * it
      *   - see [[currentExpansionOwner]].
      *
      * @since 0.4.8
      */
    def isExpandedInside(owner: ExpansionOwner): Boolean

    /** An expansion of a macro that is in progress, see [[enclosingMacroExpansions]].
      *
      * @param macroFullName
      *   the full name of the macro method (`def ... = macro ...` on Scala 2, `inline def`/`inline given` on Scala 3),
      *   in the form it is written in sources, the same on both Scala versions, e.g. `com.example.Codec.derived`
      * @param position
      *   the position of the macro call
      *
      * @since 0.4.8
      */
    final class MacroExpansion private[hearth] (val macroFullName: String, val position: Position) {
      override def toString: String = s"MacroExpansion($macroFullName, ${position.prettyPrint})"
    }

    /** `Symbol.fullName` of a macro method on either compiler, without the `$` of objects and without package objects
      * (the Scala 3 ones holding top-level definitions too).
      */
    protected def normalizedMacroFullName(symbolFullName: String): String =
      symbolFullName
        .split('.')
        .toList
        .map(segment => if (segment.length > 1 && segment.endsWith("$")) segment.dropRight(1) else segment)
        .filterNot(segment => segment == "package" || segment.endsWith("$package"))
        .mkString(".")

    /** Reports an info message at the macro expansion point.
      *
      * Hearth passes every call straight to the compiler's reporter and does not de-duplicate anything. On both Scala 2
      * and Scala 3 only the first info reported at a position is shown, so the following calls are no-ops: aggregate
      * the messages and report them once.
      *
      * @since 0.1.0
      */
    @deprecated("use Environment.message(msg).info()", "0.5.0")
    def reportInfo(msg: String): Unit

    /** Reports an info message at the given [[Position]] instead of the macro expansion point, e.g. to point at the
      * specific field/parameter that a derivation step refers to.
      *
      * @since 0.4.0
      */
    @deprecated("use Environment.message(msg).at(position).info()", "0.5.0")
    def reportInfo(msg: String, position: Position): Unit

    /** Reports a warning at the macro expansion point.
      *
      * @since 0.1.0
      */
    @deprecated("use Environment.message(msg).warn()", "0.5.0")
    def reportWarn(msg: String): Unit

    /** Reports a warning at the given [[Position]] instead of the macro expansion point, e.g. to point at the specific
      * field/parameter that a derivation step refers to.
      *
      * @since 0.4.0
      */
    @deprecated("use Environment.message(msg).at(position).warn()", "0.5.0")
    def reportWarn(msg: String, position: Position): Unit

    /** Reports an error at the macro expansion point, without aborting the expansion.
      *
      * Hearth passes every call straight to the compiler's reporter, and the compilers differ: Scala 2 shows only the
      * first error reported at a position (the following calls, including `reportErrorAndAbort`, are no-ops), while
      * Scala 3 shows every error. Aggregate the errors and report them once to get the same result on both.
      *
      * @since 0.1.0
      */
    @deprecated("use Environment.message(msg).error()", "0.5.0")
    def reportError(msg: String): Unit

    /** Reports an error at the given [[Position]] instead of the macro expansion point, e.g. to point at the specific
      * field/parameter that made a derivation step fail.
      *
      * @since 0.4.0
      */
    @deprecated("use Environment.message(msg).at(position).error()", "0.5.0")
    def reportError(msg: String, position: Position): Unit

    /** Reports an error at the macro expansion point and aborts the expansion; this is the terminal reporter that
      * [[MioExprOps.runToExprOrFail]] calls to fail a macro.
      *
      * @see
      *   [[MioExprOps.runToExprOrFail]] which calls this to fail an expansion
      *
      * @since 0.1.0
      *
      * @param msg
      *   the error message to report
      */
    @deprecated("use Environment.message(msg).errorAndAbort()", "0.5.0")
    def reportErrorAndAbort(msg: String): Nothing

    /** Reports an error at the given [[Position]] instead of the macro expansion point and aborts the expansion, e.g.
      * to point at the specific field/parameter that made a derivation step fail.
      *
      * @since 0.4.0
      */
    @deprecated("use Environment.message(msg).at(position).errorAndAbort()", "0.5.0")
    def reportErrorAndAbort(msg: String, position: Position): Nothing

    /** Starts a diagnostic to report to the compiler: choose where with [[Message.at]] (the macro expansion point by
      * default), then report it with one of the terminals [[Message.info]], [[Message.warn]], [[Message.error]] or
      * [[Message.errorAndAbort]].
      *
      * {{{
      * Environment.message("Field `x` is ignored").at(field.position.get).warn()
      * Environment.message(s"Cannot derive ${Type.prettyPrint[A]}").errorAndAbort()
      * }}}
      *
      * Hearth passes every report straight to the compiler's reporter and does not de-duplicate anything. Both
      * compilers show only the first info reported at a position, and Scala 2 also only the first error, so aggregate
      * the messages and report them once per expansion to get the same result on both.
      *
      * Nothing is reported until a terminal is called.
      *
      * @since 0.5.0
      *
      * @param msg
      *   the text of the diagnostic
      */
    final def message(msg: String): Message = new Message(msg, None)

    /** A diagnostic to report, started by [[message]]. Immutable: every step returns a new value.
      *
      * Later options of a diagnostic (e.g. an explanation, or a category for `-Wconf`) become new steps here.
      *
      * @since 0.5.0
      */
    final class Message private[hearth] (val text: String, val position: Option[Position]) {

      /** Reports at `position` instead of the macro expansion point, e.g. at the field or parameter that a derivation
        * step refers to.
        */
      def at(position: Position): Message = new Message(text, Some(position))

      /** Reports the message as an info. */
      def info(): Unit = position match {
        case Some(pos) => reportInfo(text, pos)
        case None      => reportInfo(text)
      }

      /** Reports the message as a warning. */
      def warn(): Unit = position match {
        case Some(pos) => reportWarn(text, pos)
        case None      => reportWarn(text)
      }

      /** Reports the message as an error without aborting the expansion. */
      def error(): Unit = position match {
        case Some(pos) => reportError(text, pos)
        case None      => reportError(text)
      }

      /** Reports the message as an error and aborts the expansion. */
      def errorAndAbort(): Nothing = position match {
        case Some(pos) => reportErrorAndAbort(text, pos)
        case None      => reportErrorAndAbort(text)
      }

      override def toString: String = s"Environment.message($text)${position.fold("")(p => s".at(${p.prettyPrint})")}"
    }

    /** Pass position like "File.scala:12" or "File.scala:12:34", and it will check if current expansion matches it.
      *
      * Useful for debugging macros, when we don't want to print details for every single test case but just one.
      *
      * @since 0.1.0
      *
      * @param compilationLogPosition
      *   position as seen in the compilation log
      */
    final def isExpandedAt(compilationLogPosition: String): Boolean = compilationLogPosition match {
      case fileLineColumnRegex(fileName, line, column) =>
        val fileMatches = currentPosition.file.exists(_.toString.endsWith(fileName))
        val actualLine = currentPosition.line
        val lineMatches = scala.util.Try(line.toInt).toOption.contains(actualLine)
        val columnMatches = scala.util.Try(column.toInt).toOption.contains(currentPosition.column)
        fileMatches && lineMatches && columnMatches
      case fileLineRegex(fileName, line) =>
        val fileMatches = currentPosition.file.exists(_.toString.endsWith(fileName))
        val actualLine = currentPosition.line
        val lineMatches = scala.util.Try(line.toInt).toOption.contains(actualLine)
        fileMatches && lineMatches
      case _ if compilationLogPosition.endsWith(".scala") =>
        val fileMatches = currentPosition.file.exists(_.toString.endsWith(compilationLogPosition))
        fileMatches
      case _ => reportErrorAndAbort(s"Invalid position: $compilationLogPosition")
    }
    private val fileLineRegex = """^(.+):(\d+)$""".r
    private val fileLineColumnRegex = """^(.+):(\d+):(\d+)$""".r

    /** Handle MIO termination on Ctrl+C.
      *
      * If you want to implement [[MioExprOps.runToExprOrFail]] yourself, but you want to reuse the atandard mechanism
      * of handling manual termination of the compilation (e.g. if there might be an infinite loop in the MIO, that you
      * want to allow your users to terminate with Ctrl+C) you can use this method.
      *
      * It would pretty print the last known state of MIO for debugging and consider
      * `-Xmacro-settings:hearth.mioTerminationShouldUseReportError=true|false` option (true by default), which could be
      * used to tell the macro whether it should use:
      *   - `Environment.reportErrorAndAbort` to terminate the macro expansion and show the error message using the
      *     reporter, which would terminate only the current macro,
      *   - or just print the error message to `stderr` and throw the exception to terminate the whole compilation
      *     process (on Scala 3, on Scala 3 each looped macro has to be terminated individually).
      *
      * Scala-CLI seems to not propagate the messages on Ctrl+C, no matter if we use Scala 2 or Scala 3, if we use
      * reporting or stderr, or if we use `--server=false` or not.
      *
      * @since 0.1.0
      *
      * @param thunk
      *   the code to execute
      * @return
      *   the result of the code execution or handled MIO termination exception
      */
    final def handleMioTerminationException[A](thunk: => A): A = try
      thunk
    catch {
      case e: fp.effect.MIO.MioTerminationException =>
        val shouldUseReportError = for {
          hearth <- typedSettingsFor("hearth").toOption
          mioTerminationShouldUseReportError <- hearth.get("mioTerminationShouldUseReportError")
          value <- mioTerminationShouldUseReportError.asBoolean
        } yield value

        if (shouldUseReportError.getOrElse(true)) {
          // Aborts only the current macro, so a loop spanning several macros has to be terminated in each of them.
          reportErrorAndAbort(e.prettyPrintedMessageWithStackTrace)
        } else {
          // Prints only to stderr (invisible behind a compilation server), but on Scala 2 it aborts the whole
          // compilation; on Scala 3 each looped macro still has to be terminated individually.
          e.prettyPrintMessageWithStackTrace()
          throw e
        }
    }

    /** Run a thunk with an MIO timeout deadline.
      *
      * Sets [[fp.effect.MIO.timeoutDeadlineNanos]], runs the thunk, and restores the previous deadline in a finally
      * block. If [[fp.effect.MIO.MioTimeoutException]] is thrown during execution, it is caught and returned as
      * [[Left]].
      *
      * ==Contract==
      *
      * The MIO timeout is a SINGLE, global, top-level setting — like the error aggregation and the internal state
      * threaded by an MIO run. `withMioTimeout` (and [[MioExprOps.runToExprOrFail]], which calls it) must be entered
      * '''exactly once''', at the top level of a macro expansion. It is '''not''' re-entrant by design, and re-entering
      * it within the same expansion is a contract violation (a [[HearthAssertionError]]), not an implementation gap.
      *
      * Another expansion that the compiler starts while this one is running (summoning an implicit whose macro uses
      * Hearth, or on Scala 2 typing a `val` with an inferred type to answer `knownDirectSubclasses`) runs with its own
      * deadline, and the time it takes is added to this run's deadline.
      *
      * To compose derivations that themselves produce `MIO` values (e.g. summoning a macro-derived implicit
      * mid-derivation), stay INSIDE the one MIO program: extract values with `flatMap` (or [[fp.DirectStyle]] /
      * [[fp.effect.MIO.scoped]]), use them, and re-wrap the result in `MIO`. Do not open a second timeout / run.
      * [[fp.effect.MIO.unsafe]]'s `runSync` and friends are internal escape hatches that set up no global state and do
      * not thread nested state — use them at your own risk, and never nested.
      *
      * @see
      *   [[MioExprOps.runToExprOrFail]] for the single, top-level entry point that calls this
      * @see
      *   [[fp.effect.MIO.unsafe]] for the internal, own-risk escape hatch that installs no timeout
      *
      * @since 0.3.0
      *
      * @param timeout
      *   maximum wall-clock time the thunk may run before the deadline fires and the run is terminated
      * @param thunk
      *   the top-level MIO run to execute under the timeout deadline
      * @return
      *   the thunk's result as [[Right]], or the [[fp.effect.MIO.MioTimeoutException]] as [[Left]] if the deadline
      *   fired
      */
    final def withMioTimeout[A](
        timeout: scala.concurrent.duration.FiniteDuration
    )(thunk: => A): Either[fp.effect.MIO.MioTimeoutException, A] = {
      if (fp.effect.MIO.timeoutDeadlineNanos != Long.MaxValue && (fp.effect.MIO.runOwner eq this))
        throw HearthAssertionError(
          "MIO timeout is already set — you are re-entering `runToExprOrFail`/`withMioTimeout` while one is already " +
            "running in the same macro expansion. This is a MISUSE of the API, not a bug: the MIO timeout (like error " +
            "aggregation and the run's internal state) is a single, top-level setting and is deliberately NOT " +
            "re-entrant. Call `runToExprOrFail` exactly once, at the top level of the expansion. To compose a " +
            "derivation that yields an MIO, extract it with `flatMap`/`DirectStyle` and re-wrap the result in MIO " +
            "instead of starting a nested run. `MIO.unsafe.runSync` sets up no global state and does not thread " +
            "nested state — it is internal and must not be nested either.",
          hearthVersion = HearthVersion.byHearthLibrary,
          scalaVersion = currentScalaVersion,
          platform = currentPlatform,
          jdkVersion = currentJDKVersion
        )
      fp.effect.MIO.runOwnedBy(this) {
        fp.effect.MIO.timeoutDeadlineNanos = System.nanoTime() + timeout.toNanos
        fp.effect.MIO.runOwner = this
        try Right(thunk)
        catch {
          case e: fp.effect.MIO.MioTimeoutException => Left(e)
        } finally {
          fp.effect.MIO.timeoutDeadlineNanos = Long.MaxValue
          fp.effect.MIO.runOwner = null
        }
      }
    }

    /** Runs `thunk` with MIO logging turned into no-ops: while active, `Log.info`/`warn`/`error` and `Log.namedScope`
      * record nothing, avoiding the per-entry and per-scope allocations.
      *
      * UNSAFE and opt-in: any log rendering during `thunk` will be empty, so only use it when the logs are guaranteed
      * to be discarded. [[hearth.MIOIntegrations.MioExprOps.runToExprOrFail]] enables it automatically when every
      * rendering knob is `DontRender` (and neither error-failing nor benchmarking is on). The flag is saved and
      * restored, so nesting is safe.
      *
      * @since 0.4.1
      */
    final def withMioLoggingDisabled[A](thunk: => A): A = {
      val previous = fp.effect.MIO.disableLogging
      fp.effect.MIO.disableLogging = true
      try thunk
      finally fp.effect.MIO.disableLogging = previous
    }

    /** Sets up MIO to use benchmark scopes based on the hearth.mioBenchmarkScopes setting.
      *
      * It would add to MIO logging output the duration for each scope execution if enabled by
      * `-Xmacro-settings:hearth.mioBenchmarkScopes=true|false` option (false by default).
      *
      * It additionally enables generating flame graphs for benchmarked scopes.
      *
      * @since 0.3.0
      */
    final def configureMioBenchmarking(): Unit = {
      val shouldBenchmark = for {
        hearth <- typedSettingsFor("hearth").toOption
        setting <- hearth.get("mioBenchmarkScopes")
        value <- setting.asBoolean
      } yield value

      fp.effect.MIO.benchmarkScopes = shouldBenchmark.getOrElse(false)
      if (fp.effect.MIO.benchmarkScopes) {
        fp.effect.MIO.macroStartTimestamp = fp.effect.Log.Timestamp.now
      }
    }

    /** Returns the flame graph output directory configured via
      * `-Xmacro-settings:hearth.mioBenchmarkFlameGraphDir=<path>`.
      *
      * @since 0.3.0
      */
    final def mioBenchmarkFlameGraphDir: Option[String] = for {
      hearth <- typedSettingsFor("hearth").toOption
      setting <- hearth.get("mioBenchmarkFlameGraphDir")
      value <- setting.asString
    } yield value

    /** A run of the `MIO` program of a macro expansion, started by `io.runToExpr(macroName)`. Immutable: every step
      * returns a new value, and nothing runs until [[orFail]] is called.
      *
      * The steps set one setting each; [[using]] takes all of them from a reusable [[MioRunSettings]]. Later settings
      * become new steps (and new `withX` methods of [[MioRunSettings]]).
      *
      * @since 0.5.0
      */
    final class MioExprRun[A] private[hearth] (
        io: fp.effect.MIO[Expr[A]],
        val macroName: String,
        val settings: MioRunSettings
    ) {

      /** How info logs are rendered (not at all by default). */
      def renderingInfo(rendering: fp.effect.LogRendering): MioExprRun[A] =
        new MioExprRun[A](io, macroName, settings.withInfoRendering(rendering))

      /** How warn logs are rendered (from the warn level by default). */
      def renderingWarn(rendering: fp.effect.LogRendering): MioExprRun[A] =
        new MioExprRun[A](io, macroName, settings.withWarnRendering(rendering))

      /** How error logs are rendered (from the error level by default). */
      def renderingError(rendering: fp.effect.LogRendering): MioExprRun[A] =
        new MioExprRun[A](io, macroName, settings.withErrorRendering(rendering))

      /** Whether an error log fails the expansion even if the program succeeded (no by default). */
      def failingOnErrorLog(fails: Boolean): MioExprRun[A] =
        new MioExprRun[A](io, macroName, settings.withFailingOnErrorLog(fails))

      /** The timeout guarding against a looping derivation (10 seconds by default), see [[MioRunSettings.withTimeout]].
        */
      def withTimeout(timeout: scala.concurrent.duration.FiniteDuration): MioExprRun[A] =
        new MioExprRun[A](io, macroName, settings.withTimeout(timeout))

      /** Replaces all the settings with `settings`, e.g. ones that a library built once from its `-Xmacro-settings`. */
      def using(settings: MioRunSettings): MioExprRun[A] = new MioExprRun[A](io, macroName, settings)

      /** Runs the program and returns its expression, or fails the expansion.
        *
        * The contract of `runToExprOrFail` holds: call it once per expansion, at the top level, never nested; a
        * `StackOverflowError` fails the expansion with an explanation instead of crashing the compiler.
        *
        * @param renderFailure
        *   renders the error message from the rendered logs and the errors of the failed program
        */
      def orFail(renderFailure: (String, NonEmptyVector[Throwable]) => String): Expr[A] =
        new MioExprOps[A](io).runToExprOrFail(
          macroName = macroName,
          infoRendering = settings.infoRendering,
          warnRendering = settings.warnRendering,
          errorRendering = settings.errorRendering,
          failOnErrorLog = settings.failsOnErrorLog,
          timeout = settings.timeout
        )(renderFailure)

      override def toString: String = s"MioExprRun($macroName, $settings)"
    }

    /** Loads all the macro extensions for the given extension type.
      *
      * @since 0.1.0
      *
      * @tparam Extension
      *   the type of the extension to load
      * @return
      *   `AllLoaded(loadedExtensions)` if all the extensions were loaded successfully,
      *   `SomeFailed(loadedExtensions, errors)` otherwise, `LoaderFailed(error)` if the ServiceLoader failed to load
      *   them in the first place.
      */
    @deprecated("use Environment.macroExtensions[Extension].load", "0.5.0")
    final def loadMacroExtensions[Extension <: MacroExtension[?]: ClassTag]: ExtensionLoadingResult[Extension] = {
      @scala.annotation.nowarn
      val Extension = classTag[Extension].runtimeClass.asInstanceOf[java.lang.Class[Extension]]
      loadMacroExtensionsFrom(
        platformSpecificServiceLoader.load[Extension](Extension, env.getClass.getClassLoader)
      )
    }

    /** Loads all the macro extensions for the given extension type, excluding the ones with the given names.
      *
      * @since 0.3.0
      *
      * @tparam Extension
      *   the type of the extension to load
      * @param excluded
      *   the names of the extensions to exclude (case-sensitive full qualified class names)
      * @return
      *   `AllLoaded(loadedExtensions)` if all the extensions were loaded successfully,
      *   `SomeFailed(loadedExtensions, errors)` otherwise, `LoaderFailed(error)` if the ServiceLoader failed to load
      *   them in the first place.
      */
    @deprecated("use Environment.macroExtensions[Extension].excluding(excluded*).load", "0.5.0")
    final def loadMacroExtensionsExcluding[Extension <: MacroExtension[?]: ClassTag](
        excluded: String*
    ): ExtensionLoadingResult[Extension] = {
      @scala.annotation.nowarn
      val Extension = classTag[Extension].runtimeClass.asInstanceOf[java.lang.Class[Extension]]
      loadMacroExtensionsFrom(
        platformSpecificServiceLoader.loadExcluding[Extension](Extension, env.getClass.getClassLoader)(excluded*)
      )
    }

    /** Loads all the macro extensions for the given extension type, filtering by the given condition.
      *
      * @since 0.3.0
      *
      * @tparam Extension
      *   the type of the extension to load
      * @param condition
      *   the condition to filter extensions by
      * @return
      *   `AllLoaded(loadedExtensions)` if all the extensions were loaded successfully,
      *   `SomeFailed(loadedExtensions, errors)` otherwise, `LoaderFailed(error)` if the ServiceLoader failed to load
      *   them in the first place.
      */
    @deprecated("use Environment.macroExtensions[Extension].when(condition).load", "0.5.0")
    final def loadMacroExtensionsWhen[Extension <: MacroExtension[?]: ClassTag](
        condition: java.lang.Class[?] => Boolean
    ): ExtensionLoadingResult[Extension] = {
      @scala.annotation.nowarn
      val Extension = classTag[Extension].runtimeClass.asInstanceOf[java.lang.Class[Extension]]
      loadMacroExtensionsFrom(
        platformSpecificServiceLoader.loadWhen[Extension](Extension, env.getClass.getClassLoader)(condition)
      )
    }

    /** Starts loading the macro extensions of type `Extension` (with `java.util.ServiceLoader`): narrow down which ones
      * with [[MacroExtensions.excluding]] and [[MacroExtensions.when]], then load and apply them with
      * [[MacroExtensions.load]] (or [[MacroExtensions.loadAsMIO]] inside an `MIO` program).
      *
      * {{{
      * Environment.macroExtensions[MyExtension].load
      * Environment.macroExtensions[MyExtension].excluding("com.example.Legacy").loadAsMIO
      * Environment.macroExtensions[MyExtension].when(cls => !cls.getName.contains("Test")).allowingFailures(true).loadAsMIO
      * }}}
      *
      * Extensions already applied in this expansion are not applied again. Nothing is loaded until a terminal is
      * called.
      *
      * @since 0.5.0
      *
      * @tparam Extension
      *   the type of the extensions to load
      */
    final def macroExtensions[Extension <: MacroExtension[?]: ClassTag]: MacroExtensions[Extension] =
      new MacroExtensions[Extension](Nil, Nil, allowsFailures = false)

    /** Macro extensions to load, started by [[macroExtensions]]. Immutable: every step returns a new value.
      *
      * @since 0.5.0
      */
    final class MacroExtensions[Extension <: MacroExtension[?]: ClassTag] private[hearth] (
        val excluded: List[String],
        conditions: List[java.lang.Class[?] => Boolean],
        val allowsFailures: Boolean
    ) {

      /** Skips the extensions with these fully-qualified class names (case-sensitive). */
      def excluding(classNames: String*): MacroExtensions[Extension] =
        new MacroExtensions[Extension](excluded ++ classNames, conditions, allowsFailures)

      /** Loads only the extensions whose class passes `condition` (all conditions have to pass). */
      def when(condition: java.lang.Class[?] => Boolean): MacroExtensions[Extension] =
        new MacroExtensions[Extension](excluded, conditions :+ condition, allowsFailures)

      /** Whether [[loadAsMIO]] succeeds with the extensions that loaded when some others failed (logging the failures)
        * instead of failing. [[load]] always reports the failures in its result.
        */
      def allowingFailures(allow: Boolean): MacroExtensions[Extension] =
        new MacroExtensions[Extension](excluded, conditions, allow)

      /** Loads and applies the extensions.
        *
        * @return
        *   `AllLoaded(loadedExtensions)` if all the extensions were loaded successfully,
        *   `SomeFailed(loadedExtensions, errors)` otherwise, `LoaderFailed(error)` if the ServiceLoader failed to load
        *   them in the first place.
        */
      def load: ExtensionLoadingResult[Extension] = {
        @scala.annotation.nowarn
        val Extension = classTag[Extension].runtimeClass.asInstanceOf[java.lang.Class[Extension]]
        val excludedSet = excluded.toSet
        loadMacroExtensionsFrom(
          platformSpecificServiceLoader.loadWhen[Extension](Extension, env.getClass.getClassLoader) { cls =>
            !excludedSet.contains(cls.getName) && conditions.forall(_(cls))
          }
        )
      }

      /** Loads and applies the extensions inside an `MIO` program, logging which ones were loaded; fails the program
        * when some failed, unless [[allowingFailures]] was set.
        */
      def loadAsMIO: fp.effect.MIO[ExtensionLoadingResult.Loaded[Extension]] =
        new ExtensionLoadingResultMioOps[Extension](load).toMIO(allowsFailures)

      override def toString: String =
        s"Environment.macroExtensions[${classTag[Extension].runtimeClass.getName}](excluded = ${excluded.mkString("[", ", ", "]")}, conditions = ${conditions.size}, allowsFailures = $allowsFailures)"
    }

    final private def loadMacroExtensionsFrom[Extension <: MacroExtension[?]](
        extensions: Either[Throwable, platformSpecificServiceLoader.Loaded[Extension]]
    ): ExtensionLoadingResult[Extension] = {
      // Extensions already applied in this macro expansion are skipped to avoid duplicate side effects
      // (e.g. double provider registration which causes exponential compilation time).
      def safeLoadExtension(ext: Extension): Either[(Extension, Throwable), Extension] =
        if (appliedExtensions.containsKey(ext)) {
          // Using reportInfo instead of reportWarn because warnings are fatal under -Xfatal-warnings.
          reportInfo(
            s"Extension ${ext.getClass.getName} was already loaded in this macro expansion, skipping re-initialization"
          )
          Right(ext)
        } else
          try
            if (ext.isDefinedAt(env)) {
              ext(env)
              appliedExtensions.put(ext, ()): Unit
              Right(ext)
            } else {
              // $COVERAGE-OFF$ I don't have an idea how to test this.
              Left(
                ext -> new IllegalStateException(
                  s"Instance of ${ext.getClass.getName} cannot be applied to ${env.getClass.getName}"
                )
              )
              // $COVERAGE-ON$
            }
          catch {
            case e: Throwable => Left(ext -> e)
          }

      extensions match {
        // No provider could be instantiated at all (e.g. every candidate threw, or the only service jar has a
        // forward-incompatible TASTy file): `LoaderFailed` keeps the cause visible.
        case Right(loaded) if loaded.services.isEmpty && loaded.failures.nonEmpty =>
          new ExtensionLoadingResult.LoaderFailed(loaded.failures.head._2)
        case Right(loaded) =>
          // Providers that could not be instantiated (e.g. one unloadable extension jar next to Hearth's built-ins)
          // were skipped, so that a single broken jar does not fail EVERY derivation in the module. They are NOT
          // reported here: a macro may emit only one info/warning, and shared loading machinery must not use it up
          // instead of the user's own macro.
          val sorted = loaded.services.sortBy(_.priority)(Ordering[Int].reverse)
          val (failure, success) = sorted.partitionMap(safeLoadExtension)
          val loadedExtensions = ListSet.from(success)
          NonEmptyMap.fromListMap(ListMap.from(failure)) match {
            case Some(failed) => new ExtensionLoadingResult.SomeFailed(loadedExtensions, failed)
            case None         => new ExtensionLoadingResult.AllLoaded(loadedExtensions)
          }
        case Left(error) => new ExtensionLoadingResult.LoaderFailed(error)
      }
    }
  }

  sealed trait ExtensionLoadingResult[Extension] extends Product with Serializable {
    import ExtensionLoadingResult.*

    def loadedExtensions: Loaded[Extension]

    final def fold[B](
        allLoaded: Loaded[Extension] => B
    )(
        someFailed: (Loaded[Extension], Failed[Extension]) => B
    )(
        loaderFailed: Throwable => B
    ): B = this match {
      case AllLoaded(_)          => allLoaded(loadedExtensions)
      case SomeFailed(_, errors) => someFailed(loadedExtensions, errors)
      case LoaderFailed(error)   => loaderFailed(error)
    }
    final def toEither: Either[NonEmptyVector[Throwable], Loaded[Extension]] =
      fold[Either[NonEmptyVector[Throwable], Loaded[Extension]]](loaded => Right(loaded)) { (_, errors) =>
        Left(errors.toNonEmptyVector.map(_._2))
      }(error => Left(NonEmptyVector.one(error)))

    final def toOption: Option[Loaded[Extension]] = toEither.toOption

    final def hasFailures: Boolean = toOption.isEmpty
  }
  object ExtensionLoadingResult {
    type Loaded[Extension] = ListSet[Extension]
    type Failed[Extension] = NonEmptyMap[Extension, Throwable]

    class AllLoaded[Extension] private[hearth] (val loadedExtensions: Loaded[Extension])
        extends ExtensionLoadingResult[Extension] {
      override def productPrefix: String = "AllLoaded"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => loadedExtensions; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[AllLoaded[?]]
      override def equals(other: Any): Boolean = other match {
        case that: AllLoaded[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                  => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object AllLoaded {
      @deprecated("AllLoaded is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply[Extension](loadedExtensions: Loaded[Extension]): AllLoaded[Extension] =
        new AllLoaded[Extension](loadedExtensions)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply[Extension](value: AllLoaded[Extension]): Some[Loaded[Extension]] = Some(value.loadedExtensions)
    }

    class SomeFailed[Extension] private[hearth] (val loadedExtensions: Loaded[Extension], val errors: Failed[Extension])
        extends ExtensionLoadingResult[Extension] {
      override def productPrefix: String = "SomeFailed"
      override def productArity: Int = 2
      override def productElement(n: Int): Any = n match {
        case 0 => loadedExtensions; case 1 => errors; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[SomeFailed[?]]
      override def equals(other: Any): Boolean = other match {
        case that: SomeFailed[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                   => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object SomeFailed {
      @deprecated("SomeFailed is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply[Extension](loadedExtensions: Loaded[Extension], errors: Failed[Extension]): SomeFailed[Extension] =
        new SomeFailed[Extension](loadedExtensions, errors)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply[Extension](value: SomeFailed[Extension]): Some[(Loaded[Extension], Failed[Extension])] = Some(
        (value.loadedExtensions, value.errors)
      )
    }

    class LoaderFailed[Extension] private[hearth] (val error: Throwable) extends ExtensionLoadingResult[Extension] {
      override def loadedExtensions: Loaded[Extension] = ListSet.empty
      override def productPrefix: String = "LoaderFailed"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => error; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[LoaderFailed[?]]
      override def equals(other: Any): Boolean = other match {
        case that: LoaderFailed[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                     => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object LoaderFailed {
      @deprecated("LoaderFailed is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply[Extension](error: Throwable): LoaderFailed[Extension] = new LoaderFailed[Extension](error)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply[Extension](value: LoaderFailed[Extension]): Some[Throwable] = Some(value.error)
    }
  }

  /** Module used under the hood by Cross Quotes macros on Scala 2 and Cross Quotes compiler plugin on Scala 3.
    *
    * Cross Quotes push the limits of what could be shared between Scala 2 and Scala 3 macros.
    *
    * It allows rewriting:
    *
    *   1. [[Type.of]], [[Type.Ctor1.of]], etc Scala 2/Scala 3-specific implementations, e.g.
    *
    * {{{
    * Type.of[SomeType]
    * }}}
    *
    * becomes on Scala 2:
    *
    * {{{
    * val ctx: blackbox.Context = CrossQuotes.ctx
    * ctx.weakTypeOf[SomeType]
    * }}}
    *
    * and on Scala 3:
    *
    * {{{
    * given quotes: Quotes = CrossQuotes.ctx
    * scala.quoted.Type.of[SomeType]
    * }}}
    *
    *   2. similarly [[Expr.quote]] and [[Expr.splice]]:
    *
    * {{{
    * Expr.quote {
    *   new SomeType {
    *     def method(a: A): B = Expr.splice { methodImpl(Expr.quote { a }) }
    *   }
    * }
    * }}}
    *
    * becomes on Scala 2:
    *
    * {{{
    * val ctx: blackbox.Context = CrossQuotes.ctx
    * import ctx.universe._
    * ctx.Expr(
    *   q"""
    *   new SomeType {
    *     def method(a: A): B = methodImpl(${ methodImpl(ctx.Expr(q"""a""")) })
    *   }
    *   """
    * )
    * }}}
    *
    * and on Scala 3:
    *
    * {{{
    * given quotes: Quotes = CrossQuotes.ctx
    * '{
    *   new SomeType {
    *     def method(a: A): B = ${ methodImpl('{ a }) }
    *   }
    * }
    * }}}
    *
    * In practice, a bit more work needs to be done to make it work, but that is the basic idea.
    *
    * @since 0.1.0
    */
  val CrossQuotes: CrossQuotesModule
  trait CrossQuotesModule extends CrossQuotesSupport { this: CrossQuotes.type =>

    /** `scala.reflect.macros.blackbox.Context` on Scala 2, `scala.quoted.Quotes` on Scala 3. */
    def ctx[CastAs]: CastAs

    /** Runs `thunk` with the MACRO-ENTRY (outermost) context pinned as the active Cross-Quotes context.
      *
      * On Scala 3 each `Expr.splice` evaluates its body under a fresh nested `Quotes`; a `Type`/`Expr` created there is
      * tied to that splice's scope and must not escape it (`-Xcheck-macros` aborts with "Expression created in a splice
      * was used outside of that splice"). Values created under the ENTRY context, by contrast, are valid throughout the
      * whole expansion - this is what makes lazily-initialized shared state (see [[Type.Lazy]]) safe regardless of
      * which splice touches it first. On Scala 2 there is no context scoping and this is just `thunk`.
      *
      * @since 0.4.1
      */
    private[hearth] def withMacroEntryContext[A](thunk: => A): A

    /** Identity of the macro-entry context, for caches that must not leak values between expansions.
      *
      * @since 0.4.1
      */
    private[hearth] def macroEntryContextKey: AnyRef
  }

  /** A single lexical enclosure (scope) surrounding the current macro expansion point.
    *
    * Obtained from [[enclosingScope]], which returns a [[hearth.fp.data.NonEmptyVector]] of enclosures ordered from the
    * INNERMOST (closest to the expansion point) OUTWARDS to the root package.
    *
    * The variants carry the enclosure's [[name]], optionally its [[fullName]] and source [[position]], and — for
    * [[Enclosure.Class]] and [[Enclosure.Object]] — a way to enumerate ([[Enclosure.Class.members]]) and CALL the
    * members of the enclosing instance.
    *
    * ==Calling an in-scope member (macwire-style)==
    *
    * {{{
    * // Inside a macro, find a no-argument member returning `Dependency` in the immediately-enclosing class/object and
    * // call it on `this`:
    * val receiverAndMembers: Option[(Expr_??, List[Method])] = enclosingScope.iterator.collectFirst {
    *   case enc: Enclosure.Class if enc.thisRef.isDefined => enc.thisRef.get -> enc.members
    *   case enc: Enclosure.Object                         => enc.thisRef     -> enc.members
    * }
    * val call: Option[Expr_??] = receiverAndMembers.flatMap { case (receiver, members) =>
    *   members.collectFirst {
    *     case m: Method.OnInstance if m.isNullary && m.knownReturning.exists(_.Underlying =:= Type[Dependency]) =>
    *       import receiver.value as self
    *       m.apply(self.asInstanceOf[Expr[m.Instance]]) match {
    *         case r: Method.Result[?] => r.build().toOption.map(_.as_??)
    *         case _                   => None
    *       }
    *   }.flatten
    * }
    * }}}
    *
    * @since 0.4.0
    */
  sealed trait Enclosure extends Product with Serializable {

    /** Decoded simple name of the enclosure (e.g. method/val/class/object/package name). */
    def name: String

    /** Fully-qualified name, when cheaply available from the underlying symbol. */
    def fullName: Option[String]

    /** Source position of the enclosure's definition, when available. */
    def position: Option[Position]

    /** A short, stable, cross-platform tag for the enclosure kind ("method", "value", "class", "object", "package"). */
    final def kind: String = this match {
      case _: Enclosure.Method  => "method"
      case _: Enclosure.Value   => "value"
      case _: Enclosure.Class   => "class"
      case _: Enclosure.Object  => "object"
      case _: Enclosure.Package => "package"
    }
  }

  /** Stable alias to the cake's `Method` type, so the nested `Enclosure.Method` case class does not shadow it. */
  type CakeMethod = Method

  object Enclosure {

    /** An enclosing `def` (or the initializer scope of a `val`/`var`/`lazy val` seen as a method owner).
      *
      * Local `val`s declared INSIDE this method body, BEFORE the macro call (the literal macwire case), are exposed
      * best-effort via [[localValues]]. This is populated only for the IMMEDIATELY-enclosing method; outer enclosing
      * methods always have an empty [[localValues]].
      *
      * '''Platform asymmetry''': on Scala 2 (`c.enclosingMethod` exposes the enclosing method body) the in-scope local
      * `val`s are discoverable. On Scala 3, `Symbol.tree` returns the method's `DefDef` but its `rhs` is `None` while
      * the method is being compiled (the body is not yet available during its own macro expansion), so [[localValues]]
      * is empty there. See [[Enclosure.LocalValue]].
      *
      * @since 0.4.0
      */
    case class Method(
        name: String,
        fullName: Option[String],
        position: Option[Position],
        tpe: Option[??],
        localValues: List[Enclosure.LocalValue]
    ) extends Enclosure

    /** An enclosing `val`/`var`/`lazy val`.
      *
      * For a value without a type ascription whose right-hand side contains the macro call, [[tpe]] is `Any` when its
      * type is being inferred while the macro expands: on Scala 2 always, on Scala 3 for a transparent inline macro
      * (e.g. munit's `compileErrors`).
      *
      * @since 0.4.0
      */
    case class Value(
        name: String,
        fullName: Option[String],
        position: Option[Position],
        tpe: ??
    ) extends Enclosure

    /** An enclosing `class`/`trait`.
      *
      * [[members]] lists the callable methods/values of the enclosing type. [[thisRef]] is a `this` reference for the
      * enclosing instance, present only for the IMMEDIATELY-enclosing class (a sound `this` for an OUTER enclosing
      * class cannot be materialized cross-platform, so it is [[None]] there).
      *
      * @since 0.4.0
      */
    case class Class(
        name: String,
        fullName: Option[String],
        position: Option[Position],
        tpe: ??,
        members: List[CakeMethod],
        thisRef: Option[Expr_??]
    ) extends Enclosure {

      /** The members declared in this class without a type ascription whose types are not inferred yet (only on Scala
        * 2), see [[Enclosure.UninferredMember]].
        *
        * @since 0.4.6
        */
      lazy val uninferredMembers: List[Enclosure.UninferredMember] = Environment.uninferredMembersOf(this)
    }

    /** An enclosing `object`/module.
      *
      * Because an object has a stable path, [[members]] are always callable via [[thisRef]] (the module reference).
      *
      * @since 0.4.0
      */
    case class Object(
        name: String,
        fullName: Option[String],
        position: Option[Position],
        tpe: ??,
        members: List[CakeMethod],
        thisRef: Expr_??
    ) extends Enclosure {

      /** The members declared in this object without a type ascription whose types are not inferred yet (only on Scala
        * 2), see [[Enclosure.UninferredMember]].
        *
        * @since 0.4.6
        */
      lazy val uninferredMembers: List[Enclosure.UninferredMember] = Environment.uninferredMembersOf(this)
    }

    /** An enclosing `package`. Terminal element of the chain (the root package). Has no type. */
    case class Package(
        name: String,
        fullName: Option[String],
        position: Option[Position]
    ) extends Enclosure

    /** A local `val` declared inside an enclosing [[Enclosure.Method]] body, BEFORE the macro call, with a reference
      * expression ([[ref]]) so it can be used as a constructor argument (the macwire use case).
      *
      * '''Platform asymmetry''': discovered only on Scala 2 today. On Scala 3 the enclosing method's body is not
      * available during its own macro expansion (`DefDef.rhs` is `None`), so [[Enclosure.Method.localValues]] is empty.
      * See [[Enclosure.Method]].
      *
      * @since 0.4.0
      */
    final case class LocalValue(name: String, tpe: ??, ref: Expr_??)

    /** A member of an enclosing class/object declared without a type ascription, whose type the compiler has not
      * inferred yet, see [[Enclosure.Class.uninferredMembers]] / [[Enclosure.Object.uninferredMembers]].
      *
      * Inferring the type of such a member means typing its right-hand side, which expands the macros there. For the
      * members wired from each other (e.g. `lazy val a = wire[A]; lazy val b = wire[B]` where `B` takes an `A`), it is
      * a cycle: typing `a` expands `wire[A]`, and if it reads the type of `b` (e.g. its `knownReturning`), typing `b`
      * expands `wire[B]` while the type of `a` is not known, and `a` cannot be used. [[unexpandedType]] lets a macro
      * decide whether it needs a member without inferring its type.
      *
      * Only on Scala 2: on Scala 3 a (non-transparent) inline macro is expanded after the types of all members have
      * been inferred (from the signatures of the methods their right-hand sides call), so there are no such members.
      *
      * @param name
      *   the name of the member, the same as the `name` of the member among [[Enclosure.Class.members]]
      * @param position
      *   the position of the member's definition
      * @param isBeingTyped
      *   whether the compiler is typing the member's right-hand side right now: it holds this macro call, or a macro
      *   call whose expansion (indirectly) led to this one. Such a member is not among `members`, and a reference to it
      *   cannot be typed (it is a cyclic reference). A member which is not being typed is among `members` (listing it
      *   infers nothing; the parameters of a def are taken from its definition and have no default values until its
      *   type is inferred), and reading its type (or calling it) makes the compiler infer it, expanding the macros in
      *   its right-hand side.
      *
      * @since 0.4.6
      */
    final class UninferredMember private[hearth] (
        val name: String,
        val position: Option[Position],
        val isBeingTyped: Boolean,
        computeUnexpandedType: () => Option[??]
    ) {

      /** The type of the member's right-hand side typed with macros disabled: a macro call has the result type of the
        * macro method's signature, e.g. `A` for `wire[A]` when `def wire[T]: T = macro ...`.
        *
        * The right-hand side of a def is typed with the def's parameters in scope, and a def with parameters has the
        * type of its result (not a method type).
        *
        * Computed (once) on the first access. The members referred to by the right-hand side have their types inferred
        * as usual. `None` when the right-hand side cannot be typed this way, e.g. when it refers to a member being
        * typed or to a type parameter of a method.
        */
      lazy val unexpandedType: Option[??] = computeUnexpandedType()

      override def toString: String = s"UninferredMember($name, isBeingTyped = $isBeingTyped)"
    }

    /** A value parameter of the immediately-enclosing method, see [[EnvironmentModule.enclosingMethodParameters]].
      *
      * @param tpe
      *   the parameter's type as seen from the method body: a by-name `=> A` is `A` (see [[isByName]]) and a vararg
      *   `A*` is `scala.collection.immutable.Seq[A]`
      * @param ref
      *   a reference to the parameter, usable in generated code (it evaluates a by-name parameter)
      * @param isImplicit
      *   whether the parameter belongs to an `implicit` (Scala 2/3) or `using` (Scala 3) clause
      *
      * @since 0.4.4
      */
    final case class Parameter(name: String, tpe: ??, ref: Expr_??, isImplicit: Boolean, isByName: Boolean)
  }

  /** The chain of lexical enclosures (scopes) surrounding the current macro-expansion point, from the INNERMOST
    * (closest to the expansion) OUTWARDS to the root package.
    *
    * There is always at least one element (the root package), so the result is a [[hearth.fp.data.NonEmptyVector]].
    *
    * Synthetic/compiler-internal owners (macro-expansion wrappers, `$anonfun`, the synthetic `<root>`/`<empty>` package
    * wrappers, etc.) are filtered out so that the user-visible chain is clean and identical on Scala 2 and Scala 3.
    *
    * See [[Enclosure]] for the variants and a macwire-style member-calling example.
    *
    * @since 0.4.0
    */
  def enclosingScope: NonEmptyVector[Enclosure]
}
