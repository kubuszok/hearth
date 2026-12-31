package hearth

import hearth.fp.effect.*
import scala.reflect.{classTag, ClassTag}

trait MIOIntegrations { this: MacroTypedCommons & MacroUntypedCommons =>

  implicit final class MioExprOps[A](private val io: MIO[Expr[A]]) {

    /** Expand the final result of the MIO, or fail with a message.
      *
      * ==Contract: call once, at the top level==
      *
      * `runToExprOrFail` is the '''single entry point''' ("`main`") that runs an `MIO` program for a macro expansion:
      * it installs the global timeout ([[Environment.withMioTimeout]]), configures benchmarking / flame-graph capture,
      * aggregates errors, threads the run's internal state, and renders the [[Log]] journal to the compiler reporters.
      * It must therefore be called '''exactly once''', at the top level of the expansion — it is deliberately '''not'''
      * re-entrant, and calling it again inside a run of the same expansion throws a [[HearthAssertionError]].
      *
      * A run of ANOTHER expansion, that the compiler starts while this one is running, is not a nested call: e.g.
      * summoning an implicit whose macro also calls `runToExprOrFail`, or (on Scala 2) the compiler typing a `val` with
      * an inferred type to answer `knownDirectSubclasses`. That run gets its own timeout, benchmarking and logs, and
      * the time it takes does not count towards this run's timeout.
      *
      * To compose a derivation that itself yields an `MIO` (the usual "derive a nested instance" case), stay inside the
      * one program: `flatMap` the inner `MIO` (or extract it with [[fp.DirectStyle]] / [[fp.effect.MIO.scoped]]), use
      * its value, and re-wrap the result in `MIO` — do not start a nested `runToExprOrFail`. [[fp.effect.MIO.unsafe]]'s
      * `runSync` and friends are internal escape hatches that set up no global state and thread no nested state; use
      * them at your own risk and never nested. Violating this is an API misuse, not a bug.
      *
      * ==Stack overflow==
      *
      * A `StackOverflowError` thrown during the run (e.g. by a very deep recursive derivation) fails the expansion with
      * a compilation error instead of crashing the compiler. `renderFailure` receives an empty log (the logs are lost
      * with the overflowed stack) and a `StackOverflowError` whose message names the macro, says that this is a
      * limitation of the Scala compiler, and suggests a larger stack for the compiler's JVM (`-Xss8m`, per build tool
      * in the FAQ); the original error is its cause.
      *
      * @see
      *   [[Environment.withMioTimeout]] for the single, global timeout this installs
      * @see
      *   [[fp.effect.MIO.unsafe]] for the internal, own-risk escape hatch that sets up none of the above
      * @see
      *   the "Running `MIO`" section of https://scala-hearth.readthedocs.io/en/stable/micro-fp/#running-mio
      *
      * @since 0.3.0
      *
      * @param macroName
      *   name of the macro that is being expanded, it will be used as the top scope of the logs tree
      * @param infoRendering
      *   how to render info logs, if [[DontRender]] is used, info logs will not be rendered
      * @param warnRendering
      *   how to render warn logs, if [[DontRender]] is used, warn logs will not be rendered
      * @param errorRendering
      *   how to render error logs, if [[DontRender]] is used, error logs will not be rendered
      * @param failOnErrorLog
      *   whether to fail if there are error logs, if true, the macro expansion will fail if there is any error log
      * @param timeout
      *   maximum time allowed for the MIO computation before it is terminated with a timeout error; defaults to 10
      *   seconds (2 seconds before Hearth 0.4.8). It is a guard against a looping derivation, not a performance budget:
      *   the time a large type legitimately takes on a loaded machine has to fit in it, so a library may still raise it
      *   (e.g. with its own `-Xmacro-settings` key)
      * @param renderFailure
      *   if macro expansion failed and there are both errors logs and exceptions, this function will be called to
      *   render the error message
      * @return
      *   the final expression OR fails the macro expansion with the error message
      */
    /** Starts running this `MIO` program as the whole macro expansion (its "`main`"): configure the run with steps,
      * then run it with [[Environment.MioExprRun.orFail]].
      *
      * {{{
      * derive[A].runToExpr("MyMacro").orFail(renderFailure)
      * derive[A].runToExpr("MyMacro").renderingInfo(RenderFrom(Log.Level.Info)).withTimeout(30.seconds).orFail(renderFailure)
      * derive[A].runToExpr("MyMacro").using(settingsBuiltOnceByTheLibrary).orFail(renderFailure)
      * }}}
      *
      * Call it exactly once per expansion, at the top level; the contract, the timeout and the stack-overflow handling
      * are described on `runToExprOrFail`.
      *
      * @since 0.5.0
      *
      * @param macroName
      *   name of the macro that is being expanded, it will be used as the top scope of the logs tree
      */
    def runToExpr(macroName: String): Environment.MioExprRun[A] =
      new Environment.MioExprRun[A](io, macroName, MioRunSettings.default)

    @deprecated("use io.runToExpr(macroName).<settings>.orFail(renderFailure)", "0.5.0")
    def runToExprOrFail(
        macroName: String,
        infoRendering: LogRendering = DontRender,
        warnRendering: LogRendering = RenderFrom(Log.Level.Warn),
        errorRendering: LogRendering = RenderFrom(Log.Level.Error),
        failOnErrorLog: Boolean = false,
        timeout: scala.concurrent.duration.FiniteDuration =
          scala.concurrent.duration.FiniteDuration(10, java.util.concurrent.TimeUnit.SECONDS)
    )(
        renderFailure: (String, fp.data.NonEmptyVector[Throwable]) => String
    ): Expr[A] = Environment.handleMioTerminationException(fp.effect.MIO.runOwnedBy(Environment) {
      Environment.configureMioBenchmarking()
      // When nothing will ever be rendered (all knobs DontRender, no error-failing, no benchmarking/flame graph),
      // the whole log tree is discarded — so skip building it and make logging a no-op to save allocations.
      val loggingFullyDiscarded =
        infoRendering == DontRender && warnRendering == DontRender && errorRendering == DontRender &&
          !failOnErrorLog && !fp.effect.MIO.benchmarkScopes
      val outcome =
        try
          Environment.withMioTimeout(timeout) {
            if (loggingFullyDiscarded) Environment.withMioLoggingDisabled(io.unsafe.runSync)
            else io.unsafe.runSync
          }
        catch {
          // Fatal, so MIO does not turn it into a failure, and the run's state (with the logs) is gone with the stack.
          case overflow: StackOverflowError =>
            val explained = new StackOverflowError(
              s"Macro '$macroName' failed with a StackOverflowError: recursion during the macro expansion exhausted " +
                "the stack of the compiler's thread. This is a limitation of the Scala compiler, usually solved by a " +
                "larger stack for the JVM running the compiler, e.g. -Xss8m, see " +
                "https://scala-hearth.readthedocs.io/en/stable/faq/#how-to-fix-a-macro-failing-with-stackoverflowerror " +
                "(logs are not available, they were lost with the stack)."
            )
            explained.initCause(overflow)
            val msg = renderFailure("", fp.data.NonEmptyVector.one[Throwable](explained))
            Environment.reportErrorAndAbort(if (msg.nonEmpty) msg else explained.getMessage)
        }
      outcome match {
        case Right((state, result)) =>
          val flameGraphError = writeFlameGraphIfConfigured(macroName, state)
          result match {
            case Right(expr) =>
              state.logs
                .render(macroName, infoRendering)
                .filter(_.length - 2 > macroName.length)
                .foreach(Environment.reportInfo)
              val warnMsg = (
                state.logs.render(macroName, warnRendering).filter(_.length - 2 > macroName.length),
                flameGraphError
              ) match {
                case (Some(warn), Some(fgErr)) => Some(s"$warn\n$fgErr")
                case (warn, fgErr)             => warn.orElse(fgErr)
              }
              warnMsg.foreach(Environment.reportWarn)
              state.logs
                .render(macroName, errorRendering)
                .filter(_.length - 2 > macroName.length && failOnErrorLog)
                .foreach(Environment.reportErrorAndAbort)
              expr
            case Left(errors) =>
              def infoLogs = state.logs.render(macroName, infoRendering)
              def warnLogs = state.logs.render(macroName, warnRendering)
              def errorLogs = state.logs.render(macroName, errorRendering)

              val logs = infoLogs.orElse(warnLogs).orElse(errorLogs).filter(_.trim.contains('\n'))
              val msg = logs.map(renderFailure(_, errors)).getOrElse(renderFailure("", errors))

              def fallbackMessage =
                errors
                  .map(e => e.getMessage.split("\n").map("  " + _).mkString("\n"))
                  .mkString("Macro failed with NonEmptyVector(\n", ",\n", "\n)")

              Environment.reportErrorAndAbort(if (msg.nonEmpty) msg else fallbackMessage)
          }
        case Left(timeoutEx) =>
          val flameGraphError = writeFlameGraphIfConfigured(macroName, timeoutEx.capturedState)
          val renderedLogs = timeoutEx.capturedState.logs
            .render(macroName, warnRendering)
            .filter(_.trim.contains('\n'))
          val timeoutMsg = s"Macro '$macroName' timed out after ${timeout.toMillis}ms"
          val fullMsg = Vector(Some(timeoutMsg), renderedLogs, flameGraphError).flatten.mkString("\n")
          Environment.reportErrorAndAbort(fullMsg)
      }
    })
  }

  private def writeFlameGraphIfConfigured(macroName: String, state: fp.effect.MState): Option[String] =
    if (fp.effect.MIO.benchmarkScopes && fp.effect.MIO.macroStartTimestamp != fp.effect.Log.Timestamp.empty)
      Environment.mioBenchmarkFlameGraphDir.flatMap { dir =>
        val pos = Environment.currentPosition
        val fileName = Position.fileName(pos).getOrElse("unknown")
        val strippedName = macroName.replaceAll("\u001b\\[[0-9;]*m", "")
        val sanitized = s"${fileName}_${pos.line}_${pos.column}_${strippedName.replaceAll("[^a-zA-Z0-9._-]", "_")}"
        val truncated = if (sanitized.length > 200) sanitized.take(200) else sanitized
        val path = java.nio.file.Paths.get(dir).resolve(s"$truncated.speedscope.json")

        try {
          java.nio.file.Files.createDirectories(path.getParent)
          // Write directly to file via streaming to avoid holding the entire JSON in memory
          val writer = java.nio.file.Files.newBufferedWriter(path, java.nio.charset.StandardCharsets.UTF_8)
          try {
            val written =
              fp.effect.FlameGraph.renderSpeedscopeTo(
                writer,
                strippedName,
                state.logs,
                fp.effect.MIO.macroStartTimestamp
              )
            writer.flush()
            if (!written) {
              java.nio.file.Files.deleteIfExists(path): Unit
            }
            None
          } finally writer.close()
        } catch {
          case e: java.io.IOException =>
            Some(s"Failed to write flame graph to $path: ${e.getMessage}")
        }
      }
    else None

  private def failBuildCachedWith(key: String): Nothing = throw HearthRequirementError(
    s"buildCachedWith('$key'): key+signature already built. " +
      "This is likely a mistake — check the cache before building (e.g. use get* methods to verify the key is not already present).",
    hearthVersion = HearthVersion.byHearthLibrary,
    scalaVersion = Environment.currentScalaVersion,
    platform = Environment.currentPlatform,
    jdkVersion = Environment.currentJDKVersion
  )

  implicit final class MLocalCacheOps(private val cache: MLocal[ValDefsCache]) {

    /** Declares `key` in the cache before its body is built, so recursive references from a later `buildCachedWith`
      * resolve to the declaration instead of looping.
      *
      * Pairs with `buildCachedWith` (which forward-declares internally): use this directly when you need the
      * declaration visible before you start building the body.
      *
      * @see
      *   `buildCachedWith` for the combined declare-then-build operation
      *
      * @since 0.3.0
      *
      * @param key
      *   cache key (identifies the val being declared)
      * @param builder
      *   the [[ValDefBuilder]] describing the val's signature
      */
    def forwardDeclare[Signature, Returned, Value](
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): MIO[Unit] = for {
      cache1 <- cache.get
      cache2 = builder.forwardDeclare(cache1, key)
      _ <- cache.set(cache2)
    } yield ()

    /** Builds a cached `ValDef` for `key`, forward-declaring it first so recursive calls from `f` resolve to the
      * declaration, then building on the cache as refreshed by `f`'s side effects.
      *
      * The forward-declare-then-rebuild ordering matters: `f` is called eagerly and may add its own cache entries (e.g.
      * via nested helper calls); the val is then built on the freshly re-read cache so those entries are not lost.
      *
      * '''Throws''' [[HearthRequirementError]] if `key` was already built — callers must check first with one of the
      * `getNAry` methods (e.g. [[get0Ary]]) before building.
      *
      * @see
      *   `forwardDeclare` for the forward-declaration step done here internally
      *
      * @since 0.3.0
      *
      * @param key
      *   cache key (identifies the val being built)
      * @param builder
      *   the [[ValDefBuilder]] describing the val's signature
      * @param f
      *   produces the val's body expression from the builder's value; may itself add cache entries as a side effect
      */
    def buildCachedWith[Signature, Returned, Value](
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    )(f: Value => Expr[Returned]): MIO[Unit] = for {
      cache1 <- cache.get
      _ <-
        if (builder.isBuilt(cache1, key))
          MIO(failBuildCachedWith(key))
        else
          for {
            // Forward-declared first, so that recursive calls from f see the declaration.
            _ <- cache.set(builder.forwardDeclare(cache1, key))
            // f runs eagerly and may add its own cache entries as MLocal side effects (e.g. nested helper() calls via
            // runSafe; DirectStyle's state sync makes them visible to the run loop)...
            mapped <- MIO(ValDefBuilder.traverse[Signature, Returned].map(builder)(f))
            // ...so we build on a freshly read cache: the `cache1` snapshot would overwrite those entries.
            cache2 <- cache.get
            _ <- cache.set(mapped.buildCached(cache2, key))
          } yield ()
    } yield ()

    def buildCached[Signature, Returned](
        key: String,
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): MIO[Unit] = buildCachedWith(key, builder)(identity)

    /** Declares the implicit `def` stored under `key` before it is built, see `ValDefBuilder.ImplicitDefBuilder`.
      *
      * @since 0.4.8
      */
    def forwardDeclare(key: String, builder: ValDefBuilder.ImplicitDefBuilder): MIO[Unit] = for {
      cache1 <- cache.get
      _ <- cache.set(builder.forwardDeclare(cache1, key))
    } yield ()

    /** Builds the implicit `def` stored under `key` with `body`, forward-declaring it first, see
      * `ValDefBuilder.ImplicitDefBuilder`.
      *
      * '''Fails''' with a [[HearthRequirementError]] if `key` was already built - check `builder.isBuilt` first.
      *
      * @since 0.4.8
      */
    def buildCachedWith(key: String, builder: ValDefBuilder.ImplicitDefBuilder)(
        body: ValDefBuilder.ImplicitDefContext => Expr_??
    ): MIO[Unit] = for {
      cache1 <- cache.get
      _ <-
        if (builder.isBuilt(cache1, key)) MIO(failBuildCachedWith(key))
        else
          for {
            _ <- cache.set(builder.forwardDeclare(cache1, key))
            cache2 <- cache.get
            cache3 <- MIO(builder.buildCachedWith(cache2, key)(body))
            _ <- cache.set(cache3)
          } yield ()
    } yield ()

    // format: off
    def get0Ary[Returned: Type](key: String): MIO[Option[Expr[Returned]]] =
      cache.get.map(_.get0Ary(key))
    def get1Ary[A: Type, Returned: Type](key: String): MIO[Option[Expr[A] => Expr[Returned]]] =
      cache.get.map(_.get1Ary(key))
    def get2Ary[A: Type, B: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B]) => Expr[Returned]]] =
      cache.get.map(_.get2Ary(key))
    def get3Ary[A: Type, B: Type, C: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]]] =
      cache.get.map(_.get3Ary(key))
    def get4Ary[A: Type, B: Type, C: Type, D: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]]] =
      cache.get.map(_.get4Ary(key))
    def get5Ary[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]]] =
      cache.get.map(_.get5Ary(key))
    def get6Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]]] =
      cache.get.map(_.get6Ary(key))
    def get7Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]]] =
      cache.get.map(_.get7Ary(key))
    def get8Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]]] =
      cache.get.map(_.get8Ary(key))
    def get9Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]]] =
      cache.get.map(_.get9Ary(key))
    def get10Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]]] =
      cache.get.map(_.get10Ary(key))
    def get11Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]]] =
      cache.get.map(_.get11Ary(key))
    def get12Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]]] =
      cache.get.map(_.get12Ary(key))
    def get13Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]]] =
      cache.get.map(_.get13Ary(key))
    def get14Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]]] =
      cache.get.map(_.get14Ary(key))
    def get15Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]]] =
      cache.get.map(_.get15Ary(key))
    def get16Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]]] =
      cache.get.map(_.get16Ary(key))
    def get17Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]]] =
      cache.get.map(_.get17Ary(key))
    def get18Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]]] =
      cache.get.map(_.get18Ary(key))
    def get19Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]]] =
      cache.get.map(_.get19Ary(key))
    def get20Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]]] =
      cache.get.map(_.get20Ary(key))
    def get21Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]]] =
      cache.get.map(_.get21Ary(key))
    def get22Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](key: String): MIO[Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]]] =
      cache.get.map(_.get22Ary(key))
    // format: on
  }

  implicit final class ExtensionLoadingResultMioOps[Extension: ClassTag](result: => ExtensionLoadingResult[Extension]) {

    /** Lazyly evaluate the result of the extension loading, and return a MIO that will log the result.
      *
      * @since 0.3.0
      *
      * @param allowFailures
      *   whether to allow failures, if true, the MIO will return the loaded extensions even if some extensions failed
      *   to load
      * @return
      *   a MIO that will log the result of the extension loading
      */
    @deprecated("use Environment.macroExtensions[Extension].allowingFailures(allowFailures).loadAsMIO", "0.5.0")
    def toMIO(allowFailures: Boolean = false): MIO[ExtensionLoadingResult.Loaded[Extension]] = MIO(result).flatMap {
      case ExtensionLoadingResult.AllLoaded(loadedExtensions) =>
        MIO
          .pure(loadedExtensions)
          .attemptFlatTap(_ =>
            Log.info(
              s"""${classTag[Extension].runtimeClass.getName} - Successfully loaded ${loadedExtensions.size} extensions:
                 |${loadedExtensions.map(ex => "  - " + ex.getClass.getName).mkString("\n")}""".stripMargin
            )
          )
      case ExtensionLoadingResult.SomeFailed(loadedExtensions, errors) =>
        if (allowFailures)
          MIO
            .pure(loadedExtensions)
            .attemptFlatTap(_ =>
              Log.info(
                s"""${classTag[
                    Extension
                  ].runtimeClass.getName} - Successfully loaded ${loadedExtensions.size} extensions:
                   |${loadedExtensions.map(e => s"  - ${e.getClass.getName}").mkString("\n")}
                   |Failed to load ${errors.size} extensions:
                   |${errors.toNonEmptyVector
                    .map { case (e, t) => s"  - ${e.getClass.getName}: ${t.getMessage}" }
                    .mkString("\n")}
                   |but failures were allowed""".stripMargin
              )
            )
        else
          MIO
            .fail(errors.toNonEmptyVector.map(_._2))
            .attemptFlatTap(_ =>
              Log.error(
                s"""${classTag[Extension].runtimeClass.getName} - Failed to load ${errors.size} extensions:
                   |${errors.toNonEmptyVector
                    .map { case (e, t) => s"  - ${e.getClass.getName}: ${t.getMessage}" }
                    .mkString("\n")}
                   |Successfully loaded ${loadedExtensions.size} extensions:
                   |${loadedExtensions.map(ex => s"  - ${ex.getClass.getName}").mkString("\n")}
                   |but failures were not allowed""".stripMargin
              )
            )
      case ExtensionLoadingResult.LoaderFailed(error) =>
        MIO
          .fail(error)
          .attemptFlatTap(_ =>
            Log.error(
              s"""${classTag[Extension].runtimeClass.getName} - Failed to load extensions:
                 |${error.getMessage}""".stripMargin
            )
          )
    }
  }
}
