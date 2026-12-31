package hearth
package typed

import hearth.fp.data.{NonEmptyList, NonEmptyVector}
import hearth.fp.syntax.*

import scala.collection.immutable.ListMap
import scala.language.implicitConversions

trait Exprs extends ExprsCrossQuotes with ExprsCompat { this: MacroCommons =>

  /** Platform-specific untyped type representation (`c.Expr[A]` in 2, `scala.quoted.Expr[A]` in 3).
    *
    * Typed [[Expr]] and [[UntypedExpr]] exist because some macro operations do not require the full knowledge about the
    * type (because they operate on Symbols, and we would have to convert from the typed representation to Symbols to
    * use them), and some require the full knowledge about the type (because e.g. type parameters from the class have to
    * be applied to its methods and their arguments/returned values).
    *
    * The implementation will use the right underlying representation to perform the operations, and where possible
    * convert between typed and untyped representations, but the distinction would be useful in cases where some
    * operations are available to only one of them. Then the user could convert between them in the context where the
    * missing information is available.
    *
    * Note that existential type [[Expr_??]], is not an [[UntypedExpr]] - it's a typed representation, where the macro
    * during **its execution** would know the exact type BUT it's inconvenient for us to use generics to represent that
    * exact type during compilation of the macro itself (not its expansion).
    *
    * @since 0.1.0
    */
  type Expr[A]

  val Expr: ExprModule
  trait ExprModule extends ExprCrossQuotes with ExprCompat { this: Expr.type =>

    /** Lifts a value into its [[Expr]] using the given [[ExprCodec]]: `Expr(value)` is exactly
      * `ExprCodec[A].toExpr(value)`.
      *
      * '''Pitfall:''' for enum / constant values, cross-quotes may reify a constant by its simple name, which can
      * resolve to the wrong symbol in the expansion scope; reference such values through a fully-qualified path or a
      * companion method to stay safe.
      *
      * @see
      *   [[unapply]] for the inverse (unlift), and https://scala-hearth.readthedocs.io/en/stable/cross-quotes/
      *
      * @since 0.1.0
      *
      * @param value
      *   the value to lift into an expression
      * @return
      *   an `Expr` reproducing `value` at the splice site
      */
    final def apply[A: ExprCodec](value: A): Expr[A] = ExprCodec[A].toExpr(value)

    /** Unlifts a constant [[Expr]] back to its value via the given [[ExprCodec]], enabling `case Expr(v) => ...` in a
      * pattern match; yields `None` when `expr` is not a compile-time constant.
      *
      * @see
      *   [[apply]] for the inverse (lift)
      *
      * @since 0.1.0
      *
      * @param expr
      *   the expression to unlift
      * @return
      *   `Some(value)` if `expr` is a compile-time constant, else `None`
      */
    final def unapply[A: ExprCodec](expr: Expr[A]): Option[A] = ExprCodec[A].fromExpr(expr)

    /** Uncolored source-like rendering; this is the correct key for comparing/sorting/asserting on expressions — do not
      * regex-strip ANSI escapes off [[prettyPrint]].
      *
      * Renders `expr` as compilable-looking source code without any ANSI color codes. Because the output is stable and
      * free of escape sequences, it is the value you should use as a map key, in a `Set`, when sorting, or in test
      * assertions. Its colored sibling [[prettyPrint]] is for human display only.
      *
      * Unlike the `Method`/`Type` renderers, the Expr-side printers take no `SyntaxHighlight` parameter — the
      * colored/uncolored choice IS the `plain` vs `pretty` method name. For the raw compiler-tree structure (rather
      * than source-like code) use [[plainAST]].
      *
      * @see
      *   [[prettyPrint]] for the colored, human-display variant
      * @see
      *   [[plainAST]] for the uncolored raw-AST (tree structure) variant
      * @see
      *   [[TypeModule.plainPrint]] for the analogous Type-side renderer
      * @see
      *   https://scala-hearth.readthedocs.io/en/stable/better-printers/
      *
      * @since 0.1.0
      *
      * @param expr
      *   the expression to render
      * @return
      *   uncolored, source-like rendering of `expr`
      */
    @deprecated("use Expr.print(expr, PrintOptions.plain)", "0.5.0")
    def plainPrint[A](expr: Expr[A]): String

    /** ANSI-colored, source-like rendering for human display only (compiler messages, logs); use [[plainPrint]] for
      * comparing, sorting or asserting on expressions.
      *
      * Same source-like rendering as [[plainPrint]] but with ANSI syntax highlighting. Never regex-strip the color
      * codes off this to recover a comparison key — call [[plainPrint]] instead.
      *
      * @see
      *   [[plainPrint]] for the uncolored compare/sort key
      * @see
      *   [[prettyAST]] for the colored raw-AST (tree structure) variant
      * @see
      *   [[TypeModule.prettyPrint]] for the analogous Type-side renderer
      *
      * @since 0.1.0
      *
      * @param expr
      *   the expression to render
      * @return
      *   colored, source-like rendering of `expr`
      */
    @deprecated("use Expr.print(expr, PrintOptions.pretty)", "0.5.0")
    def prettyPrint[A](expr: Expr[A]): String

    /** Uncolored dump of the raw compiler AST (tree structure, not source-like code) — for debugging tree shape; see
      * [[plainPrint]] for source rendering.
      *
      * @since 0.1.0
      *
      * @param expr
      *   the expression whose tree structure to render
      * @return
      *   uncolored dump of the underlying compiler AST
      */
    @deprecated("use Expr.printAST(expr, PrintOptions.plain)", "0.5.0")
    def plainAST[A](expr: Expr[A]): String

    /** ANSI-colored dump of the raw compiler AST (tree structure, not source-like code) — for debugging tree shape; see
      * [[prettyPrint]] for source rendering. Use [[plainAST]] for a comparison-safe (uncolored) variant.
      *
      * @since 0.1.0
      *
      * @param expr
      *   the expression whose tree structure to render
      * @return
      *   colored dump of the underlying compiler AST
      */
    @deprecated("use Expr.printAST(expr, PrintOptions.pretty)", "0.5.0")
    def prettyAST[A](expr: Expr[A]): String

    /** Renders `expr` as source-like code, as `options` say: with [[PrintOptions.plain]] for comparing and asserting,
      * with [[PrintOptions.pretty]] (ANSI colors) for logs and compiler messages.
      *
      * @see
      *   https://scala-hearth.readthedocs.io/en/stable/better-printers/
      *
      * @since 0.5.0
      */
    final def print[A](expr: Expr[A], options: PrintOptions): String =
      if (options.shortTypeNames) ???
      else if (options.highlighted) prettyPrint(expr)
      else plainPrint(expr)

    /** Renders the compiler's tree of `expr` (its structure, not source-like code), as `options` say - for debugging
      * the shape of a tree.
      *
      * @since 0.5.0
      */
    final def printAST[A](expr: Expr[A], options: PrintOptions): String =
      if (options.shortTypeNames) ???
      else if (options.highlighted) prettyAST(expr)
      else plainAST(expr)

    /** Summons an implicit / given of type `A` at the macro-expansion point, returning a [[SummoningResult]] that
      * distinguishes found / ambiguous / diverging / not-found outcomes without ever throwing.
      *
      * On Scala 2 a diverging search is reported as [[SummoningResult.NotFound]]: the compiler's silent implicit search
      * returns the same empty result for both, so only Scala 3 reports [[SummoningResult.Diverging]].
      *
      * @see
      *   [[SummoningResult]] for projecting the outcome
      * @see
      *   [[summonImplicitIgnoring]] to exclude specific implicit definitions from the search
      *
      * @since 0.1.0
      *
      * @return
      *   a [[SummoningResult]] carrying the found `Expr[A]` or the reason none was produced
      */
    def summonImplicit[A: Type]: SummoningResult[A]

    /** Like [[summonImplicit]] but excludes the given implicit definitions from the search — e.g. so a macro does not
      * summon the very instance it is currently deriving.
      *
      * The compilers exclude them only as the candidate for `A` itself, not in the searches for the implicit parameters
      * of a candidate (`Encoder[Item]` needed by `Page.enc[A](implicit a: Encoder[A]): Encoder[Page[A]]`):
      *   - on Scala 2 (since Hearth 0.4.6) an excluded implicit that is imported or defined locally at the expansion
      *     site is excluded from those searches too, because the search runs in a scope where its name is bound to
      *     something else. One found in an implicit scope (a companion object) is still a candidate there
      *   - on Scala 3 an excluded implicit is still a candidate there. A macro excluding itself, imported as an
      *     auto-derivation, can then be expanded again for a dependency of a user's instance
      *
      * @since 0.1.0
      *
      * @param excluded
      *   implicit definitions (as [[UntypedMethod]]s) to omit from the implicit search
      * @return
      *   a [[SummoningResult]] as in [[summonImplicit]]
      */
    def summonImplicitIgnoring[A: Type](excluded: UntypedMethod*): SummoningResult[A]

    def summonImplicitByType(tpe: UntypedType): Option[UntypedExpr]

    /** Summons an implicit / given of type `A` as if implicit values of the types `givens` were defined locally - e.g.
      * a user's `implicit def enc[A](implicit a: Encoder[A]): Encoder[Page[A]]` found for `Encoder[Page[Item]]` only
      * because the macro offers an `Encoder[Item]` that it would derive itself.
      *
      * The values of the givens are not needed for the search: the result tells which of the givens the found instance
      * uses ([[ImplicitWithGivens.usedGivens]]), so the macro can build (e.g. derive) only those, and then build the
      * instance with them ([[ImplicitWithGivens.build]]). The built expression is a block that defines the used givens
      * as local implicit values and summons `A` again - `{ implicit val g: Encoder[Item] = ...;
      * implicitly[Encoder[Page[Item]]] }` on Scala 2,
      * `{ given Encoder[Item] = ...; summonInline[Encoder[Page[Item]]] }` on Scala 3 - so the instance is resolved
      * again where the expression ends up. That second search does not ignore `excluded` (except for the hiding of
      * imported and local excluded implicits on Scala 2, described below).
      *
      * Use it when [[summonImplicit]] / [[summonImplicitIgnoring]] found nothing: an instance that needs none of the
      * givens is reported with empty [[ImplicitWithGivens.usedGivens]] on Scala 2, while on Scala 3 it may not be
      * found.
      *
      * Platform differences:
      *   - on Scala 3 a macro cannot add givens to the context of an implicit search, so `A` is searched with each type
      *     `B` of a given `F[B]` replaced with `B & Marker`, whose companion provides the `F[B & Marker]` placeholder.
      *     Hence on Scala 3 each given has to be a type constructor applied to a single type (`F[B]`), and it can only
      *     be used by an instance whose type mentions `B` (`Encoder[Page[Item]]` or `Encoder[List[Page[Item]]]` for an
      *     `Encoder[Item]`)
      *   - on Scala 2 a block defining the givens with placeholders (`null.asInstanceOf[...]`) is type-checked at the
      *     expansion site, so any givens are allowed; `excluded` is honoured by rejecting a found instance that refers
      *     to them (rather than by searching for another candidate). An excluded implicit imported or defined locally
      *     at the expansion site is hidden from the whole search by binding its name to a value that is not implicit
      *     (`{ val derived: Unit = (); ...; implicitly[A] }`), also in the built block, so a dependency of the found
      *     instance uses the given rather than that implicit
      *   - on Scala 3 a non-empty `excluded` requires Scala 3.7.0+, as [[summonImplicitIgnoring]] does, and it is
      *     honoured only for the candidate of `A` itself: an excluded implicit imported at the expansion site can still
      *     be used for a dependency, even instead of a given
      *
      * {{{
      * Expr.summonImplicitWith[Encoder[Page[Item]]](List(Type.of[Encoder[Item]].as_??)) match {
      *   case Right(found)  => found.build(found.usedGivens.map(_ => deriveItemEncoder.as_??))
      *   case Left(failure) => ... // failure.reason, failure.isCandidateMacroFailure
      * }
      * }}}
      *
      * @since 0.4.6
      *
      * @param givens
      *   the types of the implicit values to search with
      * @param excluded
      *   implicit definitions (as `UntypedMethod`s) to omit from the implicit search
      * @return
      *   the found instance (with the givens it uses), or the failure as [[summonImplicit]] reports it (never
      *   [[SummoningResult.Found]])
      */
    def summonImplicitWith[A: Type](
        givens: Seq[??],
        excluded: UntypedMethod*
    ): Either[SummoningResult[A], ImplicitWithGivens[A]]

    /** Starts a configured implicit search for `A`: the steps of the returned builder say how to search, and one of its
      * terminals (`resolve`, `resolveAsOption`, `resolveAsEither`) runs the search and chooses the shape of the result.
      *
      * {{{
      * // the same as Expr.summonImplicit[A].toOption
      * Expr.summoning[A].resolveAsOption
      * // ignoring the library's own auto-derivation, also in the searches for a candidate's implicit parameters
      * Expr.summoning[A].ignoring(autoDerivation*).resolve
      * // the compilers' own semantics: ignored only as the candidate for A itself
      * Expr.summoning[A].ignoring(autoDerivation*).hidingIgnoredInNestedSearches(false).resolveAsOption
      * // as if an Encoder[Item] was defined locally, see summonImplicitWith
      * Expr.summoning[Encoder[Page[Item]]].ignoring(autoDerivation*).withGivens(Type.of[Encoder[Item]].as_??).resolve
      * // one configuration reused for every summon of a derivation
      * val config = Expr.SummoningConfig.default.withIgnored(autoDerivation*)
      * Expr.summoning[F].using(config).resolveAsOption
      * }}}
      *
      * Nothing is searched until a terminal is called, so a builder whose terminal was forgotten does nothing - and the
      * compilers do not warn about it by default. `-Wnonunit-statement` and `-Wvalue-discard` together report such a
      * discarded builder (on Scala 2 the former is enough, on Scala 3 each catches cases the other misses).
      *
      * For a type known only as an `UntypedType`, take its `as_??` and summon its `Underlying`:
      * `import tpe.as_??.Underlying as T; Expr.summoning[T].resolveAsOption.map(_.asUntyped)`.
      *
      * [[summonImplicit]], [[summonImplicitIgnoring]] and [[summonImplicitWith]] are the simple forms of the same
      * searches.
      *
      * @since 0.4.8
      *
      * @tparam A
      *   the type of the implicit / given to summon
      * @return
      *   a builder searching `A` with the settings of [[SummoningConfig.default]]
      */
    final def summoning[A: Type]: Summoning[A] = new Summoning[A](Type[A], SummoningConfig.default)

    /** Settings of a configured implicit search ([[summoning]]) that do not depend on the searched type, so that one
      * value can be reused by every search of a derivation: pass it to [[Summoning.using]].
      *
      * @since 0.4.8
      */
    final class SummoningConfig private (
        val ignored: List[UntypedMethod],
        val hidingIgnoredInNestedSearches: Boolean
    ) {

      /** Replaces the implicit definitions not to use (see [[Summoning.ignoring]]) with `methods`. */
      def withIgnored(methods: UntypedMethod*): SummoningConfig =
        new SummoningConfig(methods.toList, hidingIgnoredInNestedSearches)

      /** Whether the ignored implicits are also hidden from the searches for a candidate's implicit parameters (see
        * [[Summoning.hidingIgnoredInNestedSearches]]).
        */
      def withHidingIgnoredInNestedSearches(hiding: Boolean): SummoningConfig =
        new SummoningConfig(ignored, hiding)

      // A projection, because a type test on a class nested in the cake cannot check its outer reference on Scala 2.
      override def equals(other: Any): Boolean = other match {
        case that: Exprs#ExprModule#SummoningConfig =>
          ignored == that.ignored && hidingIgnoredInNestedSearches == that.hidingIgnoredInNestedSearches
        case _ => false
      }
      override def hashCode: Int = (ignored, hidingIgnoredInNestedSearches).##
      override def toString: String =
        s"SummoningConfig(ignored = ${ignored.map(_.name).mkString("[", ", ", "]")}, hidingIgnoredInNestedSearches = $hidingIgnoredInNestedSearches)"
    }
    object SummoningConfig {

      /** Ignores nothing, and would hide the ignored implicits from the nested searches (as [[summonImplicitIgnoring]]
        * does).
        */
      val default: SummoningConfig = new SummoningConfig(Nil, hidingIgnoredInNestedSearches = true)
    }

    /** A configured implicit search for `A`, started by [[summoning]]. Immutable: every step returns a new builder, so
      * one can be shared, and nothing is searched until a terminal is called.
      *
      * @since 0.4.8
      */
    final class Summoning[A] private[hearth] (tpe: Type[A], val config: SummoningConfig) {

      /** Adds implicit definitions not to use as the candidate for `A` - e.g. so that a macro does not summon the very
        * instance it is currently deriving. Take them from the untyped listing (`UntypedType.implicitMethods`,
        * `UntypedType.unsortedMethodsNamed`), which is cheaper than the typed one.
        *
        * Needs Scala 2.13.17+ / 3.7.0+ where the macro expands (as [[summonImplicitIgnoring]] does) when it is not
        * empty: the compilers have no API for it before, so on an older one the terminal throws a
        * `HearthRequirementError` naming the API and the version it needs. A macro that has to work there checks
        * `Environment.currentScalaVersion` and searches without `ignoring`.
        */
      def ignoring(methods: UntypedMethod*): Summoning[A] = {
        val ignored = config.ignored ++ methods
        new Summoning[A](tpe, config.withIgnored(ignored*))
      }

      /** Whether an ignored implicit that is imported or defined locally at the expansion site is also hidden from the
        * searches for the implicit parameters of a candidate (`Encoder[Item]` needed by `Page.enc[A](implicit a:
        * Encoder[A]): Encoder[Page[A]]`):
        *   - `true` (the default, what [[summonImplicitIgnoring]] does): on Scala 2 such an implicit is hidden from
        *     those searches as well, so a self-excluding auto-derivation imported by the user is not expanded again for
        *     a dependency
        *   - `false`: the compilers' own semantics - ignored only as the candidate for `A`, so the nested searches can
        *     use it. For a macro that takes part in those searches on purpose, e.g. an imported auto-derivation that
        *     only records what a user's generic instance needs
        *
        * On Scala 3 both give the compiler's semantics: a macro cannot change the scope of the nested searches.
        */
      def hidingIgnoredInNestedSearches(hiding: Boolean): Summoning[A] =
        new Summoning[A](tpe, config.withHidingIgnoredInNestedSearches(hiding))

      /** Takes the settings from a reusable `config`: its ignored implicits are added to the ones of the earlier steps,
        * and its other settings replace theirs.
        */
      def using(config: SummoningConfig): Summoning[A] = {
        val ignored = this.config.ignored ++ config.ignored
        new Summoning[A](tpe, config.withIgnored(ignored*))
      }

      /** Searches `A` as if implicit values of the types `givens` were defined locally - see [[summonImplicitWith]] for
        * how the result is used and for the platform differences.
        */
      def withGivens(givens: Existential[Type]*): SummoningWithGivens[A] =
        new SummoningWithGivens[A](tpe, givens.toList, config)

      /** Runs the search: a [[SummoningResult]] carrying the found `Expr[A]` or the reason none was produced. */
      def resolve: SummoningResult[A] =
        if (config.ignored.isEmpty) summonImplicit[A](using tpe) else summonFor[A](config)(using tpe)

      /** Runs the search: the found `Expr[A]`, if any. */
      def resolveAsOption: Option[Expr[A]] = resolve.toOption

      /** Runs the search: the found `Expr[A]`, or a message saying why none was found (as
        * [[SummoningResult.toEither]]).
        */
      def resolveAsEither: Either[String, Expr[A]] = resolve.toEither

      override def toString: String = s"Expr.summoning[${tpe.plainPrint}] with $config"
    }

    /** A configured implicit search for `A` with extra givens, started by [[Summoning.withGivens]]. Immutable, like
      * [[Summoning]].
      *
      * @since 0.4.8
      */
    final class SummoningWithGivens[A] private[hearth] (
        tpe: Type[A],
        val givens: List[??],
        val config: SummoningConfig
    ) {

      /** As [[Summoning.ignoring]]. */
      def ignoring(methods: UntypedMethod*): SummoningWithGivens[A] = {
        val ignored = config.ignored ++ methods
        new SummoningWithGivens[A](tpe, givens, config.withIgnored(ignored*))
      }

      /** As [[Summoning.hidingIgnoredInNestedSearches]]. On Scala 2 the instance built from the result hides them as
        * well.
        */
      def hidingIgnoredInNestedSearches(hiding: Boolean): SummoningWithGivens[A] =
        new SummoningWithGivens[A](tpe, givens, config.withHidingIgnoredInNestedSearches(hiding))

      /** As [[Summoning.using]]. */
      def using(config: SummoningConfig): SummoningWithGivens[A] = {
        val ignored = this.config.ignored ++ config.ignored
        new SummoningWithGivens[A](tpe, givens, config.withIgnored(ignored*))
      }

      /** Adds more givens, after the earlier ones (their indices in [[ImplicitWithGivens.usedGivens]] do not change).
        */
      def withGivens(moreGivens: Existential[Type]*): SummoningWithGivens[A] =
        new SummoningWithGivens[A](tpe, givens ++ moreGivens, config)

      /** Runs the search: the found instance (with the givens it uses), or the failure as [[summonImplicit]] reports it
        * (never [[SummoningResult.Found]]).
        */
      def resolve: Either[SummoningResult[A], ImplicitWithGivens[A]] = summonWithGivensFor[A](givens, config)(using tpe)

      /** Runs the search: the found instance (with the givens it uses), if any. */
      def resolveAsOption: Option[ImplicitWithGivens[A]] = resolve.toOption

      /** Runs the search: the found instance (with the givens it uses), or a message saying why none was found (as
        * [[SummoningResult.toEither]]).
        */
      def resolveAsEither: Either[String, ImplicitWithGivens[A]] =
        resolve.left.map(failure => failure.toEither.swap.getOrElse(failure.toString))

      override def toString: String =
        s"Expr.summoning[${tpe.plainPrint}].withGivens(${givens.map(_.plainPrint).mkString(", ")}) with $config"
    }

    /** Platform hook of [[Summoning.resolve]] for a non-empty [[SummoningConfig.ignored]]. */
    private[hearth] def summonFor[A: Type](config: SummoningConfig): SummoningResult[A]

    /** Platform hook of [[SummoningWithGivens.resolve]]. */
    private[hearth] def summonWithGivensFor[A: Type](
        givens: List[??],
        config: SummoningConfig
    ): Either[SummoningResult[A], ImplicitWithGivens[A]]

    def upcast[A: Type, B: Type](expr: Expr[A]): Expr[B]

    def suppressUnused[A: Type](expr: Expr[A]): Expr[Unit]

    /** Attaches the annotation `@Ann(arguments...)` to `expr` by binding it to a fresh, annotated `val`, producing the
      * equivalent of `{ @Ann(arguments...) val fresh: A = expr; fresh }` - the `val` has the type `A`, so a singleton
      * or a literal type (`Expr[1024]`) is not widened.
      *
      * `Ann` is the annotation TYPE and `arguments` its constructor arguments (empty for a parameterless annotation).
      * The annotation is built in annotation position, so this works uniformly for Scala annotations
      * (`scala.annotation.nowarn`, with or without a message) and for JAVA annotations (`java.lang.SuppressWarnings`) —
      * the latter cannot be instantiated in expression position (`new SuppressWarnings(...)` does not typecheck), which
      * is why an annotation TYPE rather than an instance `Expr` is taken. Use this to wrap generated code in a
      * user-configured `@nowarn`/`@SuppressWarnings` (or any annotation), which is otherwise not expressible
      * cross-platform.
      *
      * {{{
      * // @nowarn
      * expr.annotated[scala.annotation.nowarn]()
      * // @nowarn("msg")
      * expr.annotated[scala.annotation.nowarn](Expr("msg").asUntyped)
      * // @SuppressWarnings(Array("..."))
      * expr.annotated[java.lang.SuppressWarnings](Expr.quote(scala.Array("...")).asUntyped)
      * }}}
      *
      * @since 0.4.1
      */
    def annotated[A: Type, Ann: Type](expr: Expr[A], arguments: List[UntypedExpr]): Expr[A]

    /** Platform hook of [[DestructuredExpr.findReferences]]: walks the WHOLE `tree` (including sub-trees that
      * destructuring left as [[DestructuredExpr.NonDestructurable]]) and returns every identifier whose symbol is a key
      * of `bindingsBySymbol`, in tree order, paired with its position.
      */
    private[hearth] def destructuredReferences(
        tree: UntypedExpr,
        bindingsBySymbol: Map[Any, DestructuredExpr.Binding]
    ): List[DestructuredExpr.Reference]

    /** Platform hook of [[DestructuredExpr.findCalls]]: walks the WHOLE `tree` and returns every call of one of
      * `methods` (matched by symbol), in tree order - the outermost node of each call, with all its type and value
      * arguments, also the calls nested in the receiver or the arguments of a found call.
      */
    private[hearth] def destructuredCalls(tree: UntypedExpr, methods: List[UntypedMethod]): List[UntypedExpr]

    /** Platform hook of `Annotations.parse`: the exact type an annotation expression constructs (`annotationType` is
      * only a fallback, it may be a supertype), the constructor it calls, and its arguments in the positional order of
      * the constructor's parameters (flattened across the parameter lists), or `None` if the expression is not a
      * constructor call.
      */
    private[hearth] def annotationConstructorCall(
        annotation: UntypedExpr,
        annotationType: UntypedType
    ): Option[(UntypedType, UntypedMethod, List[Annotations.RawArgument])]

    /** Returns the reference to the only value of `A`, when `A` is the type of an object, of a Java enum value, of a
      * Scala 2 `Enumeration` value (`WeekDay.Mon.type`), of a stable `val` (`Config.default.type`) or of a Scala 3
      * parameterless enum case. The reference is typed with `A` itself (not with the declared type of the value), so it
      * can be used where `A` is expected.
      *
      * Returns `None` for any other type, including literal types (`1024`).
      *
      * @since 0.3.0
      */
    def singletonOf[A: Type]: Option[Expr[A]]

    /** Returns the type of an expression as seen by the compiler.
      *
      * '''Warning:''' the returned type may be narrower than the declared `A`. For instance, if `A` is `Any` but the
      * expression tree carries `String`, this method returns `Type[String]` (typed as `Type[A]`). Use this only when
      * you need the compiler-inferred type and are aware that it may be more specific than the type parameter suggests.
      *
      * @since 0.3.1
      */
    def typeOf[A](expr: Expr[A]): Type[A]

    /** Evaluates an expression tree at macro-expansion time via reflection, returning the runtime value.
      *
      * `Right` holds the statically-computed value; `Left` holds the aggregated reasons the tree is NOT statically
      * evaluable (a non-constant sub-tree, an unsupported type, etc.). This is the inverse of `semiQuote`.
      *
      * Supported without overrides: primitives, `String`, `BigInt`/`BigDecimal`, `Data`, case classes (evaluated
      * field-by-field), enums / sealed traits (dispatched to the matching child at runtime), and singletons / case
      * objects; constructor and method calls on values evaluable this way, string interpolation, lambdas, `if` and
      * `match` (with literal, type, stable-identifier and alternative patterns and guards, not extractor patterns).
      *
      * Definitions compiled together with the expansion cannot be loaded by reflection; a `val`, `lazy val` or `given`
      * of an object (or a default argument) is evaluated through its right-hand side when the compiler has its tree: on
      * Scala 3 with `-Yretain-trees`; on Scala 2 when the right-hand side has been type-checked in the same run -
      * always when its file was type-checked earlier, and in the same or a later file only when it was typed in place
      * before the expansion (a literal, also of a `val` without a type ascription, whose type is inferred as soon as
      * something refers to it). A definition with a type ascription that has not been type-checked yet is refused. A
      * local `val`, `lazy val`, `implicit val` or `given` defined outside of `expr` is followed to its right-hand side.
      *
      * Never throws: a failure of the compiler while the tree is inspected is reported as a `Left`. A function in the
      * result evaluates its body when applied, and throws an exception listing the reasons if it cannot.
      *
      * `overrides` is a dispatch function keyed by the erased [[UntypedType]] of a (sub)value; it supplies custom
      * macro-time evaluation for nested types and is checked BEFORE the built-in reflection path. Each entry is an
      * [[EvalOverride]] (`Some(f)` to override, `None` to fall through).
      *
      * @see
      *   `semiQuote` for the inverse (value → `Expr`)
      * @see
      *   [[EvalOverride]] for the per-type override shape
      *
      * @since 0.3.0
      *
      * @param expr
      *   the expression tree to evaluate at macro time
      * @param overrides
      *   per-type evaluation dispatch, keyed by [[UntypedType]]
      * @return
      *   `Right(value)` if statically evaluable, else `Left` with the aggregated reasons
      */
    @deprecated("use Expr.evaluating(expr).withOverrides(overrides).resolve", "0.5.0")
    def semiEval[A](
        expr: Expr[A],
        overrides: UntypedType => Existential[EvalOverride]
    ): Either[NonEmptyVector[String], A]

    /** Evaluates an expression tree at macro time via reflection with no custom overrides — see the two-argument
      * `semiEval` overload for the full contract.
      *
      * @since 0.3.0
      *
      * @param expr
      *   the expression tree to evaluate at macro time
      * @return
      *   `Right(value)` if statically evaluable, else `Left` with the aggregated reasons
      */
    @deprecated("use Expr.evaluating(expr).resolve", "0.5.0")
    final def semiEval[A](expr: Expr[A]): Either[NonEmptyVector[String], A] = semiEval(expr, null)

    /** Turns a runtime value into an expression tree at macro time — the inverse of `semiEval`.
      *
      * `Right` holds the constructed `Expr`; `Left` holds a message when the value's type is not quotable.
      *
      * Supported without overrides: primitives, `String`, `BigInt`/`BigDecimal`, `Data`, case classes (quoted
      * field-by-field), enums / sealed traits (dispatched to the matching child at runtime), and singletons / case
      * objects.
      *
      * `overrides` is a dispatch function keyed by the erased [[UntypedType]] of a (sub)value; it supplies custom
      * macro-time quoting for nested types and is checked BEFORE the built-in path. Each entry is a [[QuoteOverride]]
      * (`Some(f)` to override, `None` to fall through).
      *
      * @see
      *   [[EvalOverride]] and the `semiEval` overloads for the inverse (`Expr` → value)
      * @see
      *   [[QuoteOverride]] for the per-type override shape
      *
      * @since 0.3.0
      *
      * @param value
      *   the runtime value to lift into an `Expr`
      * @param overrides
      *   per-type quoting dispatch, keyed by [[UntypedType]]
      * @return
      *   `Right(expr)` if the value is quotable, else `Left` with the reason
      */
    @deprecated("use Expr.quoting(value).withOverrides(overrides).resolveAsEither", "0.5.0")
    def semiQuote[A: Type](value: A, overrides: UntypedType => Existential[QuoteOverride]): Either[String, Expr[A]]

    /** Turns a runtime value into an expression tree at macro time with no custom overrides — see the two-argument
      * `semiQuote` overload for the full contract.
      *
      * @since 0.3.0
      *
      * @param value
      *   the runtime value to lift into an `Expr`
      * @return
      *   `Right(expr)` if the value is quotable, else `Left` with the reason
      */
    @deprecated("use Expr.quoting(value).resolveAsEither", "0.5.0")
    final def semiQuote[A: Type](value: A): Either[String, Expr[A]] = semiQuote(value, null)

    /** Starts evaluating `expr` at macro time (by reflection, without running the compiled program): add per-type
      * overrides with [[Evaluating.withOverrides]], then evaluate with [[Evaluating.resolve]] (all the reasons of a
      * failure), [[Evaluating.resolveAsEither]] (one message) or [[Evaluating.resolveAsOption]].
      *
      * {{{
      * Expr.evaluating(configExpr).resolve                         // Either[NonEmptyVector[String], Config]
      * Expr.evaluating(configExpr).withOverrides(byType).resolveAsEither
      * }}}
      *
      * What can be evaluated, and when definitions compiled in the same run can be followed to their right-hand sides,
      * is described on `semiEval`. Later options of the evaluation (e.g. whether same-run definitions are followed)
      * become new steps.
      *
      * @since 0.5.0
      *
      * @param expr
      *   the expression tree to evaluate at macro time
      */
    final def evaluating[A](expr: Expr[A]): Evaluating[A] = new Evaluating[A](expr, null)

    /** A macro-time evaluation of an expression, started by [[evaluating]]. Immutable: every step returns a new value,
      * and nothing is evaluated until a terminal is called.
      *
      * @since 0.5.0
      */
    final class Evaluating[A] private[hearth] (expr: Expr[A], overrides: UntypedType => Existential[EvalOverride]) {

      /** Custom evaluation for nested values, keyed by their erased [[UntypedType]] and checked before the built-in
        * reflection path; each entry is an [[EvalOverride]] (`Some(f)` to override, `None` to fall through). Replaces
        * the overrides of earlier steps.
        */
      def withOverrides(overrides: UntypedType => Existential[EvalOverride]): Evaluating[A] =
        new Evaluating[A](expr, overrides)

      /** Evaluates: the value, or all the reasons it could not be evaluated. Never throws. */
      def resolve: Either[NonEmptyVector[String], A] = semiEval(expr, overrides)

      /** Evaluates: the value, or the reasons it could not be evaluated joined into one message. */
      def resolveAsEither: Either[String, A] = resolve.left.map(_.mkString("\n"))

      /** Evaluates: the value, if it could be evaluated. */
      def resolveAsOption: Option[A] = resolve.toOption

      override def toString: String = s"Expr.evaluating(${plainPrint(expr)})"
    }

    /** Starts turning a macro-time `value` into an expression building it - the inverse of [[evaluating]]: add per-type
      * overrides with [[Quoting.withOverrides]], then quote with [[Quoting.resolve]], [[Quoting.resolveAsEither]] or
      * [[Quoting.resolveAsOption]].
      *
      * {{{
      * Expr.quoting(config).resolve                                // Either[NonEmptyVector[String], Expr[Config]]
      * }}}
      *
      * Supported without overrides: primitives, `String`, `BigInt`/`BigDecimal`, `Data`, case classes (quoted
      * field-by-field), enums / sealed traits (dispatched to the matching child at runtime), and singletons / case
      * objects.
      *
      * @since 0.5.0
      *
      * @param value
      *   the macro-time value to build an expression of
      */
    final def quoting[A: Type](value: A): Quoting[A] = new Quoting[A](value, null)

    /** A quoting of a macro-time value, started by [[quoting]]. Immutable: every step returns a new value, and nothing
      * is quoted until a terminal is called.
      *
      * @since 0.5.0
      */
    final class Quoting[A: Type] private[hearth] (value: A, overrides: UntypedType => Existential[QuoteOverride]) {

      /** Custom quoting for nested values, keyed by their erased [[UntypedType]] and checked before the built-in path;
        * each entry is a [[QuoteOverride]] (`Some(f)` to override, `None` to fall through). Replaces the overrides of
        * earlier steps.
        */
      def withOverrides(overrides: UntypedType => Existential[QuoteOverride]): Quoting[A] =
        new Quoting[A](value, overrides)

      /** Quotes: the expression, or the reasons the value could not be quoted (the same error shape as
        * [[Evaluating.resolve]]).
        */
      def resolve: Either[NonEmptyVector[String], Expr[A]] = semiQuote(value, overrides).left.map(NonEmptyVector.one)

      /** Quotes: the expression, or the reasons the value could not be quoted joined into one message. */
      def resolveAsEither: Either[String, Expr[A]] = resolve.left.map(_.mkString("\n"))

      /** Quotes: the expression, if the value could be quoted. */
      def resolveAsOption: Option[Expr[A]] = resolve.toOption

      override def toString: String = s"Expr.quoting[${Type.plainPrint[A]}]($value)"
    }

    def NullExprCodec: ExprCodec[Null]
    def UnitExprCodec: ExprCodec[Unit]
    def BooleanExprCodec: ExprCodec[Boolean]
    def ByteExprCodec: ExprCodec[Byte]
    def ShortExprCodec: ExprCodec[Short]
    def IntExprCodec: ExprCodec[Int]
    def LongExprCodec: ExprCodec[Long]
    def FloatExprCodec: ExprCodec[Float]
    def DoubleExprCodec: ExprCodec[Double]
    def CharExprCodec: ExprCodec[Char]
    def StringExprCodec: ExprCodec[String]

    def ClassExprCodec[A: Type]: ExprCodec[java.lang.Class[A]]
    def ClassTagExprCodec[A: Type]: ExprCodec[scala.reflect.ClassTag[A]]

    def BigIntExprCodec: ExprCodec[BigInt]
    def BigDecimalExprCodec: ExprCodec[BigDecimal]
    def StringContextExprCodec: ExprCodec[StringContext]

    def ArrayExprCodec[A: ExprCodec: Type]: ExprCodec[Array[A]]
    def SeqExprCodec[A: ExprCodec: Type]: ExprCodec[Seq[A]]
    def ListExprCodec[A: ExprCodec: Type]: ExprCodec[List[A]]
    def NilExprCodec: ExprCodec[Nil.type]
    def VectorExprCodec[A: ExprCodec: Type]: ExprCodec[Vector[A]]
    def MapExprCodec[K: ExprCodec: Type, V: ExprCodec: Type]: ExprCodec[Map[K, V]]
    def SetExprCodec[A: ExprCodec: Type]: ExprCodec[Set[A]]
    def OptionExprCodec[A: ExprCodec: Type]: ExprCodec[Option[A]]
    def SomeExprCodec[A: ExprCodec: Type]: ExprCodec[Some[A]]
    def NoneExprCodec: ExprCodec[None.type]
    def EitherExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Either[L, R]]
    def LeftExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Left[L, R]]
    def RightExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Right[L, R]]

    final def DataExprCodec: ExprCodec[data.Data] = new ExprCodec[data.Data] {

      private val DataType: Type[data.Data] = Type.of[hearth.data.Data]

      private val StringType: Type[String] = Type.of[String]

      def toExpr(value: data.Data): Expr[data.Data] = value.fold(
        onNull = Expr.quote(hearth.data.Data()),
        onInt = i => {
          val inner: Expr[Int] = Expr(i)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onLong = l => {
          val inner: Expr[Long] = Expr(l)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onFloat = f => {
          val inner: Expr[Float] = Expr(f)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onDouble = d => {
          val inner: Expr[Double] = Expr(d)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onBoolean = b => {
          val inner: Expr[Boolean] = Expr(b)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onString = s => {
          val inner: Expr[String] = Expr(s)
          Expr.quote(hearth.data.Data(Expr.splice(inner)))
        },
        onList = l => {
          implicit val dt: Type[hearth.data.Data] = DataType
          val inner: Expr[List[data.Data]] = Expr(l)
          Expr.quote(hearth.data.Data((Expr.splice(inner))))
        },
        onMap = m => {
          // A `Map(...)` literal with more than 4 entries builds a `HashMap`, losing the insertion order that `Data`
          // keeps, so the entries are added one by one to a `ListMap`.
          @scala.annotation.nowarn
          implicit val st: Type[String] = StringType
          implicit val dt: Type[hearth.data.Data] = DataType
          val entries = m.foldLeft(Expr.quote(scala.collection.immutable.ListMap.empty[String, hearth.data.Data])) {
            case (acc, (key, value)) =>
              val keyExpr: Expr[String] = Expr(key)
              val valueExpr: Expr[data.Data] = toExpr(value)
              Expr.quote(Expr.splice(acc).updated(Expr.splice(keyExpr), Expr.splice(valueExpr)))
          }
          Expr.quote(hearth.data.Data(Expr.splice(entries): Map[String, hearth.data.Data]))
        }
      )
      def fromExpr(expr: Expr[data.Data]): Option[data.Data] = expr.semiEval.toOption
    }

    def HearthVersionExprCodec: ExprCodec[HearthVersion]
    def JDKVersionExprCodec: ExprCodec[JDKVersion]
    def ScalaVersionExprCodec: ExprCodec[ScalaVersion]
    def LanguageVersionExprCodec: ExprCodec[LanguageVersion]
    def PlatformExprCodec: ExprCodec[Platform]

    /** The concatenation of the lists, as a balanced tree of `:::` (as deep as `log2(n)`), instead of the chain
      * `a ::: (b ::: (c ::: ...))` that a `foldRight` builds (as deep as `n`). The parts are evaluated in order.
      *
      * @since 0.4.8
      *
      * @param parts
      *   the lists to concatenate, in order
      * @return
      *   an expression building the concatenated list
      */
    final def concatLists[A: Type](parts: List[Expr[List[A]]]): Expr[List[A]] = {
      def balanced(parts: Vector[Expr[List[A]]]): Expr[List[A]] = parts.size match {
        case 0 => Expr.quote(List.empty[A])
        case 1 => parts.head
        case n =>
          val (left, right) = parts.splitAt(n / 2)
          val leftExpr = balanced(left)
          val rightExpr = balanced(right)
          Expr.quote(Expr.splice(leftExpr) ::: Expr.splice(rightExpr))
      }
      balanced(parts.toVector)
    }

    /** `items.foldRight(last)(link)` - for a chain of `if (...) ... else <rest>` built one item at a time - with the
      * chain cut into local `def`s of 16 items, each one ending with a call of the next one.
      *
      * A plain `foldRight` nests the tree once per item: hundreds of items overflow the compiler's stack, Scala 3.10
      * rejects such trees (`-Xmax-fuel`), and the method is too large for the JIT to compile it (8000 bytes). Here the
      * tree is `16 + n / 16` levels deep. Use it where the cases cannot be a `match` on literals (see
      * [[MatchCaseModule.matchOnValues]] for that).
      *
      * The items are tested in order and only as far as needed, as in the plain chain. The `def`s are local to the
      * returned expression (a block), and `link` must use its `Expr[A]` argument (the rest of the chain) at most once.
      *
      * {{{
      * Expr.foldRightChunked(subtypes, Expr.quote(fail(name))) { (subtype, rest) =>
      *   Expr.quote(if (Expr.splice(matches(subtype))) Expr.splice(decode(subtype)) else Expr.splice(rest))
      * }
      * }}}
      *
      * @since 0.4.8
      *
      * @param items
      *   the items to fold, in the order in which their cases are tested
      * @param last
      *   the end of the chain (e.g. an error)
      * @param link
      *   builds the case of one item, given the rest of the chain
      */
    final def foldRightChunked[X, A: Type](items: List[X], last: Expr[A])(link: (X, Expr[A]) => Expr[A]): Expr[A] = {
      // Deep enough to keep most chains in one method, shallow enough for the JIT to compile each local `def`.
      val chunkSize = 16
      if (items.sizeIs <= chunkSize) items.foldRight(last)(link)
      else {
        var cache = ValDefsCache.empty
        var next = last
        items.grouped(chunkSize).toList.zipWithIndex.reverse.foreach { case (chunk, index) =>
          val body = chunk.foldRight(next)(link)
          val key = s"chunk$index"
          cache = ValDefBuilder.ofDef0[A](FreshName.FromPrefix("chunk")).buildCachedWith(cache, key)(_ => body)
          next = cache.get0Ary[A](key).get
        }
        cache.toValDefs.use(_ => next)
      }
    }
  }

  implicit final class ExprMethods[A](private val expr: Expr[A]) {

    def value(implicit codec: ExprCodec[A]): Option[A] = codec.fromExpr(expr)

    /** Uncolored source-like rendering; this is the correct key for comparing/sorting/asserting on expressions — do not
      * regex-strip ANSI escapes off [[prettyPrint]]. See [[ExprModule.plainPrint]].
      *
      * @since 0.1.0
      */
    @deprecated("use print(PrintOptions.plain)", "0.5.0")
    def plainPrint: String = Expr.plainPrint(expr)

    /** ANSI-colored source-like rendering for human display only; use [[plainPrint]] for comparisons — see
      * [[ExprModule.prettyPrint]].
      *
      * @since 0.1.0
      */
    @deprecated("use print(PrintOptions.pretty)", "0.5.0")
    def prettyPrint: String = Expr.prettyPrint(expr)

    /** Uncolored dump of the raw compiler AST (tree structure, not source) — see [[ExprModule.plainAST]].
      *
      * @since 0.1.0
      */
    @deprecated("use printAST(PrintOptions.plain)", "0.5.0")
    def plainAST: String = Expr.plainAST(expr)

    /** ANSI-colored dump of the raw compiler AST (tree structure, not source) — see [[ExprModule.prettyAST]].
      *
      * @since 0.1.0
      */
    @deprecated("use printAST(PrintOptions.pretty)", "0.5.0")
    def prettyAST: String = Expr.prettyAST(expr)

    /** Renders the expression as source-like code, see [[ExprModule.print]]. */
    def print(options: PrintOptions): String = Expr.print(expr, options)

    /** Renders the compiler's tree of the expression, see [[ExprModule.printAST]]. */
    def printAST(options: PrintOptions): String = Expr.printAST(expr, options)

    def upcast[B](implicit A: Type[A], B: Type[B]): Expr[B] = Expr.upcast(expr)
    def suppressUnused(implicit A: Type[A]): Expr[Unit] = Expr.suppressUnused(expr)

    /** Attaches an annotation to this expression — see [[ExprModule.annotated]].
      *
      * @since 0.4.1
      */
    def annotated[Ann: Type](arguments: UntypedExpr*)(implicit A: Type[A]): Expr[A] =
      Expr.annotated[A, Ann](expr, arguments.toList)

    /** Returns the type of this expression as seen by the compiler.
      *
      * '''Warning:''' the returned type may be narrower than `A` — see [[ExprModule.typeOf]].
      *
      * @since 0.3.1
      */
    def tpe: Type[A] = Expr.typeOf(expr)

    /** Evaluates this expression at macro time with no custom overrides — see `semiEval`.
      *
      * @since 0.3.0
      */
    @deprecated("use Expr.evaluating(expr).resolve", "0.5.0")
    def semiEval: Either[NonEmptyVector[String], A] = Expr.semiEval(expr)

    /** Evaluates this expression at macro time with per-type overrides — see `semiEval`.
      *
      * @since 0.3.0
      *
      * @param overrides
      *   per-type evaluation dispatch, keyed by [[UntypedType]]
      */
    @deprecated("use Expr.evaluating(expr).withOverrides(overrides).resolve", "0.5.0")
    def semiEval(overrides: UntypedType => Existential[EvalOverride]): Either[NonEmptyVector[String], A] =
      Expr.semiEval(expr, overrides)

    def asUntyped: UntypedExpr = UntypedExpr.fromTyped(expr)

    /** Returns the [[Position]] of this expression's underlying tree, if available.
      *
      * @since 0.4.0
      */
    def position: Option[Position] = UntypedExpr.position(UntypedExpr.fromTyped(expr))

    /** Returns the original source text of this expression, if available.
      *
      * Useful for assert-style macros that want to show the source of a (sub)expression in a failure message.
      *
      * @since 0.4.0
      */
    def sourceCode: Option[String] = position.flatMap(Position.sourceCode)

    def as_??(implicit A: Type[A]): Expr_?? = Existential[Expr, A](expr)
    def as_??>:[L <: A](implicit A: Type[A]): Expr_??>:[L] = Existential.LowerBounded[L, Expr, A](expr)
    def as_??<:[U >: A](implicit A: Type[A]): Expr_??<:[U] = Existential.UpperBounded[U, Expr, A](expr)
    def as_<:??<:[L <: A, U >: A](implicit A: Type[A]): Expr_<:??<:[L, U] = Existential.Bounded[L, U, Expr, A](expr)
  }

  final type Expr_?? = Existential[Expr]
  final type Expr_??>:[L] = Existential.LowerBounded[L, Expr]
  final type Expr_??<:[U] = Existential.UpperBounded[U, Expr]
  final type Expr_<:??<:[L, U >: L] = Existential.Bounded[L, U, Expr]

  implicit final def ExistentialExprMethods(expr: Expr_??): BoundedExistentialExprMethods[Nothing, Any] =
    new BoundedExistentialExprMethods[Nothing, Any](expr)
  implicit final def LowerBoundedExistentialExprMethods[L](expr: Expr_??>:[L]): BoundedExistentialExprMethods[L, Any] =
    new BoundedExistentialExprMethods[L, Any](expr)
  implicit final def UpperBoundedExistentialExprMethods[U](
      expr: Expr_??<:[U]
  ): BoundedExistentialExprMethods[Nothing, U] =
    new BoundedExistentialExprMethods[Nothing, U](expr)
  implicit final class BoundedExistentialExprMethods[L, U >: L](private val expr: Expr_<:??<:[L, U]) {

    /** Uncolored source-like rendering; this is the correct key for comparing/sorting/asserting on expressions — do not
      * regex-strip ANSI escapes off [[prettyPrint]]. See [[ExprModule.plainPrint]].
      *
      * @since 0.1.0
      */
    @deprecated("use print(PrintOptions.plain)", "0.5.0")
    def plainPrint: String = Expr.plainPrint(expr.value)

    /** ANSI-colored source-like rendering for human display only; use [[plainPrint]] for comparisons — see
      * [[ExprModule.prettyPrint]].
      *
      * @since 0.1.0
      */
    @deprecated("use print(PrintOptions.pretty)", "0.5.0")
    def prettyPrint: String = Expr.prettyPrint(expr.value)

    /** Uncolored dump of the raw compiler AST (tree structure, not source) — see [[ExprModule.plainAST]].
      *
      * @since 0.1.0
      */
    @deprecated("use printAST(PrintOptions.plain)", "0.5.0")
    def plainAST: String = Expr.plainAST(expr.value)

    /** ANSI-colored dump of the raw compiler AST (tree structure, not source) — see [[ExprModule.prettyAST]].
      *
      * @since 0.1.0
      */
    @deprecated("use printAST(PrintOptions.pretty)", "0.5.0")
    def prettyAST: String = Expr.prettyAST(expr.value)

    /** Renders the expression as source-like code, see [[ExprModule.print]]. */
    def print(options: PrintOptions): String = Expr.print(expr.value, options)

    /** Renders the compiler's tree of the expression, see [[ExprModule.printAST]]. */
    def printAST(options: PrintOptions): String = Expr.printAST(expr.value, options)

    def asUntyped: UntypedExpr = UntypedExpr.fromTyped(expr.value)
  }

  /** Generalizes over type classes for converting values to and from `Expr`s.
    *
    *   - `Lifting`/`Unlifting` on Scala 2
    *   - `ToExpr`/`FromExpr` on Scala 3
    *
    * Built-in codecs exist for primitives, collections, options, eithers, and Hearth types. For custom types (case
    * classes, sealed traits, singletons), use `ExprCodec.derived[A]` to derive a codec semi-automatically:
    *
    * {{{
    * val codec: ExprCodec[MyType] = ExprCodec.derived[MyType]
    * }}}
    *
    * Derivation supports:
    *   - '''Case classes''' — fields are lifted via their own `ExprCodec` instances (built-in or recursively derived),
    *     constructed via `CaseClass.construct`
    *   - '''Sealed traits / enums''' — runtime dispatch to the matching child codec
    *   - '''Singletons''' (case objects) — lifted via `SingletonValue.singletonExpr`
    *   - '''Nested types''' — field codecs are resolved recursively
    *
    * `derived` is a '''semi-automatic''' derivation you call '''explicitly''' — it is NOT an implicit and is not
    * summoned for you; hand the result to `Expr(...)` / `Expr.unapply` or keep it in a `val`.
    *
    * Derivation short-circuits on a fixed set of '''built-in''' types (leaves) and derives everything else
    * structurally. That fast-path set is exactly: `Null`, `Unit`, all primitives (`Boolean`, `Byte`, `Short`, `Int`,
    * `Long`, `Float`, `Double`, `Char`), `String`, `BigInt`, `BigDecimal`, `Data`, and `Seq[E]` where `E` is itself a
    * built-in (this last case exists only so vararg case-class fields round-trip). Note this is NARROWER than the set
    * of implicit `ExprCodec` instances available from this companion (which also covers
    * `List`/`Vector`/`Set`/`Map`/`Option`/ `Either`/`Array`/`Class`/`ClassTag`/`StringContext` and Hearth
    * version/platform types).
    *
    * '''Pitfall:''' when lifting enum / constant values, cross-quotes may reify a constant by its simple name, which
    * can resolve to the wrong symbol in the expansion scope — reference such values through a fully-qualified path or a
    * companion method (see https://scala-hearth.readthedocs.io/en/stable/cross-quotes/).
    *
    * @see
    *   [[https://docs.scala-lang.org/overviews/quasiquotes/lifting.html]] for Scala 2 underlying concept
    * @see
    *   [[https://github.com/scala/scala/blob/master/src/reflect/scala/reflect/api/StandardLiftables.scala]] for Scala 2
    *   built-in liftables
    * @see
    *   [[https://docs.scala-lang.org/scala3/guides/macros/macros.html#extracting-values-from-expressions]] for Scala 3
    *   `FromExpr`
    * @see
    *   [[https://github.com/scala/scala3/blob/master/library/src/scala/quoted/FromExpr.scala]] for Scala 3 built-in
    *   FromExpr
    * @see
    *   [[https://docs.scala-lang.org/scala3/guides/macros/macros.html#creating-expression-from-values]] for Scala 3
    *   `ToExpr`
    * @see
    *   [[https://github.com/scala/scala3/blob/master/library/src/scala/quoted/ToExpr.scala]] for Scala 3 built-in
    *   ToExpr
    *
    * @since 0.1.0
    */
  trait ExprCodec[A] {

    def toExpr(value: A): Expr[A]
    def fromExpr(expr: Expr[A]): Option[A]

    /** As [[fromExpr]], but with the reasons why `expr` could not be decoded.
      *
      * Hearth calls this one (e.g. in `ExprCodec.derived`). A codec that knows the reasons (e.g. one evaluating `expr`
      * with `Expr.evaluating`) should override it; the default only says that [[fromExpr]] returned `None`.
      *
      * @since 0.5.0
      */
    def fromExprWithReason(expr: Expr[A]): Either[NonEmptyVector[String], A] =
      fromExpr(expr).toRight(NonEmptyVector.one(s"Cannot decode a value from the expression ${expr.plainPrint}"))
  }
  object ExprCodec extends ExprCodecImplicits0 {

    def apply[A](implicit codec: ExprCodec[A]): ExprCodec[A] = codec

    implicit lazy val NullExprCodec: ExprCodec[Null] = Expr.NullExprCodec
    implicit lazy val UnitExprCodec: ExprCodec[Unit] = Expr.UnitExprCodec
    implicit lazy val BooleanExprCodec: ExprCodec[Boolean] = Expr.BooleanExprCodec
    implicit lazy val ByteExprCodec: ExprCodec[Byte] = Expr.ByteExprCodec
    implicit lazy val ShortExprCodec: ExprCodec[Short] = Expr.ShortExprCodec
    implicit lazy val IntExprCodec: ExprCodec[Int] = Expr.IntExprCodec
    implicit lazy val LongExprCodec: ExprCodec[Long] = Expr.LongExprCodec
    implicit lazy val FloatExprCodec: ExprCodec[Float] = Expr.FloatExprCodec
    implicit lazy val DoubleExprCodec: ExprCodec[Double] = Expr.DoubleExprCodec
    implicit lazy val CharExprCodec: ExprCodec[Char] = Expr.CharExprCodec
    implicit lazy val StringExprCodec: ExprCodec[String] = Expr.StringExprCodec

    implicit def ClassExprCodec[A: Type]: ExprCodec[java.lang.Class[A]] = Expr.ClassExprCodec[A]
    implicit def ClassTagExprCodec[A: Type]: ExprCodec[scala.reflect.ClassTag[A]] = Expr.ClassTagExprCodec[A]

    implicit lazy val BigIntExprCodec: ExprCodec[BigInt] = Expr.BigIntExprCodec
    implicit lazy val BigDecimalExprCodec: ExprCodec[BigDecimal] = Expr.BigDecimalExprCodec
    implicit lazy val StringContextExprCodec: ExprCodec[StringContext] = Expr.StringContextExprCodec

    implicit def ArrayExprCodec[A: ExprCodec: Type]: ExprCodec[Array[A]] = Expr.ArrayExprCodec[A]
    implicit lazy val NilExprCodec: ExprCodec[Nil.type] = Expr.NilExprCodec
    implicit def SomeExprCodec[A: ExprCodec: Type]: ExprCodec[Some[A]] = Expr.SomeExprCodec[A]
    implicit lazy val NoneExprCodec: ExprCodec[None.type] = Expr.NoneExprCodec
    implicit def LeftExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Left[L, R]] = Expr.LeftExprCodec[L, R]
    implicit def RightExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Right[L, R]] =
      Expr.RightExprCodec[L, R]

    implicit lazy val DataCodec: ExprCodec[data.Data] = Expr.DataExprCodec

    implicit lazy val HearthVersionCodec: ExprCodec[HearthVersion] = Expr.HearthVersionExprCodec
    implicit lazy val JDKVersionCodec: ExprCodec[JDKVersion] = Expr.JDKVersionExprCodec
    implicit lazy val ScalaVersionCodec: ExprCodec[ScalaVersion] = Expr.ScalaVersionExprCodec
    implicit lazy val LanguageVersionCodec: ExprCodec[LanguageVersion] = Expr.LanguageVersionExprCodec
    implicit lazy val PlatformCodec: ExprCodec[Platform] = Expr.PlatformExprCodec
  }
  private[hearth] trait ExprCodecImplicits0 extends ExprCodecImplicits1 with ExprCodecCompat { this: ExprCodec.type =>

    implicit def ListExprCodec[A: ExprCodec: Type]: ExprCodec[List[A]] = Expr.ListExprCodec[A]
    implicit def VectorExprCodec[A: ExprCodec: Type]: ExprCodec[Vector[A]] = Expr.VectorExprCodec[A]
    implicit def MapExprCodec[K: ExprCodec: Type, V: ExprCodec: Type]: ExprCodec[Map[K, V]] = Expr.MapExprCodec[K, V]
    implicit def SetExprCodec[A: ExprCodec: Type]: ExprCodec[Set[A]] = Expr.SetExprCodec[A]
    implicit def OptionExprCodec[A: ExprCodec: Type]: ExprCodec[Option[A]] = Expr.OptionExprCodec[A]
    implicit def EitherExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Either[L, R]] =
      Expr.EitherExprCodec[L, R]
  }
  private[hearth] trait ExprCodecImplicits1 { this: ExprCodec.type =>

    implicit def SeqExprCodec[A: ExprCodec: Type]: ExprCodec[Seq[A]] = Expr.SeqExprCodec[A]
  }

  /** Per-type override for `semiEval`: `Some(f)` supplies custom macro-time evaluation for values of type `A`,
    * dispatched by [[UntypedType]]; `None` falls through to the built-in reflection path.
    *
    * @see
    *   `semiEval`
    * @see
    *   [[QuoteOverride]] for the inverse (value → `Expr`)
    *
    * @since 0.3.0
    */
  type EvalOverride[A] = Option[Expr[A] => Either[String, A]]
  object EvalOverride {

    /** Wraps a macro-time evaluation function as an override.
      *
      * @since 0.3.0
      *
      * @param f
      *   evaluates an `Expr[A]` to `Right(value)` or `Left(reason)`
      */
    def apply[A](f: Expr[A] => Either[String, A]): EvalOverride[A] = Some(f)

    /** No override — fall through to the built-in reflection path.
      *
      * @since 0.3.0
      */
    def none[A]: EvalOverride[A] = None
  }

  /** Per-type override for `semiQuote`: `Some(f)` supplies custom macro-time quoting for values of type `A`, dispatched
    * by [[UntypedType]]; `None` falls through to the built-in path.
    *
    * @see
    *   `semiQuote`
    * @see
    *   [[EvalOverride]] for the inverse (`Expr` → value)
    *
    * @since 0.3.0
    */
  type QuoteOverride[A] = Option[A => Either[String, Expr[A]]]
  object QuoteOverride {

    /** Wraps a macro-time quoting function as an override.
      *
      * @since 0.3.0
      *
      * @param f
      *   quotes a value of type `A` to `Right(expr)` or `Left(reason)`
      */
    def apply[A](f: A => Either[String, Expr[A]]): QuoteOverride[A] = Some(f)

    /** No override — fall through to the built-in path.
      *
      * @since 0.3.0
      */
    def none[A]: QuoteOverride[A] = None
  }

  /** Outcome of [[ExprModule.summonImplicit]], distinguishing found / ambiguous / diverging / not-found without
    * throwing. Project it via `toOption`, `toEither` or `fold`.
    *
    * @see
    *   [[ExprModule.summonImplicit]]
    *
    * @since 0.1.0
    */
  sealed trait SummoningResult[A] extends Product with Serializable {

    /** The compiler's explanation of a failed search, when it gives one (never for [[SummoningResult.Found]]).
      *
      * It is computed on first access: on Scala 2 that repeats the search without the silent mode, so ask for it only
      * when you need it.
      *
      * @since 0.4.6
      */
    def reason: Option[String] = None

    /** Whether the search failed because the macro of a candidate threw an exception during its expansion - a macro
      * deriving `A` should then fail with the [[reason]] instead of deriving `A` some other way, which would silently
      * change the result.
      *
      * Reported on Scala 3. On Scala 2 the silent search reports such a candidate as [[SummoningResult.Found]], and the
      * compiler reports the exception where the found expression is used.
      *
      * @since 0.4.6
      */
    final def isCandidateMacroFailure: Boolean = reason.exists(SummoningResult.isCandidateMacroFailure)

    /** When [[isCandidateMacroFailure]]: the exception that the candidate's macro threw and its message, without the
      * stack trace, e.g. `"Exception occurred while executing macro expansion. java.lang.IllegalStateException: boom"`
      *   - short enough for an error message of the macro deriving `A`.
      *
      * @since 0.4.7
      */
    final def candidateMacroFailure: Option[String] =
      reason.filter(SummoningResult.isCandidateMacroFailure).map(SummoningResult.withoutStackTrace)

    final def isDefined: Boolean = this match {
      case SummoningResult.Found(_) => true
      case _                        => false
    }
    final def isEmpty: Boolean = !isDefined
    final def nonEmpty: Boolean = isDefined

    final def get: Expr[A] = toEither match {
      case Right(expr) => expr
      case Left(error) => throw new NoSuchElementException(error)
    }

    final def toOption: Option[Expr[A]] = this match {
      case SummoningResult.Found(expr) => Some(expr)
      case _                           => None
    }

    final def toEither: Either[String, Expr[A]] = this match {
      case SummoningResult.Found(expr)    => Right(expr)
      case SummoningResult.Ambiguous(tpe) => Left(s"Ambiguous implicit value of type ${tpe.prettyPrint}")
      case SummoningResult.Diverging(tpe) => Left(s"Diverging implicit value of type ${tpe.prettyPrint}")
      case SummoningResult.NotFound(tpe)  => Left(s"No implicit value of type ${tpe.prettyPrint} found")
    }

    final def fold[B](
        found: Expr[A] => B,
        ambiguous: Type[A] => B,
        diverging: Type[A] => B,
        notFound: Type[A] => B
    ): B = this match {
      case SummoningResult.Found(expr)    => found(expr)
      case SummoningResult.Ambiguous(tpe) => ambiguous(tpe)
      case SummoningResult.Diverging(tpe) => diverging(tpe)
      case SummoningResult.NotFound(tpe)  => notFound(tpe)
    }
  }
  object SummoningResult {

    case class Found[A](expr: Expr[A]) extends SummoningResult[A]
    // Not final, so that the lazily computed `reason` can be attached without changing the constructor and the
    // extractor that code compiled against older versions links to.
    case class Ambiguous[A](tpe: Type[A]) extends SummoningResult[A]

    /** The implicit search diverged. Only reported on Scala 3 - on Scala 2 a diverging search is [[NotFound]]. */
    case class Diverging[A](tpe: Type[A]) extends SummoningResult[A]
    case class NotFound[A](tpe: Type[A]) extends SummoningResult[A]

    private[hearth] def ambiguous[A](tpe: Type[A], explanation: => Option[String]): SummoningResult[A] =
      new Ambiguous(tpe) {
        override lazy val reason: Option[String] = explanation
      }
    private[hearth] def diverging[A](tpe: Type[A], explanation: => Option[String]): SummoningResult[A] =
      new Diverging(tpe) {
        override lazy val reason: Option[String] = explanation
      }
    private[hearth] def notFound[A](tpe: Type[A], explanation: => Option[String]): SummoningResult[A] =
      new NotFound(tpe) {
        override lazy val reason: Option[String] = explanation
      }

    private val candidateMacroFailureMarkers = List(
      "Exception occurred while executing macro expansion", // Scala 3
      "exception during macro expansion" // Scala 2
    )
    private[hearth] def isCandidateMacroFailure(reason: String): Boolean =
      candidateMacroFailureMarkers.exists(reason.contains)

    /** The lines of `reason` from the one mentioning the macro's failure, up to the stack trace, joined into one line.
      */
    private[hearth] def withoutStackTrace(reason: String): String = {
      val lines = reason.linesIterator.map(_.trim).filter(_.nonEmpty).toList
      val fromFailure = lines.dropWhile(line => !candidateMacroFailureMarkers.exists(line.contains))
      val message = fromFailure.drop(1).takeWhile(line => !line.startsWith("at "))
      // A message can be long - e.g. one embedding the generated code - so only its beginning is kept.
      (fromFailure.take(1) ++ message.take(10)).mkString(" ")
    }
  }

  /** An instance found by [[ExprModule.summonImplicitWith]]: which of the offered givens it uses, and how to build it
    * from their values.
    *
    * @since 0.4.6
    */
  final class ImplicitWithGivens[A] private[hearth] (
      val givens: List[??],
      val usedGivens: List[Int],
      buildFrom: List[Expr_??] => Expr[A]
  ) {

    /** The types of [[usedGivens]] (indices in [[givens]]), in the same order. */
    def usedGivenTypes: List[??] = usedGivens.map(givens)

    /** Builds the instance from the values of [[usedGivens]] (in the same order, each a subtype of its given type).
      *
      * Throws [[hearth.HearthRequirementError]] when the values do not match [[usedGivenTypes]].
      */
    def build(usedGivenValues: List[Expr_??]): Expr[A] = {
      if (usedGivenValues.size != usedGivens.size)
        hearthRequirementFailed(
          s"ImplicitWithGivens.build expects ${usedGivens.size} values (for ${usedGivenTypes.map(_.plainPrint).mkString(", ")}), got ${usedGivenValues.size}"
        )
      usedGivenValues.zip(usedGivenTypes).foreach { case (value, givenType) =>
        if (!(value.Underlying <:< givenType.Underlying))
          hearthRequirementFailed(
            s"ImplicitWithGivens.build: ${value.Underlying.plainPrint} is not a subtype of the given ${givenType.plainPrint}"
          )
      }
      buildFrom(usedGivenValues)
    }

    override def toString: String =
      s"ImplicitWithGivens(usedGivens = ${usedGivenTypes.map(_.plainPrint).mkString("[", ", ", "]")})"
  }

  /** Allow us to convert VarArgs to various collection types.
    *
    * When the macro input is variadic argument, we have different interface between Scala 2 and Scala 3:
    *   - Scala 2: `Seq[Expr[A]]`
    *   - Scala 3: `Expr[Seq[A]]`
    *
    * This type allows us to use the same interface in both cases.
    *
    * @since 0.1.0
    */
  type VarArgs[A]

  val VarArgs: VarArgsModule
  trait VarArgsModule { this: VarArgs.type =>

    /** The individual argument expressions.
      *
      * '''A splatted, non-literal sequence''' (`f(xs*)` / `f(xs: _*)`) cannot be split into elements: on Scala 3 it
      * gives `Nil` (indistinguishable from no arguments), on Scala 2 a single `xs: _*` element (which is a `Seq`, not
      * an `A`). Use [[toIterableOption]] to detect it.
      */
    def toIterable[A](args: VarArgs[A]): Iterable[Expr[A]]

    /** The individual argument expressions, when the varargs were written out literally (`f(a, b)`, also `f()`), or
      * `None` for a splatted, non-literal sequence (`f(xs*)` / `f(xs: _*)`), whose elements are only known at runtime.
      *
      * @since 0.4.4
      */
    def toIterableOption[A](args: VarArgs[A]): Option[Iterable[Expr[A]]]

    def from[A: Type](iterable: Iterable[Expr[A]]): Expr[Seq[A]]
    final def apply[A: Type](exprs: Expr[A]*): Expr[Seq[A]] = from(exprs.to(Iterable))

    /** All the arguments as one `Seq[A]` expression, also when they were passed as a sequence (`f(xs*)` / `f(xs: _*)`),
      * which [[toIterable]] cannot split.
      *
      * @since 0.4.8
      */
    def asSeqExpr[A: Type](args: VarArgs[A]): Expr[Seq[A]]
  }

  implicit final class VarArgsMethods[A](private val varArgs: VarArgs[A]) {

    def toIterable: Iterable[Expr[A]] = VarArgs.toIterable(varArgs)
    def toIterableOption: Option[Iterable[Expr[A]]] = VarArgs.toIterableOption(varArgs)
    def toSeq: Seq[Expr[A]] = toIterable.toSeq
    def toList: List[Expr[A]] = toIterable.toList
    def toVector: Vector[Expr[A]] = toIterable.toVector
    def to[C](factory: scala.collection.Factory[Expr[A], C]): C = toIterable.to(factory)

    /** @see [[VarArgsModule.asSeqExpr]] @since 0.4.8 */
    def asSeqExpr(implicit A: Type[A]): Expr[Seq[A]] = VarArgs.asSeqExpr(varArgs)
  }

  /** Provides support for building pattern-matching expressions.
    *
    * {{{
    * // generates:
    * // expr match {
    * //   case aName: A =>
    * //     ... // : Out
    * //   case bName: B =>
    * //     ... //: Out
    * //   ...
    * // } // : Out
    * expr.matchOn(
    *   MatchCase.typeMatch[A]("aName").map { a: Expr[A] =>
    *     // use a
    *     createExprOut(a): Expr[Out]
    *   },
    *   MatchCase.typeMatch[B]("bName").map { b: Expr[B] =>
    *     // use b
    *     createExprOut(b): Expr[Out]
    *   },
    *   ...
    * )
    * }}}
    *
    * @since 0.1.0
    */
  type MatchCase[A]

  val MatchCase: MatchCaseModule
  trait MatchCaseModule { this: MatchCase.type =>

    def typeMatch[A: Type](freshName: FreshName = FreshName.FromType): MatchCase[Expr[A]]

    def eqValue[A: Type](expr: Expr[A], freshName: FreshName = FreshName.FromExpr): MatchCase[Expr[A]]

    /** Creates a case that matches the value with a user-provided `scala.reflect.TypeTest` extractor (Scala 3-only).
      *
      * Generates `case name @ tt(_) => ...` where `tt` is the implicit `scala.reflect.TypeTest[A, B]` summoned at the
      * macro expansion point (`A` being the type of the matched value, `B` the type the case narrows it to). Used for
      * union members that a runtime class test cannot discriminate soundly (same/related erasure like
      * `List[Int] | List[String]`, abstract types, type parameters) - the `TypeTest` acts as a total runtime
      * discriminator supplied by the user.
      *
      * Fails (with an `AssertionError`) when no implicit `scala.reflect.TypeTest[A, B]` is in scope; guard calls with
      * [[Type.unionMemberRequiresTypeTest]] + [[Type.directChildren]] (which verifies summonability for unions), or
      * make sure the instance exists. On Scala 2 (which has no `scala.reflect.TypeTest`) this method always fails the
      * same way; guard calls with [[Type.isUnionType]] / [[Type.unionMemberRequiresTypeTest]], which are always `false`
      * on Scala 2.
      *
      * @since 0.4.0
      */
    def typeTestMatch[A: Type, B: Type](freshName: FreshName = FreshName.FromType): MatchCase[Expr[B]]

    /** Creates a case that matches when any of `alternatives` would: `case name @ (_: A1 | _: A2 | A3) => ...`.
      *
      * Only what the alternatives match on is used - the language does not allow binding a value inside an alternative,
      * so their names and results are ignored, and the case has a single value.
      *
      * `A` has to be the type of the matched value (or its supertype): that is the only type which the value has on
      * every Scala version, whichever alternative matched.
      *
      * Fails (with an `AssertionError`) when an alternative is an [[eqValue]] of an expression that is not a stable
      * value (a literal, an object, an enum's value...), since such a value is compared in a guard, which an
      * alternative cannot have.
      *
      * @since 0.4.7
      *
      * @tparam A
      *   the type of the matched value
      * @param alternatives
      *   the cases whose patterns should be matched by this one
      * @param freshName
      *   how to name the matched value
      */
    def anyOf[A: Type, B](
        alternatives: NonEmptyVector[MatchCase[B]],
        // $COVERAGE-OFF$
        freshName: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): MatchCase[Expr[A]]

    def matchOn[A: Type, B: Type](toMatch: Expr[A])(cases: NonEmptyVector[MatchCase[Expr[B]]]): Expr[B]

    /** `scrutinee match { case <key1> => <result1>; case <key2> => <result2>; ...; case _ => default }` - a dispatch on
      * a value (the name of a subtype, an enum value, a field, a numeric tag...) as flat code.
      *
      * A key that is a literal (as `ExprCodec[K]` reads it: `String`, `Int`, `Long`, `Char`, ...) becomes a literal
      * pattern, so both compilers emit a switch (a `hashCode` switch for `String`s) instead of a chain of `equals`, and
      * a `match` is as deep as its widest case, however many cases it has. A key that is not a literal is compared with
      * `==` in the guard of its own case. The first case wins: a literal key repeated by a later case is dropped (that
      * case would be unreachable).
      *
      * More than 32 cases are cut into `match`es of 32 cases, each one a local `def` whose `case _` calls the next one:
      * a single `match` with hundreds of cases is a method too large for the JIT to compile (8000 bytes).
      *
      * {{{
      * MatchCase.matchOnValues(nameExpr, subtypes.map(s => Expr(s.name) -> decode(s)), Expr.quote(fail(name)))
      * }}}
      *
      * @since 0.4.8
      *
      * @param scrutinee
      *   the value to dispatch on (evaluated once)
      * @param cases
      *   the keys and their results, in order
      * @param default
      *   the result when no key matches
      */
    final def matchOnValues[K: Type: ExprCodec, A: Type](
        scrutinee: Expr[K],
        cases: List[(Expr[K], Expr[A])],
        default: Expr[A]
    ): Expr[A] = {
      val chunkSize = 32
      val seen = scala.collection.mutable.Set.empty[K]
      val unique = cases.filter { case (key, _) =>
        ExprCodec[K].fromExpr(key) match {
          case Some(literal) => seen.add(literal)
          case None          => true
        }
      }
      // Bound to a val also when it is a literal: Scala 2 reports the other cases of a match on a literal as
      // unreachable code.
      ValDefs.createVal[K](scrutinee, FreshName.FromPrefix("value")).use { value =>
        if (unique.sizeIs <= chunkSize) matchOnValuesOnce[K, A](value, unique, default)
        else {
          var cache = ValDefsCache.empty
          var next = default
          unique.grouped(chunkSize).toList.zipWithIndex.reverse.foreach { case (chunk, index) =>
            val body = matchOnValuesOnce[K, A](value, chunk, next)
            val key = s"values$index"
            cache = ValDefBuilder.ofDef0[A](FreshName.FromPrefix("values")).buildCachedWith(cache, key)(_ => body)
            next = cache.get0Ary[A](key).get
          }
          cache.toValDefs.use(_ => next)
        }
      }
    }

    private def matchOnValuesOnce[K: Type, A: Type](
        scrutinee: Expr[K],
        cases: List[(Expr[K], Expr[A])],
        default: Expr[A]
    ): Expr[A] = {
      val keyCases = cases.map { case (key, result) =>
        eqValue[K](key, FreshName.FromPrefix("value")).map(_ => result)
      }
      val defaultCase = typeMatch[K](FreshName.FromPrefix("other")).map(_ => default)
      matchOn[K, A](scrutinee)(
        NonEmptyVector.fromVector((keyCases :+ defaultCase).toVector).getOrElse(NonEmptyVector(defaultCase))
      )
    }

    def partition[A, B, C](matchCase: MatchCase[A])(f: A => Either[B, C]): Either[MatchCase[B], MatchCase[C]]

    def traverse: fp.Traverse[MatchCase]

    /** DirectStyle instance for MatchCase.
      *
      * '''Safety:''' `MatchCase` wraps exactly one metadata (name + expression) alongside the value. This means:
      *   - `runSafe` '''must''' be called exactly once inside `scoped` — calling it zero times will throw an
      *     `AssertionError`, and calling it more than once will silently discard metadata from earlier calls.
      *   - This is in contrast to types like `Either`/`Option`/`Try` where zero or multiple `runSafe` calls are safe.
      *
      * Because of these constraints, the implicit is placed inside `object unsafe` and requires an explicit import:
      * {{{
      * import MatchCase.unsafe.*
      * }}}
      *
      * @since 0.3.0
      */
    def directStyle: fp.DirectStyle[MatchCase]

    object unsafe {
      implicit final val MatchCaseDirectStyle: fp.DirectStyle[MatchCase] = directStyle
    }
  }
  implicit final val MatchCaseTraverse: fp.Traverse[MatchCase] = MatchCase.traverse

  implicit final class MatchCaseMethods[A](private val matchCase: MatchCase[A]) {

    def partition[B, C](f: A => Either[B, C]): Either[MatchCase[B], MatchCase[C]] =
      MatchCase.partition(matchCase)(f)
  }

  implicit final class MatchClauseMethods[A: Type](private val toMatch: Expr[A]) {

    def matchOn[B: Type](cases: NonEmptyVector[MatchCase[Expr[B]]]): Expr[B] =
      MatchCase.matchOn(toMatch)(cases)

    def matchOn[B: Type](cases: NonEmptyList[MatchCase[Expr[B]]]): Expr[B] =
      matchOn(cases.toNonEmptyVector)

    def matchOn[B: Type](head: MatchCase[Expr[B]], tail: MatchCase[Expr[B]]*): Expr[B] =
      matchOn(NonEmptyVector(head, tail*))
  }

  /** To avoid name clashes, we need to generate them. This enum provides various strategies to generate fresh names.
    *
    * @since 0.1.0
    */
  sealed trait FreshName extends Product with Serializable
  object FreshName {
    case object FromType extends FreshName
    case object FromExpr extends FreshName
    case class FromPrefix(prefix: String) extends FreshName

    /** Allows passing String instead of `FreshName.FromPrefix(value)`.
      *
      * @since 0.1.0
      */
    implicit def stringToFreshName(prefix: String): FreshName = FromPrefix(prefix)
  }

  /** How many `lazy val`s [[ValDefs.closeScope]] (so also [[ValDefs.use]]) leaves in the block of the expansion, before
    * it moves all of them to holder objects: `-Xmacro-settings:hearth.lazyValHolderThreshold=N` (default 16, a negative
    * number turns the holders off).
    *
    * Why: a local `lazy val` which another local definition reads is passed to it as an extra parameter (Scala 2 and 3
    * lift local definitions to methods, each captured local becomes a `LazyRef` parameter), and JVM methods cannot have
    * more than 254 of them: a derivation caching a `lazy val` per subtype of a sealed trait with a few hundred subtypes
    * failed with "Platform restriction: a parameter list's length cannot exceed 254". Every call of such a method
    * passes all of them as well, so it is also slower for the derivations below the limit. A holder `object` is one
    * local whatever it contains: the definitions' references become selects from it, nothing else changes.
    */
  protected lazy val lazyValHolderThreshold: Int = hearthIntSetting("lazyValHolderThreshold", 16)

  /** How many `lazy val`s one holder object has at most (the JVM's class limits are in the tens of thousands):
    * `-Xmacro-settings:hearth.lazyValHolderSize=N` (default 2000).
    */
  protected lazy val lazyValHolderSize: Int = hearthIntSetting("lazyValHolderSize", 2000).max(1)

  private def hearthIntSetting(key: String, default: Int): Int = (for {
    hearth <- Environment.typedSettingsFor("hearth").toOption
    setting <- hearth.get(key)
    value <- setting.asInt
  } yield value).getOrElse(default)

  /** Stores one or more val/var/lazy val/def definitions, as well as the code that uses them.
    *
    * Allow us to use the val/var/lazy val/def to construct some expression, and then safely close the scope, make sure
    * that the definition that's inaccessible outside of it, won't ve visible outside of it, while returning the value
    * of a whole block.
    *
    * Prior to 0.2.0 it was named `Scoped`.
    *
    * @since 0.1.0
    */
  type ValDefs[A]

  /** Create definitions, like `val`, `var`, `lazy val`, `def`, that should be accessible only inside some scope.
    *
    * Will take care of opening and closing that scope, which makes it easier to e.g. not use the definition before it
    * was defined.
    *
    * {{{
    * ValDefs.createVal(Expr(1), "a").use { (a: Expr[A]) =>
    *   createExprB(a): Expr[B] // use a
    * } // : Expr[B]
    * // a is not accessible here
    * }}}
    *
    * Prior to 0.2.0 it was named `Scoped`.
    *
    * @since 0.1.0
    */
  val ValDefs: ValDefsModule
  trait ValDefsModule { this: ValDefs.type =>

    def createVal[A: Type](
        value: Expr[A],
        // $COVERAGE-OFF$
        freshName: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): ValDefs[Expr[A]]
    def createVar[A: Type](
        initialValue: Expr[A],
        // $COVERAGE-OFF$
        freshName: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): ValDefs[(Expr[A], Expr[A] => Expr[Unit])]
    def createLazy[A: Type](
        value: Expr[A],
        // $COVERAGE-OFF$
        freshName: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): ValDefs[Expr[A]]
    def createDef[A: Type](
        value: Expr[A],
        // $COVERAGE-OFF$
        freshName: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): ValDefs[Expr[A]]

    /** A type parameter of an implicit `def` created by `ValDefBuilder.ofImplicitDef`.
      *
      * Created with `TypeParameterDefinition(name)` (an unbounded proper type), refined with `withTypeParameters`
      * (making it a type constructor), `withLowerBound` and `withUpperBound`:
      * {{{
      * TypeParameterDefinition("F").withTypeParameters(List(TypeParameterDefinition("X")))  // F[_]
      * TypeParameterDefinition("A").withUpperBound(_ => UntypedType.fromTyped[AnyVal])      // A <: AnyVal
      * TypeParameterDefinition("B").withUpperBound(typeParameters => typeParameters.head)   // B <: A (the first one)
      * }}}
      *
      * @since 0.4.8
      */
    final class TypeParameterDefinition private (
        val name: String,
        val typeParameters: List[TypeParameterDefinition],
        private[typed] val lowerBound: List[UntypedType] => Option[UntypedType],
        private[typed] val upperBound: List[UntypedType] => Option[UntypedType]
    ) {

      /** The type parameters of a type constructor parameter (its kind): `F` with `List(X)` is `F[_]`, `Alg` with
        * `List(F with List(X))` is `Alg[_[_]]`. They can have bounds too (their bound functions also get the type
        * parameters of the `def`).
        */
      def withTypeParameters(typeParameters: List[TypeParameterDefinition]): TypeParameterDefinition =
        new TypeParameterDefinition(name, typeParameters, lowerBound, upperBound)

      /** The lower bound (`A >: Bound`), computed from all the type parameters of the `def` (so it can mention them).
        */
      def withLowerBound(bound: List[UntypedType] => UntypedType): TypeParameterDefinition =
        new TypeParameterDefinition(
          name,
          typeParameters,
          defTypeParameters => Some(bound(defTypeParameters)),
          upperBound
        )

      /** The upper bound (`A <: Bound`), computed from all the type parameters of the `def` (so it can mention them).
        * For a type constructor parameter it is a type constructor of the same kind (`F[X] <: Iterable[X]` is
        * `Iterable`).
        */
      def withUpperBound(bound: List[UntypedType] => UntypedType): TypeParameterDefinition =
        new TypeParameterDefinition(
          name,
          typeParameters,
          lowerBound,
          defTypeParameters => Some(bound(defTypeParameters))
        )

      override def toString: String = s"TypeParameterDefinition($name)"
    }
    object TypeParameterDefinition {

      /** An unbounded proper type parameter (bounded by `Nothing` and `Any`); `name` is made fresh. */
      def apply(name: String): TypeParameterDefinition = new TypeParameterDefinition(name, Nil, _ => None, _ => None)
    }

    def partition[A, B, C](scoped: ValDefs[A])(f: A => Either[B, C]): Either[ValDefs[B], ValDefs[C]]

    def closeScope[A](scoped: ValDefs[Expr[A]]): Expr[A]

    def traverse: fp.ApplicativeTraverse[ValDefs]

    /** DirectStyle instance for ValDefs.
      *
      * '''Safety:''' `ValDefs` accumulates definitions, so zero `runSafe` calls produce empty definitions and multiple
      * calls correctly merge them — matching the behavior of `map2`. This instance is safe to use without restrictions.
      *
      * @since 0.3.0
      */
    def directStyle: fp.DirectStyle[ValDefs]
  }
  implicit final val ValDefsTraverse: fp.ApplicativeTraverse[ValDefs] = ValDefs.traverse
  implicit final val ValDefsDirectStyle: fp.DirectStyle[ValDefs] = ValDefs.directStyle

  implicit final class ValDefsMethods[A](private val scoped: ValDefs[A]) {

    def partition[B, C](f: A => Either[B, C]): Either[ValDefs[B], ValDefs[C]] = ValDefs.partition(scoped)(f)

    def close[B](implicit ev: A <:< Expr[B]): Expr[B] = use(ev(_))

    def use[B](f: A => Expr[B]): Expr[B] = ValDefs.closeScope(scoped.map(f))
  }

  /** Allow us to build def, when we might need to call it recursively and we want to aggregate errors.
    *
    * One use case could be building some def, where:
    *   - we want to construct the type class method's body
    *   - we want to reuse the same transformation logic and "cache" it as a def
    *   - we want it to take some arguments
    *   - we want to handle recursive data types
    *   - the whole computation is fallible, and we would like to aggregate "parallel" errors
    *
    * as such case requires us to know the return type at the time of building the def, but also having the reference to
    * the def that will be build. It also becomes impossible to use: `Expr.quotes { def ... =  ... }` approach with
    * direct style (it has no error aggregation and a def is a statement).
    *
    * {{{
    * // Simple case (where builder is not actually needed)
    * ValDefBuilder.of1[A, Return]("myMethod", "a").buildWith { (self: Expr[A] => Expr[Return], a: Expr[A]) =>
    *   // use self and a
    *   createExprB(self, a): Expr[B]
    * } // : ValDefs[Expr[A] => Expr[Return]]
    *
    * // More complex case (where builder is needed to aggregate errors)
    * ValDefBuilder.of1[A, Return]("myMethod2", "a").traverse[MIO, Return] { (self: Expr[A] => Expr[Return], a: Expr[A]) =>
    *   // use a
    *   createExprBOrError(self, a): MIO[Expr[Return]]
    * }.map(_.build) // : MIO[ValDefs[Expr[A] => Expr[Return]]]
    * }}}
    *
    * If we are not taking arguments, do not need recursion nor error aggregation, we can use [[ValDefs]] to create a
    * def.
    *
    * @since 0.2.0
    *
    * @param Signature
    *   def signature, as used by a macro, e.g. `Expr[A] => Expr[Return]`, `Expr[A], Expr[B] => Expr[Return]`, etc.
    * @param Return
    *   return type of the def, as used by a macro, e.g. `Return`, `Return`, etc.
    * @param Value
    *   current value of a builder - when it becomes Expr of Return, we can build the def returning this Expr
    */
  type ValDefBuilder[Signature, Return, Value]

  val ValDefBuilder: ValDefBuilderModule
  trait ValDefBuilderModule { this: ValDefBuilder.type =>

    def ofVal[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Unit]
    def ofVar[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned] => Expr[Unit]]
    def ofLazy[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]]

    // format: off
    def ofDef0[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]]
    def ofDef1[A: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[Expr[A] => Expr[Return], Return, (Expr[A] => Expr[Return], Expr[A])]
    def ofDef2[A: Type, B: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B]) => Expr[Return], Return, ((Expr[A], Expr[B]) => Expr[Return], (Expr[A], Expr[B]))]
    def ofDef3[A: Type, B: Type, C: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C]) => Expr[Return], (Expr[A], Expr[B], Expr[C]))]
    def ofDef4[A: Type, B: Type, C: Type, D: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D]))]
    def ofDef5[A: Type, B: Type, C: Type, D: Type, E: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]))]
    def ofDef6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]))]
    def ofDef7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]))]
    def ofDef8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]))]
    def ofDef9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]))]
    def ofDef10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]))]
    def ofDef11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]))]
    def ofDef12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]))]
    def ofDef13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]))]
    def ofDef14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]))]
    def ofDef15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Return: Type](
        freshName: FreshName,
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]))]
    def ofDef16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]))]
    def ofDef17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]))]
    def ofDef18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]))]
    def ofDef19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]))]
    def ofDef20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]))]
    def ofDef21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType,
        freshU: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]))]
    def ofDef22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Return: Type](
        freshName: FreshName,
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType,
        freshU: FreshName = FreshName.FromType,
        freshV: FreshName = FreshName.FromType,
        // $COVERAGE-ON$
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Return], Return, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Return], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]))]
    // format: on

    /** Makes the definition of a builder created by `ofVal`, `ofLazy` or `ofDef0` an `implicit val`/`implicit lazy
      * val`/`implicit def` (on Scala 3 too), so implicit searches in the code using it (including the ones of macros
      * expanded in that code, e.g. a `summonInline` or a derivation of another library) find it:
      * {{{
      * ValDefBuilder.ofLazy[Show[Int]]("showInt").asImplicit.buildCachedWith(cache, "showInt")(_ => showIntExpr)
      * }}}
      *
      * Only the code that the definition is visible from can find it: the code given to `use` of its [[ValDefs]], or
      * the code given to `use` of `ValDefsCache.toValDefs`. Implicit `lazy val`s are never moved to the holder objects
      * (see `-Xmacro-settings:hearth.lazyValHolderThreshold`), where implicit searches would not see them.
      *
      * '''Throws''' a `HearthRequirementError` for any other builder: a `var` cannot be implicit, a `def` with
      * parameters would be an implicit conversion (see [[ofImplicitDef]] for an `implicit def` with implicit
      * parameters), and a builder whose value was already mapped or traversed may have exposed the non-implicit
      * definition to its body - call `asImplicit` right after `ofVal`/`ofLazy`/`ofDef0`.
      *
      * @since 0.4.8
      */
    def asImplicit[Signature, Returned, Value](
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefBuilder[Signature, Returned, Value]

    /** Starts building an `implicit def` which may take type parameters (also bounded, also type constructors) and an
      * implicit parameter list - a generic instance built from other instances, as derivations generate them for their
      * sibling instances:
      * {{{
      * implicit def codec[A](implicit a: Codec[A]): Codec[List[A]] = ...
      * implicit def functor[F[_]](implicit F: Functor[F]): Functor[Nested[F, *]] = ...
      * implicit def num[A <: AnyVal](implicit a: Codec[A]): Codec[Option[A]] = ...
      * }}}
      * (on Scala 3 too). It is found by implicit searches in the code given to `use` (including the ones of macros
      * expanded there). Its parameters are always implicit: a non-implicit parameter list would make it an implicit
      * conversion.
      *
      * The type parameters are given to `signature` and to the body as `UntypedType`s: `.as_??` for a proper type, a
      * type constructor can be applied with `UntypedType.applyTypeArgs` (or turned into a `Type.CtorN` with
      * `fromUntyped`). The body is given to `buildWith` or `buildCachedWith` of the returned [[ImplicitDefBuilder]].
      *
      * @param freshName
      *   name of the `def`
      * @param typeParameters
      *   the type parameters, empty for a `def` without type parameters
      * @param signature
      *   for the type parameters: the types of the implicit parameters (empty for a `def` without parameters) and the
      *   result type
      *
      * @since 0.4.8
      */
    def ofImplicitDef(freshName: FreshName, typeParameters: List[ValDefs.TypeParameterDefinition])(
        signature: List[UntypedType] => (List[??], ??)
    ): ImplicitDefBuilder = new ImplicitDefBuilder(freshName, typeParameters, signature)

    /** What the body of an `implicit def` built by [[ImplicitDefBuilder]] is computed for: its type parameters and its
      * implicit parameters.
      *
      * {{{
      * // implicit def showList[A](implicit a: Show[A]): Show[List[A]] = ...
      * builder.buildWith { ctx =>
      *   val a = ctx.typeParameters.head.as_??
      *   import a.Underlying as A
      *   val showA = ctx.implicitParameters.head.value.asInstanceOf[Expr[Show[A]]]
      *   ...
      * }
      * }}}
      *
      * Hearth creates it; more of the definition may be exposed here in future versions.
      *
      * @since 0.4.8
      */
    final class ImplicitDefContext private[typed] (
        typeParameterTypes: List[UntypedType],
        implicitParameterExprs: List[Expr_??]
    ) {

      /** The type parameters, in the order of `ofImplicitDef`'s `typeParameters`: `.as_??` for a proper type,
        * `UntypedType.applyTypeArgs` (or `fromUntyped` of a `Type.CtorN`) for a type constructor.
        */
      def typeParameters: List[UntypedType] = typeParameterTypes

      /** References to the implicit parameters, of the types returned by `ofImplicitDef`'s `signature`, in its order.
        */
      def implicitParameters: List[Expr_??] = implicitParameterExprs

      override def toString: String =
        s"ImplicitDefContext(typeParameters = $typeParameters, implicitParameters = $implicitParameters)"
    }

    /** An `implicit def` waiting for its body, created by [[ofImplicitDef]].
      *
      * Its lifecycle mirrors the one of [[ValDefBuilder]]: `buildWith` creates [[ValDefs]]; `forwardDeclare`,
      * `buildCachedWith` and `isBuilt` store it in a [[ValDefsCache]] under a key, to be emitted by `toValDefs`
      * together with the other cached definitions. It is not called by name (implicit searches find it), so there is no
      * `getNAry` for it - `isDeclared` tells whether it was forward-declared or built, e.g. for a recursive derivation
      * not to build it twice.
      *
      * The body gets an [[ImplicitDefContext]] with the type parameters and the implicit parameters, and has to conform
      * to the result type: Scala 3 reports it when the macro builds it, Scala 2 when the expansion is typed. It is
      * computed synchronously, when the definition is built (on Scala 3 the type parameters exist only then), so
      * compute anything that can fail before.
      *
      * @since 0.4.8
      */
    final class ImplicitDefBuilder private[typed] (
        private[typed] val freshName: FreshName,
        private[typed] val typeParameters: List[ValDefs.TypeParameterDefinition],
        private[typed] val signature: List[UntypedType] => (List[??], ??)
    ) {

      /** Builds the `def` with the `body` computed for the type parameters and the implicit parameters. */
      def buildWith(body: ImplicitDefContext => Expr_??): ValDefs[Unit] =
        buildImplicitDef(this, body)

      /** Declares that the `def` stored under `key` will be built, so that `isDeclared` tells a recursive derivation
        * not to build it again. `toValDefs` fails if it was not built.
        */
      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache = forwardDeclareImplicitDef(cache, key)

      /** Whether the `def` stored under `key` was forward-declared or built. */
      def isDeclared(cache: ValDefsCache, key: String): Boolean = isImplicitDefDeclared(cache, key)

      /** Whether the `def` stored under `key` was built. */
      def isBuilt(cache: ValDefsCache, key: String): Boolean = isImplicitDefBuilt(cache, key)

      /** Builds the `def` (like `buildWith`) and stores it under `key`.
        *
        * '''Throws''' a `HearthRequirementError` if `key` was already built - check `isBuilt` first.
        */
      def buildCachedWith(cache: ValDefsCache, key: String)(
          body: ImplicitDefContext => Expr_??
      ): ValDefsCache = buildCachedImplicitDef(cache, key, this, body)

      override def toString: String = s"ImplicitDefBuilder($freshName, $typeParameters)"
    }

    private[typed] def buildImplicitDef(
        builder: ImplicitDefBuilder,
        body: ImplicitDefContext => Expr_??
    ): ValDefs[Unit]
    private[typed] def buildCachedImplicitDef(
        cache: ValDefsCache,
        key: String,
        builder: ImplicitDefBuilder,
        body: ImplicitDefContext => Expr_??
    ): ValDefsCache
    private[typed] def forwardDeclareImplicitDef(cache: ValDefsCache, key: String): ValDefsCache
    private[typed] def isImplicitDefDeclared(cache: ValDefsCache, key: String): Boolean
    private[typed] def isImplicitDefBuilt(cache: ValDefsCache, key: String): Boolean

    def build[Signature, Returned](builder: ValDefBuilder[Signature, Returned, Expr[Returned]]): ValDefs[Signature]

    def buildCached[Signature, Returned](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): ValDefsCache

    def forwardDeclare[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefsCache

    def isBuilt[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): Boolean

    def partition[Signature, Returned, A, B, C](builder: ValDefBuilder[Signature, Returned, A])(
        f: A => Either[B, C]
    ): Either[ValDefBuilder[Signature, Returned, B], ValDefBuilder[Signature, Returned, C]]

    def traverse[Signature, Returned]: fp.Traverse[ValDefBuilder[Signature, Returned, *]]

    /** DirectStyle instance for ValDefBuilder.
      *
      * '''Safety:''' `ValDefBuilder` wraps exactly one `Mk` (build strategy) alongside the value. This means:
      *   - `runSafe` '''must''' be called exactly once inside `scoped` — calling it zero times will throw an
      *     `AssertionError`, and calling it more than once will silently discard metadata from earlier calls.
      *   - This is in contrast to types like `Either`/`Option`/`Try` where zero or multiple `runSafe` calls are safe.
      *
      * Because of these constraints, the implicit is placed inside `object unsafe` and requires an explicit import:
      * {{{
      * import ValDefBuilder.unsafe.*
      * }}}
      *
      * @since 0.3.0
      */
    def directStyle[Signature, Returned]: fp.DirectStyle[ValDefBuilder[Signature, Returned, *]]

    object unsafe {
      implicit final def ValDefBuilderDirectStyle[Signature, Returned]
          : fp.DirectStyle[ValDefBuilder[Signature, Returned, *]] =
        directStyle
    }
  }
  implicit final def ValDefBuilderTraverse[Signature, Returned]: fp.Traverse[ValDefBuilder[Signature, Returned, *]] =
    ValDefBuilder.traverse

  implicit final class ValDefBuilderMethods[Signature, Returned, A](
      private val builder: ValDefBuilder[Signature, Returned, A]
  ) {

    def partition[B, C](
        f: A => Either[B, C]
    ): Either[ValDefBuilder[Signature, Returned, B], ValDefBuilder[Signature, Returned, C]] =
      ValDefBuilder.partition(builder)(f)

    /** See `ValDefBuilder.asImplicit`.
      *
      * @since 0.4.8
      */
    def asImplicit: ValDefBuilder[Signature, Returned, A] = ValDefBuilder.asImplicit(builder)

    def buildWith(f: A => Expr[Returned]): ValDefs[Signature] = ValDefBuilder.build(builder.map(f))

    def build(implicit ev: A <:< Expr[Returned]): ValDefs[Signature] = buildWith(ev)

    def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache =
      ValDefBuilder.forwardDeclare(cache, key, builder)

    def isBuilt(cache: ValDefsCache, key: String): Boolean =
      ValDefBuilder.isBuilt(cache, key, builder)

    def buildCachedWith(cache: ValDefsCache, key: String)(f: A => Expr[Returned]): ValDefsCache =
      ValDefBuilder.buildCached(cache, key, builder.map(f))

    def buildCached(cache: ValDefsCache, key: String)(implicit ev: A <:< Expr[Returned]): ValDefsCache =
      buildCachedWith(cache, key)(ev)
  }

  /** Cache for defs, so that you can avoid computing everything inside nested [[ValDefs]]s when you need to construct
    * multiple defs.
    *
    * Assumes that cached values are distinguished by:
    *   - a key String
    *   - a list of input parameters' types
    *   - a return type
    *
    * We should provide the string key ourselves, to prevent e.g. accidentally creating the same def twice, in 2
    * branches, without noticing (defs would use fresh names, so they would be different)
    *
    * {{{
    * // Simple case (where builder is not actually needed)
    *
    * var cache = ValDefsCache.empty
    *
    * val myMethod = ValDefBuilder.of1[A, Return]("myMethod", "a")
    *
    * // This will let us use cache.get1[A, Return]("myMethod") to call the method
    * // before it's actually built, e.g. inside of if.
    * cache = myMethod.forwardDeclare(cache, "myMethod")
    *
    * myMethod.buildWith { (_, a: Expr[A]) =>
    *   // pass cache and a
    *   createExprB(cache, a): Expr[B]
    * } // : ValDefs[Expr[A] => Expr[Return]]
    * }}}
    *
    * {{{
    * // More complex case (where builder is needed to aggregate errors)
    *
    * val cacheLocal = ValDefsCache.mlocal
    *
    * def createExprBOrError(a): MIO[Return] = ... // using cacheLocal.get1[A, Return]("myMethod2")
    *
    * for {
    *   _ <- MIO.void
    *   myMethod2 = ValDefBuilder.of1[A, Return]("myMethod2", "a")
    *   // This will let us use cacheLocal.get1[A, Return]("myMethod") to call the method
    *   // before it's actually built, e.g. inside of if.
    *   _ <- cacheLocal.forwardDeclare(myMethod2, "myMethod2")
    *   myMethod2WithBody <- myMethod2.traverse[MIO, Return] { (_, a: Expr[A]) =>
    *     // use a, cache would be handled as a "global" variable
    *     createExprBOrError(a): MIO[Expr[Return]]
    *   }
    * } yield myMethod2WithBody.build // : MIO[ValDefs[Expr[A] => Expr[Return]]]
    * }}}
    *
    * @since 0.2.0
    */
  type ValDefsCache

  val ValDefsCache: ValDefsCacheModule
  trait ValDefsCacheModule { this: ValDefsCache.type =>

    def empty: ValDefsCache

    def mlocal: fp.effect.MLocal[ValDefsCache] = fp.effect.MLocal.unsafeSharedParallel(empty)

    // format: off
    def get0Ary[Returned: Type](cache: ValDefsCache, key: String): Option[Expr[Returned]]
    def get1Ary[A: Type, Returned: Type](cache: ValDefsCache, key: String): Option[Expr[A] => Expr[Returned]]
    def get2Ary[A: Type, B: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B]) => Expr[Returned]]
    def get3Ary[A: Type, B: Type, C: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]]
    def get4Ary[A: Type, B: Type, C: Type, D: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]]
    def get5Ary[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]]
    def get6Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]]
    def get7Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]]
    def get8Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]]
    def get9Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]]
    def get10Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]]
    def get11Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]]
    def get12Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]]
    def get13Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]]
    def get14Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]]
    def get15Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]]
    def get16Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]]
    def get17Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]]
    def get18Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]]
    def get19Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]]
    def get20Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]]
    def get21Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]]
    def get22Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]]
    // format: on

    def toValDefs(cache: ValDefsCache): ValDefs[Unit]
  }
  implicit final class ValDefsCacheMethods(private val cache: ValDefsCache) {

    // format: off
    def get0Ary[Returned: Type](key: String): Option[Expr[Returned]] = ValDefsCache.get0Ary(cache, key)
    def get1Ary[A: Type, Returned: Type](key: String): Option[Expr[A] => Expr[Returned]] = ValDefsCache.get1Ary(cache, key)
    def get2Ary[A: Type, B: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B]) => Expr[Returned]] = ValDefsCache.get2Ary(cache, key)
    def get3Ary[A: Type, B: Type, C: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]] = ValDefsCache.get3Ary(cache, key)
    def get4Ary[A: Type, B: Type, C: Type, D: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]] = ValDefsCache.get4Ary(cache, key)
    def get5Ary[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]] = ValDefsCache.get5Ary(cache, key)
    def get6Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]] = ValDefsCache.get6Ary(cache, key)
    def get7Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]] = ValDefsCache.get7Ary(cache, key)
    def get8Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]] = ValDefsCache.get8Ary(cache, key)
    def get9Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]] = ValDefsCache.get9Ary(cache, key)
    def get10Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]] = ValDefsCache.get10Ary(cache, key)
    def get11Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]] = ValDefsCache.get11Ary(cache, key)
    def get12Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]] = ValDefsCache.get12Ary(cache, key)
    def get13Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]] = ValDefsCache.get13Ary(cache, key)
    def get14Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]] = ValDefsCache.get14Ary(cache, key)
    def get15Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]] = ValDefsCache.get15Ary(cache, key)
    def get16Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]] = ValDefsCache.get16Ary(cache, key)
    def get17Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]] = ValDefsCache.get17Ary(cache, key)
    def get18Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]] = ValDefsCache.get18Ary(cache, key)
    def get19Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]] = ValDefsCache.get19Ary(cache, key)
    def get20Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]] = ValDefsCache.get20Ary(cache, key)
    def get21Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]] = ValDefsCache.get21Ary(cache, key)
    def get22Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]] = ValDefsCache.get22Ary(cache, key)
    // format: on

    def toValDefs: ValDefs[Unit] = ValDefsCache.toValDefs(cache)
  }

  /** Allow us to build Lambda, when we don't know the return type and we want to aggregate errors.
    *
    * One use case could be building some lambda, where:
    *   - depending on available implicits, the final result would have a different return type
    *   - the whole computation is fallible, and we would like to aggregate "parallel" errors
    *
    * as such case makes it impossible to use: `(Expr[A], Expr[B], ...) => { ... }` approach (unknown return type) with
    * direct style (it has no error aggregation).
    *
    * {{{
    * // Simple case (where builder is not actually needed)
    * LambdaBuilder.of1[A]("a").buildWith { (a: Expr[A]) =>
    *   // use a
    *   createExprB(a): Expr[B]
    * } // : Expr[A => B]
    *
    * // More complex case (where builder is needed to aggregate errors)
    * LambdaBuilder.of1[A]("a").traverse[MIO, B] { (a: Expr[A]) =>
    *   // use a
    *   createExprBOrError(a): MIO[Expr[B]]
    * }.map(_.build) // : MIO[Expr[A => B]]
    * }}}
    *
    * If we don't need to aggregate errors, we can use direct-style to combine partial results inside the lambda body.
    *
    * {{{
    * Expr.quote { (a: A) => Expr.unquote(createExprB(Expr.quote(a))) } // : Expr[A => B]
    * }}}
    *
    * If we are not building a lambda, but a normal expression we can use [[ValDefs]] with Applicative/Parallel/Traverse
    * combinators.
    *
    * @since 0.1.0
    *
    * @param From
    *   lambda signature without return type (e.g. `A => *`, `(A, B) => *`, ...) - if we just used A, (A, B), (A, B, C),
    *   we would define all lambdas as tupled, and we don't want that
    * @param To
    *   current result - when we reach the point that it's Expr of sth, we can build the lambda returning this Expr
    */
  type LambdaBuilder[From[_], To]

  val LambdaBuilder: LambdaBuilderModule
  trait LambdaBuilderModule { this: LambdaBuilder.type =>

    // format: off
    def of1[A: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[A => *, Expr[A]]
    def of2[A: Type, B: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B) => *, (Expr[A], Expr[B])]
    def of3[A: Type, B: Type, C: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C) => *, (Expr[A], Expr[B], Expr[C])]
    def of4[A: Type, B: Type, C: Type, D: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D) => *, (Expr[A], Expr[B], Expr[C], Expr[D])]
    def of5[A: Type, B: Type, C: Type, D: Type, E: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E])]
    def of6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F])]
    def of7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G])]
    def of8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H])]
    def of9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I])]
    def of10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J])]
    def of11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K])]
    def of12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L])]
    def of13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M])]
    def of14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N])]
    def of15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O])]
    def of16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P])]
    def of17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q])]
    def of18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R])]
    def of19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S])]
    def of20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T])]
    def of21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType,
        freshU: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U])]
    def of22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type](
        // $COVERAGE-OFF$
        freshA: FreshName = FreshName.FromType,
        freshB: FreshName = FreshName.FromType,
        freshC: FreshName = FreshName.FromType,
        freshD: FreshName = FreshName.FromType,
        freshE: FreshName = FreshName.FromType,
        freshF: FreshName = FreshName.FromType,
        freshG: FreshName = FreshName.FromType,
        freshH: FreshName = FreshName.FromType,
        freshI: FreshName = FreshName.FromType,
        freshJ: FreshName = FreshName.FromType,
        freshK: FreshName = FreshName.FromType,
        freshL: FreshName = FreshName.FromType,
        freshM: FreshName = FreshName.FromType,
        freshN: FreshName = FreshName.FromType,
        freshO: FreshName = FreshName.FromType,
        freshP: FreshName = FreshName.FromType,
        freshQ: FreshName = FreshName.FromType,
        freshR: FreshName = FreshName.FromType,
        freshS: FreshName = FreshName.FromType,
        freshT: FreshName = FreshName.FromType,
        freshU: FreshName = FreshName.FromType,
        freshV: FreshName = FreshName.FromType
        // $COVERAGE-ON$
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V])]
    // format: on

    def build[From[_], To: Type](builder: LambdaBuilder[From, Expr[To]]): Expr[From[To]]

    def partition[From[_], A, B, C](builder: LambdaBuilder[From, A])(
        f: A => Either[B, C]
    ): Either[LambdaBuilder[From, B], LambdaBuilder[From, C]]

    def traverse[From[_]]: fp.Traverse[LambdaBuilder[From, *]]

    /** DirectStyle instance for LambdaBuilder.
      *
      * '''Safety:''' `LambdaBuilder` wraps exactly one `Mk` (build strategy) alongside the value. This means:
      *   - `runSafe` '''must''' be called exactly once inside `scoped` — calling it zero times will throw an
      *     `AssertionError`, and calling it more than once will silently discard metadata from earlier calls.
      *   - This is in contrast to types like `Either`/`Option`/`Try` where zero or multiple `runSafe` calls are safe.
      *
      * Because of these constraints, the implicit is placed inside `object unsafe` and requires an explicit import:
      * {{{
      * import LambdaBuilder.unsafe.*
      * }}}
      *
      * @since 0.3.0
      */
    def directStyle[From[_]]: fp.DirectStyle[LambdaBuilder[From, *]]

    object unsafe {
      implicit final def LambdaBuilderDirectStyle[From[_]]: fp.DirectStyle[LambdaBuilder[From, *]] = directStyle
    }
  }
  implicit final def LambdaBuilderTraverse[From[_]]: fp.Traverse[LambdaBuilder[From, *]] = LambdaBuilder.traverse

  implicit final class LambdaBuilderMethods[From[_], A](private val builder: LambdaBuilder[From, A]) {

    def partition[B, C](f: A => Either[B, C]): Either[LambdaBuilder[From, B], LambdaBuilder[From, C]] =
      LambdaBuilder.partition(builder)(f)

    def buildWith[To: Type](f: A => Expr[To]): Expr[From[To]] = LambdaBuilder.build(builder.map(f))

    def build[To: Type](implicit ev: A <:< Expr[To]): Expr[From[To]] = buildWith(ev)
  }

  // --- Expression destructuring ---

  /** A decomposed expression representing the high-level intent of a compiler AST.
    *
    * Unlike a raw AST mirror, `DestructuredExpr` captures **semantic** structure: a [[DestructuredExpr.MethodCall]]
    * holds a resolved [[Method]] from Hearth's API plus an ordered list of what was applied (instance, type args, value
    * args). This maps directly to [[Method.fold]] for reconstruction.
    *
    * Parsing is total and maximal: every sub-expression is recursively destructured; only the smallest unresolvable
    * leaf becomes [[DestructuredExpr.NonDestructurable]]. Compiler noise (Scala 3 `Inlined` wrappers, etc.) is stripped
    * automatically.
    *
    * '''Block-shaped DSLs.''' Local `val`s of a [[DestructuredExpr.Block]] become [[DestructuredExpr.ValDefinition]]s
    * and references to them [[DestructuredExpr.LocalReference]]s sharing the same [[DestructuredExpr.LocalBinding]]
    * instance (likewise [[DestructuredExpr.Lambda.Param]] and [[DestructuredExpr.Lambda.ParamRef]]), so uses can be
    * linked to declarations by identity. `import`s and other local definitions have their own nodes.
    * [[DestructuredExpr.findReferences]] finds references to bindings anywhere in the underlying tree, and
    * [[DestructuredExpr.MethodCall.receiver]] reads `implicit class` and `extension` methods alike.
    *
    * '''Tuples.''' A tuple literal `(a, b)` is a [[DestructuredExpr.MethodCall]] of `apply` on the `Tuple2` companion
    * [[DestructuredExpr.Singleton]] (with the element types as `AppliedTypes`), the same as `Tuple2(a, b)` - on Scala 2
    * and, since 0.4.6, on Scala 3. On Scala 3, a tuple of more than 22 elements is `scala.runtime.TupleXXL.apply` with
    * the elements as one [[DestructuredExpr.Varargs]], typed as the tuple.
    *
    * '''Recovering a singleton / enum value (the `Type.Ctor` idiom).''' To pull a singleton or (Java/Scala) enum value
    * back out of a destructured expression, collect the [[DestructuredExpr.Singleton]] nodes (its `name` is the module
    * path) or match a node's `tpe` against a `Type.Ctor` extractor. Beware: on Scala 2 the typer WIDENS singleton
    * types, so a lambda parameter ascribed `Color.Black.type` shows up as `Color` in `Lambda.Param.tpe`; use
    * [[DestructuredExpr.Lambda.Param]]'s `declaredTpe` (the syntactic type, singleton preserved; on Scala 3 the two are
    * equal) when you need to `Type.Ctor`-match a selected singleton:
    *
    * {{{
    * // e.g. lambda `(c: Color.Black.type) => ...` fed through the fixtures:
    * DestructuredExpr.extractLambda(expr) match {
    *   case Right(info) =>
    *     info.params.map(_.declaredTpe.plainPrint) // "Color.Black.type" (not the widened "Color")
    *   case Left(error) => // ...
    * }
    *
    * // Collect every singleton/enum reference in a parsed tree:
    * DestructuredExpr.parse(expr).collect {
    *   case s: DestructuredExpr.Singleton => s.name // "None", "Nil", "Color.Black", ...
    * }
    * }}}
    *
    * @see
    *   [[DestructuredExpr.Lambda.Param]] (`tpe` vs `declaredTpe`) for the widened-vs-syntactic parameter type
    *   distinction
    *
    * @since 0.4.0
    */
  sealed trait DestructuredExpr {

    val tpe: ??

    def toUntypedExpr: UntypedExpr

    def plainPrint: String

    /** Position of the source tree this node was parsed from, if the compiler kept one.
      *
      * Use it to report errors at the offending sub-expression (e.g. `Environment.reportErrorAndAbort(msg, pos)`)
      * instead of at the whole macro call.
      *
      * @since 0.4.3
      */
    def position: Option[Position] = UntypedExpr.position(toUntypedExpr)

    /** Every reference to one of `bindings` anywhere inside this expression, in source order.
      *
      * Unlike [[collect]] (which follows the semantic [[children]] and stops at [[DestructuredExpr.NonDestructurable]]
      * leaves), this walks the '''complete''' underlying compiler tree - so references nested in pattern matches,
      * `if`s, `try`s, local `def`s, etc. are found too. Matching is by symbol identity, never by name: shadowing
      * declarations with the same name are not reported.
      *
      * Typical uses: rejecting references to DSL-only bindings inside user-supplied functions, or finding which lambda
      * parameters are actually used ([[DestructuredExpr.Lambda.unusedParams]]).
      *
      * @since 0.4.3
      */
    final def findReferences(bindings: Iterable[DestructuredExpr.Binding]): List[DestructuredExpr.Reference] = {
      val bySymbol = bindings.iterator.collect {
        case binding if binding.bindingSymbol != null => binding.bindingSymbol -> binding
      }.toMap
      if (bySymbol.isEmpty) Nil else Expr.destructuredReferences(toUntypedExpr, bySymbol)
    }

    /** Whether `binding` is referenced anywhere inside this expression - see [[findReferences]].
      *
      * @since 0.4.3
      */
    final def references(binding: DestructuredExpr.Binding): Boolean = findReferences(List(binding)).nonEmpty

    final def children: List[DestructuredExpr] = this match {
      case _: DestructuredExpr.Literal           => Nil
      case _: DestructuredExpr.Singleton         => Nil
      case _: DestructuredExpr.NonDestructurable => Nil
      case _: DestructuredExpr.Lambda.ParamRef   => Nil
      case _: DestructuredExpr.LocalReference    => Nil
      case _: DestructuredExpr.LocalDefinition   => Nil
      case imp: DestructuredExpr.Import          => List(imp.qualifier)
      case vd: DestructuredExpr.ValDefinition    => List(vd.rhs)
      case mc: DestructuredExpr.MethodCall       =>
        mc.applied.flatMap {
          case ai: DestructuredExpr.MethodCall.AppliedInstance => List(ai.value)
          case _: DestructuredExpr.MethodCall.AppliedTypes     => Nil
          case av: DestructuredExpr.MethodCall.AppliedValues   => av.args
        }
      case lam: DestructuredExpr.Lambda => List(lam.body)
      case b: DestructuredExpr.Block    => b.statements :+ b.result
      case va: DestructuredExpr.Varargs => va.elements
    }

    final def collect[B](pf: PartialFunction[DestructuredExpr, B]): List[B] = {
      val buffer = new scala.collection.mutable.ListBuffer[B]
      def go(node: DestructuredExpr): Unit = {
        if (pf.isDefinedAt(node)) buffer += pf(node)
        node.children.foreach(go)
      }
      go(this)
      buffer.result()
    }
  }
  object DestructuredExpr {

    /** Parse a typed expression into a [[DestructuredExpr]].
      *
      * Start here, then either pattern-match on the node types (`MethodCall`, `Lambda`, `Singleton`, `Literal`,
      * `Block`, `ValDefinition`, `LocalReference`, `Import`, `LocalDefinition`, `Varargs`, `NonDestructurable`) or use
      * the `extract*` helpers ([[extractFieldPath]], [[extractLambda]]). To recover a singleton / enum value, collect
      * [[Singleton]] nodes or `Type.Ctor`-match a node's `tpe` — see the [[DestructuredExpr]] trait doc for the worked
      * idiom (and the `declaredTpe` caveat on Scala 2).
      *
      * @see
      *   [[DestructuredExpr]] for the node types and the singleton/enum-extraction example
      *
      * @since 0.4.0
      *
      * @param expr
      *   the typed expression to destructure
      * @return
      *   the semantic decomposition of `expr`
      */
    final def parse[A: Type](expr: Expr[A]): DestructuredExpr = destructureExpr(UntypedExpr.fromTyped(expr))

    /** Parse an untyped expression into a [[DestructuredExpr]].
      *
      * @since 0.4.0
      */
    final def parseUntyped(expr: UntypedExpr): DestructuredExpr = destructureExpr(expr)

    /** Every call of one of `methods` anywhere in `expr`, as a [[MethodCall]] (with its typed [[MethodCall.method]],
      * its type arguments - explicit or inferred - and value arguments in [[MethodCall.applied]], its
      * [[MethodCall.receiver]] and its position), in tree order.
      *
      * Like [[DestructuredExpr.findReferences]], it walks the '''complete''' compiler tree of `expr` - also inside
      * lambdas, pattern matches, local definitions and code that macros generated (e.g. in an instance returned by
      * `Expr.summonImplicit`) - and matches the methods by identity, never by name; only each call found is
      * destructured. Calls nested in the receiver or the arguments of a found call are found too, after it.
      *
      * {{{
      * // the types that `placeholder[A]` of MyLib was called with in the summoned instance
      * val placeholders = Type.of[MyLib.type].asUntyped.unsortedMethodsNamed("placeholder")
      * DestructuredExpr.findCalls(summoned, placeholders*).flatMap(_.applied).collect {
      *   case types: DestructuredExpr.MethodCall.AppliedTypes => types.typeArgs.head
      * }
      * }}}
      *
      * A call that cannot be destructured as a [[MethodCall]] (e.g. of a method that is not a member of its receiver's
      * type) is skipped.
      *
      * @since 0.4.8
      */
    final def findCalls[A](expr: Expr[A], methods: UntypedMethod*): List[MethodCall] =
      if (methods.isEmpty) Nil
      else
        Expr.destructuredCalls(UntypedExpr.fromTyped(expr), methods.toList).flatMap { call =>
          destructureExpr(call) match {
            case methodCall: MethodCall => List(methodCall)
            case _                      => Nil
          }
        }

    /** Extract a field access path from a lambda like `_.field1.field2`.
      *
      * Walks the [[MethodCall]] chain: each call with only an [[MethodCall.AppliedInstance]] and no value/type args is
      * a field access step.
      *
      * @since 0.4.0
      */
    final def extractFieldPath[A: Type, B: Type](lambda: Expr[A => B]): Either[String, FieldPath] = {
      val parsed = parseUntyped(UntypedExpr.fromTyped(lambda))
      parsed match {
        case lam: Lambda =>
          lam.params match {
            case List(param) =>
              collectFieldSteps(lam.body, param).flatMap {
                case Nil      => Left("Empty field path - the lambda body must access at least one field")
                case segments => Right(new FieldPath(Type[A].as_??, segments))
              }
            case params => Left(s"Expected a single-parameter lambda, got ${params.size} parameters")
          }
        case _ =>
          Left(s"Expected a lambda expression, got ${parsed.plainPrint}")
      }
    }

    private def collectFieldSteps(
        expr: DestructuredExpr,
        rootParam: Lambda.Param
    ): Either[String, List[FieldPathSegment]] = expr match {
      case mc: MethodCall =>
        mc.applied match {
          case List(ai: MethodCall.AppliedInstance) =>
            val segment = new FieldPathSegment(mc.method.name, ai.value.tpe, mc.tpe, mc.method)
            collectFieldSteps(ai.value, rootParam).map(_ :+ segment)
          case _ =>
            Left(s"Expected a field access (method with only an instance), got ${expr.plainPrint}")
        }
      case ref: Lambda.ParamRef if ref.param eq rootParam =>
        Right(Nil)
      case _ =>
        Left(s"Expected a field access chain on the lambda parameter, got ${expr.plainPrint}")
    }

    /** Extract lambda parameters and body from an expression.
      *
      * @since 0.4.0
      */
    final def extractLambda[A: Type](expr: Expr[A]): Either[String, LambdaInfo] = {
      val parsed = parse[A](expr)
      parsed match {
        case lam: Lambda =>
          Right(new LambdaInfo(lam.params, lam.body))
        case _ =>
          Left(s"Expected a lambda expression, got ${parsed.plainPrint}")
      }
    }

    /** Skips the wrappers that Scala 3 puts around a context-function argument (`Ctx ?=> A => B`) so that the "real"
      * lambda underneath can be inspected - a no-op for anything else (and on Scala 2, which has no context functions).
      *
      * Depending on how the argument was passed, the compiler may produce:
      *   - a contextual lambda `(ctx: Ctx) ?=> (a => ...)` - [[Lambda.isContextual]], or
      *   - a block binding the resolved `given` to a synthetic val, `{ val contextual$1 = summon[Ctx]; (a => ...) }` -
      *     a [[Block]] whose statements are only [[ValDefinition]]s of implicit/synthetic bindings.
      *
      * Both are peeled, repeatedly. References to the skipped contextual parameters/bindings may remain in the body
      * (e.g. as implicit evidence arguments of DSL marker methods).
      *
      * @since 0.4.3
      */
    final def skipContextualWrappers(expr: DestructuredExpr): DestructuredExpr = expr match {
      case lambda: Lambda if lambda.isContextual => skipContextualWrappers(lambda.body)
      case block: Block if block.statements.forall {
            case vd: ValDefinition => vd.binding.isImplicit || vd.binding.isSynthetic
            case _                 => false
          } =>
        skipContextualWrappers(block.result)
      case other => other
    }

    // --- Bindings ---

    /** A named binding introduced by the destructured code: a lambda parameter ([[Lambda.Param]]) or a local
      * `val`/`var`/`lazy val` ([[LocalBinding]]).
      *
      * Bindings have '''identity''': the very same instance is shared by the definition and by every reference to it
      * ([[Lambda.ParamRef]], [[LocalReference]]), so compare them with `eq` - never by name (names can be shadowed).
      *
      * @since 0.4.3
      */
    // Not `sealed`: a sealed parent whose child (`Lambda.Param`) is nested in a sibling's companion makes Scaladoc of
    // downstream projects fail with a CyclicReference when reading this TASTy (Param -> object Lambda -> class Lambda ->
    // Param). Only Hearth can implement it anyway (`bindingSymbol` is `private[hearth]`).
    trait Binding {
      def name: String
      def tpe: ??
      private[hearth] def bindingSymbol: Any
    }

    /** A local `val`/`var`/`lazy val` (or a parameter of an enclosing method, when [[isExternal]]).
      *
      * @since 0.4.3
      *
      * @param name
      *   the source name of the binding
      * @param tpe
      *   the declared (or inferred) type of the binding
      * @param isMutable
      *   whether it is a `var`
      * @param isLazy
      *   whether it is a `lazy val`
      * @param isImplicit
      *   whether it is an `implicit val` / `given` (including the synthetic `contextual$N` vals Scala 3 introduces when
      *   it resolves a context function's parameter)
      * @param isSynthetic
      *   whether the compiler generated it
      * @param isExternal
      *   `true` when the binding is defined OUTSIDE of the destructured expression (a local val or a parameter of the
      *   method enclosing the macro call): there is no [[ValDefinition]] for it, only [[LocalReference]]s
      * @param position
      *   position of the definition
      */
    class LocalBinding private[hearth] (
        val name: String,
        val tpe: ??,
        val isMutable: Boolean,
        val isLazy: Boolean,
        val isImplicit: Boolean,
        val isSynthetic: Boolean,
        val isExternal: Boolean,
        val position: Option[Position],
        private[hearth] val bindingSymbol: Any
    ) extends Binding {

      // Set by the platform parser after construction: a new constructor parameter would break binary compatibility.
      private[hearth] var parseRhs: () => Option[DestructuredExpr] = () => None
      private[hearth] var inlineProxy: Boolean = false

      /** Whether this is a proxy that Scala 3 inlining binds `this` or an argument of an `inline def` to (`val
        * Builder_this = new Builder(...)`), rather than a `val` the user wrote. Always `false` on Scala 2.
        *
        * A macro called from an `inline def` receives references to such proxies instead of the expressions the user
        * passed, and their [[rhs]] holds those expressions. Following the [[rhs]] of a user's `val` instead would
        * duplicate an expression that the program already evaluated once.
        *
        * @since 0.4.8
        */
      def isInlineProxy: Boolean = inlineProxy

      /** The right-hand side this binding was initialized with (`val name = rhs`), destructured.
        *
        * For a binding defined in the destructured expression it is the [[ValDefinition.rhs]]. For an [[isExternal]]
        * one it is read from the definition outside of the parsed expression: a local `val`/`var`/`lazy val` of the
        * method enclosing the macro call, or (on Scala 3) a proxy that inlining binds an argument or `this` of an
        * `inline def` to (`val Builder_this = new Builder(...)`), whose reference is all that a macro called from the
        * `inline def` receives. `None` for parameters, and when the compiler does not give the definition's tree.
        *
        * @since 0.4.8
        */
      lazy val rhs: Option[DestructuredExpr] = parseRhs()
    }

    /** A reference to a [[Binding]] found by [[DestructuredExpr.findReferences]].
      *
      * @since 0.4.3
      */
    class Reference private[hearth] (val binding: Binding, val position: Option[Position])

    // --- Node types ---
    //
    // The node classes are not `final`: Scala 2 drops the outer reference from a final inner class, and then cannot
    // check it in a type test (`case call: DestructuredExpr.MethodCall`), which it reports as a warning in user code.

    /** A resolved method/field call with its applied arguments.
      *
      * `method` is the resolved [[Method]] from Hearth's API. `applied` mirrors `method.expectations` in order — each
      * entry corresponds to one step of the [[Method]] builder chain. To reconstruct, walk `method.fold` feeding each
      * [[MethodCall.Applied]] entry.
      *
      * @since 0.4.0
      */
    class MethodCall private[hearth] (
        val tpe: ??,
        val method: Method,
        appliedPerClause: List[MethodCall.Applied],
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {

      /** The steps of this call, aligned with `method.expectations`: value arguments of parameter clauses that
        * [[Method]] applies in one [[Method.ApplyValues]] step are merged into one [[MethodCall.AppliedValues]].
        */
      lazy val applied: List[MethodCall.Applied] = {
        val clausesPerValuesStep = method.expectations.collect { case MethodExpectation.NeedsValues(parameters) =>
          parameters.size
        }
        val valueClauses = appliedPerClause.count(_.isInstanceOf[MethodCall.AppliedValues])
        // Platform trees can carry clauses the expectations do not know about; then we cannot tell how to merge them.
        if (clausesPerValuesStep.sum != valueClauses || clausesPerValuesStep.forall(_ == 1)) appliedPerClause
        else {
          val result = List.newBuilder[MethodCall.Applied]
          var remaining = appliedPerClause
          var stepSizes = clausesPerValuesStep
          while (remaining.nonEmpty) remaining.head match {
            case _: MethodCall.AppliedValues =>
              val (merged, rest) = remaining.splitAt(stepSizes.head)
              result += new MethodCall.AppliedValues(merged.flatMap {
                case values: MethodCall.AppliedValues => values.args
                case _                                => Nil
              })
              remaining = rest
              stepSizes = stepSizes.tail
            case other =>
              result += other
              remaining = remaining.tail
          }
          result.result()
        }
      }
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = {
        val instance = applied.collectFirst { case ai: MethodCall.AppliedInstance =>
          ai.value match {
            case _: Lambda | _: Block => s"(${ai.value.plainPrint})."
            case other                => s"${other.plainPrint}."
          }
        }
        def values(av: MethodCall.AppliedValues): String = av.args.map(_.plainPrint).mkString("(", ", ", ")")
        if (method.isConstructor)
          // the type arguments of a constructor are a part of the constructed type
          s"new ${tpe.plainPrint}${applied.collect { case av: MethodCall.AppliedValues => values(av) }.mkString}"
        else {
          val arguments = applied.collect {
            case at: MethodCall.AppliedTypes  => at.typeArgs.map(_.plainPrint).mkString("[", ", ", "]")
            case av: MethodCall.AppliedValues => values(av)
          }
          s"${instance.getOrElse("")}${method.name}${arguments.mkString}"
        }
      }

      /** The value this method was called on, as written in the source, normalized across platforms.
        *
        * Usually this is just the [[MethodCall.AppliedInstance]]. However, a method added by an implicit class or an
        * implicit conversion (`x.method` desugared to `Wrapper(x).method`) has the conversion call as its instance;
        * then the conversion's argument (`x`) is returned, also when the implicit class is created explicitly (`new
        * Wrapper(x).method`, but not for constructors of classes that are not implicit). On Scala 3 extension methods
        * already have their receiver in the instance slot, so `implicit class` (both versions) and `extension` (Scala
        * 3) DSLs can be read with the same code.
        *
        * `None` for calls without a receiver (e.g. constructors, methods imported from a module).
        *
        * @since 0.4.3
        */
      def receiver: Option[DestructuredExpr] =
        applied.collectFirst { case ai: MethodCall.AppliedInstance => ai.value }.map {
          case wrapper: MethodCall if wrapper.method.asUntyped.isReceiverWrapper =>
            wrapper.applied
              .collectFirst { case av: MethodCall.AppliedValues => av.args }
              .collect { case List(single) => single }
              .getOrElse(wrapper)
          case direct => direct
        }
    }
    object MethodCall {

      /** One step of an applied method call, mapping to [[Method]] builder chain steps.
        *
        * @since 0.4.0
        */
      sealed trait Applied

      /** Instance expression (receiver). Maps to [[Method.OnInstance]].
        *
        * @since 0.4.0
        */
      class AppliedInstance private[hearth] (val value: DestructuredExpr) extends Applied

      /** Type arguments. Maps to [[Method.ApplyTypes]].
        *
        * @since 0.4.0
        */
      class AppliedTypes private[hearth] (val typeArgs: List[??]) extends Applied

      /** Value arguments of the parameter clauses applied in one [[Method.ApplyValues]] step (see
        * [[MethodExpectation.NeedsValues]]).
        *
        * @since 0.4.0
        */
      class AppliedValues private[hearth] (val args: List[DestructuredExpr]) extends Applied
    }

    /** A lambda expression: `(params) => body`, or a Scala 3 polymorphic lambda: `[A] => (a: A) => body` (see
      * [[typeParams]]).
      *
      * @since 0.4.0
      */
    class Lambda private[hearth] (
        val tpe: ??,
        val params: List[Lambda.Param],
        val body: DestructuredExpr,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {

      // Set by the platform parser after construction: a new constructor parameter would break binary compatibility.
      private[hearth] var contextual: Boolean = false
      private[hearth] var typeParameters: List[Lambda.TypeParam] = Nil

      /** Type parameters of a polymorphic lambda (`[A, B <: A] => (a: A, b: B) => body`, Scala 3 only), empty for any
        * other lambda.
        *
        * A polymorphic lambda is parsed into the same node on every Scala 3 version (before 3.10 the compiler
        * represents it as an anonymous `PolyFunction` subclass, since 3.10 as a closure returning a closure): its
        * [[tpe]] is the polymorphic function type, [[params]] are its value parameters and [[body]] is its body.
        *
        * @since 0.4.6
        */
      def typeParams: List[Lambda.TypeParam] = typeParameters

      /** Whether this is a polymorphic lambda: `[A] => (a: A) => body` (Scala 3 only).
        *
        * @since 0.4.6
        */
      def isPolymorphic: Boolean = typeParameters.nonEmpty

      /** Whether this is a context function literal (`(ctx: Ctx) ?=> body`, Scala 3 only).
        *
        * @see
        *   [[DestructuredExpr.skipContextualWrappers]]
        *
        * @since 0.4.3
        */
      def isContextual: Boolean = contextual

      /** Parameters that are not referenced anywhere in the body (see [[DestructuredExpr.findReferences]]).
        *
        * @since 0.4.3
        */
      def unusedParams: List[Lambda.Param] = {
        val used = body.findReferences(params).map(_.binding)
        params.filterNot(param => used.exists(_ eq param))
      }

      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = {
        val tps = if (typeParameters.isEmpty) "" else typeParameters.map(_.plainPrint).mkString("[", ", ", "] => ")
        val ps = params.map(p => s"${p.name}: ${p.tpe.plainPrint}").mkString(", ")
        val arrow = if (contextual) "?=>" else "=>"
        s"$tps($ps) $arrow ${body.plainPrint}"
      }
    }
    object Lambda {

      /** A type parameter of a polymorphic lambda (see [[Lambda.typeParams]]).
        *
        * @since 0.4.6
        *
        * @param name
        *   the source name of the type parameter
        * @param tpe
        *   the type parameter itself, as the types in the lambda's body refer to it: e.g. the type argument of
        *   `List.apply[A]` in `[A] => (a: A) => List(a)` is `=:=` to it. It is only valid within the lambda, so it must
        *   not end up in code generated outside of it
        * @param lowerBound
        *   `Nothing` unless declared (`[A >: Lower]`)
        * @param upperBound
        *   `Any` unless declared (`[A <: Upper]`)
        */
      class TypeParam private[hearth] (
          val name: String,
          val tpe: ??,
          val lowerBound: ??,
          val upperBound: ??
      ) {

        /** As declared in sources: `A`, `A <: Upper`, `A >: Lower <: Upper`. */
        def plainPrint: String = {
          val lower = if (lowerBound.Underlying =:= Type.of[Nothing]) "" else s" >: ${lowerBound.plainPrint}"
          val upper = if (upperBound.Underlying =:= Type.of[Any]) "" else s" <: ${upperBound.plainPrint}"
          name + lower + upper
        }
      }

      /** A lambda parameter.
        *
        * @since 0.4.0
        *
        * @param tpe
        *   the parameter type as seen by the compiler — WIDENED on Scala 2 (the typer widens singleton parameter types,
        *   so e.g. a Java-enum-value ascription `Color.Black.type` shows as `Color`).
        * @param declaredTpe
        *   the DECLARED / syntactic parameter type, with singletons preserved (from `tpt.original` on Scala 2); use
        *   this to recover e.g. a selected Java-enum value via `Type.Ctor` matching. On Scala 3 the compiler already
        *   retains the precise type, so `declaredTpe == tpe` there.
        */
      class Param private[hearth] (val name: String, val tpe: ??, val declaredTpe: ??) extends Binding {
        private[hearth] def this(name: String, tpe: ??) = this(name, tpe, tpe)

        // Set by the platform parser after construction: a new constructor parameter would break binary compatibility.
        private[hearth] var bindingSymbol: Any = null
      }

      /** Reference to a lambda parameter in the body.
        *
        * @since 0.4.0
        */
      class ParamRef private[hearth] (
          val tpe: ??,
          val param: Param,
          private[hearth] val rebuild: () => UntypedExpr
      ) extends DestructuredExpr {
        def toUntypedExpr: UntypedExpr = rebuild()
        def plainPrint: String = param.name
      }
    }

    /** A literal constant: `42`, `"hello"`, `true`, `null`, `()`, etc.
      *
      * @since 0.4.0
      */
    class Literal private[hearth] (
        val tpe: ??,
        val value: Any,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = value match {
        case s: String => s"\"$s\""
        case null      => "null"
        case ()        => "()"
        case c: Char   => s"'$c'"
        case l: Long   => s"${l}L"
        case f: Float  => s"${f}f"
        case other     => other.toString
      }
    }

    /** A singleton/module reference: `None`, `Nil`, companion objects.
      *
      * @since 0.4.0
      */
    class Singleton private[hearth] (
        val tpe: ??,
        val name: String,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = name
    }

    /** A block: `{ stmt1; stmt2; ...; result }`.
      *
      * @since 0.4.0
      */
    class Block private[hearth] (
        val tpe: ??,
        val statements: List[DestructuredExpr],
        val result: DestructuredExpr,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = {
        val stmts = (statements.map(_.plainPrint) :+ result.plainPrint).mkString("; ")
        s"{ $stmts }"
      }
    }

    /** A local `val`/`var`/`lazy val` definition - a statement of a [[Block]]: `val name = rhs`.
      *
      * Every [[LocalReference]] to it shares the same [[binding]] instance. [[tpe]] is `Unit` (it is a statement), the
      * defined value's type is `binding.tpe`. [[toUntypedExpr]] returns `{ val name = rhs; () }`, since a definition is
      * not a standalone expression.
      *
      * @since 0.4.3
      */
    class ValDefinition private[hearth] (
        val tpe: ??,
        val binding: LocalBinding,
        val rhs: DestructuredExpr,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      binding.parseRhs = () => Some(rhs)

      def toUntypedExpr: UntypedExpr = rebuild()
      override def position: Option[Position] = binding.position
      def plainPrint: String = {
        val keyword = if (binding.isMutable) "var" else if (binding.isLazy) "lazy val" else "val"
        s"$keyword ${binding.name} = ${rhs.plainPrint}"
      }
    }

    /** A reference to a local `val`/`var`/`lazy val`: either one defined by a [[ValDefinition]] in the destructured
      * expression (the same [[binding]] instance), or one defined outside of it (`binding.isExternal`).
      *
      * @since 0.4.3
      */
    class LocalReference private[hearth] (
        val tpe: ??,
        val binding: LocalBinding,
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = binding.name
    }

    /** An `import qualifier.{selectors}` statement of a [[Block]].
      *
      * The compiler has already resolved the names an import brings into scope (identifiers come out of destructuring
      * as resolved [[MethodCall]]s/[[Singleton]]s), so this node only describes the statement. [[toUntypedExpr]]
      * returns `{ import ...; () }`.
      *
      * @since 0.4.3
      *
      * @param qualifier
      *   the imported-from expression (e.g. a [[Lambda.ParamRef]] for `g => { import g._; ... }`)
      * @param selectors
      *   normalized to the same spelling on both Scala versions: `"*"` for a wildcard (`_` / `*`), `"name"`,
      *   `"name => renamed"`, `"name => _"` (hidden), `"given"` (Scala 3 given selector)
      */
    class Import private[hearth] (
        val tpe: ??,
        val qualifier: DestructuredExpr,
        val selectors: List[String],
        private[hearth] val rebuild: () => UntypedExpr,
        pos: Option[Position]
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      override def position: Option[Position] = pos
      def plainPrint: String = selectors match {
        case List(single) if !single.contains(" ") => s"import ${qualifier.plainPrint}.$single"
        case _                                     => s"import ${qualifier.plainPrint}.{${selectors.mkString(", ")}}"
      }
    }

    /** A local definition other than a `val`/`var` - a statement of a [[Block]] that DSLs usually want to reject at its
      * own position (with a precise message) rather than treat as an arbitrary expression. [[toUntypedExpr]] returns
      * `{ definition; () }`.
      *
      * @since 0.4.3
      *
      * @param kind
      *   one of `"def"`, `"class"`, `"trait"`, `"object"`, `"type"`
      * @param name
      *   the defined name
      */
    class LocalDefinition private[hearth] (
        val tpe: ??,
        val kind: String,
        val name: String,
        private[hearth] val rebuild: () => UntypedExpr,
        pos: Option[Position]
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      override def position: Option[Position] = pos
      def plainPrint: String = s"$kind $name"
    }

    /** A vararg (repeated) argument slot filled with individual elements: `method(a, b, c)` where the parameter is
      * declared as `xs: A*`.
      *
      * The whole slot is represented as **one** argument inside [[MethodCall.AppliedValues]], mirroring how
      * [[Method.ApplyValues]] expects a single `Expr[Seq[A]]` argument for a vararg parameter (see
      * [[Parameter.isVararg]]). [[tpe]] is the normalized `scala.collection.immutable.Seq[A]` on both platforms, and
      * the individual element expressions stay recoverable through [[elements]].
      *
      * Note: when the call site spreads an existing sequence (`method(seq*)`), there is no `Varargs` node — the slot is
      * simply the destructured sequence expression itself (already of type `Seq[A]`).
      *
      * [[toUntypedExpr]] synthesizes a `scala.collection.immutable.Seq(elements*)` expression, since the raw repeated
      * argument tree is not a valid standalone expression.
      *
      * @since 0.4.0
      */
    class Varargs private[hearth] (
        val tpe: ??,
        val elements: List[DestructuredExpr],
        private[hearth] val rebuild: () => UntypedExpr
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = rebuild()
      def plainPrint: String = elements.map(_.plainPrint).mkString(", ")
      // The rebuilt `Seq(elements*)` is synthesized, so it has no position of its own.
      override def position: Option[Position] = elements.iterator.flatMap(_.position).nextOption()
    }

    /** A sub-expression that could not be destructured into a semantic node.
      *
      * @since 0.4.0
      */
    class NonDestructurable private[hearth] (
        val tpe: ??,
        val raw: UntypedExpr,
        val description: String
    ) extends DestructuredExpr {
      def toUntypedExpr: UntypedExpr = raw
      def plainPrint: String = s"<non-destructurable: $description>"
    }
  }

  protected def destructureExpr(expr: UntypedExpr): DestructuredExpr

  /** A single step in a field access path, resolved against the [[Method]] API.
    *
    * @since 0.4.0
    */
  final class FieldPathSegment(
      val name: String,
      val sourceType: ??,
      val resultType: ??,
      val method: Method
  )

  /** A parsed field access path extracted from a lambda like `_.a.b.c`.
    *
    * @since 0.4.0
    */
  final class FieldPath(
      val root: ??,
      val segments: List[FieldPathSegment]
  ) {

    final def fieldNames: List[String] = segments.map(_.name)

    final def leafType: ?? = segments.last.resultType

    final def depth: Int = segments.size

    final def plainPrint: String = fieldNames.mkString("_.", ".", "")
  }

  /** Decomposed lambda information: parameters and body.
    *
    * @since 0.4.0
    */
  final class LambdaInfo(
      val params: List[DestructuredExpr.Lambda.Param],
      val body: DestructuredExpr
  )

  /** Utilities for working with annotation expressions returned by `Type.annotations`, `Method.annotations` and
    * `Parameter.annotations`.
    *
    * Annotation expressions are constructor invocations (`new MyAnnotation(args...)`), so their arguments can be
    * recovered structurally via [[DestructuredExpr]] - `constructorArguments` does exactly that. Combined with the
    * `annotationsOfType`/`hasAnnotationOfType` filters this allows reading annotations without dropping to
    * platform-specific APIs:
    *
    * {{{
    * // Read the Int argument of the first @MyAnnotation(n) on type A:
    * val n: Option[Int] = Type.annotationsOfType[A, MyAnnotation].headOption
    *   .flatMap(ann => Annotations.constructorArguments(ann))
    *   .flatMap(_.headOption)
    *   .flatMap { arg =>
    *     import arg.Underlying as ArgType
    *     arg.value.semiEval.toOption.collect { case n: Int => n }
    *   }
    * }}}
    *
    * @since 0.4.0
    */
  object Annotations {

    /** Filters annotation expressions to those whose type is a subtype of `Ann`, typing each result as `Expr[Ann]`.
      *
      * Subtype (`<:<`) matching is used (rather than `=:=`) so that a whole annotation hierarchy can be matched by its
      * common base type. The upcast is safe because each annotation expression carries its exact type.
      *
      * @since 0.4.0
      */
    def filterOfType[Ann: Type](annotations: List[Expr_??]): List[Expr[Ann]] =
      annotations.collect {
        case ann if ann.Underlying <:< Type[Ann] =>
          import ann.Underlying as ExactAnn
          ann.value.upcast[Ann]
      }

    /** Extracts the constructor arguments of an annotation expression (`new MyAnnotation(args...)`).
      *
      * Returns the argument expressions flattened across all parameter lists, in order, each with its exact type
      * (`Some(Nil)` for no-argument annotations). Returns `None` if the expression is not a constructor invocation.
      *
      * Individual arguments can then be decoded with `arg.value.semiEval` (after `import arg.Underlying`) or via
      * [[ExprCodec]]-based `Expr.unapply`.
      *
      * @since 0.4.0
      */
    def constructorArguments(annotation: Expr_??): Option[List[Expr_??]] =
      constructorArguments(annotation.value)

    /** Extracts the constructor arguments of an annotation expression (`new MyAnnotation(args...)`).
      *
      * Variant of the `Expr_??` overload for already-typed annotation expressions, e.g. those returned by
      * `annotationsOfType`.
      *
      * @since 0.4.0
      */
    def constructorArguments[A](annotation: Expr[A]): Option[List[Expr_??]] =
      DestructuredExpr.parseUntyped(UntypedExpr.fromTyped(annotation)) match {
        case mc: DestructuredExpr.MethodCall if mc.method.isConstructor =>
          Some(
            mc.applied
              .collect { case av: DestructuredExpr.MethodCall.AppliedValues => av.args }
              .flatten
              .map { arg =>
                import arg.tpe.Underlying as ArgType
                arg.toUntypedExpr.asTyped[ArgType].as_??
              }
          )
        case _ => None
      }

    /** Extracts the constructor arguments of an annotation expression and decodes each to its runtime value.
      *
      * Convenience over `constructorArguments` + `semiEval`: each argument is evaluated at macro time, so literal
      * arguments (e.g. the `"first_name"` in `@fieldName("first_name")`) come back as plain values. Arguments that
      * cannot be evaluated are returned as `Left` with the evaluation errors, without failing the whole list.
      *
      * Returns `None` if the expression is not a constructor invocation. Example:
      *
      * {{{
      * // Read the String argument of the first @fieldName(...) on a constructor parameter:
      * val name: Option[String] = param.annotationsOfType[fieldName].headOption
      *   .flatMap(ann => Annotations.decodedConstructorArguments(ann))
      *   .flatMap(_.headOption.flatMap(_.toOption))
      *   .collect { case s: String => s }
      * }}}
      *
      * @since 0.4.0
      */
    def decodedConstructorArguments(annotation: Expr_??): Option[List[Either[String, Any]]] =
      decodedConstructorArguments(annotation.value)

    /** Extracts the constructor arguments of an annotation expression and decodes each to its runtime value.
      *
      * Variant of the `Expr_??` overload for already-typed annotation expressions, e.g. those returned by
      * `annotationsOfType`.
      *
      * @since 0.4.0
      */
    def decodedConstructorArguments[A](annotation: Expr[A]): Option[List[Either[String, Any]]] =
      constructorArguments(annotation).map(_.map { arg =>
        (arg.value.semiEval: Either[NonEmptyVector[String], Any]).left.map(_.mkString(", "))
      })

    /** An argument of an annotation's constructor call, as the platform-specific code finds it in the tree. */
    sealed private[hearth] trait RawArgument
    private[hearth] object RawArgument {

      /** An argument written in the annotation (the name of a named argument is dropped). */
      case class Written(expr: UntypedExpr) extends RawArgument

      /** The elements passed to a vararg parameter, on Scala 3. */
      case class Repeated(elements: List[UntypedExpr]) extends RawArgument

      /** A sequence passed to a vararg parameter as `seq: _*` / `seq*`. */
      case class Spread(seq: UntypedExpr) extends RawArgument

      /** An argument left to the parameter's default. */
      case object Default extends RawArgument
    }

    /** `Seq[E]` of the `elements`, typed as `S` (= `Seq[E]`, the normalized type of a vararg parameter). */
    private def sequenceOf[S: Type](elements: List[UntypedExpr]): Expr[S] = {
      val element = Type.typeArguments[S].head
      import element.Underlying as E
      elements
        .foldLeft(Expr.quote(scala.collection.immutable.Seq.empty[E])) { (sequence, untyped) =>
          val next = untyped.asTyped[E]
          Expr.quote(Expr.splice(sequence) :+ Expr.splice(next))
        }
        .asInstanceOf[Expr[S]]
    }

    /** An annotation split into its type and the arguments of all its constructor parameters, see `Annotations.parse`.
      *
      * @since 0.4.7
      */
    final class ParsedAnnotation private[Annotations] (
        /** The annotation expression that was parsed. */
        val annotation: Expr_??,
        /** The constructor that the annotation calls. */
        val constructor: Method,
        /** Every value parameter of the [[constructor]], in declaration order across its parameter lists. */
        val arguments: ListMap[String, Existential[ParsedAnnotationArgument]]
    ) {

      /** The exact type of the annotation, with its type arguments. */
      def tpe: ?? = annotation.Underlying.as_??

      /** Whether the annotation is a subtype of `Ann`. */
      def isOfType[Ann: Type]: Boolean = annotation.Underlying <:< Type[Ann]

      /** The argument of the parameter `name`, typed as `A`, which the parameter's type has to be a subtype of.
        *
        * Returns `Left` with an error message if there is no such parameter, or if its type is not a subtype of `A`.
        */
      def argument[A: Type](name: String): Either[String, ParsedAnnotationArgument[A]] = arguments.get(name) match {
        case Some(argument) if argument.Underlying <:< Type[A] =>
          import argument.Underlying as Arg
          Right(argument.value.upcast[A])
        case Some(argument) =>
          Left(
            s"Parameter `$name` of annotation ${tpe.plainPrint} has type ${argument.Underlying.plainPrint}, which is not a subtype of ${Type.plainPrint[A]}"
          )
        case None =>
          Left(
            s"Annotation ${tpe.plainPrint} has no parameter `$name`, its parameters are: ${arguments.keys.mkString(", ")}"
          )
      }

      override def toString: String =
        arguments.view
          .map { case (name, argument) => s"$name = ${argument.value}" }
          .mkString(s"ParsedAnnotation(${tpe.plainPrint}: ", ", ", ")")
    }

    /** The argument of one parameter of a [[ParsedAnnotation]].
      *
      * An argument that was not written in the annotation has no [[valueExpr]]; the expression of its default, if the
      * parameter has one, is always available as [[defaultExpr]]. A vararg parameter is typed as `Seq[A]`, and its
      * [[valueExpr]] is always present (empty `Seq` when no element was passed).
      *
      * @since 0.4.7
      */
    final class ParsedAnnotationArgument[A] private[Annotations] (
        /** The constructor parameter this argument is passed to. */
        val parameter: Parameter,
        /** The argument as written in the annotation, `None` if it was left to its default. */
        val valueExpr: Option[Expr[A]],
        /** The default value of the parameter, `None` if it has no default. */
        val defaultExpr: Option[Expr[A]]
    ) {

      /** The name of the parameter. */
      def name: String = parameter.name

      /** The argument as written in the annotation, or the default of its parameter if it was not written. */
      def valueOrDefaultExpr: Option[Expr[A]] = valueExpr.orElse(defaultExpr)

      /** [[valueExpr]] evaluated at macro time with `Expr.semiEval`: `Left` if it could not be evaluated. */
      def value: Either[String, Option[A]] = valueExpr match {
        case Some(expr) => ParsedAnnotationArgument.eval(name, expr).map(Some(_))
        case None       => Right(None)
      }

      /** [[defaultExpr]] evaluated at macro time with `Expr.semiEval`: `Left` if it could not be evaluated. */
      def default: Either[String, Option[A]] = defaultExpr match {
        case Some(expr) => ParsedAnnotationArgument.eval(name, expr).map(Some(_))
        case None       => Right(None)
      }

      /** [[valueOrDefaultExpr]] evaluated at macro time with `Expr.semiEval`: `Left` if there is neither a value nor a
        * default, or if it could not be evaluated.
        */
      def valueOrDefault: Either[String, A] = valueOrDefaultExpr match {
        case Some(expr) => ParsedAnnotationArgument.eval(name, expr)
        case None       => Left(s"Parameter `$name` has neither an argument nor a default value")
      }

      private[Annotations] def upcast[B: Type](implicit A: Type[A]): ParsedAnnotationArgument[B] =
        new ParsedAnnotationArgument[B](parameter, valueExpr.map(_.upcast[B]), defaultExpr.map(_.upcast[B]))

      override def toString: String =
        valueExpr.map(_.plainPrint).getOrElse(defaultExpr.fold("<missing>")(_.plainPrint + " (default)"))
    }
    object ParsedAnnotationArgument {

      private def eval[A](name: String, expr: Expr[A]): Either[String, A] =
        Expr
          .semiEval(expr)
          .left
          .map(errors => s"Cannot evaluate the argument of parameter `$name`: ${errors.mkString(", ")}")
    }

    /** Parses an annotation expression (as returned by `Type.annotations`, `Method.annotations` and
      * `Parameter.annotations`) into its exact type and the arguments of all its constructor parameters, keyed by the
      * parameter names, in declaration order.
      *
      * A parameter left to its default gets no `valueExpr`, but its `defaultExpr`, so code reading an annotation does
      * not have to know which arguments were written, nor in which order, nor whether by name:
      *
      * {{{
      * // class fieldName(val name: String, val ignoreCase: Boolean = false) extends StaticAnnotation
      * val ignoreCase: Either[String, Boolean] = param.annotationsOfType[fieldName].headOption match {
      *   case Some(ann) => Annotations.parse(ann).flatMap(_.argument[Boolean]("ignoreCase")).flatMap(_.valueOrDefault)
      *   case None      => Right(false)
      * }
      * }}}
      *
      * Returns `Left` if the expression is not a constructor call (e.g. a Java annotation).
      *
      * On Scala 2 the compiler itself loses some arguments, and warns about each annotation it does it to: the
      * arguments of the parameter lists after the first one are dropped, and when an annotation has named arguments,
      * the defaults and every named argument that is not a literal are replaced with references to local values that
      * are not kept. Such arguments are parsed as left to their defaults.
      *
      * @since 0.4.7
      */
    def parse(annotation: Expr_??): Either[String, ParsedAnnotation] = {
      import annotation.Underlying as Ann
      parseOfType[Ann](annotation.value)
    }

    /** Parses an annotation expression into its type and the arguments of all its constructor parameters.
      *
      * Variant of the `Expr_??` overload for already-typed annotation expressions, e.g. those returned by
      * `annotationsOfType` - the annotation's exact type is taken from the expression.
      *
      * @since 0.4.7
      */
    def parse[A](annotation: Expr[A]): Either[String, ParsedAnnotation] =
      parseOfType[A](annotation)(annotation.tpe)

    private def parseOfType[A: Type](annotation: Expr[A]): Either[String, ParsedAnnotation] =
      Expr.annotationConstructorCall(UntypedExpr.fromTyped(annotation), UntypedType.fromTyped[A]) match {
        case Some((instanceTpe, untypedConstructor, rawArguments)) =>
          val exactAnnotation = UntypedExpr.as_??(UntypedExpr.fromTyped(annotation), instanceTpe)
          import exactAnnotation.Underlying as Exact
          val constructor = untypedConstructor.asTyped[Exact]
          val parameters = constructor.totalParameters.flatMap(_.toList)
          var resolved: UntypedArguments = Map.empty
          var remaining = rawArguments
          val arguments = parameters.map { case (name, parameter) =>
            import parameter.tpe.Underlying as Param
            val valueExpr: Option[Expr[Param]] =
              if (parameter.isVararg) remaining match {
                case RawArgument.Spread(seq) :: rest =>
                  remaining = rest
                  Some(seq.asTyped[Param])
                case RawArgument.Repeated(elements) :: rest =>
                  remaining = rest
                  Some(sequenceOf[Param](elements))
                case _ =>
                  // Scala 2 passes the elements of a vararg as separate arguments, the last ones of the list.
                  val (elements, rest) = remaining.span(_.isInstanceOf[RawArgument.Written])
                  remaining = rest
                  Some(sequenceOf[Param](elements.collect { case RawArgument.Written(expr) => expr }))
              }
              else
                remaining match {
                  case RawArgument.Written(expr) :: rest =>
                    remaining = rest
                    Some(expr.asTyped[Param])
                  case _ :: rest =>
                    remaining = rest
                    None
                  case Nil => None
                }
            val defaultExpr = parameter.asUntyped.defaultArgument(instanceTpe, None, resolved).map(_.asTyped[Param])
            valueExpr.orElse(defaultExpr).foreach(expr => resolved += (name -> expr.asUntyped))
            name -> Existential[ParsedAnnotationArgument, Param](
              new ParsedAnnotationArgument[Param](parameter, valueExpr, defaultExpr)
            )
          }
          Right(new ParsedAnnotation(exactAnnotation, constructor, ListMap.from(arguments)))
        case None =>
          Left(s"Annotation ${Type.plainPrint[A]} is not a constructor call: ${annotation.plainPrint}")
      }
  }
}
