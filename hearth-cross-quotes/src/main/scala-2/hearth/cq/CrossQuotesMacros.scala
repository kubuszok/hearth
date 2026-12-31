package hearth
package cq

import java.util.regex.{Matcher, Pattern}
import hearth.treeprinter.*
import scala.reflect.macros.blackbox
import scala.util.chaining.*

/** These macros are responsible for rewriting Expr.quote/Expr.splice into native quotes
  * ([[scala.reflect.macros.blackbox.Context.Expr]]/[[scala.reflect.macros.blackbox.Context.Type]]) in Scala 2.
  *
  * ==1. Type.of[A]==
  *
  * Replaces:
  *
  * {{{
  * Type.of[A]
  * }}}
  *
  * with:
  *
  * {{{
  * val ctx: blackbox.Context = CrossQuotes.ctx
  * import ctx.universe.{Type => _, internal => _, _}
  * implicit def convertProvidedTypesForCrossQuotes[B](implicit B: Type[B]): ctx.WeakTypeTag[B] =
  *   B.asInstanceOf[ctx.WeakTypeTag[B]]
  * _root_.hearth.fp.ignore(convertProvidedTypesForCrossQuotes[Any](_: Type[Any])) // suppress warnings
  * weakTypeTag[A].asInstanceOf[Type[A]]
  * }}}
  *
  * ==2. Expr.quote[A](expr)==
  *
  * Replaces:
  *
  * {{{
  * Expr.quote[A](expr)
  * }}}
  *
  * with:
  *
  * {{{
  * c.Expr[A](
  *   q"""
  *   expr
  *   """
  * ).asInstanceOf[Expr[A]]
  * }}}
  *
  * ==3. Expr.splice[A](expr)==
  *
  * Replaces:
  *
  * {{{
  * Expr.splice[A](expr)
  * }}}
  *
  * with:
  *
  * {{{
  * $${ expr.asInstanceOf[c.Expr[A]] } // interpolation within q""
  * }}}
  *
  * It uses intermediate fresh name to create a stub and replace it with the actual expression using Regex.
  *
  * Same for: Type.Ctor1.of[HKT], Type.Ctor2.of[HKT], Type.Ctor3.of[HKT], ..., Type.Ctor22.of[HKT].
  *
  * ==Code printing challenges==
  *
  * The challenges here are:
  *   - `expr.toString` and `showCode(expr)` does not always print the correct Scala code:
  *     - `def <init>` is correct AST... but parser does not understand it, similarly many `<synthetic>` methods
  *       (`expr.toString` prints it `showCode(expr)` has it fixed)
  *     - `final class $anon` + `new $anon()` could break the interpolation (and looks odd in the printed code)
  *   - applied type parameter [A] makes sense outside the code... in the AST it's just an abstract type that doesn't
  *     make sense
  *
  * So, we have to:
  *
  *   - use `showCodePretty` to print the code - it fixes most of the issues
  *   - escape the remaining `$`s
  *   - carefully replace the type parameter [A] with something that makes sense - actually, the type that is
  *     represented by `Type[A]` - this is the most fragile part of the whole macro.
  *
  * The result while not perfect, should be robust enough for most cases.
  *
  * ==4. Local type params in Expr.splice inside Expr.quote==
  *
  * When `Expr.splice` inside `Expr.quote` references type parameters from methods defined inside the quote body
  * (''local type params''), these type params don't exist at macro-expansion time. For example:
  *
  * {{{
  * Expr.quote {
  *   def helper[A]: String = Expr.splice {
  *     hearth.fp.ignore(Type.of[A]) // A is from helper, not available at macro time
  *     Expr("ok")
  *   }
  *   Data(helper[Int])
  * }
  * }}}
  *
  * The `SpliceReplacer` detects local type param references and wraps the splice body in a workaround method:
  *
  * {{{
  * $${ {
  *   def workaround[A: ctx.WeakTypeTag] = {
  *     <original splice body, unchanged>
  *   }
  *   workaround[Any]({
  *     val __ctx = CrossQuotes.ctx[blackbox.Context]
  *     __ctx.WeakTypeTag(CrossQuotes.localTypeParam("A", 0).asInstanceOf[__ctx.Type])
  *       .asInstanceOf[ctx.WeakTypeTag[Any]]
  *   }).asInstanceOf[ctx.Expr[Any]]
  * } }
  * }}}
  *
  * Key insight: the workaround method uses the '''same''' type param names as the originals. `showCodePretty` renders
  * the tree with `A` references — by defining a type param `A` on the workaround, these references resolve to the
  * workaround's `A`. The free type (`CrossQuotes.localTypeParam`) is resolved by name during quasiquote expansion,
  * connecting to the actual type param in the generated code.
  *
  * A higher-kinded local type param (`def helper[G[_]]`) cannot have a `WeakTypeTag`, so the workaround method only
  * declares it (`def workaround[G[_]]`), and `Type.Ctor1.of[G]` uses `CrossQuotes.localTypeParam` directly.
  *
  * Every tag of a type mentioning a local type param (`G[A]`, `List[A]`) is materialized by the compiler with free
  * types of its own, which would make `A` of one tag different from `A` of another one, so `Type.of` replaces them with
  * the ones that `CrossQuotes.localTypeParam` shares.
  *
  * ==5. Nested Expr.quote inside Expr.splice==
  *
  * Nested `Expr.quote` inside `Expr.splice` also works with local type params. The inner `quoteImpl` expands first and
  * produces typechecked code where `WeakTypeTag` resolutions are already baked in. The outer `SpliceReplacer` then
  * wraps the entire splice body (including the inner expansion) in the workaround method, and the free types resolve
  * correctly through the quasiquote system.
  *
  * ==6. Outer enclosing method implicits==
  *
  * When `Expr.splice` is nested inside `Expr.quote` and the nearest enclosing method (e.g. `map[A, B]`) is NOT the
  * method that provides `Type.CtorN[F]`, the standard `enclosingMethodImplicitTypes` only inspects the nearest
  * `c.enclosingMethod` and misses the outer method's implicit params.
  *
  * `outerEnclosingMethodImplicitTypes` walks the full owner chain via `c.internal.enclosingOwner` to find implicit
  * params from all enclosing methods (skipping the nearest, already covered). This is used ONLY in
  * `ImplicitTypeReferenceReplacer` (the `Expr.quote`/`convert` code-generation path), NOT in
  * `TypeWithUnderlyingInjected` (the standalone `Type.of` path). Adding it to `TypeWithUnderlyingInjected` caused
  * regressions in library code using `Type.of` with existential types (e.g. `Type.of[java.lang.Enum[?]]`).
  *
  * ==Gotchas and limitations (Scala 2)==
  *
  *   - '''Self-referential implicit Type:''' in `implicit val ConfigT: Type[Configuration] = Type.of[Configuration]`
  *     the `weakTypeTag[Configuration]` would pick up the implicit being defined and generate
  *     `implicit val ConfigT: Type[Configuration] = ConfigT` (forward-reference error in blocks, null self-assignment
  *     in class bodies). So `typeOfImpl` emits `selfReferenceShadows` (`val ConfigT: Unit = ()`) at the top of the
  *     generated block — Scala 2 implicit search skips shadowed implicits, so the WeakTypeTag materializer is used
  *     instead. Note that `implicit val A: Type[A] = Type.of[A]` where `A` is an abstract type whose ONLY `Type`
  *     instance would be the val itself still cannot work (there is genuinely no way to materialize it).
  *   - '''Free types from local type params do not cross quasiquote boundaries:''' When `Expr.splice` inside
  *     `Expr.quote` uses local type params (from methods defined inside the quote body), these are resolved via free
  *     type symbols in the quasiquote. Free types resolve only within the quasiquote where they were created. If a
  *     helper method's `Expr.quote` expands into a '''separate''' quasiquote referencing those local type params, the
  *     free types will fail to resolve. Keep `Expr.quote` calls that reference local type params inline in the splice
  *     body. Helper methods can do any non-quoting work (build strings, call `Expr(...)`, apply `Type.Ctor1`, etc.) —
  *     only the `Expr.quote` itself needs to stay inline.
  *   - '''`outerEnclosingMethodImplicitTypes` is only in `ImplicitTypeReferenceReplacer`:''' Deliberately excluded from
  *     `TypeWithUnderlyingInjected` (used by `typeOfImpl` for standalone `Type.of` calls). Adding it there caused
  *     regressions in library code using `Type.of` with existential types (e.g. `Type.of[java.lang.Enum[?]]`), because
  *     walking the owner chain from unrelated call sites found spurious candidates.
  */
final class CrossQuotesMacros(val c: blackbox.Context) extends ShowCodePrettyScala2 with CrossQuotesMacrosCtorMethods {

  import c.universe.{Expr as _, *}

  protected def reportIssue(throwable: Throwable): Nothing =
    // a deliberate `c.abort` (an actionable error, e.g. from `hktTypeExpr`) is passed through as-is
    if (throwable.getClass.getName == "scala.reflect.macros.runtime.AbortMacroException") throw throwable
    else
      c.abort(
        c.enclosingPosition,
        s"""Unexpected error ${throwable.getClass.getName} at ${c.enclosingPosition.source.path}:${c.enclosingPosition.line}:${c.enclosingPosition.column}:
           |
           |${indent(throwable.getMessage)}
           |
           |from:
           |${throwable.getStackTrace.map(item => s"  at: $item").mkString("\n")}
           |
           |Please, report an issue at https://github.com/kubuszok/hearth/issues
           |""".stripMargin
      )

  private val loggingEnabled = CrossQuotesSettings.parseLoggingSettingsForScala2(c.settings)(
    scala.util.Try(c.enclosingPosition.source.file.file).toOption,
    c.enclosingPosition.line,
    c.enclosingPosition.column
  )

  protected def log(message: => String): Unit =
    if (loggingEnabled) {
      // println(s"Logging: $message at ${c.enclosingPosition.source.path}:${c.enclosingPosition.line}")
      c.echo(c.enclosingPosition, message)
    }

  protected def pp(any: Any): String = {
    val result = showCodePretty(any, SyntaxHighlight.ANSI)
    // Sometimes the code is empty, not sure why, but for the debugging purposes we need a fallback.
    if (result.nonEmpty) result else any.toString
  }

  private def renderCode(any: Any): String = {
    val result = showCodePretty(any, SyntaxHighlight.plain)
    // If we are rendering code to actually use it and rely on it, we cannot get empty results!!!
    assert(
      result.trim.nonEmpty,
      s"Expected non-empty result for `$any`, unhandle AST:\n${showRawPretty(any, SyntaxHighlight.ANSI)}"
    )
    result
  }

  // We're adding `_` to the prefix to make sure that if there was a trailing digit, it would not affect the order of stubs.
  protected def freshName(prefix: String): TermName =
    c.universe.internal.reificationSupport.freshTermName(prefix + "_")
  protected def freshTypeName(prefix: String): TypeName =
    c.universe.internal.reificationSupport.freshTypeName(prefix + "_")

  private def paint(color: String)(text: String): String =
    text.split("\n").map(line => s"$color$line${Console.RESET}").mkString("\n")

  protected def paintExclDot(color: String)(text: String): String =
    text.split("[.]").map(segment => s"$color$segment${Console.RESET}").mkString(".")

  protected def indent(text: String): String =
    text.split("\n").map(line => s"  $line").mkString("\n")

  /** The expression of the type constructor `hkt` for `Type.CtorN.of[hkt]` / `Type.CtorK1.of[hkt]`.
    *
    * Normally it is read off a `weakTypeTag` of a stub applied to `hkt` (`stubBased`). But when `hkt` is a type
    * parameter of an enclosing method (`def impl[F[_]]` - the entry point of a derivation macro), that tag would
    * capture the abstract `F` itself, not the constructor the macro was called with. Scala 2 macros cannot take a
    * `WeakTypeTag[F[_]]`, so they take an implicit `c.WeakTypeTag[F[Any]]` (or `Type[F[Any]]`) instead: if the method
    * has one, its type constructor is used; otherwise the expansion fails with an error explaining the alternatives.
    *
    * @param example
    *   type arguments of `hkt` to suggest in the error message (e.g. `Any` or `Option`)
    */
  protected def hktTypeExpr(
      ctx: TermName,
      hkt: Type,
      stubBased: => c.Tree,
      ctorName: String,
      example: String
  ): c.Tree = {
    val hktSym = hkt.typeSymbol
    if (!(hktSym.isType && hktSym.asType.isParameter && hktSym.owner.isMethod)) stubBased
    else {
      val method = hktSym.owner.asMethod
      def isTagOfAppliedHkt(param: Symbol): Boolean = param.isImplicit && (param.typeSignature.dealias match {
        case TypeRef(_, tagSym, List(applied)) if tagSym.name.decodedName.toString == "WeakTypeTag" =>
          // by name: in the method's body `F` is a skolem of the type parameter, a different symbol than in its signature
          applied.typeConstructor.typeSymbol.name == hktSym.name
        case _ => false
      })
      method.paramLists.flatten.find(isTagOfAppliedHkt) match {
        case Some(tag) =>
          q"${Ident(tag.name.toTermName)}.asInstanceOf[$ctx.WeakTypeTag[_]].tpe.typeConstructor"
        case None =>
          val f = hktSym.name.decodedName.toString
          val m = method.name.decodedName.toString
          c.abort(
            c.enclosingPosition,
            s"""Type.$ctorName.of[$f]: `$f` is a type parameter of `$m`, so the type constructor it stands for is unknown here.
               |  - in a Scala 2 macro: a macro method cannot take a `WeakTypeTag[$f[_]]`, but it can take an implicit
               |    `c.WeakTypeTag[$f[$example]]` (or `Type[$f[$example]]`) parameter - add one to `$m` and it will be used here,
               |  - or build it from an untyped representation: `Type.$ctorName.fromUntyped[$f](...)`,
               |  - or, in code shared between Scala 2 and Scala 3, take it as a parameter (`implicit $f: Type.$ctorName[$f]`)
               |    instead of calling `Type.$ctorName.of[$f]`.""".stripMargin
          )
      }
    }
  }

  /** `Type.Ctor1.of[G]`/`Type.Ctor2.of[G]` for a type parameter `G` of a method in the code being generated.
    *
    * It is always used inside an `Expr.splice` inside an `Expr.quote`, so it is printed and parsed again, which the
    * class that `Type.CtorN.of` normally expands to does not survive.
    */
  private def ctorOfLocalTypeParam(hkt: Type, localCtor: TermName, bounds: Type*): Option[c.Tree] = {
    val sym = hkt.typeSymbol
    val isUnbounded = bounds.forall(bound => bound =:= definitions.NothingTpe || bound =:= definitions.AnyTpe)
    if (isUnbounded && isLocalTypeParam(sym))
      Some(q"Type.$localCtor[$hkt](${sym.name.toString})")
    else None
  }

  private def isLocalTypeParam(sym: Symbol): Boolean =
    sym.isType && sym.asType.isParameter && sym.owner.isMethod && {
      // Methods of macros usually take the `Type` of their type parameters: no need to search the whole file then.
      val hasTypeProvided = sym.owner.asMethod.paramLists.flatten.exists { param =>
        param.isImplicit && (param.typeSignature match {
          case TypeRef(_, tag, List(arg)) =>
            Set("Type", "WeakTypeTag")(tag.name.toString) && arg.typeSymbol.name == sym.name
          case _ => false
        })
      }
      !hasTypeProvided && isDeclaredInsideQuote(sym.owner)
    }

  /** Whether the method is a part of the code being generated (`Expr.quote { def method[G[_]] = ... }`), so its type
    * parameters stand for themselves, rather than for types known when the macro is expanded.
    */
  private def isDeclaredInsideQuote(method: Symbol): Boolean = {
    object finder extends Traverser {
      var found = false
      private var insideQuote = false

      private def isQuote(fun: Tree): Boolean = fun match {
        case TypeApply(inner, _)                                    => isQuote(inner)
        case Select(Ident(TermName("Expr")), TermName("quote"))     => true
        case Select(Select(_, TermName("Expr")), TermName("quote")) => true
        case _                                                      => false
      }

      override def traverse(tree: Tree): Unit = tree match {
        case Apply(fun, args) if isQuote(fun) =>
          val outside = insideQuote
          insideQuote = true
          try args.foreach(traverse)
          finally insideQuote = outside
        case dd: DefDef
            if insideQuote && dd.name == method.name && dd.pos != NoPosition && dd.pos.point == method.pos.point =>
          found = true
        case _ => if (!found) super.traverse(tree)
      }
    }
    // The closest class could be an anonymous one inside of the quote.
    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val enclosingFile = c.enclosingUnit.body
    method.pos != NoPosition && { finder.traverse(enclosingFile); finder.found }
  }

  protected def suppressWarnings(result: c.Tree): c.Tree =
    if (SyntheticSuppression.ofCurrentExpansion(c)) result
    else q"$result : @_root_.scala.annotation.nowarn"

  // One day we'll use Symbol's annotations but for now we'll use this list.
  private val ImportedCrossTypeImplicit = Set(
    "Underlying", // from Existential
    "Returned", // from Method.NoInstance && Method.OfInstance
    "Instance", // from Method.OfInstance
    "Result", // from CtorLike
    "CtorResult", // from IsCollectionOf
    "Key", // from IsMapOf
    "Value", // from IsMapOf
    "LeftValue", // from IsEither
    "RightValue" // from IsEither
  )
  implicit private class ImportedCrossTypeImplicitOps(private val name: Name) {
    // Should handle all imported values defined as:
    //   @ImportedCrossTypeImplicit
    //   implicit val SomeName: Type[SomeName]
    // and used as:
    //   import someValue.SomeName // potentially SomeName as SomeOtherName
    def isImportedCrossTypeImplicit: Boolean = ImportedCrossTypeImplicit(name.decodedName.toString)
  }

  /* `implicit val ConfigT: Type[Configuration] = Type.of[Configuration]` — the very value being
   * defined is the best implicit candidate for the `Type[Configuration]` lookup performed by the generated code
   * (via `convertProvidedTypesForCrossQuotes`), producing `implicit val ConfigT = ConfigT` (a forward-reference
   * error in blocks, a null self-assignment in class/trait bodies).
   *
   * To prevent that, we walk the owner chain from the expansion site up to the closest class/object and collect
   * every implicit term definition we are lexically inside of (its RHS is being typechecked right now, so any
   * reference to it would be a self-reference). For each such name `selfReferenceShadows` emits
   * `val $name: Unit = ()` at the top of the generated block — Scala 2 implicit search ignores implicits whose
   * simple name is shadowed by a closer definition, so the generated code falls back to the compiler's
   * WeakTypeTag materializer instead of referencing the value being defined.
   */
  protected def selfReferenceShadowNames: Set[String] = {
    // Names that the generated code itself references — never shadow them.
    val unsafeNames = Set("Type", "Expr", "CrossQuotes")
    var owner = c.internal.enclosingOwner
    val names = Set.newBuilder[String]
    while (owner != NoSymbol && !owner.isClass) {
      // A val of a class or an object is typed with its field as the owner, and only its getter is implicit. Asking
      // for the getter would complete the class being typed, so the field is shadowed whether it is implicit or not:
      // its own initializer cannot use it anyway.
      val isField = owner.isTerm && !owner.isMethod && owner.owner.isClass
      if (owner.isTerm && (owner.isImplicit || isField)) {
        val name = owner.name.decodedName.toString.trim
        if (name.nonEmpty && !name.contains("$") && !unsafeNames(name)) names += name
      }
      owner = owner.owner
    }
    names.result()
  }

  protected def selfReferenceShadows: List[c.Tree] = selfReferenceShadowNames.toList.sorted.flatMap { name =>
    val shadow = TermName(name)
    List(
      q"val $shadow: _root_.scala.Unit = ()",
      q"_root_.hearth.fp.ignore($shadow)"
    )
  }

  def typeOfImpl[A: c.WeakTypeTag]: c.Tree = try {
    val ctx = freshName("ctx")
    val typeValue = TypeWithUnderlyingInjected(ctx, tq"${weakTypeOf[A]}")
    val convertProvidedTypesForCrossQuotes = freshName("convertProvidedTypesForCrossQuotes")
    val termInner = freshName("Inner")
    val typeInner = freshTypeName("Inner")

    // TODO: This: import _root_.scala.reflect.api.{Mirror, TypeCreator, Universe}
    // is kind of a hack, because apparently these types were not sanitized during printing.
    // We should fix the printing, so that we don't have to introduce this import.
    val unchecked = q"""
    ..$selfReferenceShadows
    val $ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
    import _root_.scala.reflect.api.{Mirror, TypeCreator, Universe}
    import $ctx.universe.{ TypeRef, TypeRefTag }
    implicit def $convertProvidedTypesForCrossQuotes[$typeInner](implicit $termInner: Type[$typeInner]): $ctx.WeakTypeTag[$typeInner] =
      $termInner.asInstanceOf[$ctx.WeakTypeTag[$typeInner]]
    _root_.hearth.fp.ignore($convertProvidedTypesForCrossQuotes[Any](_: Type[Any]))
    $typeValue
    """

    val result = suppressWarnings(c.typecheck(unchecked))

    log(
      s"""Cross-quotes ${paintExclDot(Console.BLUE)("Type.of")} expansion:
         |From: ${paintExclDot(Console.BLUE)("Type.of")}[${pp(weakTypeOf[A])}]
         |To: ${indent(pp(result))}""".stripMargin
    )

    result
  } catch { case e: Throwable => reportIssue(e) }

  // typeCtor*Impl and typeCtor*FromUntypedImpl forward to implementations in CrossQuotesMacrosCtorMethods.
  // The implementations are generated by project/CrossQuotesMacrosGen.scala.

  // format: off
  def typeCtor1Impl[L1, U1 >: L1, HKT[_ >: L1 <: U1]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], HKTE: c.WeakTypeTag[HKT[?]]): c.Tree =
    ctorOfLocalTypeParam(HKTE.tpe.typeConstructor, TermName("localCtor1"), L1.tpe, U1.tpe).getOrElse(typeCtor1Body[L1, U1, HKT])
  def typeCtor2Impl[L1, U1 >: L1, L2, U2 >: L2, HKT[_ >: L1 <: U1, _ >: L2 <: U2]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], HKTE: c.WeakTypeTag[HKT[?, ?]]): c.Tree =
    ctorOfLocalTypeParam(HKTE.tpe.typeConstructor, TermName("localCtor2"), L1.tpe, U1.tpe, L2.tpe, U2.tpe).getOrElse(typeCtor2Body[L1, U1, L2, U2, HKT])
  def typeCtor3Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], HKTE: c.WeakTypeTag[HKT[?, ?, ?]]): c.Tree = typeCtor3Body[L1, U1, L2, U2, L3, U3, HKT]
  def typeCtor4Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?]]): c.Tree = typeCtor4Body[L1, U1, L2, U2, L3, U3, L4, U4, HKT]
  def typeCtor5Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?]]): c.Tree = typeCtor5Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, HKT]
  def typeCtor6Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor6Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, HKT]
  def typeCtor7Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor7Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, HKT]
  def typeCtor8Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor8Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, HKT]
  def typeCtor9Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor9Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, HKT]
  def typeCtor10Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor10Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, HKT]
  def typeCtor11Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor11Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, HKT]
  def typeCtor12Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor12Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, HKT]
  def typeCtor13Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor13Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, HKT]
  def typeCtor14Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor14Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, HKT]
  def typeCtor15Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor15Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, HKT]
  def typeCtor16Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor16Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, HKT]
  def typeCtor17Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor17Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, HKT]
  def typeCtor18Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor18Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, HKT]
  def typeCtor19Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor19Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, HKT]
  def typeCtor20Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor20Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, HKT]
  def typeCtor21Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, L21, U21 >: L21, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20, _ >: L21 <: U21]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], L21: c.WeakTypeTag[L21], U21: c.WeakTypeTag[U21], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor21Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, L21, U21, HKT]
  def typeCtor22Impl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, L21, U21 >: L21, L22, U22 >: L22, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20, _ >: L21 <: U21, _ >: L22 <: U22]](implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], L21: c.WeakTypeTag[L21], U21: c.WeakTypeTag[U21], L22: c.WeakTypeTag[L22], U22: c.WeakTypeTag[U22], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor22Body[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, L21, U21, L22, U22, HKT]

  def typeCtor1FromUntypedImpl[L1, U1 >: L1, HKT[_ >: L1 <: U1]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], HKTE: c.WeakTypeTag[HKT[?]]): c.Tree = typeCtor1FromUntypedBody[L1, U1, HKT](untyped)
  def typeCtor2FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, HKT[_ >: L1 <: U1, _ >: L2 <: U2]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], HKTE: c.WeakTypeTag[HKT[?, ?]]): c.Tree = typeCtor2FromUntypedBody[L1, U1, L2, U2, HKT](untyped)
  def typeCtor3FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], HKTE: c.WeakTypeTag[HKT[?, ?, ?]]): c.Tree = typeCtor3FromUntypedBody[L1, U1, L2, U2, L3, U3, HKT](untyped)
  def typeCtor4FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?]]): c.Tree = typeCtor4FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, HKT](untyped)
  def typeCtor5FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?]]): c.Tree = typeCtor5FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, HKT](untyped)
  def typeCtor6FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor6FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, HKT](untyped)
  def typeCtor7FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor7FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, HKT](untyped)
  def typeCtor8FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor8FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, HKT](untyped)
  def typeCtor9FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor9FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, HKT](untyped)
  def typeCtor10FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor10FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, HKT](untyped)
  def typeCtor11FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor11FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, HKT](untyped)
  def typeCtor12FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor12FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, HKT](untyped)
  def typeCtor13FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor13FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, HKT](untyped)
  def typeCtor14FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor14FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, HKT](untyped)
  def typeCtor15FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor15FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, HKT](untyped)
  def typeCtor16FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor16FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, HKT](untyped)
  def typeCtor17FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor17FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, HKT](untyped)
  def typeCtor18FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor18FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, HKT](untyped)
  def typeCtor19FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor19FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, HKT](untyped)
  def typeCtor20FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor20FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, HKT](untyped)
  def typeCtor21FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, L21, U21 >: L21, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20, _ >: L21 <: U21]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], L21: c.WeakTypeTag[L21], U21: c.WeakTypeTag[U21], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor21FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, L21, U21, HKT](untyped)
  def typeCtor22FromUntypedImpl[L1, U1 >: L1, L2, U2 >: L2, L3, U3 >: L3, L4, U4 >: L4, L5, U5 >: L5, L6, U6 >: L6, L7, U7 >: L7, L8, U8 >: L8, L9, U9 >: L9, L10, U10 >: L10, L11, U11 >: L11, L12, U12 >: L12, L13, U13 >: L13, L14, U14 >: L14, L15, U15 >: L15, L16, U16 >: L16, L17, U17 >: L17, L18, U18 >: L18, L19, U19 >: L19, L20, U20 >: L20, L21, U21 >: L21, L22, U22 >: L22, HKT[_ >: L1 <: U1, _ >: L2 <: U2, _ >: L3 <: U3, _ >: L4 <: U4, _ >: L5 <: U5, _ >: L6 <: U6, _ >: L7 <: U7, _ >: L8 <: U8, _ >: L9 <: U9, _ >: L10 <: U10, _ >: L11 <: U11, _ >: L12 <: U12, _ >: L13 <: U13, _ >: L14 <: U14, _ >: L15 <: U15, _ >: L16 <: U16, _ >: L17 <: U17, _ >: L18 <: U18, _ >: L19 <: U19, _ >: L20 <: U20, _ >: L21 <: U21, _ >: L22 <: U22]](untyped: c.Expr[Any])(implicit L1: c.WeakTypeTag[L1], U1: c.WeakTypeTag[U1], L2: c.WeakTypeTag[L2], U2: c.WeakTypeTag[U2], L3: c.WeakTypeTag[L3], U3: c.WeakTypeTag[U3], L4: c.WeakTypeTag[L4], U4: c.WeakTypeTag[U4], L5: c.WeakTypeTag[L5], U5: c.WeakTypeTag[U5], L6: c.WeakTypeTag[L6], U6: c.WeakTypeTag[U6], L7: c.WeakTypeTag[L7], U7: c.WeakTypeTag[U7], L8: c.WeakTypeTag[L8], U8: c.WeakTypeTag[U8], L9: c.WeakTypeTag[L9], U9: c.WeakTypeTag[U9], L10: c.WeakTypeTag[L10], U10: c.WeakTypeTag[U10], L11: c.WeakTypeTag[L11], U11: c.WeakTypeTag[U11], L12: c.WeakTypeTag[L12], U12: c.WeakTypeTag[U12], L13: c.WeakTypeTag[L13], U13: c.WeakTypeTag[U13], L14: c.WeakTypeTag[L14], U14: c.WeakTypeTag[U14], L15: c.WeakTypeTag[L15], U15: c.WeakTypeTag[U15], L16: c.WeakTypeTag[L16], U16: c.WeakTypeTag[U16], L17: c.WeakTypeTag[L17], U17: c.WeakTypeTag[U17], L18: c.WeakTypeTag[L18], U18: c.WeakTypeTag[U18], L19: c.WeakTypeTag[L19], U19: c.WeakTypeTag[U19], L20: c.WeakTypeTag[L20], U20: c.WeakTypeTag[U20], L21: c.WeakTypeTag[L21], U21: c.WeakTypeTag[U21], L22: c.WeakTypeTag[L22], U22: c.WeakTypeTag[U22], HKTE: c.WeakTypeTag[HKT[?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?]]): c.Tree = typeCtor22FromUntypedBody[L1, U1, L2, U2, L3, U3, L4, U4, L5, U5, L6, U6, L7, U7, L8, U8, L9, U9, L10, U10, L11, U11, L12, U12, L13, U13, L14, U14, L15, U15, L16, U16, L17, U17, L18, U18, L19, U19, L20, U20, L21, U21, L22, U22, HKT](untyped)

  def typeCtorK1Impl[HKT[_[_]]](implicit HKTE: c.WeakTypeTag[HKT[Option]]): c.Tree = typeCtorK1Body[HKT]
  def typeCtorK1FromUntypedImpl[HKT[_[_]]](untyped: c.Expr[Any])(implicit HKTE: c.WeakTypeTag[HKT[Option]]): c.Tree = typeCtorK1FromUntypedBody[HKT](untyped)
  // format: on

  /** The body of every `Type.CtorN.of`/`Type.CtorN.UpperBounded.of`/`Type.CtorN.Bounded.of` (and of the
    * `Type.CtorN.fromUntyped` macros of the previous releases): `Type.CtorN.Bounded.Impl` of the constructor `hkte`
    * with the bounds `bounds` (lower and upper bound of each parameter).
    *
    * Every name used in the tree is fully qualified: quasiquotes are not hygienic, and users routinely keep
    * constructors in vals named after the types they hold (`val List: Type.Ctor1[List] = Type.Ctor1.of[List]`), which
    * would capture a bare `List(...)`.
    */
  protected def typeCtorBody(n: Int, bounds: List[Type], hkte: Type, untyped: Option[c.Tree]): c.Tree = try {
    val ctorName = s"Ctor$n"
    if (untyped.isEmpty)
      assert(hkte.typeParams.size == n, s"HKT must have exactly $n type parameter${if (n > 1) "s" else ""}")
    val HKT = hkte.typeConstructor
    val ctx = freshName("ctx")
    val convertProvidedTypesForCrossQuotes = freshName("convertProvidedTypesForCrossQuotes")
    val termInner = freshName("Inner")
    val typeInner = freshTypeName("Inner")
    // The stub is wrapped in `Option` because in a macro bundle class `Type[A]` is `c.WeakTypeTag[A]`, so the implicit
    // search for the stub's tag goes through `convertProvidedTypesForCrossQuotes[Inner]`, and inferring `Inner` from a
    // bare stub dealiases it: for a constructor ignoring its parameters (`type F[A] = Any`) `Inner` becomes `Any`, whose
    // tag has no type arguments to read `HKT` from. A type argument of a class is inferred as written.
    val hktExpr = untyped.getOrElse(
      hktTypeExpr(
        ctx,
        HKT,
        q"$ctx.weakTypeTag[_root_.scala.Option[Type.${TermName(ctorName)}.Stub[..$bounds, $HKT]]].tpe.typeArgs.head.typeArgs.last",
        ctorName,
        List.fill(n)("Any").mkString(", ")
      )
    )
    val boundPairs = bounds.grouped(2).toList.map {
      case List(lower, upper) => q"($ctx.weakTypeTag[$lower].tpe, $ctx.weakTypeTag[$upper].tpe)"
      case other              => throw new IllegalArgumentException(s"Unpaired bounds: $other")
    }
    val unchecked = q"""{
      val $ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
      implicit def $convertProvidedTypesForCrossQuotes[$typeInner](implicit $termInner: Type[$typeInner]): $ctx.WeakTypeTag[$typeInner] =
        $termInner.asInstanceOf[$ctx.WeakTypeTag[$typeInner]]
      _root_.hearth.fp.ignore($convertProvidedTypesForCrossQuotes[_root_.scala.Any](_: Type[_root_.scala.Any]))
      new Type.${TermName(ctorName)}.Bounded.Impl[..$bounds, $HKT]($hktExpr, () => _root_.scala.List(..$boundPairs))
    }"""
    val result = suppressWarnings(c.typecheck(unchecked))
    val label = if (untyped.isEmpty) s"Type.$ctorName.of" else s"Type.$ctorName.fromUntyped"
    log(
      s"""Cross-quotes ${paintExclDot(Console.BLUE)(label)} expansion:
         |From: ${paintExclDot(Console.BLUE)(label)}[${(bounds :+ HKT).map(pp).mkString(", ")}]
         |To: ${indent(pp(result))}""".stripMargin
    )
    result
  } catch { case e: Throwable => reportIssue(e) }

  protected def typeCtorK1Body[HKT[_[_]]](implicit HKTE: c.WeakTypeTag[HKT[Option]]): c.Tree =
    typeCtorK1Tree(HKTE.tpe.typeConstructor, None)

  protected def typeCtorK1FromUntypedBody[HKT[_[_]]](
      untyped: c.Expr[Any]
  )(implicit HKTE: c.WeakTypeTag[HKT[Option]]): c.Tree =
    typeCtorK1Tree(HKTE.tpe.typeConstructor, Some(untyped.tree))

  private def typeCtorK1Tree(HKT: Type, untyped: Option[c.Tree]): c.Tree = try {
    val ctx = freshName("ctx")
    val hktExpr = untyped.getOrElse(
      hktTypeExpr(ctx, HKT, q"""$ctx.weakTypeTag[Type.CtorK1.Stub[$HKT]].tpe.typeArgs.last""", "CtorK1", "Option")
    )
    val unchecked = q"""{
      val $ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
      new Type.CtorK1.Impl[$HKT]($hktExpr)
    }"""
    val result = suppressWarnings(c.typecheck(unchecked))
    val label = if (untyped.isEmpty) "Type.CtorK1.of" else "Type.CtorK1.fromUntyped"
    log(
      s"""Cross-quotes ${paintExclDot(Console.BLUE)(label)} expansion:
         |From: ${paintExclDot(Console.BLUE)(label)}[${pp(HKT)}]
         |To: ${indent(pp(result))}""".stripMargin
    )
    result
  } catch { case e: Throwable => reportIssue(e) }

  /** Replaces the implicit `Type.Ctor.Of[C]` with `new Type.Ctor.Of[C](<untyped constructor>)`: `C` is an evidence type
    * (extends `Type.Ctor`) and the constructor is its last type argument.
    *
    * A constructor which is a type parameter of an enclosing method stands for whatever the evidence of it in scope
    * stands for.
    */
  def ctorOfImpl[C: c.WeakTypeTag]: c.Tree = try {
    val C = weakTypeOf[C]
    val shown = C.toString
    val dealiased = C.dealias
    def fail(reason: String): Nothing = c.abort(c.enclosingPosition, s"Type.Ctor.Of[$shown]: $reason")
    if (!dealiased.baseClasses.exists(_.fullName == "hearth.typed.TypeConstructors.Ctors.Ctor"))
      fail(s"$shown does not extend Type.Ctor, so it is not a type constructor evidence")
    val HKT = dealiased.typeArgs.lastOption.getOrElse(
      fail(
        s"$shown has no type arguments, while by convention the constructor is the last type argument of a Type.Ctor"
      )
    )
    if (HKT.typeParams.isEmpty)
      fail(
        s"the last type argument of $shown ($HKT) is not a type constructor, while by convention the constructor is the last type argument of a Type.Ctor"
      )
    val ctx = freshName("ctx")
    val hktSym = HKT.typeSymbol
    val hktExpr =
      if (hktSym.isType && (hktSym.asType.isParameter || (hktSym.asType.isAbstract && !hktSym.isClass))) {
        val name = hktSym.name.decodedName.toString
        ctorEvidenceFor(name, hktSym) match {
          case Some(evidence) => q"${Ident(TermName(evidence.name))}.asUntyped"
          case None           =>
            fail(
              s"`$name` is a type parameter of `${hktSym.owner.name.decodedName}`, so the type constructor it stands for is unknown here - take its evidence as an implicit parameter of `${hktSym.owner.name.decodedName}` instead"
            )
        }
      } else
        // Wrapped in `Option`: the tag of a bare type, inferred through `convertProvidedTypesForCrossQuotes`, is dealiased.
        q"$ctx.weakTypeTag[_root_.scala.Option[$C]].tpe.typeArgs.head.dealias.typeArgs.last"
    val convertProvidedTypesForCrossQuotes = freshName("convertProvidedTypesForCrossQuotes")
    val termInner = freshName("Inner")
    val typeInner = freshTypeName("Inner")
    val unchecked = q"""{
      val $ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
      implicit def $convertProvidedTypesForCrossQuotes[$typeInner](implicit $termInner: Type[$typeInner]): $ctx.WeakTypeTag[$typeInner] =
        $termInner.asInstanceOf[$ctx.WeakTypeTag[$typeInner]]
      _root_.hearth.fp.ignore($convertProvidedTypesForCrossQuotes[_root_.scala.Any](_: Type[_root_.scala.Any]))
      new Type.Ctor.Of[$C]($hktExpr.asInstanceOf[UntypedType])
    }"""
    val result = suppressWarnings(c.typecheck(unchecked))
    log(
      s"""Cross-quotes ${paintExclDot(Console.BLUE)("Type.Ctor.Of")} expansion:
         |From: ${paintExclDot(Console.BLUE)("Type.Ctor.Of")}[${pp(C)}]
         |To: ${indent(pp(result))}""".stripMargin
    )
    result
  } catch { case e: Throwable => reportIssue(e) }

  private def packageRef(packageClass: Symbol): Tree =
    if (packageClass == c.mirror.RootClass) Ident(termNames.ROOTPKG)
    else
      packageClass.fullName.split('.').foldLeft[Tree](Ident(termNames.ROOTPKG)) { (acc, part) =>
        Select(acc, TermName(part))
      }

  // The empty package has no name, so its members can be referred to only by their own names.
  private def packageMemberRef(packageClass: Symbol, name: Name): Tree =
    if (packageClass == c.mirror.EmptyPackageClass) Ident(name)
    else Select(packageRef(packageClass), name)

  /** The declaration of a type quantified by an existential type (`type _$1 >: L <: U` of `F[_$1] forSome { ... }`). */
  private def existentialTypeDef(quantified: Symbol, typeToTree: Type => Tree): TypeDef = {
    def boundTree(bound: Type, trivial: Type): Tree = if (bound =:= trivial) EmptyTree else typeToTree(bound)
    val bounds = quantified.typeSignature match {
      case TypeBounds(lower, upper) =>
        TypeBoundsTree(boundTree(lower, definitions.NothingTpe), boundTree(upper, definitions.AnyTpe))
      case _ => TypeBoundsTree(EmptyTree, EmptyTree)
    }
    TypeDef(Modifiers(Flag.DEFERRED), quantified.name.toTypeName, Nil, bounds)
  }

  /** Scala 2 quasiquotes are not hygienic: Cross-Quotes reifies an `Expr.quote` body by printing it back to source and
    * re-parsing it at the (possibly separately-compiled) expansion site. A reference to a top-level object printed by
    * its SHORT name can there be captured by a same-named class/companion or be out of scope (e.g.
    * `value wrap is not a member of ...Wrapper; did you mean unwrap?` for a companion call, or `not found: value
    * support` for a plain object) — which breaks e.g. separately-compiled macro extensions.
    *
    * By the time the body is printed it has already been untypechecked (symbols stripped), so we cannot qualify at
    * print time. Instead, while `expr.tree` is still fully typed, we rewrite every reference to a
    * statically-addressable public object into a fully-qualified, ROOTED `Select` chain (`_root_.a.b.C`). Being a
    * structural rewrite (rather than a symbol on a bare `Ident`), it survives the later untypecheck and prints as the
    * full path — the same hygiene treatment bare `scala.*` names get, generalised to arbitrary objects.
    *
    * Statically-addressable public objects only: hearth API objects like `Expr`/`Type` are instance members (not
    * reachable via `mirror.staticModule`) and are left untouched, so `Expr.splice`/`Expr.quote` detection downstream is
    * unaffected; likewise locals, instance-nested objects and symbol-less stubs are never rewritten.
    */
  /** The quote's body is typed before `Expr.quote` expands, so a macro called in it has already been expanded - with
    * the quote's own types, e.g. with the abstract type parameter `A` for `TypeName.derived[A]`. Putting the macro call
    * back makes it expand where the quote is spliced, with the types it is used with there, like an `inline` call in a
    * Scala 3 quote. Splices are left alone: their contents run in the macro, not in the generated code.
    *
    * Calls that could not be written back (non-public macros and the compiler's own materializers of `scala.reflect`
    * tags) keep their expansion.
    */
  private def restoreMacroCalls(tree: c.Tree): c.Tree = {
    def isRestorable(call: Tree): Boolean = {
      val sym = call.symbol
      sym != null && sym != NoSymbol && sym.isMethod && sym.isPublic && !sym.fullName.startsWith("scala.reflect.")
    }
    def macroCall(expansion: Tree): Option[Tree] =
      c.internal
        .attachments(expansion)
        .all
        .collectFirst {
          case attachment: Product if attachment.productPrefix == "MacroExpansionAttachment" =>
            attachment.productElement(0).asInstanceOf[Tree]
        }
        .filter(call => call.nonEmpty && (call ne expansion) && isRestorable(call))
    object restorer extends Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case Apply(TypeApply(Select(Select(This(_) | Ident(_), TermName("Expr")), TermName("splice")), _), _) => tree
        // The call also carries the attachment, so it is not looked up again, only its arguments are.
        case _ => macroCall(tree).fold(super.transform(tree))(super.transform)
      }
    }
    restorer.transform(tree)
  }

  /** `_ => body` is parsed into a parameter with a fresh name (`x$1`) that the compiler knows not to report as unused,
    * but the quote is printed and parsed again (by a quasiquote, which forgets that), after which it is an ordinary
    * parameter, reported where the quote is spliced. So the generated code uses it, as
    * `param match { case _ => body }`: `val _ = param` would be a pattern definition in a quasiquote (whose statements,
    * lubbed with the following ones, get a refinement type that cannot be printed if the quote is nested in another
    * one), and `val _ : T = param` is a type test, reported as unchecked for an erased `T`.
    */
  private def keepWildcardLambdaParamsUnreported(tree: c.Tree): c.Tree = {
    def isFreshName(name: Name): Boolean = name.decodedName.toString.matches("x\\$\\d+")
    object transformer extends Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case function @ Function(params, body) if params.exists(param => isFreshName(param.name)) =>
          val renamed = params.map { param =>
            val isUnused = isFreshName(param.name) && !body.exists {
              case ident: Ident => ident.name == param.name
              case _            => false
            }
            if (isUnused) treeCopy.ValDef(param, param.mods, freshName("wildcard"), param.tpt, param.rhs) else param
          }
          val transformedBody = transform(body)
          // typed, as the trees around them, for the passes that follow
          val bodyUsingRenamed = params.zip(renamed).foldRight(transformedBody) {
            case ((param, renamedParam), usingBody) if param ne renamedParam =>
              val paramType = param.symbol.info
              val ident = c.internal.setType(c.internal.setSymbol(Ident(renamedParam.name), param.symbol), paramType)
              val wildcardCase = CaseDef(Ident(termNames.WILDCARD), EmptyTree, usingBody)
              c.internal.setType(Match(ident, List(wildcardCase)), usingBody.tpe)
            case (_, usingBody) => usingBody
          }
          treeCopy.Function(function, renamed, bodyUsingRenamed)
        case _ => super.transform(tree)
      }
    }
    transformer.transform(tree)
  }

  private def qualifyStaticModuleRefs(tree: c.Tree): c.Tree = {
    def rootedSelect(fullName: String): c.Tree =
      fullName.split('.').foldLeft(Ident(TermName("_root_")): c.Tree)((acc, part) => Select(acc, TermName(part)))
    def rootedTypeSelect(fullName: String): c.Tree = {
      val parts = fullName.split('.')
      val init = parts.init.foldLeft(Ident(TermName("_root_")): c.Tree)((acc, part) => Select(acc, TermName(part)))
      Select(init, TypeName(parts.last))
    }
    // There is no path to a member of the empty package, it can be referred to only by its own name.
    @scala.annotation.tailrec
    def isInEmptyPackage(sym: Symbol): Boolean =
      sym != NoSymbol && (sym.owner == c.mirror.EmptyPackageClass || isInEmptyPackage(sym.owner))
    def qualifiedName(sym: Symbol): Option[String] =
      if (sym == null || sym == NoSymbol || !sym.isPublic || isInEmptyPackage(sym)) None
      else if (sym.isTerm && sym.asTerm.isModule) {
        val full = sym.fullName
        if (full.isEmpty || full.contains('$') || full.contains('<')) None
        // `mirror.staticModule(full)` succeeds and returns THIS symbol iff `_root_.full` is a valid stable path to it
        // (i.e. it is a genuinely static, top-level-reachable object) — the robust addressability check.
        else scala.util.Try(c.mirror.staticModule(full)).toOption.filter(_ == sym).map(_ => full)
      } else if (sym.isType && sym.isClass) {
        // Same hygiene for TYPE references: a class of the macro's own package needs no import in the macro's sources,
        // so it would otherwise be printed by its bare name and not resolve at an expansion site in another package.
        val full = sym.fullName
        if (full.isEmpty || full.contains('$') || full.contains('<')) None
        // `mirror.staticClass(full)` succeeds and returns THIS symbol iff `_root_.full` is a valid path to it.
        else scala.util.Try(c.mirror.staticClass(full)).toOption.filter(_ == sym).map(_ => full)
      } else None
    def qualifiedNameIsType(sym: Symbol): Boolean = sym != null && sym != NoSymbol && sym.isType
    def isPackageSym(sym: Symbol): Boolean =
      sym != null && sym != NoSymbol && (sym.isPackage || sym.isPackageClass) &&
        sym != c.mirror.RootPackage && sym != c.mirror.RootClass && sym != c.mirror.EmptyPackage &&
        sym != c.mirror.EmptyPackageClass && {
          val full = sym.fullName
          full.nonEmpty && full != "_root_" && !full.contains('<') && !full.contains('$')
        }
    def hasNoSymbol(tree: Tree): Boolean = tree.symbol == null || tree.symbol == NoSymbol
    // A path through a package, e.g. `scala.Some`, `java.util.UUID`, `cats.data.NonEmptyList` or the typer-inserted
    // `math.Numeric.IntIsIntegral`: its first segment would be captured by a same-named member at the expansion site
    // (`def scala`, `val cats`, ...) or would not even resolve there (`math` is only visible through `import scala._`).
    // The package `Ident` does not always carry a symbol, so it is also recognized by the owner of the selected one.
    def packageOf(qual: Tree, selected: Symbol): Option[Symbol] = qual match {
      case _: Ident | _: This if isPackageSym(qual.symbol) => Some(qual.symbol)
      case Ident(name)
          if hasNoSymbol(qual) && selected != null && selected != NoSymbol && isPackageSym(selected.owner) &&
            selected.owner.name.toTermName == name.toTermName =>
        Some(selected.owner)
      case _ => None
    }
    object transformer extends Transformer {
      override def transform(t: Tree): Tree = t match {
        case sel @ Select(qual, name) if packageOf(qual, sel.symbol).isDefined =>
          treeCopy.Select(sel, rootedSelect(packageOf(qual, sel.symbol).get.fullName), name)
        case id: Ident if isPackageSym(id.symbol) => rootedSelect(id.symbol.fullName)
        case id: Ident                            =>
          qualifiedName(id.symbol).fold(super.transform(t))(fullName =>
            if (qualifiedNameIsType(id.symbol)) rootedTypeSelect(fullName) else rootedSelect(fullName)
          )
        // Types written in the quote are printed from TypeTree.original, which Transformer does not visit.
        case tt: TypeTree if tt.original != null =>
          val original = transform(tt.original)
          if (original eq tt.original) tt else c.internal.setOriginal(TypeTree(tt.tpe), original)
        case _ => super.transform(t)
      }
    }
    transformer.transform(tree)
  }

  /** `Expr.quote` - expanded before the body passed to the builder it returns is typed (see [[QuotedMacroCalls]]). */
  def quoteBuilderImpl: c.Tree = try {
    QuotedMacroCalls.markQuoteBody(c)
    q"null.asInstanceOf[${TypeTree(c.macroApplication.tpe.finalResultType)}]"
  } catch { case e: Throwable => reportIssue(e) }

  def quoteImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Tree = try {
    val ctx = freshName("ctx")
    val convertProvidedTypesForCrossQuotes = freshName("convertProvidedTypesForCrossQuotes")
    val termInner = freshName("Inner")
    val typeInner = TypeName(freshName("Inner").toString)
    val wtt = freshName("wtt")

    val A = weakTypeOf[A]
    val typeA =
      try
        c.inferImplicitValue(
          pt = c.typecheck(tq"Type[$A]", mode = c.TYPEmode).tpe,
          silent = false,
          withMacrosDisabled = true
        )
      catch {
        // If there is no such implicit, we have to create it.
        case e: Throwable if e.getClass.getName == "scala.reflect.macros.TypecheckException" =>
          if (loggingEnabled) {
            println(s"""No implicit Type[$A] found in the scope, creating one with Type.of[$A]""")
          }
          val resolved = typeOfImpl[A]
          if (loggingEnabled) {
            println(s"""Created Type[$A] with: ${pp(resolved)}""")
          }
          resolved
      }
    // Qualified while the tree is still typed, so that they survive convert's print-then-reparse at a
    // separately-compiled expansion site.
    val converted =
      convert(ctx)(keepWildcardLambdaParamsUnreported(qualifyStaticModuleRefs(restoreMacroCalls(expr.tree))))

    // Scala 2 infers a function literal's result type from its body with literal types widened (`"a"` becomes
    // `String`), so a quoted lambda returning a literal type would not conform to its own type. Whether the result is
    // a literal (or other singleton) type is only known once the type parameters of the quote are known.
    def isFunctionLiteral(tree: Tree): Boolean = tree match {
      case _: Function       => true
      case Typed(inner, _)   => isFunctionLiteral(inner)
      case Block(Nil, inner) => isFunctionLiteral(inner)
      case _                 => false
    }
    val quasiquote =
      if (!isFunctionLiteral(expr.tree)) converted
      else {
        val lambda = freshName("lambda")
        val lambdaType = freshName("lambdaType")
        q"""{
          val $lambda = $converted
          val $lambdaType = $wtt.asInstanceOf[$ctx.WeakTypeTag[$A]].tpe
          if ($lambdaType.typeArgs.lastOption.exists(result => !(result =:= result.widen)))
            $ctx.universe.Typed($lambda, $ctx.universe.TypeTree($lambdaType))
          else $lambda
        }"""
      }

    val quasiquoteFresh = freshName("Quasiquote")
    val unchecked = q"""
    val $wtt = $typeA
    val $ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
    import $ctx.universe.{Quasiquote => $quasiquoteFresh}
    implicit def $convertProvidedTypesForCrossQuotes[$typeInner](implicit $termInner: Type[$typeInner]): $ctx.WeakTypeTag[$typeInner] =
      $termInner.asInstanceOf[$ctx.WeakTypeTag[$typeInner]]
    _root_.hearth.fp.ignore($convertProvidedTypesForCrossQuotes[Any](_: Type[Any]))
    $ctx.Expr[$A]($quasiquote)($wtt.asInstanceOf[$ctx.WeakTypeTag[$A]]).asInstanceOf[Expr[$A]]
    """

    // purposefully not typechecking, because it would fail with: unexpected error: Position.point on NoPosition
    val result = suppressWarnings(unchecked)

    log(
      s"""Cross-quotes ${paintExclDot(Console.BLUE)("Expr.quote")} expansion:
         |From: ${paintExclDot(Console.BLUE)("Expr.quote")}[${pp(weakTypeOf[A])}](${pp(expr)})
         |To: ${pp(result)}""".stripMargin
    )

    result
  } catch { case e: Throwable => reportIssue(e) }

  // Type utilities

  /* When `c.weakTypeTag[Tpe]` is used, the compiler ignores WeakTypeTags for types that were imported
   * (e.g. `tpe.Underlying`), defined as implicit val/def/given, or obtained via HKT candidates. The result
   * is that `tpe.Underlying` inside `Tpe` resolves to the local variable's WeakTypeTag instead of the actual
   * underlying type.
   *
   * To work around this, we consider imported underlying types, enclosing method implicit types, and HKT
   * candidates, then rewrite the tree into:
   *
   * {{{
   * def $workaround[A1, B, ...](implicit A1: $ctx.WeakTypeTag[A1], B: $ctx.WeakTypeTag[B], ...) = $ctx.weakTypeTag[...] // use A1, B2, ...
   * $workaround[A, B, ...](A.asInstanceOf[$ctx.WeakTypeTag[A]], B.asInstanceOf[$ctx.WeakTypeTag[B]], ...)
   * }}}
   *
   * and only then WeakTypeTag could be correctly resolved.
   */
  protected def TypeWithUnderlyingInjected(ctx: TermName, weakTypeTagOf: c.Tree, excluding: TypeName*): c.Tree = {
    lazy val noInjectResult = q"""$ctx.weakTypeTag[$weakTypeTagOf].asInstanceOf[Type[$weakTypeTagOf]]"""
    lazy val ctx2 = freshName("ctx2")

    val candidates: List[(Type, String)] =
      importedUnderlyingTypes ++ enclosingMethodImplicitTypes
    val excludingSet: Set[String] = excluding.view.map(_.decodedName.toString).toSet

    // HKT candidates (type constructors from Type.CtorN) cannot use WeakTypeTag[F], so they are substituted afterwards.
    // Only Type.CtorN.Bounded[..., HKT] implicits qualify - NOT arbitrary HKT types like DirectStyle[F].
    val hktCandidates: List[(Type, String)] = {
      val tpe = weakTypeTagOf.tpe
      def mentionsConstructor =
        tpe != null && tpe.exists { part =>
          val constructor = part.typeConstructor
          constructor.typeParams.nonEmpty && isSubstitutableConstructor(constructor)
        }
      if (!mentionsConstructor) Nil
      else
        ctorEvidencesInScope
          .map(_.hkt.typeSymbol)
          .distinct
          .filter(symbol => tpe != null && tpe.exists(_.typeSymbol == symbol))
          .flatMap(symbol => ctorEvidenceFor(symbol.name.decodedName.toString, symbol))
          .filterNot(ev => excludingSet(ev.name))
          .map(ev => ev.hkt -> ev.name)
    }

    val selfShadowedNames = selfReferenceShadowNames

    val collected: Seq[(Type, String, Tree)] = candidates.view
      .filterNot { case (_, renamed) => excludingSet(renamed) }
      .flatMap { case (tpeToReplace, renamed) =>
        try {
          val typeValue: Tree =
            c.inferImplicitValue(c.typecheck(tq"Type[$tpeToReplace]", mode = c.TYPEmode).tpe, silent = false)
          typeValue match {
            // The inferred implicit is the very definition being initialized — skip the candidate,
            // the fallback path (WeakTypeTag materializer with `selfReferenceShadows` in scope) handles it.
            case Ident(name) if selfShadowedNames(name.decodedName.toString) =>
              Iterable.empty
            case _ =>
              val weakTypeTagValue = q"""$typeValue.asInstanceOf[$ctx2.WeakTypeTag[$tpeToReplace]]"""
              Iterable((tpeToReplace, renamed, weakTypeTagValue))
          }
        } catch {
          // Scala 2 WeakTypeTag does not support higher-kinded types (F[_] from Type.CtorN[F]) - these are handled by
          // `wrapWithHKTSubstitution` instead.
          case e: Throwable if e.getClass.getName == "scala.reflect.macros.TypecheckException" =>
            Iterable.empty
        }
      }
      .toSeq

    // The workaround re-declares the type parameters under fresh names, so their bounds have to be carried over
    // (with the references to sibling parameters renamed as well) - otherwise e.g. `E <: Entry[V]` would be lost and
    // `Holder[V, E]` in the workaround's body would not typecheck against Holder's bounds.
    val paramNames: Seq[TypeName] = collected.map { case (_, renamed, _) => freshTypeName(renamed) }
    val paramSymToName: Map[Symbol, TypeName] =
      collected.map(_._1.typeSymbol).zip(paramNames).filter(_._1 != NoSymbol).toMap
    def boundTree(tpe: Type): Tree = tpe.dealias match {
      case TypeRef(NoPrefix, sym, Nil) if paramSymToName.contains(sym) => Ident(paramSymToName(sym))
      case TypeRef(pre, sym, args)                                     =>
        val base: Tree = pre match {
          case NoPrefix                            => Ident(sym.name.toTypeName)
          case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTypeName)
          case _                                   => Select(boundTree(pre), sym.name.toTypeName)
        }
        if (args.isEmpty) base else AppliedTypeTree(base, args.map(boundTree))
      case SingleType(pre, sym) =>
        pre match {
          case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTermName)
          case _                                   => Select(boundTree(pre), sym.name.toTermName)
        }
      case ThisType(sym) if sym.isPackageClass => packageRef(sym)
      // `E <: EntryA[V] with EntryB[V]` - a `TypeTree` of it would not survive the untypecheck of the workaround.
      case RefinedType(parents, decls) if decls.isEmpty =>
        CompoundTypeTree(Template(parents.map(boundTree), noSelfType, Nil))
      case _ => TypeTree(tpe)
    }
    // A bound is only carried over when it consists of plain type references: some symbols report bounds that
    // reference term members (e.g. a private implicit evidence val like `instanceEvidence.Underlying`), and
    // injecting those would break the prototype's typecheck with an accessibility error.
    def boundIsPlainTypeRefs(tpe: Type): Boolean = {
      def loop(t: Type): Boolean = t.dealias match {
        case TypeRef(pre, sym, args) =>
          sym.isType && !sym.isPrivate && loop(pre) && args.forall(loop)
        case SingleType(_, _)            => false // references a term (val/object)
        case ThisType(sym)               => sym.isPackageClass || !sym.isPrivate
        case RefinedType(parents, decls) => decls.isEmpty && parents.forall(loop)
        case _                           => true
      }
      loop(tpe)
    }
    def safeBoundTree(tpe: Type): Option[Tree] =
      if (boundIsPlainTypeRefs(tpe)) Some(boundTree(tpe)) else None
    def paramDefOf(tpeToReplace: Type, paramName: TypeName): TypeDef = {
      val sym = tpeToReplace.typeSymbol
      val bounds =
        if (sym != NoSymbol && sym.isType && sym.asType.isParameter) scala.util.Try(sym.asType.typeSignature).toOption
        else None
      val (loTree, hiTree) = bounds match {
        case Some(TypeBounds(lo, hi)) =>
          (
            if (lo =:= c.universe.definitions.NothingTpe) None else safeBoundTree(lo),
            if (hi =:= c.universe.definitions.AnyTpe) None else safeBoundTree(hi)
          )
        case _ => (None, None)
      }
      (loTree, hiTree) match {
        case (None, None)         => q"type $paramName"
        case (None, Some(hi))     => q"type $paramName <: $hi"
        case (Some(lo), None)     => q"type $paramName >: $lo"
        case (Some(lo), Some(hi)) => q"type $paramName >: $lo <: $hi"
      }
    }

    val importedUnderlying = collected.zipWithIndex.map { case ((tpeToReplace, renamed, weakTypeTagValue), i) =>
      val paramName = paramNames(i)
      val paramDef: TypeDef = paramDefOf(tpeToReplace, paramName)
      val paramVal: ValDef = q"val ${freshName(renamed)}: $ctx2.WeakTypeTag[$paramName]"
      (paramDef, paramVal, tpeToReplace, weakTypeTagValue)
    }

    def wrapWithHKTSubstitution(baseResult: c.Tree): c.Tree =
      if (hktCandidates.isEmpty) baseResult
      else {
        // Only at runtime FC.asUntyped provides the concrete type constructor (e.g. Option), so the substitution of
        // F (found by name in the raw type) is generated as code.
        val ctxSub = freshName("ctxSub")
        val rawTpe = freshName("rawTpe")
        val fixedTpe = freshName("fixedTpe")

        val substitutionSteps: List[Tree] = hktCandidates.flatMap { case (hktTpe, implicitName) =>
          val symName = Literal(Constant(hktTpe.typeSymbol.name.toString))
          val isLabel = Literal(Constant(isConstructorLabel(hktTpe.typeSymbol)))
          val implRef = Ident(TermName(implicitName))
          val symVar = freshName("hktSym")
          // `substituteTypes` replaces only references without a prefix, which a label (`this.AnyK1`) or an abstract
          // type member (`this.F`) has.
          val hasPrefix = hktTpe.typeConstructor match {
            case TypeRef(NoPrefix, _, _) => false
            case _                       => true
          }
          List(
            q"var $symVar: $ctxSub.universe.Symbol = $ctxSub.universe.NoSymbol",
            q"""$rawTpe.foreach { (t: $ctxSub.universe.Type) =>
              if (t.typeSymbol.name.toString == $symName && ($isLabel || !t.typeSymbol.isClass)) $symVar = t.typeSymbol
            }""",
            if (isConstructorLabel(hktTpe.typeSymbol) || hasPrefix)
              q"""if ($symVar != $ctxSub.universe.NoSymbol) {
                val ctorTpe = $implRef.asUntyped.asInstanceOf[$ctxSub.universe.Type]
                $fixedTpe = $fixedTpe.map { (t: $ctxSub.universe.Type) =>
                  if (t.typeSymbol == $symVar) $ctxSub.universe.appliedType(ctorTpe, t.typeArgs).dealias else t
                }
              }"""
            else
              q"""if ($symVar != $ctxSub.universe.NoSymbol)
              $fixedTpe = $fixedTpe.substituteTypes($symVar :: _root_.scala.Nil, $implRef.asUntyped.asInstanceOf[$ctxSub.universe.Type] :: _root_.scala.Nil)"""
          )
        }

        q"""{
          val $ctxSub = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
          val $rawTpe = ($baseResult).asInstanceOf[$ctxSub.WeakTypeTag[_]].tpe
          var $fixedTpe: $ctxSub.universe.Type = $rawTpe
          ..$substitutionSteps
          $ctxSub.WeakTypeTag($fixedTpe).asInstanceOf[Type[$weakTypeTagOf]]
        }"""
      }

    def wrapWithLocalTypeParams(baseResult: c.Tree): c.Tree = {
      val providedNames = (candidates ++ hktCandidates).map(_._1.typeSymbol.name.toString).toSet
      val localParams = scala.collection.mutable.LinkedHashMap.empty[String, Int]
      weakTypeTagOf.foreach {
        case tt: TypeTree if tt.tpe != null =>
          tt.tpe.foreach { tpe =>
            val sym = tpe.typeSymbol
            val name = sym.name.toString
            if (!providedNames(name) && !localParams.contains(name) && isLocalTypeParam(sym))
              localParams(name) = sym.asType.typeParams.size
          }
        case _ => ()
      }
      localParams.foldLeft(baseResult) { case (result, (name, arity)) =>
        q"CrossQuotes.withLocalTypeParam($result, $name, $arity).asInstanceOf[Type[$weakTypeTagOf]]"
      }
    }

    if (importedUnderlying.isEmpty) {
      wrapWithLocalTypeParams(wrapWithHKTSubstitution(noInjectResult))
    } else
      {
        var skipWorkaround = true
        val usedParams = scala.collection.mutable.Set.empty[Int]

        val workaround: TermName = freshName("workaround")
        val paramDefs: Seq[TypeDef] = importedUnderlying.map(_._1)
        val paramVals: Seq[ValDef] = importedUnderlying.map(_._2)
        val tpesToReplace: Seq[Type] = importedUnderlying.map(_._3)
        val weakTypeTagValues: Seq[Tree] = importedUnderlying.map(_._4)

        // `$ctx2.weakTypeTag[$weakTypeTagOf]` would not do: `weakTypeTagOf` must first be patched with the
        // c.Type/Symbol of each type parameter, which requires typechecking. So this prototype has to typecheck on its
        // own (the outer `ctx` is not in scope, hence a fresh `$ctx2`) with a `null` body, which `fixWorkaroundBody`
        // replaces later.
        val uncheckedResultPrototype = q"""
      val $ctx2 = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
      import $ctx2.universe.{ TypeRef, TypeRefTag }
      def $workaround[..$paramDefs](implicit ..$paramVals): Type[$weakTypeTagOf] = null.asInstanceOf[Type[$weakTypeTagOf]]
      $workaround[..$tpesToReplace](..$weakTypeTagValues)
      """

        // Existential types are built at runtime from free types (see `CrossQuotes.withExistentialTypes`), declared as
        // additional type parameters of the workaround: `marker[Body, W1, ..., Wn]`.
        val existentialTypeParams = scala.collection.mutable.ListBuffer.empty[TypeDef]
        val existentialTypeArgs = scala.collection.mutable.ListBuffer.empty[Tree]
        val existentialMarkers = scala.collection.mutable.ListBuffer.empty[String]

        def fixWorkaroundBody(patchBody: DefDef => c.Tree): c.Tree = {
          val Block(List(ctxVal, ctxImport, unpatchedDef: DefDef), callDef) = c.typecheck(uncheckedResultPrototype)
          val patchedBody = patchBody(unpatchedDef)
          // Every `Type` in scope is a candidate, but a tag that the patched type does not mention would be reported by
          // `-Wunused:implicits` under `-Wmacros:after` - without a position, so no suppression of the expansion covers
          // it. The type parameters stay: the bounds of the used ones can mention the others.
          val usedVparamss = unpatchedDef.vparamss.map(_.zipWithIndex.collect { case (p, i) if usedParams(i) => p })
          val patchedDef = treeCopy.DefDef(
            unpatchedDef,
            unpatchedDef.mods,
            unpatchedDef.name,
            unpatchedDef.tparams ++ existentialTypeParams,
            usedVparamss,
            unpatchedDef.tpt,
            patchedBody
          )
          val patchedCall = callDef match {
            case Apply(TypeApply(fun, typeArgs), args) =>
              val usedArgs = args.zipWithIndex.collect { case (arg, i) if usedParams(i) => arg }
              Apply(TypeApply(fun, typeArgs ++ existentialTypeArgs), usedArgs)
            case _ => callDef
          }
          if (skipWorkaround) noInjectResult
          // Mixing typed and untyped trees makes the later typecheck throw NullPointerExceptions from Symbols:
          //   Cannot invoke "scala.reflect.internal.Types$Type.typeSymbol()" because "tp" is null
          else c.untypecheck(Block(List(ctxVal, ctxImport, patchedDef), patchedCall))
        }

        fixWorkaroundBody { unpatchedDef =>
          // A Type representation could miss some value.Underlying - Types of the workaround's type parameters would be
          // picked up instead.
          object typePatcher extends Transformer {

            // To obtain these we had to typecheck the Tree above, because we need them to be able to recursively replace
            // e.g. somevalue.Underlying with SomeValueTypeParameter (substituteTypes and substituteSymbols seem to not work
            // and only replacing the top level Type in TypeTree is not enough).
            private val paramTpes = unpatchedDef.symbol.asMethod.typeParams.map(_.asType.toType)
            def patchTpe(tpe: Type): Type = tpe.map { oldType =>
              val index = tpesToReplace.indexWhere(oldType =:= _)
              if (index < 0) oldType
              else {
                skipWorkaround = false
                usedParams += index
                paramTpes(index)
              }
            }

            private val wildcardNames = scala.collection.mutable.Map.empty[Symbol, TypeName]

            // The patched type has to be reified as a Tree to survive the c.untypecheck of the result: otherwise e.g.
            // `weakTypeTag[Option[B1]]` (B1 being a type parameter) untypechecks to `weakTypeTag`, which retypechecks
            // to `weakTypeTag[B1]`.
            def typeToTree(t: Type): Tree = t match {
              // Matched before dealiasing: dealiasing `Either[A, _$1] forSome { type _$1 }` (`scala.Either` is an alias)
              // re-quantifies it, which widens the lone covariant `_$1` to `Any`.
              case ExistentialType(quantified, underlying) if quantified.size <= 7 =>
                val names = quantified.map(q => freshTypeName(s"wildcard${q.name.decodedName}"))
                wildcardNames ++= quantified.zip(names)
                val marker = freshTypeName("existential")
                // The bounds are passed as arguments of the marker, so the wildcards themselves need none and `Nothing`
                // can be passed for them.
                val boundTrees = quantified.flatMap { q =>
                  val (lower, upper) = q.typeSignature match {
                    case TypeBounds(lower, upper) => (lower, upper)
                    case _                        => (definitions.NothingTpe, definitions.AnyTpe)
                  }
                  List(typeToTree(lower), typeToTree(upper))
                }
                def typeParam(name: TypeName, arity: Int): TypeDef = TypeDef(
                  Modifiers(Flag.PARAM),
                  name,
                  List.fill(arity)(
                    TypeDef(Modifiers(Flag.PARAM), freshTypeName("arg"), Nil, TypeBoundsTree(EmptyTree, EmptyTree))
                  ),
                  TypeBoundsTree(EmptyTree, EmptyTree)
                )
                val markerArity = 1 + 3 * quantified.size
                existentialTypeParams ++= names.map(typeParam(_, 0))
                existentialTypeParams += typeParam(marker, markerArity)
                existentialTypeArgs ++= names.map(_ =>
                  packageMemberRef(definitions.ScalaPackageClass, TypeName("Nothing"))
                )
                existentialTypeArgs += packageMemberRef(definitions.ScalaPackageClass, TypeName(s"Tuple$markerArity"))
                existentialMarkers += marker.decodedName.toString
                val wildcardsWithBounds = names.zip(boundTrees.grouped(2).toList).flatMap { case (name, bounds) =>
                  Ident(name) :: bounds
                }
                AppliedTypeTree(Ident(marker), typeToTree(underlying) :: wildcardsWithBounds)
              case ExistentialType(quantified, underlying) =>
                ExistentialTypeTree(typeToTree(underlying), quantified.map(existentialTypeDef(_, typeToTree)))
              case _ => dealiasedTypeToTree(t.dealias)
            }
            def dealiasedTypeToTree(t: Type): Tree = t match {
              case TypeRef(NoPrefix, sym, Nil) if wildcardNames.contains(sym) => Ident(wildcardNames(sym))
              case TypeRef(pre, sym, args)                                    =>
                val base: Tree = pre match {
                  // unqualified simple type (e.g. List, MyType)
                  case NoPrefix => Ident(sym.name.toTypeName)
                  // *** THIS IS THE IMPORTANT BIT ***
                  // Option[B1] often has pre = ThisType(scala.package)
                  case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTypeName)
                  // other prefixes (path-dependent types etc.)
                  case _ => Select(typeToTree(pre), sym.name.toTypeName)
                }
                if (args.isEmpty) base
                else AppliedTypeTree(base, args.map(typeToTree))
              case SingleType(pre, sym) =>
                pre match {
                  case ThisType(pkg) if pkg.isPackageClass => packageMemberRef(pkg, sym.name.toTermName)
                  case _                                   => Select(typeToTree(pre), sym.name.toTermName)
                }
              case ThisType(sym) if sym.isPackageClass          => packageRef(sym)
              case ThisType(sym)                                => This(sym.name.toTypeName)
              case ConstantType(c)                              => Literal(c)
              case AnnotatedType(_, underlying)                 => typeToTree(underlying)
              case ExistentialType(_, _)                        => typeToTree(t)
              case RefinedType(parents, decls) if decls.isEmpty =>
                CompoundTypeTree(Template(parents.map(typeToTree), noSelfType, Nil))
              case other => TypeTree(other) // fallback
            }

            override def transform(tree: Tree): Tree = tree match {
              case tpeTree: TypeTree if tpeTree.tpe != null =>
                val patchedType = patchTpe(tpeTree.tpe)
                if (patchedType =:= tpeTree.tpe) tpeTree
                else typeToTree(patchedType)
              case _ => super.transform(tree)
            }
          }

          val patched = typePatcher.transform(weakTypeTagOf)
          if (existentialMarkers.isEmpty)
            q"""$ctx2.weakTypeTag[$patched].asInstanceOf[Type[$weakTypeTagOf]]"""
          else
            q"""CrossQuotes.withExistentialTypes($ctx2.weakTypeTag[$patched], _root_.scala.List(..${existentialMarkers.toList}))
              .asInstanceOf[Type[$weakTypeTagOf]]"""
        }
      }.pipe(wrapWithHKTSubstitution).pipe(wrapWithLocalTypeParams)
  }

  /** Collects names imported from *.Underlying patterns in the macro expansion's enclosings.
    *
    * Looks for imports like:
    *   - import someName.Underlying
    *   - import someName.{Underlying => SomeName}
    *   - import a.{Underlying => A}, b.{Underlying => B}
    *
    * Traverses the enclosing method/class trees to find import statements that come before the macro expansion point.
    */
  private def importedUnderlyingTypes: List[(Type, String)] = try {
    val importedNames = scala.collection.mutable.ListBuffer[(Type, String)]()
    val expansionPos = c.enclosingPosition

    def isBeforeExpansionPoint(pos: Position): Boolean =
      pos != NoPosition &&
        (pos.line < expansionPos.line ||
          (pos.line == expansionPos.line && pos.column < expansionPos.column))

    def extractNamesFromImport(importTree: Import): Unit =
      if (isBeforeExpansionPoint(importTree.pos)) {
        val found = importTree.selectors
          .collect {
            case ImportSelector(name, _, rename, _) if name.isImportedCrossTypeImplicit =>
              val toReplace = scala.util.Try {
                c.typecheck(tq"${importTree.expr}.${name.toTypeName}", mode = c.TYPEmode).tpe
              }.toOption
              toReplace -> Option(rename).getOrElse(name).decodedName.toString
          }
          .collect { case (Some(toReplace), name) =>
            (toReplace, name)
          }

        importedNames ++= found
      }

    object finder extends Traverser {
      override def traverse(tree: Tree): Unit = tree match {
        case importTree: Import =>
          extractNamesFromImport(importTree)
          super.traverse(tree)
        case _ =>
          super.traverse(tree)
      }
    }

    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val enclosingMethod = c.enclosingMethod
    if (enclosingMethod != EmptyTree) {
      finder.traverse(enclosingMethod)
    }

    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val enclosingClass = c.enclosingClass
    if (enclosingClass != EmptyTree) {
      finder.traverse(enclosingClass)
    }

    // We do NOT deduplacate here, because we want to keep the order of imports,
    // AND we may want to check e.g. if there are actual implicits for these,
    // before we deduplicate them.
    importedNames.toList
  } catch { case _: Throwable => Nil }

  /** Collects implicit vals with ImportedCrossTypeImplicit names from the enclosing class.
    *
    * These are vals like `implicit val Key: Type[Key]` defined in the same class/trait as the Expr.quote call. Unlike
    * `importedUnderlyingTypes`, these are NOT fed into `TypeWithUnderlyingInjected` (which handles `Type.of[A]`
    * resolution) because same-class type members with `ThisType` prefixes cause issues there. Instead, these are only
    * used by `ImplicitTypeReferenceReplacer` for type substitution in `Expr.quote`.
    */
  private def sameClassImplicitTypes: List[(Type, String)] = try {
    val result = scala.collection.mutable.ListBuffer[(Type, String)]()

    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val enclosingClass = c.enclosingClass
    if (enclosingClass != EmptyTree) {
      object implicitValFinder extends Traverser {
        override def traverse(tree: Tree): Unit = tree match {
          case vd: ValDef
              if vd.mods.hasFlag(Flag.IMPLICIT) &&
                vd.name.isImportedCrossTypeImplicit &&
                vd.symbol != null =>
            // Extract the inner type from Type[X] - the symbol's info is Type[X], we want X.
            // symbol.info is e.g. TypeRef(_, Type, List(TypeRef(ThisType($anon), Key, List())))
            scala.util
              .Try {
                vd.symbol.info match {
                  case TypeRef(_, _, List(innerType)) => innerType
                }
              }
              .toOption
              .foreach { tpeToReplace =>
                result += (tpeToReplace -> vd.name.decodedName.toString)
              }
          case _ => super.traverse(tree)
        }
      }
      implicitValFinder.traverse(enclosingClass)
    }

    result.toList
  } catch { case _: Throwable => Nil }

  /** `AnyK1`/`AnyK2` stand for constructors found while the macro runs (`Type.decompose1`), so they are substituted
    * with their `Type.CtorN` like abstract types, instead of being references to the macro's own classes.
    */
  private def isConstructorLabel(sym: Symbol): Boolean =
    sym.isClass && Set("AnyK1", "AnyK2")(sym.name.decodedName.toString) && sym.owner.fullName == "hearth.typed.Types"

  /** Whether the constructor of a `Type.CtorN` in scope stands for a type unknown until the macro runs. */
  private def isSubstitutableConstructor(hkt: Type): Boolean =
    !hkt.typeSymbol.isClass || isConstructorLabel(hkt.typeSymbol)

  /** The constructor of a type constructor evidence: the last type argument of a type extending `Type.Ctor`
    * (`Type.CtorN.Bounded[L1, U1, ..., HKT]`, `Type.CtorK1[HKT]`, or an evidence defined by the user for another kind).
    */
  private def extractCtorHKT(tpe: Type): Option[Type] = {
    val dealiased = tpe.dealias
    if (dealiased.baseClasses.exists(_.fullName == "hearth.typed.TypeConstructors.Ctors.Ctor"))
      dealiased.typeArgs.lastOption.filter(_.typeParams.nonEmpty)
    else None
  }

  /** Collects implicit vals of type Type[X] from the enclosing method body, where X is a type parameter.
    *
    * Unlike `sameClassImplicitTypes`, these are local variables without `ThisType` prefixes, so they can safely be fed
    * into `TypeWithUnderlyingInjected`. Unlike `importedUnderlyingTypes`, these are not filtered by
    * `ImportedCrossTypeImplicit` names, allowing detection of any local `implicit val A: Type[A]`.
    *
    * Only type parameters are included (not concrete types like `java.lang.Boolean`) because concrete types don't need
    * injection — they're globally available and resolve correctly without the workaround mechanism.
    */
  /** The symbol of a `val` found in the tree of the enclosing method.
    *
    * The cases of a pattern-matching anonymous function (`option.map { case (a, b) => ... }`) are typed as a copy, so
    * the `val`s in them have no symbol in that tree - the `val` in scope at the expansion site is looked up by name
    * then.
    */
  private def typedSymbolOf(vd: ValDef): Symbol =
    if (vd.symbol != null && vd.symbol != NoSymbol) vd.symbol
    else
      scala.util
        .Try(c.typecheck(Ident(vd.name), silent = true).symbol)
        .toOption
        .filter(sym => sym != null && sym != NoSymbol && sym.isTerm && sym.isImplicit && sym.pos.point == vd.pos.point)
        .getOrElse(NoSymbol)

  private def enclosingMethodImplicitTypes: List[(Type, String)] = try {
    val result = scala.collection.mutable.ListBuffer[(Type, String)]()
    val expansionPos = c.enclosingPosition

    def isBeforeExpansionPoint(pos: Position): Boolean =
      pos != NoPosition &&
        (pos.line < expansionPos.line ||
          (pos.line == expansionPos.line && pos.column < expansionPos.column))

    @scala.annotation.nowarn
    val enclosingMethod = c.enclosingMethod
    if (enclosingMethod != EmptyTree) {
      object finder extends Traverser {
        override def traverse(tree: Tree): Unit = tree match {
          case vd: ValDef
              if vd.mods.hasFlag(Flag.IMPLICIT) &&
                !vd.name.isImportedCrossTypeImplicit &&
                isBeforeExpansionPoint(vd.pos) &&
                typedSymbolOf(vd) != NoSymbol =>
            val info = typedSymbolOf(vd).info
            scala.util
              .Try {
                info match {
                  case TypeRef(_, _, List(innerType)) if !innerType.typeSymbol.isClass => innerType
                }
              }
              .orElse(scala.util.Try {
                // Fallback: detect Type.CtorN[F] and extract the HKT F
                extractCtorHKT(info).filter(isSubstitutableConstructor).get
              })
              .toOption
              .foreach { tpeToReplace =>
                result += (tpeToReplace -> vd.name.decodedName.toString)
              }
          case _ => super.traverse(tree)
        }
      }
      finder.traverse(enclosingMethod)
    }

    result.toList
  } catch { case _: Throwable => Nil }

  /** An implicit value in scope that is an evidence of the type constructor `hkt` (see `extractCtorHKT`). */
  private case class CtorEvidence(hktName: String, hkt: Type, name: String, builtIn: Boolean)

  // `Type.CtorN[F]` (unbounded) and `Type.CtorK1[F]`: preferred over the other evidences of `F`.
  private def isBuiltInCtor(tpe: Type): Boolean = tpe.dealias match {
    case TypeRef(_, sym, args) if sym.name.toString == "Bounded" && sym.owner.name.toString.matches("Ctor\\d+") =>
      args.init.grouped(2).forall {
        case List(lower, upper) => lower =:= definitions.NothingTpe && upper =:= definitions.AnyTpe
        case _                  => false
      }
    case TypeRef(_, sym, _) => sym.name.toString == "CtorK1" && sym.owner.name.toString == "Ctors"
    case _                  => false
  }

  // The trees of the typer contexts the macro is expanded in: the public macro API exposes only the closest enclosing
  // class and method, so they are read through the compiler's own `Context`.
  private lazy val enclosingContextTrees: List[(Tree, Symbol)] = scala.util
    .Try {
      val macroContext = c.asInstanceOf[scala.reflect.macros.contexts.Context]
      val noContext = macroContext.universe.analyzer.NoContext
      Iterator
        .iterate(macroContext.callsiteTyper.context)(_.outer)
        .takeWhile(context => context != noContext && context.outer != context)
        .map(context => (context.tree.asInstanceOf[Tree], context.owner.asInstanceOf[Symbol]))
        .toList
    }
    .getOrElse(Nil)

  /** The evidences of type constructors visible where the macro expands, innermost first, without the ones whose name
    * is shadowed by an inner one: implicit values and parameters of the enclosing method, implicit parameters of the
    * outer methods, implicit members of the enclosing classes, and imported implicits.
    */
  private lazy val ctorEvidencesInScope: List[CtorEvidence] = try {
    val expansionPos = c.enclosingPosition
    def isBeforeExpansionPoint(pos: Position): Boolean =
      pos != NoPosition &&
        (pos.line < expansionPos.line || (pos.line == expansionPos.line && pos.column < expansionPos.column))
    val shadowed = selfReferenceShadowNames
    def evidence(name: String, tpe: Type): Option[CtorEvidence] =
      if (shadowed(name)) None
      else
        scala.util
          .Try(extractCtorHKT(tpe).filter(isSubstitutableConstructor))
          .toOption
          .flatten
          .map(hkt => CtorEvidence(hkt.typeSymbol.name.decodedName.toString, hkt, name, isBuiltInCtor(tpe)))
    def isImplicitValue(sym: Symbol): Boolean =
      sym.isTerm && sym.isImplicit && (!sym.isMethod || sym.asMethod.isGetter)

    val method = List.newBuilder[(String, Type)]
    @scala.annotation.nowarn
    val enclosingMethod = c.enclosingMethod
    if (enclosingMethod != EmptyTree) new Traverser {
      override def traverse(tree: Tree): Unit = tree match {
        case vd: ValDef
            if vd.mods.hasFlag(Flag.IMPLICIT) && isBeforeExpansionPoint(vd.pos) && typedSymbolOf(vd) != NoSymbol =>
          method += (vd.name.decodedName.toString -> typedSymbolOf(vd).info)
        case _ => super.traverse(tree)
      }
    }.traverse(enclosingMethod)

    @scala.annotation.nowarn
    val nearestMethod: Symbol = enclosingMethod match {
      case dd: DefDef if dd.symbol != null => dd.symbol
      case _                               => NoSymbol
    }
    val outer = List.newBuilder[(String, Type)]
    val enclosingClasses = List.newBuilder[Symbol]
    var owner = c.internal.enclosingOwner
    while (owner != NoSymbol) {
      if (owner.isMethod && owner != nearestMethod)
        for (param <- owner.asMethod.paramLists.flatten if param.isImplicit)
          outer += (param.name.decodedName.toString -> param.info)
      if (owner.isClass) enclosingClasses += owner
      owner = owner.owner
    }
    // Implicit members of the enclosing classes, read from their trees: only the ones with a written type, because
    // asking for an inferred type of a member that is being type-checked breaks the typer.
    val classes = List.newBuilder[(String, Type)]
    val classSymbols = enclosingClasses.result()
    def hasWrittenType(tpt: Tree): Boolean = tpt match {
      case tt: TypeTree => tt.original != null
      case other        => !other.isEmpty
    }
    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val unitBody = c.enclosingUnit.body
    val membersByClass = scala.collection.mutable.Map.empty[Symbol, List[(String, Type)]]
    def classOf(sym: Symbol): Symbol = if (sym.isModule) sym.asModule.moduleClass else sym
    def implicitMembers(body: List[Tree]): List[(String, Type)] = body.collect {
      case vd: ValDef
          if vd.mods.hasFlag(Flag.IMPLICIT) && vd.symbol != null && vd.symbol != NoSymbol && hasWrittenType(vd.tpt) =>
        vd.name.decodedName.toString.trim -> vd.symbol.info
      case dd: DefDef
          if dd.mods.hasFlag(Flag.IMPLICIT) && dd.tparams.isEmpty && dd.vparamss.isEmpty && dd.symbol != null &&
            dd.symbol != NoSymbol && hasWrittenType(dd.tpt) =>
        dd.name.decodedName.toString -> dd.symbol.info.finalResultType
    }
    new Traverser {
      override def traverse(tree: Tree): Unit = tree match {
        case impl: ImplDef if impl.symbol != null && classSymbols.contains(classOf(impl.symbol)) =>
          membersByClass(classOf(impl.symbol)) = implicitMembers(impl.impl.body)
          super.traverse(tree)
        case _ => super.traverse(tree)
      }
    }.traverse(unitBody)
    // The expansion of a macro annotation (e.g. `@CrossMacroBundle` on the enclosing trait) is typed in place of its
    // annottee, which stays untyped in `c.enclosingUnit`, but the typer contexts of the expansion hold its trees.
    enclosingContextTrees.foreach { case (tree, owner) =>
      val cls = classOf(owner)
      if (classSymbols.contains(cls) && membersByClass.getOrElse(cls, Nil).isEmpty) tree match {
        case impl: ImplDef      => membersByClass(cls) = implicitMembers(impl.impl.body)
        case template: Template => membersByClass(cls) = implicitMembers(template.body)
        case _                  => ()
      }
    }
    classSymbols.foreach(cls => classes ++= membersByClass.getOrElse(cls, Nil))

    val imported = List.newBuilder[(String, Type)]
    def addImport(imp: Import): Unit = if (imp.expr.tpe != null) imp.selectors.foreach { selector =>
      val prefix = imp.expr.tpe
      if (selector.name == termNames.WILDCARD)
        prefix.members.filter(isImplicitValue).foreach { member =>
          scala.util.Try(member.typeSignatureIn(prefix).finalResultType).foreach { tpe =>
            imported += (member.name.decodedName.toString.trim -> tpe)
          }
        }
      else {
        val member = prefix.member(selector.name.toTermName)
        if (member != NoSymbol && isImplicitValue(member))
          scala.util.Try(member.typeSignatureIn(prefix).finalResultType).foreach { tpe =>
            imported += (Option(selector.rename).getOrElse(selector.name).decodedName.toString -> tpe)
          }
      }
    }
    // An import is in scope for the rest of its block (or template), so only the blocks around the expansion point
    // count. Without range positions it cannot be told, so every earlier import counts.
    def containsExpansionPoint(tree: Tree): Boolean =
      !tree.pos.isRange || (tree.pos.start <= expansionPos.point && expansionPos.point <= tree.pos.end)
    def importsAround(tree: Tree): Unit = tree match {
      case Block(stats, expr) if containsExpansionPoint(tree) =>
        stats.foreach {
          case imp: Import if isBeforeExpansionPoint(imp.pos) => addImport(imp)
          case stat                                           => importsAround(stat)
        }
        importsAround(expr)
      case _: ImplDef | _: Import                 => ()
      case other if containsExpansionPoint(other) => other.children.foreach(importsAround)
      case _                                      => ()
    }
    if (enclosingMethod != EmptyTree) importsAround(enclosingMethod)
    @scala.annotation.nowarn
    val enclosingClass = c.enclosingClass
    enclosingClass match {
      case impl: ImplDef =>
        impl.impl.body.foreach {
          case imp: Import if isBeforeExpansionPoint(imp.pos) => addImport(imp)
          case _                                              => ()
        }
      case _ => ()
    }

    // Within the enclosing method a later definition is the inner one (a local value shadowing a parameter).
    val all = (method.result().reverse ++ outer.result() ++ classes.result() ++ imported.result()).flatMap {
      case (n, t) =>
        evidence(n, t)
    }
    all.foldLeft(List.empty[CtorEvidence]) { (kept, next) =>
      if (kept.exists(_.name == next.name)) kept else kept :+ next
    }
  } catch { case _: Throwable => Nil }

  /** The evidence of the type constructor called `hktName` that Cross-Quotes use: the only built-in one (`Type.CtorN`,
    * `Type.CtorK1`) in scope, otherwise the only one; with several of them it is ambiguous, which is reported.
    */
  private def ctorEvidenceFor(hktName: String, hktSymbol: Symbol): Option[CtorEvidence] = {
    val all = ctorEvidencesInScope.filter(evidence =>
      evidence.hktName == hktName && (hktSymbol == NoSymbol || evidence.hkt.typeSymbol == hktSymbol)
    )
    val builtIns = all.filter(_.builtIn)
    def ambiguous(evidences: List[CtorEvidence]): Nothing =
      c.abort(
        c.enclosingPosition,
        s"Cross-Quotes: several type constructor evidences of $hktName are in implicit scope (${evidences.map(_.name).sorted.mkString(", ")}), so it is ambiguous which constructor $hktName stands for - keep only one of them"
      )
    if (builtIns.size == 1) builtIns.headOption
    else if (builtIns.size > 1) ambiguous(builtIns)
    else if (all.size <= 1) all.headOption
    else ambiguous(all)
  }

  /** Collects implicit params of type `Type[X]` or `Type.CtorN[F]` from OUTER enclosing methods.
    *
    * `enclosingMethodImplicitTypes` only inspects the nearest `c.enclosingMethod`. When macros are nested (e.g., inner
    * `Expr.quote` inside `Expr.splice` inside outer `Expr.quote`), the inner macro's nearest enclosing method might not
    * have the relevant implicits — they could be on an outer method higher up the call chain.
    *
    * This method walks the owner chain via `c.internal.enclosingOwner` to find implicit params from all enclosing
    * methods, skipping the nearest one (already covered by the other methods).
    */
  private def outerEnclosingMethodImplicitTypes: List[(Type, String)] = try {
    val result = scala.collection.mutable.ListBuffer[(Type, String)]()

    // Find the nearest enclosing method's symbol so we can skip it
    @scala.annotation.nowarn
    val nearestMethodSym: Symbol = c.enclosingMethod match {
      case dd: DefDef if dd.symbol != null => dd.symbol
      case _                               => NoSymbol
    }

    var owner = c.internal.enclosingOwner
    while (owner != NoSymbol) {
      if (owner.isMethod && owner != nearestMethodSym) {
        for {
          params <- owner.asMethod.paramLists
          param <- params
          if param.isImplicit
        }
          // Type[X] pattern — same as enclosingMethodImplicitTypes
          scala.util
            .Try {
              param.info match {
                case TypeRef(_, _, List(innerType)) if !innerType.typeSymbol.isClass => innerType
              }
            }
            .orElse(scala.util.Try {
              extractCtorHKT(param.info).filter(isSubstitutableConstructor).get
            })
            .toOption
            .foreach { tpeToReplace =>
              result += (tpeToReplace -> param.name.decodedName.toString)
            }
      }
      owner = owner.owner
    }

    result.toList
  } catch { case _: Throwable => Nil }

  // Expr utilities

  private def convert(ctx: TermName)(tree: c.Tree): c.Tree = {
    // 1. Replace certain trees with stubs,
    // 2. then print the tree,
    // 3. put it into quasiquotes and escape `$`
    // 4. replace stubs with their actual replacements
    // 5. and parse it back into Tree
    // It is _so much easier_ than properly modifying the tree.
    val spliceReplacer = new SpliceReplacer(ctx)
    val implicitTypeReferenceReplacer = new ImplicitTypeReferenceReplacer(ctx)
    val putIntoQuasiquote: String => String = str =>
      "q\"\"\"" + str.view.map {
        // Escape $ - we have to do it before replacing stubs, because we might have accidentaly removed some actual string interpolation
        case '$' => "$$"
        case c   => c
      }.mkString + "\"\"\""
    tree
      // Replace Expr.splice and Types that have implicit Type[T] values with stubs:
      // - there will be no nested Expr.quotes - if there is one, the nested one would expand a macro, so splice would contain only the result
      // - the content of Expr.splice would NOT require adjustment, because it would appear inside ${ ... } where tree rewriting is undesired
      // - that's why we start with replacing Expr.splice stubs first, and ONLY THEN we replace type parameter stubs
      .tap { source =>
        if (loggingEnabled) {
          println("Checkpoint 0")
        }
      }
      .pipe(spliceReplacer.transform)
      .tap { source =>
        if (loggingEnabled) {
          println("Checkpoint 1")
        }
      }
      .pipe(implicitTypeReferenceReplacer.transform)
      .pipe(SyntheticBlockValInliner.transform)
      // Convert to String - we are assuming that showCodePretty produces correct Scala code (that cannot be said of toString or showCode)
      .tap { source =>
        if (loggingEnabled) {
          println("Checkpoint 2")
          println(
            s"""Stubbed source:
               |${indent(pp(source))}
               |""".stripMargin
          )
        }
      }
      .pipe(showCodePretty(_, SyntaxHighlight.plain, printRootPkg = true))
      // Put into quasiquote - we have to do it before replacing stubs, because we might have accidentaly removed some actual string interpolation
      .pipe(putIntoQuasiquote)
      // Replace stubs with their values:
      // - Expr.splice replacement should NOT BE EDITED, which is why we replace type stubs first
      // - only then we are replacing Expr.splice stubs
      .pipe(implicitTypeReferenceReplacer.replaceStubsInSource)
      .pipe(spliceReplacer.replaceStubsInSource)
      .pipe(implicitTypeReferenceReplacer.validateNoStubsLeft)
      .pipe(spliceReplacer.validateNoStubsLeft)
      .tap { source =>
        if (loggingEnabled) {
          println(
            s"""Parsing source:
               |${indent(paint(Console.BLUE)(source))}
               |""".stripMargin
          )
        }

      }
      .pipe(c.parse(_))
      .tap { tree =>
        if (loggingEnabled) {
          println(s"""Parsed source:
                     |${indent(pp(tree))}
                     |""".stripMargin)
        }
      }
  }

  /** Inlines synthetic block vals whose RHS is a simple Ident.
    *
    * After SpliceReplacer runs, compiler-generated synthetic vals (e.g. `rassoc$1` from right-associative operator
    * desugaring) have their RHS replaced with a stub Ident. When `Expr.quote` is used inside a loop (e.g. `foldLeft`),
    * the quasiquote is compiled once but evaluated N times, producing N trees all with the same synthetic val name. At
    * 12+ nesting levels, the Scala 2 compiler fails to resolve these duplicate names.
    *
    * By inlining `{ val synth = stubIdent; body(synth) }` into `body(stubIdent)`, we eliminate the val entirely.
    */
  private object SyntheticBlockValInliner extends Transformer {

    private def isSimpleIdent(tree: Tree): Boolean = tree match {
      case Ident(_) => true
      case _        => false
    }

    override def transform(tree: Tree): Tree = tree match {
      case Block(List(vd: ValDef), body) if vd.mods.hasFlag(Flag.SYNTHETIC) && isSimpleIdent(vd.rhs) =>
        var refCount = 0
        object counter extends Traverser {
          override def traverse(t: Tree): Unit = t match {
            case Ident(name) if name == vd.name => refCount += 1
            case _                              => super.traverse(t)
          }
        }
        counter.traverse(body)
        if (refCount == 1) {
          object replacer extends Transformer {
            override def transform(t: Tree): Tree = t match {
              case Ident(name) if name == vd.name => vd.rhs
              case _                              => super.transform(t)
            }
          }
          transform(replacer.transform(body))
        } else super.transform(tree)
      case _ => super.transform(tree)
    }
  }

  /** When we replace stubs, we should be careful to e.g. not replace Something$1 before Something$10, or we will end up
    * with a broken code. To avoid this, we sort stubs in descending order of their suffixes.
    */
  private val stubSuffixDescending: Ordering[String] = Ordering.by { (string: String) =>
    val lastNonDigit = {
      var i = string.length - 1
      while (i >= 0 && string.charAt(i).isDigit) i -= 1
      i
    }
    val prefix = string.substring(0, lastNonDigit + 1)
    val suffix = string.substring(lastNonDigit + 1).toIntOption.getOrElse(0)
    (prefix, suffix)
  }.reverse

  /** Handles type parameters and imported value.Underlying inside Expr.quote: Expr.quote { def foo[A] = ... // use A },
    * as we as type parameters and imported value.Underlying inside Expr.splice: that require Type[A] from the outside.
    */
  private class ImplicitTypeReferenceReplacer(ctx: TermName) extends Transformer {

    def newTypeRef(pre: Type, sym: Symbol, args: List[Type]): Type = c.internal.typeRef(pre, sym, args)

    case class Cache(stub: TypeName, symbol: Symbol, weakTypeTag: Tree) {

      def ident: Ident = Ident(stub)
      def typeRef: Type = c.internal.typeRef(NoPrefix, symbol, List())
    }
    object Cache {
      def forTypeName(name: String): Option[Cache] = try {
        val parsed = c.typecheck(c.parse(s"Type[$name]"))
        val stub = freshTypeName("TypeStub")
        @scala.annotation.nowarn
        val symbol = {
          val originalSymbol = parsed.tpe match {
            case TypeRef(_, _, List(TypeRef(_, nameSymbol, List()))) => nameSymbol
          }
          c.universe.internal.newTypeSymbol(
            owner = originalSymbol.owner,
            name = stub,
            pos = originalSymbol.pos,
            flags = c.internal.flags(originalSymbol)
          )
        }
        val ttag = c.parse(s"$parsed.asInstanceOf[$ctx.WeakTypeTag[$name]]")
        _root_.scala.Some(Cache(stub, symbol, ttag))
      } catch {
        // case e: scala.tools.reflect.ToolBoxError =>
        //   println(s"Error: $e")
        //   None
        case _: Exception => None
      }

      /** Creates a Cache for a type constructor, if there is an implicit `Type.CtorN` for it where the macro is
        * expanded.
        */
      def forHKTSymbol(sym: Symbol): Option[Cache] =
        if (sym == null || sym == NoSymbol || !sym.isType || sym.isClass || sym.asType.typeParams.isEmpty) None
        else
          try {
            val ctor = s"Type.Ctor${sym.asType.typeParams.size}[${sym.name}]"
            c.typecheck(c.parse(s"_root_.scala.Predef.implicitly[$ctor]")) match {
              case Apply(_, List(instance)) => forHKTType(renderCode(instance), sym.asType.toTypeConstructor)
              case _                        => None
            }
          } catch {
            case _: Exception => None
          }

      /** Creates a Cache for an HKT (higher-kinded type) from a Type.CtorN implicit.
        *
        * Since `Type[F]` is invalid when F has kind `* -> *`, we construct a WeakTypeTag at runtime from the CtorN's
        * `.asUntyped` method, which provides the raw `c.Type`.
        */
      def forHKTType(implicitValName: String, hktTpe: Type): Option[Cache] = try {
        val stub = freshTypeName("TypeStub")
        val originalSymbol = hktTpe.typeSymbol
        @scala.annotation.nowarn
        val symbol = c.universe.internal.newTypeSymbol(
          owner = originalSymbol.owner,
          name = stub,
          pos = originalSymbol.pos,
          flags = c.internal.flags(originalSymbol)
        )
        // `typeSymbol` of an alias or a type lambda fixing some arguments (`type L[F[_]] = Alg[F, String]`) is the
        // aliased class, which takes a different number of type parameters. A named alias is spliced as the alias itself
        // (as the source would name it); a lambda, which has no name, as a type projection. `Any`/`Nothing` are
        // kind-polymorphic, so they stand for any constructor through their symbol.
        val ttag = c.parse(
          s"""{
             |  val hkt = $implicitValName.asUntyped.asInstanceOf[$ctx.universe.Type]
             |  val sym = hkt.typeSymbol
             |  val alias = hkt.asInstanceOf[_root_.scala.reflect.internal.Types#Type].typeSymbolDirect
             |    .asInstanceOf[$ctx.universe.Symbol]
             |  if (sym == $ctx.universe.definitions.AnyClass || sym == $ctx.universe.definitions.NothingClass ||
             |      sym.asType.typeParams.size == hkt.typeParams.size) $ctx.universe.Ident(sym)
             |  else if (alias.isType && alias.asType.isAliasType) $ctx.universe.Ident(alias)
             |  else CrossQuotes.typeConstructorTree(hkt).asInstanceOf[$ctx.universe.Tree]
             |}""".stripMargin
        )
        _root_.scala.Some(Cache(stub, symbol, ttag))
      } catch {
        case _: Exception => None
      }
    }

    object AbstractTypes {
      private val caches = scala.collection.mutable.Map.empty[String, Option[Cache]]

      def find(name: Name, symbol: Symbol): Option[Cache] =
        caches.getOrElseUpdate(
          name.toString,
          Cache
            .forTypeName(name.toString)
            .orElse {
              if (symbol == null || symbol == NoSymbol || !symbol.isType || symbol.asType.typeParams.isEmpty) None
              else ctorEvidenceFor(name.decodedName.toString, symbol).flatMap(ev => Cache.forHKTType(ev.name, ev.hkt))
            }
            .orElse(Cache.forHKTSymbol(symbol))
        )
      def find(symbol: Symbol): Option[Cache] = find(symbol.name, symbol)

      /** Register an HKT type so that Ident(TypeName("F")) resolves to its stub. */
      def register(name: String, cache: Cache): Unit = caches(name) = Some(cache)

      def toReplace = caches.view.collect { case (_, Some(Cache(stub, _, weakTypeTag))) =>
        val printedWeakTypeTag = renderCode(weakTypeTag)
        val stubString = stub.toString
        (stubString, Pattern.quote(stubString), Matcher.quoteReplacement(s"$${ $printedWeakTypeTag }"))
      }
      def toCheck = caches.view.collect { case (name, Some(Cache(stub, _, _))) =>
        name -> stub.toString
      }.toMap
    }

    object ImportedTypes {
      private val cachesAliases = scala.collection.mutable.Map.empty[String, Cache]
      // Same-class implicit vals are only used here (not in TypeWithUnderlyingInjected) because
      // their ThisType prefixes cause issues in the WeakTypeTag workaround mechanism.
      private val caches =
        (importedUnderlyingTypes ++ enclosingMethodImplicitTypes ++ sameClassImplicitTypes ++ outerEnclosingMethodImplicitTypes)
          // type constructors are resolved by `AbstractTypes.find`, only when the quote uses them
          .filter { case (tpe, _) => tpe.typeParams.isEmpty }
          .flatMap { case (tpe, name) =>
            def byName = Cache.forTypeName(name)
            def byType = try
              Cache.forTypeName(renderCode(tpe))
            catch {
              case _: Throwable => None
            }
            // For HKT types (type constructors like F[_] from Type.CtorN[F]),
            // Cache.forTypeName fails because Type[F] is a kind error.
            // Instead, construct a WeakTypeTag from the CtorN's .asUntyped at runtime.
            def byHKT =
              if (tpe.typeParams.nonEmpty) Cache.forHKTType(name, tpe)
              else None
            byType.orElse(byName).orElse(byHKT).map { cache =>
              cachesAliases += (name -> cache)
              cachesAliases += (s"$name.type" -> cache)
              cachesAliases += (renderCode(tpe) -> cache)
              // For HKT types, also register in AbstractTypes so that
              // Ident(TypeName("F")) is resolved when F appears in the tree.
              if (tpe.typeParams.nonEmpty) {
                AbstractTypes.register(tpe.typeSymbol.name.toString, cache)
              }
              tpe -> cache
            }
          }
          .toMap

      // It's riddiculous but:
      //  - we have both: someValue.Underlying (type Underlying = ...)
      //  - and: someValue.Underlying.type (val Underlying = ...)
      // and we have to address that.
      private def isImportedType(imported: Type, tpe: Type): Boolean =
        imported =:= tpe || s"$imported.type" == tpe.toString

      def find(tpe: Type): Option[Cache] = caches.collectFirst {
        case (imported, cache) if isImportedType(imported, tpe) => cache
      }
      def find(name: String): Option[Cache] = cachesAliases.get(name)

      def toReplace = cachesAliases.view.collect { case (_, Cache(stub, _, weakTypeTag)) =>
        val printedWeakTypeTag = renderCode(weakTypeTag)
        val stubString = stub.toString
        (stubString, Pattern.quote(stubString), Matcher.quoteReplacement(s"$${ $printedWeakTypeTag }"))
      }
      def toCheck = caches.view.collect { case (name, Cache(stub, _, _)) =>
        name -> stub.toString
      }.toMap
    }

    // Force ImportedTypes initialization before traversal so that HKT types
    // registered via AbstractTypes.register are available before AbstractTypes.find is called.
    locally { ImportedTypes; () }

    override def transform(tree: Tree): Tree = tree match {
      // A label (`this.AnyK1`) or an abstract type member (`this.F`) that stands for a constructor.
      case s: Select
          if s.symbol != null && s.symbol.isType &&
            (isConstructorLabel(s.symbol) ||
              (s.symbol.asType.isAbstract && !s.symbol.isClass && s.symbol.asType.typeParams.nonEmpty)) =>
        AbstractTypes.find(s.symbol).map(_.ident).getOrElse(super.transform(s))
      // Transform references like someValue.Underlying to Ident(ImportStub).
      case s: Select =>
        // While it looks perfectly reasonable to test `ImportedTypes.find(s.tpe)` as well,
        // if we have e.g. an expression of type `(key.Underlying, value.Underlying)` (key being scala.Int) we'd get e.g. `scala.Int`
        // instead of the `key.Underlying` expression value.
        ImportedTypes
          .find(renderCode(s))
          .map(_.ident)
          .map { stub =>
            if (loggingEnabled) {
              println(s"""Replaced Select with stub:
                         |In:  ${pp(tree)}
                         |     ${showRawPretty(tree, SyntaxHighlight.ANSI)}
                         |Out: ${pp(stub)}
                         |     ${showRawPretty(stub, SyntaxHighlight.ANSI)}
                         |""".stripMargin)
            }
            stub
          }
          .getOrElse(super.transform(s))
      // Transform references like TypeParameter to Ident(TypeStub).
      case Ident(name) =>
        AbstractTypes
          .find(name, tree.symbol)
          .map { cache =>
            val stub = cache.ident
            if (loggingEnabled) {
              println(s"""Replaced Ident with stub:
                         |In:  ${pp(tree)}
                         |     ${showRawPretty(tree, SyntaxHighlight.ANSI)}
                         |Out: ${pp(stub)}
                         |     ${showRawPretty(stub, SyntaxHighlight.ANSI)}
                         |""".stripMargin)
            }
            stub
          }
          .getOrElse(Ident(name))
      // Transform references like EITHER TypeParameter OR someType.Underlying to Ident(TypeStub).
      case tt: TypeTree =>
        try
          if (tt.original != null) {
            val updated = transform(tt.original)
            if (updated == tt.original) tt.original
            else {
              if (loggingEnabled) {
                println(s"""Stubbed TypeTree original:
                           |In:  ${pp(tree)}
                           |     ${showRawPretty(tree, SyntaxHighlight.ANSI)}
                           |Out: ${pp(updated)}
                           |     ${showRawPretty(updated, SyntaxHighlight.ANSI)}
                           |""".stripMargin)
              }
              updated
            }
          } else {
            val updated = transformType(tt.tpe)
            if (updated == tt.tpe) tt
            else {
              val newTypeTree = TypeTree(updated)
              if (loggingEnabled) {
                println(s"""Stubbed TypeTree:
                           |In:  ${pp(tree)}
                           |     ${showRawPretty(tree, SyntaxHighlight.ANSI)}
                           |Out: ${pp(newTypeTree)}
                           |     ${showRawPretty(newTypeTree, SyntaxHighlight.ANSI)}
                           |""".stripMargin)
              }
              newTypeTree
            }
          }
        catch {
          // We ignore CyclicReference errors, because they are expected and harmless.
          // E.g. referemce to $anon class that will be erased on printing.
          case e: Throwable if e.getClass.getName == "scala.reflect.internal.Symbols$CyclicReference" => tt
        }
      case tree => super.transform(tree)
    }

    private def transformType(tpe: Type): Type = {
      // Makes sure to use exactly the same cache key for .Underlying, even if we have some aliases etc
      val importedType = ImportedTypes.find(tpe).map(_.typeRef).getOrElse(tpe)
      tpe match {
        case _ if importedType ne tpe       => importedType
        case TypeRef(NoPrefix, sym, List()) =>
          AbstractTypes.find(sym).map(_.typeRef).getOrElse(tpe)
        // A type parameter `F[_]` of an enclosing method, applied.
        case TypeRef(NoPrefix, sym, args) =>
          newTypeRef(NoPrefix, AbstractTypes.find(sym).fold(sym)(_.symbol), args.map(transformType))
        case TypeRef(pre, sym, args) if isConstructorLabel(sym) =>
          AbstractTypes.find(sym) match {
            case Some(cache) => newTypeRef(NoPrefix, cache.symbol, args.map(transformType))
            case None        => newTypeRef(pre, sym, args.map(transformType))
          }
        case TypeRef(pre, sym, args) =>
          newTypeRef(pre, sym, args.map(transformType))
        // Not written down by anyone, but inferred, e.g. for `List(new Foo[A] { ... })`.
        case _: RefinedTypeApi | _: ExistentialTypeApi =>
          tpe.map {
            case part @ TypeRef(_, _, _) => transformType(part)
            case part                    => part
          }
        case _ => tpe
      }
    }

    def replaceStubsInSource(source: String): String =
      (AbstractTypes.toReplace ++ ImportedTypes.toReplace).toVector
        .sortBy(_._1)(using stubSuffixDescending)
        .foldLeft(source) { case (result, (_, pattern, replacement)) =>
          result.replaceAll(pattern, replacement)
        }

    def validateNoStubsLeft(source: String): String = {
      val remainingStubs = (AbstractTypes.toCheck.view ++ ImportedTypes.toCheck.view).collect {
        case (name, stub) if source.contains(stub) => name
      }
      assert(
        remainingStubs.isEmpty,
        s"Type parameter/imported type stubs left: ${remainingStubs.mkString(", ")} in:\n$source"
      )
      source
    }
  }

  /** Handles `Expr.splice[A](a)` inside `Expr.quote` bodies.
    *
    * For simple splices (no local type param references), renders the splice expression and wraps it in `$${ ... }` for
    * quasiquote interpolation.
    *
    * For splices that reference local type params (from `DefDef` nodes in the quote body), generates a workaround
    * method that provides the type params as implicit `WeakTypeTag` context bounds, with free-type-based values that
    * the quasiquote system resolves by name. See the class-level Scaladoc for details.
    *
    * Also tracks `DefDef` type params during tree traversal to build the local type param scope.
    */
  private class SpliceReplacer(ctx: TermName) extends Transformer {

    /** Local type params from DefDef nodes currently in scope during tree traversal. */
    private var localTypeParamsInScope = Map.empty[Symbol, String]

    /** Whether the traversal is inside a definition written in the quote (a lambda, a `def`, a `lazy val`, a class). */
    private var insideDefinition = false

    /** A splice inside a definition of the quote gets that definition as its new owner, see `inDefinitionOfQuote`, a
      * splice outside of them the expansion's owner, see `atTopLevelOfQuote`.
      */
    private def inItsOwner(splicedExpr: String): String =
      if (insideDefinition) s"CrossQuotes.inDefinitionOfQuote($splicedExpr)"
      else s"CrossQuotes.atTopLevelOfQuote($splicedExpr)"

    /** Finds local type param symbols referenced in a tree.
      *
      * Checks TypeTrees (which have `.tpe`) and Idents for references to any of the tracked local type param symbols.
      */
    private def findLocalTypeParamRefs(tree: Tree): Set[(Symbol, String)] = {
      val refs = scala.collection.mutable.Set.empty[(Symbol, String)]
      object finder extends Traverser {
        override def traverse(t: Tree): Unit = {
          t match {
            case tt: TypeTree if tt.tpe != null =>
              tt.tpe.foreach { tpe =>
                localTypeParamsInScope.get(tpe.typeSymbol).foreach(name => refs += (tpe.typeSymbol -> name))
              }
            case id @ Ident(_) if id.symbol != null && id.symbol.isType =>
              localTypeParamsInScope.get(id.symbol).foreach(n => refs += (id.symbol -> n))
            case _ => ()
          }
          super.traverse(t)
        }
      }
      finder.traverse(tree)
      refs.toSet
    }

    /** Generates the free type construction code for a local type param.
      *
      * Creates a `Type[Any]` value that wraps a free type symbol named after the original type param. The quasiquote
      * system resolves free types by name, connecting them to the actual type params in the generated code.
      */
    private def freeTypeCode(paramName: String): String =
      s"""{
         |  val __ctx = CrossQuotes.ctx[_root_.scala.reflect.macros.blackbox.Context]
         |  __ctx.WeakTypeTag(CrossQuotes.localTypeParam("$paramName", 0).asInstanceOf[__ctx.Type])
         |    .asInstanceOf[$ctx.WeakTypeTag[Any]]
         |}""".stripMargin

    /** How to declare, instantiate and provide the local type params in the workaround method: `(typeParams, typeArgs,
      * implicitArgs)`. Only those of kind `*` can have a `WeakTypeTag`.
      */
    private def workaroundSignature(sortedRefs: List[(Symbol, String)]): (String, String, String) = {
      def arity(sym: Symbol): Int = sym.asType.typeParams.size
      def declaration(sym: Symbol, name: String): String =
        if (arity(sym) == 0) s"$name: $ctx.WeakTypeTag"
        else s"$name${sym.asType.typeParams.map(kindOf).mkString("[", ", ", "]")}"
      def kindOf(param: Symbol): String =
        if (arity(param) == 0) "_" else s"_${param.asType.typeParams.map(kindOf).mkString("[", ", ", "]")}"
      val tagged = sortedRefs.collect { case (sym, name) if arity(sym) == 0 => freeTypeCode(name) }
      (
        sortedRefs.map((declaration _).tupled).mkString("[", ", ", "]"),
        // `Any` is kind-polymorphic, so it can be given for a type param of any kind.
        sortedRefs.map(_ => "Any").mkString("[", ", ", "]"),
        if (tagged.isEmpty) "" else tagged.mkString("(", ", ", ")")
      )
    }

    object Splices {
      private val caches = scala.collection.mutable.Map.empty[String, String]

      def store(expr: Tree, tpe: Tree): Tree = {
        val localRefs = findLocalTypeParamRefs(expr)

        if (localRefs.isEmpty) {
          // Simple case: no local type params referenced
          val printedExpr = renderCode(expr)
          val printedTpe = renderCode(tpe)
          val stub = Ident(freshName("expressionStub"))
          caches += (stub.toString() ->
            s"$${ ${inItsOwner(s"{$printedExpr}")}.asInstanceOf[$ctx.Expr[$printedTpe]] }")
          stub
        } else {
          // Workaround case: splice references local type params
          storeWithWorkaround(expr, tpe, localRefs)
        }
      }

      /** Generates a workaround method for splices that reference local type params.
        *
        * Instead of `$${ expr.asInstanceOf[ctx.Expr[A]] }`, generates:
        * {{{
        * $${
        *   def workaround[A: ctx.WeakTypeTag] = {
        *     <original expr unchanged>
        *   }
        *   workaround[Any](<freeType("A")>).asInstanceOf[ctx.Expr[Any]]
        * }
        * }}}
        *
        * Key insight: the workaround method uses the SAME type param names as the originals. The rendered expression
        * code (via showCodePretty) contains references to `A` — by defining a type param `A` on the workaround method,
        * these references resolve to the workaround's `A`, which receives a free-type-based WeakTypeTag. This avoids
        * the need to rewrite tree nodes in the showCodePretty output (which is fragile because showCodePretty uses
        * TypeTree.original fields). Note that `stripFreeTypes` is still applied afterward to sanitize any type trees
        * generated by Hearth utilities (CaseClass, Method, LambdaBuilder, etc.) that may contain free type symbols.
        */
      private def storeWithWorkaround(
          expr: Tree,
          tpe: Tree,
          localRefs: Set[(Symbol, String)]
      ): Tree = {
        val sortedRefs = localRefs.toList.sortBy(_._2)
        val workaroundName = freshName("workaround")

        // Render the original expression as-is — references to local type params (e.g. `A`)
        // will be resolved by the workaround method's own type params with the same names.
        val printedExpr = renderCode(expr)

        val (typeParamDecls, typeArgs, freeTypeArgs) = workaroundSignature(sortedRefs)

        val workaroundStr = workaroundName.decodedName.toString

        // Wrap the result with CrossQuotes.stripFreeTypes to replace TypeTree nodes containing free type symbols
        // with untyped type trees. Without this, trees generated by Hearth utilities (CaseClass, Method,
        // LambdaBuilder, etc.) would leak free type symbols into the final macro expansion, causing
        // "Macro expansion contains free type variable" errors.
        val code =
          s"""$${ {
             |  def $workaroundStr$typeParamDecls = {
             |    $printedExpr
             |  }
             |  ${inItsOwner(
              s"CrossQuotes.stripFreeTypes($workaroundStr$typeArgs$freeTypeArgs)"
            )}.asInstanceOf[$ctx.Expr[Any]]
             |} }""".stripMargin

        log(
          s"""Cross-quotes ${paintExclDot(Console.BLUE)("Expr.splice")} workaround for local type params:
             |Type params: ${sortedRefs.map(_._2).mkString(", ")}
             |Code: ${indent(code)}""".stripMargin
        )

        val stub = Ident(freshName("expressionStub"))
        caches += (stub.toString() -> code)
        stub
      }

      def storeVarArgs(expr: Tree, tpe: Tree): Tree = {
        val localRefs = findLocalTypeParamRefs(expr)

        if (localRefs.isEmpty) {
          // Simple case: no local type params referenced
          val printedExpr = renderCode(expr)
          val printedTpe = renderCode(tpe)

          val stub = Ident(freshName("expressionStub"))
          caches += (stub.toString() ->
            s"..$${ CrossQuotes.varArgsElements(${inItsOwner(s"{$printedExpr}")}.asInstanceOf[$ctx.Expr[$printedTpe]]).asInstanceOf[List[$ctx.universe.Tree]] }")
          stub
        } else {
          // Workaround case: VarArgs splice references local type params
          storeVarArgsWithWorkaround(expr, tpe, localRefs)
        }
      }

      /** Generates a workaround method for VarArgs splices that reference local type params.
        *
        * Like `storeWithWorkaround` but adapted for the VarArgs splice pattern: instead of producing an `Expr`, the
        * result is unwrapped via `CrossQuotes.varArgsElements` to yield the spliced sequence elements.
        */
      private def storeVarArgsWithWorkaround(
          expr: Tree,
          tpe: Tree,
          localRefs: Set[(Symbol, String)]
      ): Tree = {
        val sortedRefs = localRefs.toList.sortBy(_._2)
        val workaroundName = freshName("workaround")

        val printedExpr = renderCode(expr)

        val (typeParamDecls, typeArgs, freeTypeArgs) = workaroundSignature(sortedRefs)

        val workaroundStr = workaroundName.decodedName.toString

        val code =
          s"""..$${ {
             |  def $workaroundStr$typeParamDecls = {
             |    $printedExpr
             |  }
             |  CrossQuotes.varArgsElements(${inItsOwner(
              s"CrossQuotes.stripFreeTypes($workaroundStr$typeArgs$freeTypeArgs)"
            )}).asInstanceOf[List[$ctx.universe.Tree]]
             |} }""".stripMargin

        log(
          s"""Cross-quotes ${paintExclDot(Console.BLUE)("Expr.splice")} VarArgs workaround for local type params:
             |Type params: ${sortedRefs.map(_._2).mkString(", ")}
             |Code: ${indent(code)}""".stripMargin
        )

        val stub = Ident(freshName("expressionStub"))
        caches += (stub.toString() -> code)
        stub
      }

      def toReplace = caches.view.collect { case (stub, expr) =>
        val stubString = stub.toString
        (stubString, Pattern.quote(stubString), Matcher.quoteReplacement(expr))
      }
      def toCheck = caches.keys.toSet
    }

    private val WildcardStar = typeNames.WILDCARD_STAR

    private def isNewOwner(tree: Tree): Boolean = tree match {
      case _: Function | _: DefDef | _: ImplDef => true
      case ValDef(mods, _, _, _)                => mods.hasFlag(Flag.LAZY)
      case _                                    => false
    }

    override def transform(tree: Tree): Tree =
      if (isNewOwner(tree) && !insideDefinition) {
        insideDefinition = true
        try transformSplices(tree)
        finally insideDefinition = false
      } else transformSplices(tree)

    private def transformSplices(tree: Tree): Tree = tree match {
      /* Track local type params from DefDef nodes inside the quote body. */
      case dd: DefDef if dd.tparams.nonEmpty =>
        val newParams = dd.tparams.flatMap { tp =>
          if (tp.symbol != null) Some(tp.symbol -> tp.name.decodedName.toString)
          else None
        }.toMap
        val oldScope = localTypeParamsInScope
        localTypeParamsInScope = oldScope ++ newParams
        try super.transform(tree)
        finally localTypeParamsInScope = oldScope

      /* Replaces:
       *   Expr.splice[Seq[A]](a): _*
       * with:
       *   ..${CrossQuotes.varArgsElements({a}.asInstanceOf[ctx.Expr[Seq[A]]]).asInstanceOf[List[ctx.universe.Tree]]}
       * This avoids the redundant Seq(...): _* wrapping when using VarArgs.
       */
      case Typed(
            Apply(
              TypeApply(
                Select(Select(This(_) | Ident(_), TermName("Expr")), TermName("splice")),
                List(tpe)
              ),
              List(expr)
            ),
            Ident(WildcardStar)
          ) =>
        val result = Splices.storeVarArgs(expr, tpe)

        log(
          s"""Cross-quotes ${paintExclDot(Console.BLUE)("Expr.splice")} VarArgs expansion:
             |From: ${paintExclDot(Console.BLUE)("Expr.splice")}(${pp(expr)})*
             |To: ${indent(pp(result))}""".stripMargin
        )

        result

      /* Replaces:
       *   Expr.splice[A](a)
       * with:
       *   ${{a}.asInstanceOf[ctx.Expr[A]]}
       */
      case Apply(
            TypeApply(
              Select(Select(This(_) | Ident(_), TermName("Expr")), TermName("splice")),
              List(tpe)
            ),
            List(expr)
          ) =>
        val result = Splices.store(expr, tpe)

        log(
          s"""Cross-quotes ${paintExclDot(Console.BLUE)("Expr.splice")} expansion:
             |From: ${paintExclDot(Console.BLUE)("Expr.splice")}(${pp(expr)})
             |To: ${indent(pp(result))}""".stripMargin
        )

        result

      case tree => super.transform(tree)
    }

    def replaceStubsInSource(source: String): String =
      Splices.toReplace.toVector.sortBy(_._1)(using stubSuffixDescending).foldLeft(source) {
        case (result, (_, pattern, replacement)) =>
          result.replaceAll(pattern, replacement)
      }

    def validateNoStubsLeft(source: String): String = {
      val stubs = Splices.toCheck.filter(source.contains)
      assert(stubs.isEmpty, s"Expr stubs left: ${stubs.mkString(", ")} in:\n$source")
      source
    }
  }
}
