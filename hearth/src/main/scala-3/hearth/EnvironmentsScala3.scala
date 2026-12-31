package hearth

trait EnvironmentsScala3 extends Environments { this: MacroCommonsScala3 =>

  import quotes.*, quotes.reflect.*

  final override type Position = quotes.reflect.Position

  object Position extends PositionModule {

    override def current: Position = quotes.reflect.Position.ofMacroExpansion

    override def file(pos: Position): Option[java.nio.file.Path] = pos.sourceFile.getJPath
    override def offset(pos: Position): Int = pos.start
    override def line(pos: Position): Int = pos.startLine + 1 // for some reason, the line number is 0-based in Scala 3
    override def column(pos: Position): Int = pos.startColumn + 1 // same for the column number

    // We slice the SourceFile content by [start, end) rather than calling `pos.sourceCode` directly, because
    // `pos.sourceCode` (a quotes.reflect extension) would clash with our own `PositionMethods.sourceCode` implicit
    // class (in scope here) and resolve to it, causing infinite recursion.
    override def sourceCode(pos: Position): Option[String] = scala.util
      .Try {
        pos.sourceFile.content.flatMap { content =>
          val start = pos.start
          val end = pos.end
          if start >= 0 && start <= end && end <= content.length then Some(content.substring(start, end))
          else None
        }
      }
      .toOption
      .flatten
  }

  override lazy val enclosingScope: hearth.fp.data.NonEmptyVector[Enclosure] = {
    // NOTE: we intentionally do NOT call `pos.sourceFile` here. Owner symbols in user code do not carry `.sig`
    // positions, so the plain `symbol.pos` is sufficient.
    def positionOf(symbol: Symbol): Option[Position] = symbol.pos

    // `Symbol.tree` is @experimental on Scala 3.3.x. We reach it through Java reflection on `quotes.reflect`
    // (`SymbolMethods.tree(symbol)`), the same bypass `UntypedTypesScala3` uses for `TypeReprMethods`.
    def symbolTree(symbol: Symbol): Option[Tree] = scala.util.Try {
      val q = quotes
      val reflectModule = q.getClass.getMethod("reflect").invoke(q)
      val symbolMethods = reflectModule.getClass.getMethod("SymbolMethods").invoke(reflectModule)
      val method = symbolMethods.getClass.getMethod("tree", classOf[Object])
      method.invoke(symbolMethods, symbol).asInstanceOf[Tree]
    }.toOption

    // Empirically (Scala 3.3.x / 3.8.x) `Symbol.tree` DOES return a `DefDef` for the enclosing method during its own
    // expansion, BUT its `rhs` is `None` - the body is not available while the method is being compiled - so this
    // yields `Nil` today. It is not hard-coded to `Nil` so that it starts working should a future Scala version expose
    // the body.
    def localValuesOf(methodSymbol: Symbol): List[Enclosure.LocalValue] = scala.util
      .Try {
        val macroStart = quotes.reflect.Position.ofMacroExpansion.start
        symbolTree(methodSymbol) match {
          case Some(dd: DefDef) =>
            val stmts: List[Statement] = dd.rhs match {
              case Some(Block(s, _)) => s
              case _                 => Nil
            }
            stmts.flatMap {
              case vd: ValDef =>
                // Only definitions that end before the macro call are in scope at the call site.
                val endsBefore = scala.util.Try(vd.pos.end <= macroStart).getOrElse(false)
                if !endsBefore then None
                else
                  scala.util.Try {
                    val tpe = vd.tpt.tpe
                    val ev = UntypedType.as_??(tpe)
                    val ref = UntypedExpr.as_??(Ref(vd.symbol): Term, tpe)
                    Enclosure.LocalValue(vd.name.stripSuffix("$").trim, ev, ref)
                  }.toOption
              case _ => None
            }
          case _ => Nil
        }
      }
      .toOption
      .getOrElse(Nil)

    def decodedName(symbol: Symbol): String = symbol.name.stripSuffix("$").trim

    // Owners we never want to surface to the user (compiler-internal wrappers).
    def isHiddenOwner(symbol: Symbol): Boolean = {
      val n = symbol.name
      n == "<root>" || n == "<empty>" || n == "<none>" ||
      // The `inline def`/`${ }` splice expansion glue is a synthetic owner literally named "macro".
      n == "macro" ||
      // synthetic anonymous functions / by-name wrappers
      n.startsWith("$anonfun") || n.contains("$anon") ||
      // macro-expansion synthetic method wrappers (the `inline def` expansion glue)
      (symbol.isDefDef && symbol.flags.is(Flags.Synthetic) && symbol.flags.is(Flags.Macro)) ||
      // the owner of the statements in a class body (`<local ClassName>`)
      symbol.isLocalDummy
    }

    // A transparent inline macro (e.g. munit's `compileErrors`) expands while the type of a value without a type
    // ascription holding it is being inferred: reading that type is a cyclic reference, so the value gets `Any`, as on
    // Scala 2. The compiler's exception is matched by name, its class is not on the macro's classpath.
    // The type is computed only when it is used, so it is wrapped as an existential in the `try`.
    def valueTypeOf(symbol: Symbol): ?? =
      try UntypedType.as_??(symbol.termRef.widen)
      catch {
        case e: Throwable if e.getClass.getName == "dotty.tools.dotc.core.CyclicReference" =>
          UntypedType.as_??(TypeRepr.of[Any])
      }

    def toEnclosure(symbol: Symbol): Option[Enclosure] =
      if symbol.isNoSymbol || isHiddenOwner(symbol) then None
      else if symbol.isPackageDef then Some(
        Enclosure.Package(decodedName(symbol), Some(symbol.fullName), positionOf(symbol))
      )
      else if symbol.isClassDef then {
        // A package object surfaces as a ClassDef whose name ends with `package$` - treat as Package.
        if symbol.flags.is(Flags.Package) then Some(
          Enclosure.Package(decodedName(symbol), Some(symbol.fullName), positionOf(symbol))
        )
        else {
          val tpe = symbol.typeRef
          val ev = UntypedType.as_??(tpe)
          import ev.Underlying
          val members = UntypedMethod.methods(tpe).map(_.asTyped[ev.Underlying])
          if symbol.flags.is(Flags.Module) then {
            // object/module: stable path, members callable via module Ref. On Scala 3 the owner is the module CLASS,
            // whose `companionModule` is the object's term (val) symbol that `Ref` can reference.
            val moduleSym = {
              val cm = symbol.companionModule
              if cm.isNoSymbol then symbol else cm
            }
            val refTerm: Term = Ref(moduleSym)
            Some(
              Enclosure.Object(
                decodedName(symbol),
                Some(symbol.fullName),
                positionOf(symbol),
                ev,
                members,
                UntypedExpr.as_??(refTerm)
              )
            )
          } else {
            // class/trait: `this` reference only for the immediately-enclosing class.
            val thisRef =
              scala.util.Try(UntypedExpr.as_??(This(symbol): Term)).toOption
            Some(
              Enclosure.Class(
                decodedName(symbol),
                Some(symbol.fullName),
                positionOf(symbol),
                ev,
                members,
                thisRef
              )
            )
          }
        }
      } else if symbol.isValDef then {
        Some(Enclosure.Value(decodedName(symbol), Some(symbol.fullName), positionOf(symbol), valueTypeOf(symbol)))
      } else if symbol.isDefDef then
      // Result type is intentionally None: a non-experimental, cross-platform-consistent way to read a def's result
      // type from an owner Symbol alone is not available on Scala 3 (`Symbol.info` is @experimental), so we keep the
      // method enclosure's `tpe` None on both platforms for identical output.
      Some(Enclosure.Method(decodedName(symbol), Some(symbol.fullName), positionOf(symbol), None, Nil))
      else None

    // `This(symbol)` is only sound for the immediately-enclosing class - blank it out for outer ones.
    var seenImmediateClass = false
    // `localValues` is populated only for the immediately-enclosing method (the macwire case); outer methods keep Nil.
    var seenImmediateMethod = false
    val enclosures = scala.collection.mutable.ArrayBuffer.empty[Enclosure]
    var current = Symbol.spliceOwner
    while !current.isNoSymbol do {
      toEnclosure(current).foreach {
        case c: Enclosure.Class =>
          if seenImmediateClass then enclosures += c.copy(thisRef = None)
          else { enclosures += c; seenImmediateClass = true }
        case m: Enclosure.Method =>
          if seenImmediateMethod then enclosures += m
          else { enclosures += m.copy(localValues = localValuesOf(current)); seenImmediateMethod = true }
        case other => enclosures += other
      }
      current = current.maybeOwner
    }

    hearth.fp.data.NonEmptyVector
      .fromVector(enclosures.toVector)
      .getOrElse(
        hearth.fp.data.NonEmptyVector.one(Enclosure.Package("<root>", Some("<root>"), None))
      )
  }

  object Environment extends EnvironmentModule {

    // Composed instead of mixed into the bundle, so that their members do not become members of every user's bundle
    // (where no option and no method could ever be added to them).
    private[hearth] lazy val betterPrinters
        : treeprinter.ShowCodePrettyScala3 & treeprinter.RuntimeAwareTypePrinterScala3 {
          val quotes: EnvironmentsScala3.this.quotes.type
        } = {
      val q: EnvironmentsScala3.this.quotes.type = EnvironmentsScala3.this.quotes
      new treeprinter.ShowCodePrettyScala3 with treeprinter.RuntimeAwareTypePrinterScala3 { val quotes: q.type = q }
    }

    // A non-transparent inline macro expands after the types of all members are inferred.
    override private[hearth] def uninferredMembersOf(enclosure: Enclosure): List[Enclosure.UninferredMember] = Nil

    override lazy val enclosingMethodParameters: List[List[Enclosure.Parameter]] = {
      def isHidden(symbol: Symbol): Boolean = {
        val name = symbol.name
        name == "macro" || name.startsWith("$anonfun") || name.contains("$anon") ||
        (symbol.isDefDef && symbol.flags.is(Flags.Synthetic) && symbol.flags.is(Flags.Macro))
      }
      def parameter(param: Symbol): Enclosure.Parameter = {
        // By-name-ness is not visible on the parameter symbol (its termRef widens the `ByNameType` away) - but it is in
        // the type of the parameter's declaration (`Symbol.info` would have it too, but it is @experimental on 3.3).
        val declared = param.tree match {
          case ValDef(_, tpt, _) => tpt.tpe
          case _                 => param.termRef.widen
        }
        val (tpe, isByName) = declared match {
          case ByNameType(underlying) => (underlying, true)
          case other                  => (other, false)
        }
        // `A*` -> `Seq[A]`, as in `Method` parameters
        val normalized = tpe match {
          case AppliedType(tycon, List(elem)) if tycon.typeSymbol == defn.RepeatedParamClass =>
            TypeRepr.of[scala.collection.immutable.Seq].appliedTo(elem)
          case other => other
        }
        Enclosure.Parameter(
          name = param.name,
          tpe = UntypedType.as_??(normalized),
          ref = UntypedExpr.as_??(Ref(param): Term, normalized),
          isImplicit = param.flags.is(Flags.Implicit) || param.flags.is(Flags.Given),
          isByName = isByName
        )
      }
      @scala.annotation.tailrec
      def loop(symbol: Symbol): List[List[Enclosure.Parameter]] =
        if symbol.isNoSymbol || symbol.isPackageDef || symbol.isClassDef then Nil
        else if symbol.isDefDef && !isHidden(symbol) then
        // `paramSymss` also lists type-parameter clauses - skip them (an empty clause is a `()` value clause)
        symbol.paramSymss.filterNot(clause => clause.headOption.exists(_.isType)).map(_.map(parameter))
        else loop(symbol.maybeOwner)
      loop(Symbol.spliceOwner)
    }

    override lazy val currentScalaVersion: ScalaVersion =
      ScalaVersion.byScala3Compiler.getOrElse(ScalaVersion.byScalaLibrary(quotes))

    override lazy val XMacroSettings: List[String] = {
      // workaround to contain @experimental from polluting the whole codebase
      val info = quotes.reflect.CompilationInfo
      info.getClass.getMethod("XmacroSettings").invoke(info).asInstanceOf[List[String]]
    }

    // The compiler keeps the inline calls being expanded in the context, innermost (the current macro call) first. The
    // Quotes API does not expose them, so they are read with the compiler's own `tpd.enclosingInlineds`.
    override def enclosingMacroExpansions: List[MacroExpansion] = {
      val classLoader = quotes.getClass.getClassLoader
      val contextClass = java.lang.Class.forName("dotty.tools.dotc.core.Contexts$Context", true, classLoader)
      val tpd = java.lang.Class.forName("dotty.tools.dotc.ast.tpd$", true, classLoader).getField("MODULE$").get(null)
      val ctx = quotes.getClass.getMethod("ctx").invoke(quotes)
      val inlineCalls = tpd.getClass
        .getMethod("enclosingInlineds", contextClass)
        .invoke(tpd, ctx)
        .asInstanceOf[List[Tree]]
      inlineCalls.drop(1).collect {
        case call if !call.symbol.isNoSymbol && call.symbol.flags.is(Flags.Macro) =>
          new MacroExpansion(normalizedMacroFullName(call.symbol.fullName), call.pos)
      }
    }

    override def currentExpansionOwner: ExpansionOwner =
      new ExpansionOwner(Symbol.spliceOwner, Symbol.spliceOwner.fullName)

    override def isExpandedInside(owner: ExpansionOwner): Boolean =
      Iterator.iterate(Symbol.spliceOwner)(_.maybeOwner).takeWhile(!_.isNoSymbol).exists(_ == owner.symbol)

    override def reportInfo(msg: String): Unit = report.info(msg, currentPosition)
    override def reportInfo(msg: String, position: Position): Unit = report.info(msg, position)
    override def reportWarn(msg: String): Unit = report.warning(msg, currentPosition)
    override def reportWarn(msg: String, position: Position): Unit = report.warning(msg, position)
    override def reportError(msg: String): Unit = report.error(msg, currentPosition)
    override def reportError(msg: String, position: Position): Unit = report.error(msg, position)
    override def reportErrorAndAbort(msg: String): Nothing = report.errorAndAbort(msg, currentPosition)
    override def reportErrorAndAbort(msg: String, position: Position): Nothing = report.errorAndAbort(msg, position)
  }

  object CrossQuotes extends CrossQuotesModule {

    currentCtx = quotes

    override protected def macroEntryCtx: scala.quoted.Quotes = quotes

    override def ctx[CastAs]: CastAs = currentCtx.asInstanceOf[CastAs]

    override private[hearth] def withMacroEntryContext[A](thunk: => A): A = withMacroEntryCtx(thunk)

    override private[hearth] def macroEntryContextKey: AnyRef = macroEntryCtx
  }
}
