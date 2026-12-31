package hearth

trait EnvironmentsScala2 extends Environments { this: MacroCommonsScala2 =>

  final override type Position = c.universe.Position

  object Position extends PositionModule {
    override def current: Position = c.enclosingPosition

    override def file(pos: Position): Option[java.nio.file.Path] =
      scala.util.Try(new java.io.File(pos.source.path).toPath).toOption
    override def offset(pos: Position): Int = pos.start - macroPositionCorrection(pos)
    override def line(pos: Position): Int = pos.line
    override def column(pos: Position): Int = pos.column - macroPositionCorrection(pos)

    // Slices with the RAW pos.start/pos.end: macroPositionCorrection only adjusts reporting offsets, applying it here
    // would cut the wrong characters.
    override def sourceCode(pos: Position): Option[String] = scala.util
      .Try {
        if (pos == c.universe.NoPosition) None
        else {
          val content = pos.source.content
          if (pos.start >= 0 && pos.start <= pos.end && pos.end <= content.length)
            Some(new String(content.slice(pos.start, pos.end)))
          else None
        }
      }
      .toOption
      .flatten

    /** So, apparently when we are expanding a macro, the position of the macro expansion is computed differently for
      * macro-methods that have no parameter lists and for those that have:
      *
      * {{{
      * MyType.noParamMacro
      * //     ^ macro expansion is counted from this place
      * MyType.nullaryMacro()
      * //                 ^ macro expansion is counted from this place
      * MyType.paramMacro(arg)
      * //               ^ macro expansion is counted from this place
      * }}}
      *
      * It means that the column/offset has to be adjusted by the macro-method's name length.
      */
    private def macroPositionCorrection(pos: Position) =
      if (pos.source == current.source && pos.start == current.start) macroPossitionCorrectonValue else 0
    private lazy val macroPossitionCorrectonValue: Int = {
      val currentMacro = c.macroApplication.symbol.asMethod
      if (currentMacro.paramLists.isEmpty) 0
      else currentMacro.name.decodedName.toString.length
    }
  }

  override lazy val enclosingScope: hearth.fp.data.NonEmptyVector[Enclosure] = {
    import c.universe.{Position as _, *}

    def positionOf(symbol: Symbol): Option[Position] =
      Option(symbol.pos)
        .filter(_ != NoPosition)
        .filter(pos => scala.util.Try(pos.start).isSuccess)

    def decodedName(symbol: Symbol): String = symbol.name.decodedName.toString.trim

    // `c.enclosingMethod` is deprecated but is the only way on Scala 2 to reach the enclosing `DefDef` body tree.
    @scala.annotation.nowarn("cat=deprecation")
    def localValuesOf(methodSymbol: Symbol): List[Enclosure.LocalValue] = scala.util
      .Try {
        val macroStart = c.macroApplication.pos.start
        c.enclosingMethod match {
          case dd: DefDef if dd.symbol == methodSymbol =>
            val stmts: List[Tree] = dd.rhs match {
              case Block(s, _) => s
              case _           => Nil
            }
            stmts.flatMap {
              case vd: ValDef =>
                val endsBefore = scala.util.Try(vd.pos.end <= macroStart).getOrElse(false)
                if (!endsBefore) None
                else
                  scala.util.Try {
                    val sym = vd.symbol
                    val tpe: UntypedType =
                      if (sym != null && sym != NoSymbol && sym.typeSignature != NoType) sym.typeSignature
                      else vd.tpt.tpe
                    val ev = UntypedType.as_??(tpe)
                    val refTree: c.Tree = c.universe.internal.gen.mkAttributedRef(sym)
                    Enclosure.LocalValue(decodedName(sym), ev, UntypedExpr.as_??(refTree, tpe))
                  }.toOption
              case _ => None
            }
          case _ => Nil
        }
      }
      .toOption
      .getOrElse(Nil)

    def isHiddenOwner(symbol: Symbol): Boolean = {
      val n = decodedName(symbol)
      n == "<root>" || n == "<empty>" || n == "<none>" ||
      n.startsWith("$anonfun") || n.contains("$anon") ||
      // synthetic accessor/macro glue methods
      (symbol.isMethod && symbol.isSynthetic) ||
      // the owner of the statements in a class body (`<local ClassName>`)
      symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].isLocalDummy
    }

    def toEnclosure(symbol: Symbol): Option[Enclosure] =
      if (symbol == NoSymbol || isHiddenOwner(symbol)) None
      else if (symbol.isPackage || symbol.isPackageClass)
        Some(Enclosure.Package(decodedName(symbol), Some(symbol.fullName), positionOf(symbol)))
      else if (symbol.isModule || symbol.isModuleClass) {
        val moduleSym = if (symbol.isModuleClass) symbol.asClass.module else symbol
        val tpe: UntypedType = symbol.asClass.toType
        val ev = UntypedType.as_??(tpe)
        import ev.Underlying
        val members = UntypedMethod.methods(tpe).map(_.asTyped[ev.Underlying])
        val refTree: c.Tree = c.universe.internal.gen.mkAttributedRef(moduleSym)
        Some(
          Enclosure.Object(
            decodedName(symbol),
            Some(symbol.fullName),
            positionOf(symbol),
            ev,
            members,
            UntypedExpr.as_??(refTree)
          )
        )
      } else if (symbol.isClass) {
        val classTpe: UntypedType = symbol.asClass.toType
        // A self-type requirement (`this: Provider =>`) makes members visible on `this` that are absent from `toType`,
        // so we use `typeOfThis` (equal to `toType` without a self-type) - it is only on the internal Symbol API.
        val selfTpe: UntypedType =
          symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].typeOfThis.asInstanceOf[c.universe.Type]
        val tpe: UntypedType =
          if (selfTpe <:< classTpe) selfTpe
          else c.internal.intersectionType(List(classTpe, selfTpe))
        val ev = UntypedType.as_??(tpe)
        import ev.Underlying
        val members = UntypedMethod.methods(tpe).map(_.asTyped[ev.Underlying])
        val thisRef = scala.util.Try(UntypedExpr.as_??(c.universe.internal.gen.mkAttributedThis(symbol))).toOption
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
        // A lazy val is owned by its accessor, a method whose signature is `=> A`.
      } else if (symbol.isTerm && (symbol.asTerm.isVal || symbol.asTerm.isVar || symbol.asTerm.isLazy)) {
        // A value without a type ascription is being typed while its right-hand side (with this macro call) is
        // expanded: reading its signature now would be a cyclic reference.
        val tpe: UntypedType =
          if (UntypedType.platformSpecific.isBeingTyped(symbol)) c.universe.definitions.AnyTpe
          else symbol.typeSignature.finalResultType
        Some(Enclosure.Value(decodedName(symbol), Some(symbol.fullName), positionOf(symbol), UntypedType.as_??(tpe)))
      } else if (symbol.isMethod)
        // Result type kept None for cross-platform parity with Scala 3 (where `Symbol.info` is @experimental).
        Some(Enclosure.Method(decodedName(symbol), Some(symbol.fullName), positionOf(symbol), None, Nil))
      else None

    var seenImmediateClass = false
    // `localValues` is populated only for the immediately-enclosing method (the macwire case); outer methods keep Nil.
    var seenImmediateMethod = false
    val enclosures = scala.collection.mutable.ArrayBuffer.empty[Enclosure]
    var current: Symbol = c.internal.enclosingOwner
    while (current != NoSymbol) {
      toEnclosure(current).foreach {
        case cls: Enclosure.Class =>
          if (seenImmediateClass) enclosures += cls.copy(thisRef = None)
          else { enclosures += cls; seenImmediateClass = true }
        case m: Enclosure.Method =>
          if (seenImmediateMethod) enclosures += m
          else { enclosures += m.copy(localValues = localValuesOf(current)); seenImmediateMethod = true }
        case other => enclosures += other
      }
      current = current.owner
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
        : treeprinter.ShowCodePrettyScala2 & treeprinter.RuntimeAwareTypePrinterScala2 {
          val c: EnvironmentsScala2.this.c.type
        } = {
      val ctx: EnvironmentsScala2.this.c.type = EnvironmentsScala2.this.c
      new treeprinter.ShowCodePrettyScala2 with treeprinter.RuntimeAwareTypePrinterScala2 { val c: ctx.type = ctx }
    }

    override lazy val enclosingMethodParameters: List[List[Enclosure.Parameter]] = {
      import c.universe.{Position as _, *}
      def isHidden(symbol: Symbol): Boolean = {
        val name = symbol.name.decodedName.toString.trim
        name.startsWith("$anonfun") || name.contains("$anon") || (symbol.isMethod && symbol.isSynthetic)
      }
      def parameter(param: Symbol): Enclosure.Parameter = {
        val raw = param.typeSignature
        val isByName = raw.typeSymbol == definitions.ByNameParamClass
        val tpe =
          if (isByName) raw.typeArgs.head
          // `A*` -> `Seq[A]`, as in `Method` parameters
          else if (raw.typeSymbol == definitions.RepeatedParamClass)
            appliedType(typeOf[scala.collection.immutable.Seq[Any]].typeConstructor, raw.typeArgs)
          else raw
        Enclosure.Parameter(
          name = param.name.decodedName.toString.trim,
          tpe = UntypedType.as_??(tpe),
          ref = UntypedExpr.as_??(internal.gen.mkAttributedRef(param), tpe),
          isImplicit = param.isImplicit,
          isByName = isByName
        )
      }
      @scala.annotation.tailrec
      def loop(symbol: Symbol): List[List[Enclosure.Parameter]] =
        if (symbol == NoSymbol || symbol.isPackage || symbol.isPackageClass || symbol.isClass || symbol.isModule) Nil
        else if (symbol.isMethod && !isHidden(symbol)) parameterSymbolsOf(symbol).map(_.map(parameter))
        else loop(symbol.owner)
      // The signature of a method declared without a result type is not complete until its body (holding this macro
      // call) is typed, so reading it would be a cyclic reference. Its parameters are already in its definition.
      def parameterSymbolsOf(method: Symbol): List[List[Symbol]] =
        if (!UntypedType.platformSpecific.isBeingTyped(method)) method.asMethod.paramLists
        else if (method.asMethod.isGetter || method.asMethod.isLazy) Nil
        else
          enclosingDefinitions
            .collectFirst { case (definition: DefDef, _) if definition.symbol == method => definition }
            .orElse(definitionInEnclosingUnit { case definition: DefDef if definition.symbol == method => definition })
            .fold(method.asMethod.paramLists)(_.vparamss.map(_.map(_.symbol)))
      loop(c.internal.enclosingOwner)
    }

    // A class or method typechecked by `c.typecheck` (or a toolbox) is not a part of `c.enclosingUnit`, but the typer
    // contexts the macro is expanded in still hold its definition. The public macro API only exposes the closest
    // enclosing class and method, so we read the contexts through the compiler's own `Context`.
    private[hearth] lazy val enclosingDefinitions: List[(c.Tree, c.Symbol)] = scala.util
      .Try {
        val macroContext = c.asInstanceOf[scala.reflect.macros.contexts.Context]
        val noContext = macroContext.universe.analyzer.NoContext
        Iterator
          .iterate(macroContext.callsiteTyper.context)(_.outer)
          .takeWhile(context => context != noContext && context.outer != context)
          .map(context => (context.tree.asInstanceOf[c.Tree], context.owner.asInstanceOf[c.Symbol]))
          .toList
      }
      .getOrElse(Nil)

    // `c.enclosingUnit` is deprecated but is the only public way on Scala 2 to reach the definitions of an enclosing
    // class or method which is not the closest one.
    @scala.annotation.nowarn("cat=deprecation")
    private def definitionInEnclosingUnit[A](matching: PartialFunction[c.Tree, A]): Option[A] =
      scala.util.Try(c.enclosingUnit.body.collect(matching).headOption).toOption.flatten

    override private[hearth] def uninferredMembersOf(enclosure: Enclosure): List[Enclosure.UninferredMember] = {
      import c.universe.{Position as _, *}
      val ownerTpe: Option[c.Type] = enclosure match {
        case cls: Enclosure.Class  => Some(cls.tpe.asUntyped)
        case obj: Enclosure.Object => Some(obj.tpe.asUntyped)
        case _                     => None
      }
      // The `this` type of a self-typed class is `C with Self`.
      val ownerSymbol: Symbol = ownerTpe.fold(NoSymbol) {
        case RefinedType(parents, _) => parents.headOption.fold(NoSymbol)(_.typeSymbol)
        case tpe                     => tpe.typeSymbol
      }
      val ownerBody: List[Tree] =
        if (ownerSymbol == NoSymbol) Nil
        else
          enclosingDefinitions
            .collectFirst { case (template: Template, owner) if owner == ownerSymbol => template.body }
            .orElse(definitionInEnclosingUnit {
              case cls: ClassDef if cls.symbol == ownerSymbol => cls.impl.body
              case obj: ModuleDef if obj.symbol.isModule && obj.symbol.asModule.moduleClass == ownerSymbol =>
                obj.impl.body
            })
            .getOrElse(Nil)
      def isBeingTyped(definition: ValOrDefDef): Boolean = {
        val name = definition.name.decodedName.toString.trim
        (definition.symbol :: ownerSymbol.info.decls.filter(_.name.decodedName.toString.trim == name).toList)
          .exists(UntypedType.platformSpecific.isBeingTyped)
      }
      ownerBody.collect {
        // A definition without a type ascription has an empty `TypeTree` until its type is inferred.
        case definition: ValOrDefDef
            if definition.tpt.isEmpty && definition.symbol != NoSymbol &&
              definition.name != termNames.CONSTRUCTOR && !definition.mods.hasFlag(Flag.SYNTHETIC) =>
          new Enclosure.UninferredMember(
            name = definition.name.decodedName.toString.trim,
            position = Option(definition.pos).filter(_ != NoPosition),
            isBeingTyped = isBeingTyped(definition),
            computeUnexpandedType = () => if (definition.rhs.isEmpty) None else unexpandedTypeOf(definition)
          )
      }
    }

    // Expanding the macros of the right-hand side is what inferring the member's type would do (and could lead back to
    // this very expansion). Copies are typed because the compiler types the original trees later. The right-hand side
    // of a def with parameters refers to them, so it is typed as the body of a local def with the same parameters.
    private def unexpandedTypeOf(definition: c.universe.ValOrDefDef): Option[??] = {
      import c.universe.{Position as _, *}
      def isUsable(tpe: c.Type): Boolean =
        tpe != null && tpe != NoType && !tpe.asInstanceOf[scala.reflect.internal.Types#Type].isErroneous
      def typecheck(tree: Tree): Option[Tree] =
        scala.util.Try(c.typecheck(tree, withMacrosDisabled = true, silent = true)).toOption.filter(_.nonEmpty)
      val unexpanded: Option[c.Type] = definition match {
        case method: DefDef if method.vparamss.nonEmpty && method.tparams.isEmpty =>
          val local = TermName(c.freshName("unexpanded"))
          val paramss = method.vparamss.map(_.map { param =>
            val flags = if (param.mods.hasFlag(Flag.IMPLICIT)) Flag.PARAM | Flag.IMPLICIT else Flag.PARAM
            val tpt = if (isUsable(param.tpt.tpe)) TypeTree(param.tpt.tpe) else param.tpt.duplicate
            ValDef(Modifiers(flags), param.name, tpt, EmptyTree)
          })
          typecheck(q"{ def $local(...$paramss) = ${method.rhs.duplicate}; () }").collect {
            case Block(List(typedLocal: DefDef), _) => typedLocal.tpt.tpe
          }
        case _ => typecheck(definition.rhs.duplicate).map(_.tpe)
      }
      unexpanded.filter(isUsable).map(tpe => UntypedType.as_??(tpe.widen))
    }

    override lazy val currentScalaVersion: ScalaVersion = ScalaVersion.byScalaLibrary(c)

    override lazy val XMacroSettings: List[String] = c.settings

    override def enclosingMacroExpansions: List[MacroExpansion] = {
      // An expansion nested in another one is typed in the other one's owner or in definitions within it. A macro that
      // the compiler expands to infer a type the other one needs (a `val` without a type ascription defined elsewhere)
      // is typed in its own definition, outside of the other one's owner.
      val owners: Set[Any] = {
        def chain(symbol: c.universe.Symbol): List[c.universe.Symbol] =
          if (symbol == null || symbol == c.universe.NoSymbol) Nil else symbol :: chain(symbol.owner)
        chain(c.internal.enclosingOwner).toSet
      }
      c.openMacros.collect {
        case open
            if (open.macroApplication ne c.macroApplication) && open.macroApplication.symbol != null &&
              open.macroApplication.symbol != open.universe.NoSymbol && owners(open.internal.enclosingOwner) =>
          new MacroExpansion(
            normalizedMacroFullName(open.macroApplication.symbol.fullName),
            open.enclosingPosition.asInstanceOf[Position]
          )
      }
    }

    override def currentExpansionOwner: ExpansionOwner =
      new ExpansionOwner(c.internal.enclosingOwner, c.internal.enclosingOwner.fullName)

    override def isExpandedInside(owner: ExpansionOwner): Boolean =
      Iterator
        .iterate(c.internal.enclosingOwner)(_.owner)
        .takeWhile(symbol => symbol != null && symbol != c.universe.NoSymbol)
        .exists(_ == owner.symbol)

    override def reportInfo(msg: String): Unit = c.echo(c.enclosingPosition, msg)
    override def reportInfo(msg: String, position: Position): Unit = c.echo(position, msg)
    override def reportWarn(msg: String): Unit = c.warning(c.enclosingPosition, msg)
    override def reportWarn(msg: String, position: Position): Unit = c.warning(position, msg)
    override def reportError(msg: String): Unit = c.error(c.enclosingPosition, msg)
    override def reportError(msg: String, position: Position): Unit = c.error(position, msg)
    override def reportErrorAndAbort(msg: String): Nothing = c.abort(c.enclosingPosition, msg)
    override def reportErrorAndAbort(msg: String, position: Position): Nothing = c.abort(position, msg)
  }

  /** Do not use this module, it exists only to be used by Scala 2 Cross-Quotes macros and Scala 3 Cross-Quotes compiler
    * plugin.
    *
    * Here live dragons.
    */
  object CrossQuotes extends CrossQuotesModule {

    override def ctx[CastAs]: CastAs = c.asInstanceOf[CastAs]

    // Scala 2 has a single macro Context: there is no splice scoping, so pinning the entry context is a no-op.
    override private[hearth] def withMacroEntryContext[A](thunk: => A): A = thunk

    override private[hearth] def macroEntryContextKey: AnyRef = c
  }
}
