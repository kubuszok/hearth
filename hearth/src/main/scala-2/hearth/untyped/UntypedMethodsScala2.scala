package hearth
package untyped

import scala.collection.immutable.ListMap

trait UntypedMethodsScala2 extends UntypedMethods { this: MacroCommonsScala2 =>

  import c.universe.*

  import UntypedType.platformSpecific.{isBeingTyped, positionOf, symbolAvailable, symbolName, visibilitySymbol}

  // The annotations written on `symbol` (its signature is completed first, which enters them), without the compiler's
  // internal ones. Until the class is type-checked, its field and accessor of a constructor parameter also hold every
  // annotation of the parameter, and those whose meta-annotations do not target them are typed as placeholders without
  // a type (the typer drops them later).
  private def sourceAnnotations(symbol: Symbol): List[Annotation] = {
    if (!isBeingTyped(symbol)) symbol.typeSignature: Unit
    symbol.annotations.filterNot { annotation =>
      val tpe = annotation.tree.tpe
      tpe == null || tpe == NoType || tpe.typeSymbol.fullName.startsWith("scala.annotation.internal.")
    }
  }

  final class UntypedParameter private (val method: UntypedMethod, val symbol: TermSymbol, val index: Int)
      extends UntypedParameterMethods {

    override def name: String = symbolName(symbol)
    override def position: Option[Position] = positionOf(symbol)

    // The accessor and the field of a constructor parameter that is a `val` (e.g. a case class field).
    private lazy val accessorAndField: List[Symbol] =
      if (!method.symbol.isConstructor) Nil
      else {
        val accessors = method.symbol.owner.info.decl(TermName(symbol.name.toString)).alternatives.filter { member =>
          member.isMethod && member.asMethod.isParamAccessor
        }
        accessors.flatMap(accessor => accessor :: List(accessor.asMethod.accessed).filter(_ != NoSymbol))
      }

    // An annotation whose meta-annotations target the field or the accessor (`@transient`, `@(A @field)`) is moved off
    // the parameter, while Scala 3 keeps such annotations on the parameter too.
    private lazy val ownAnnotations: List[Annotation] = {
      val onParameter = sourceAnnotations(symbol)
      onParameter ++ accessorAndField.flatMap(sourceAnnotations).filterNot { moved =>
        onParameter.exists(written => written.tree.tpe =:= moved.tree.tpe && written.tree.pos == moved.tree.pos)
      }
    }
    override def annotations: List[UntypedExpr] =
      ownAnnotations.map(ann => c.untypecheck(ann.tree))
    override def annotationTypes: List[UntypedType] =
      ownAnnotations.map(_.tree.tpe)

    private lazy val inheritedFrom: List[Symbol] =
      if (method.symbol.isConstructor) accessorAndField.filter(_.isMethod).flatMap(_.overrides).distinct
      else if (method.symbol.isMethod)
        method.symbol.asMethod.overrides.flatMap { overridden =>
          overridden.asMethod.paramLists.flatten.lift(index)
        }
      else Nil
    override def inheritedAnnotations: List[UntypedExpr] =
      inheritedFrom.flatMap(sourceAnnotations).map(ann => c.untypecheck(ann.tree))
    override def inheritedAnnotationTypes: List[UntypedType] =
      inheritedFrom.flatMap(sourceAnnotations).map(_.tree.tpe)

    override def isByName: Boolean = symbol.isByNameParam
    override def isVararg: Boolean = {
      val tpeSymbol = symbol.typeSignature.typeSymbol
      tpeSymbol == definitions.RepeatedParamClass || tpeSymbol == definitions.JavaRepeatedParamClass
    }
    override def isImplicit: Boolean = symbol.isImplicit
    override def hasDefault: Boolean = symbol.asTerm.isParamWithDefault

    // A by-name parameter's type is the applied wrapper `<byname>[A]`, so the underlying `A` is its sole type argument.
    override def byNameUnderlying: Option[c.universe.Type] =
      if (symbol.isByNameParam) symbol.typeSignature.typeArgs.headOption
      else None
  }

  object UntypedParameter extends UntypedParameterModule {

    def parse(method: UntypedMethod, symbol: Symbol, index: Int): Either[String, UntypedParameter] =
      if (symbol.isTerm) Right(new UntypedParameter(method, symbol.asTerm, index))
      else Left(s"Expected param Symbol, got $symbol")
  }

  /** Normalizes the raw repeated-parameter marker type `A*` (`scala.<repeated>[A]` / `scala.<repeated...>[A]`) to
    * `scala.collection.immutable.Seq[A]`, so that [[Parameter.tpe]] is a real, usable type, consistent between Scala 2
    * and Scala 3. Non-repeated types are returned unchanged.
    */
  private def normalizeRepeatedParamType(tpe: c.universe.Type): c.universe.Type = {
    val tpeSymbol = tpe.typeSymbol
    if (
      (tpeSymbol == definitions.RepeatedParamClass || tpeSymbol == definitions.JavaRepeatedParamClass) &&
      tpe.typeArgs.sizeIs == 1
    )
      appliedType(c.typeOf[scala.collection.immutable.Seq[Any]].typeConstructor, tpe.typeArgs)
    else tpe
  }

  override protected def adaptVarargArgument(expr: UntypedExpr): UntypedExpr = q"$expr: _*"

  object UntypedParameters extends UntypedParametersModule {

    override def toTyped[Instance: Type](untyped: UntypedParameters): Parameters =
      toTypedWith[Instance](
        untyped,
        // If params are empty, `.head` would throw... unless we don't use it (the thunk is forced per-param only).
        () => resolveTypesByParamName(UntypedType.fromTyped[Instance], untyped.head.head._2.method)
      )

    /** Seen from an instance type, a signature that mentions an abstract type member of the instance (`ev: this.TC[T]`)
      * or an inner class of it is existentially quantified over the instance (`[T](t: T)(ev: _1.TC[T])... forSome { val
      * _1 }`). For a polymorphic method the quantifier sits under the `PolyType`, where `paramLists` stops, so the
      * existentials are removed at every level before the parameter lists are read.
      */
    private[hearth] def withoutExistentials(tpe: c.universe.Type): c.universe.Type = tpe match {
      // The quantified instance (`_1`) cannot be named outside the signature, so its members are read from its type
      // (`Alg[F]#TC[T]`), which every instance's members conform to.
      case ExistentialType(quantified, underlying) =>
        def withoutSingleton(bound: c.universe.Type): c.universe.Type = bound match {
          case TypeBounds(_, high) => withoutSingleton(high)
          case RefinedType(ps, _)  =>
            ps.filterNot(_.typeSymbol == c.mirror.staticClass("scala.Singleton")) match {
              case List(single) => single
              case other        => internal.refinedType(other, NoSymbol)
            }
          case other => other
        }
        // The instance is quantified either as a value (`_1.TC`) or as its singleton type (`_1.type#TC`).
        def quantifiedInstance(prefix: c.universe.Type): Option[c.universe.Type] = prefix match {
          case SingleType(NoPrefix, value) if quantified.contains(value) => Some(withoutSingleton(value.typeSignature))
          case TypeRef(NoPrefix, singleton, Nil) if quantified.contains(singleton) =>
            Some(withoutSingleton(singleton.typeSignature))
          case _ => None
        }
        withoutExistentials(underlying.map {
          case tpe @ TypeRef(prefix, member, args) =>
            quantifiedInstance(prefix).fold(tpe: c.universe.Type)(instance => internal.typeRef(instance, member, args))
          case other => other
        })
      case PolyType(typeParams, result) => c.internal.polyType(typeParams, withoutExistentials(result))
      case MethodType(params, result)   => c.internal.methodType(params, withoutExistentials(result))
      case other                        => other
    }

    /** Resolves the parameter-name -> parameter-type map for ALL value clauses of `method` as seen from `instanceTpe`.
      * Since the map covers every clause, `UntypedMethod.toTyped` computes it ONCE and shares it between the per-clause
      * expectations and `totalParameters`.
      */
    private[hearth] def resolveTypesByParamName(
        instanceTpe: UntypedType,
        method: UntypedMethod
    ): Map[String, c.universe.Type] = method.parametersOfUninferredDef match {
      case Some(paramss) => paramss.flatten.map(param => symbolName(param) -> param.typeSignature).toMap
      case None          => resolveTypesByParamNameFromSignature(instanceTpe, method)
    }

    private def resolveTypesByParamNameFromSignature(
        instanceTpe: UntypedType,
        method: UntypedMethod
    ): Map[String, c.universe.Type] = {
      val sig = withoutExistentials(method.symbol.asMethod.typeSignatureIn(instanceTpe))
      val firstListSize = sig.paramLists.headOption.map(_.size).getOrElse(0)
      sig.paramLists.flatten.zipWithIndex.map { case (param, idx) =>
        val rawType = param.typeSignatureIn(instanceTpe)
        val resolvedType =
          if (idx < firstListSize) rawType
          else {
            val asMethodType = rawType.asInstanceOf[scala.reflect.internal.Types#Type]
            asMethodType match {
              case imt: scala.reflect.internal.Types#MethodType =>
                val paramIdx = imt.params.indexWhere(_.decodedName.toString.trim == symbolName(param))
                if (paramIdx >= 0) {
                  val internalParams = imt.asInstanceOf[scala.reflect.internal.SymbolTable#MethodType].paramTypes
                  internalParams(paramIdx).asInstanceOf[c.universe.Type]
                } else rawType
              case _ => rawType
            }
          }
        symbolName(param) -> resolvedType
      }.toMap
    }

    private[hearth] def toTypedWith[Instance: Type](
        untyped: UntypedParameters,
        typesByParamName0: () => Map[String, c.universe.Type]
    ): Parameters = {
      val instanceTpe = UntypedType.fromTyped[Instance]
      lazy val typesByParamName = typesByParamName0()

      untyped.map { params =>
        params.flatMap { case (paramName, untyped) =>
          typesByParamName.get(paramName).map { tpe =>
            val param = new Parameter(
              asUntyped = untyped,
              untypedInstanceType = instanceTpe,
              tpe = normalizeRepeatedParamType(tpe).as_??
            )
            paramName -> param
          }
        }
      }
    }
  }

  type UntypedTypeParameter = Symbol

  object UntypedTypeParameter extends UntypedTypeParameterModule {
    override def name(param: UntypedTypeParameter): String = symbolName(param)
    override def upperBound(param: UntypedTypeParameter): UntypedType = param.asType.typeSignature match {
      case TypeBounds(_, hi) => hi
      case other             => other
    }
    override def lowerBound(param: UntypedTypeParameter): UntypedType = param.asType.typeSignature match {
      case TypeBounds(lo, _) => lo
      case _                 => c.universe.definitions.NothingTpe
    }

    private def typeParamAwarePrint(tpe: c.universe.Type): String = {
      def containsTP(t: c.universe.Type): Boolean = t.dealias match {
        case TypeRef(_, sym, _) if sym.isType && (sym.asType.isParameter || sym.owner.isMethod) =>
          true
        case TypeRef(_, _, args) => args.exists(containsTP)
        case _                   => false
      }
      def printType(t: c.universe.Type): String = t.dealias match {
        case TypeRef(_, sym, Nil) if sym.isType && (sym.asType.isParameter || sym.owner.isMethod) =>
          symbolName(sym)
        case TypeRef(_, sym, args) if args.exists(containsTP) =>
          val base =
            if (sym.isType && (sym.asType.isParameter || sym.owner.isMethod))
              symbolName(sym)
            else sym.fullName
          s"$base[${args.map(printType).mkString(", ")}]"
        case _ => scala.util.Try(UntypedType.plainPrint(t)).getOrElse(t.toString)
      }
      printType(tpe)
    }

    override def upperBoundPrint(param: UntypedTypeParameter): String = typeParamAwarePrint(upperBound(param))
    override def lowerBoundPrint(param: UntypedTypeParameter): String = typeParamAwarePrint(lowerBound(param))
  }

  final class UntypedMethod private (
      val symbol: TermSymbol,
      val invocation: Invocation,
      val isDeclared: Boolean,
      val isConstructorArgument: Boolean,
      val constructorArgumentIndex: Option[Int],
      val isCaseField: Boolean
  ) extends UntypedMethodMethods {

    override def unsafeApply(
        instanceTpe: UntypedType
    )(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr = {
      lazy val adaptedArguments = arguments.adaptToParams(instanceTpe, instance, this)
      invocation match {
        case Invocation.Constructor =>
          q"new $instanceTpe(...$adaptedArguments)"
        case Invocation.OnInstance =>
          instance match {
            case None =>
              hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
            case Some(instance) =>
              q"$instance.$symbol(...$adaptedArguments)"
          }
        case Invocation.OnModule(module) =>
          q"$module.$symbol(...$adaptedArguments)"
      }
    }

    override lazy val hasTypeParameters: Boolean = typeParameters.flatten.nonEmpty

    // A value takes no type or value parameters, and reading them from its signature would make the compiler infer
    // the type of a value declared without an ascription - typing its right-hand side and expanding the macros there -
    // only because the value was listed among the members.
    private lazy val isValueAccessor: Boolean = symbol.isMethod && (symbol.asMethod.isGetter || symbol.isLazy)

    // The same for a def declared without a result type: its signature is complete only once its body is typed. Its
    // parameters are taken from its definition instead, and its result type is read only when someone asks for it.
    private[hearth] lazy val parametersOfUninferredDef: Option[List[List[Symbol]]] =
      if (isValueAccessor) None else UntypedMethod.parametersOfUninferredDef(symbol)

    override lazy val typeParameters: UntypedTypeParameters =
      if (!symbol.isMethod) Nil
      else if (isValueAccessor || parametersOfUninferredDef.isDefined) List(Nil)
      else List(symbol.asMethod.typeParams)

    override def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr = {
      lazy val adaptedArguments = arguments.adaptToParams(instanceTpe, instance, this)
      lazy val typeArgTypes: List[c.universe.Type] =
        if (typeArgs.isEmpty) Nil
        else typeParameters.flatten.map(tp => typeArgs.get(tp).fold(tp.asType.toType)(_.Underlying.asUntyped))
      invocation match {
        case Invocation.Constructor =>
          if (typeArgTypes.nonEmpty) q"new $instanceTpe[..$typeArgTypes](...$adaptedArguments)"
          else q"new $instanceTpe(...$adaptedArguments)"
        case Invocation.OnInstance =>
          instance match {
            case None =>
              hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
            case Some(instance) =>
              if (typeArgTypes.nonEmpty) q"$instance.$symbol[..$typeArgTypes](...$adaptedArguments)"
              else q"$instance.$symbol(...$adaptedArguments)"
          }
        case Invocation.OnModule(module) =>
          if (typeArgTypes.nonEmpty) q"$module.$symbol[..$typeArgTypes](...$adaptedArguments)"
          else q"$module.$symbol(...$adaptedArguments)"
      }
    }

    override def methodExpectations(instanceTpe: UntypedType): List[UntypedMethodExpectation] = {
      val steps = List.newBuilder[UntypedMethodExpectation]
      if (invocation == Invocation.OnInstance) steps += UntypedMethodExpectation.NeedsInstance
      // Constructor type params are class-level — they're already resolved by the instance type
      if (!isConstructor && typeParameters.flatten.nonEmpty)
        steps += UntypedMethodExpectation.NeedsTypes(typeParameters)
      val valueParamLists = parameters
      if (valueParamLists.nonEmpty) {
        val groups = groupParamListsIntoSteps(instanceTpe, valueParamLists)
        groups.foreach(group => steps += UntypedMethodExpectation.NeedsValues(group))
      }
      steps.result()
    }

    private def groupParamListsIntoSteps(
        instanceTpe: UntypedType,
        paramLists: UntypedParameters
    ): List[UntypedParameters] = {
      if (paramLists.sizeIs <= 1) return List(paramLists)

      val rawParamLists = parametersOfUninferredDef.getOrElse {
        if (symbol.isMethod)
          UntypedParameters.withoutExistentials(symbol.asMethod.typeSignatureIn(instanceTpe)).paramLists
        else Nil
      }

      if (rawParamLists.isEmpty) return List(paramLists)

      val allPrecedingParamSymbols = scala.collection.mutable.Set.empty[Symbol]
      val result = List.newBuilder[UntypedParameters]
      var currentGroup = List.newBuilder[ListMap[String, UntypedParameter]]

      var previousWasImplicit = false
      paramLists.zip(rawParamLists).zipWithIndex.foreach { case ((paramList, rawList), idx) =>
        val isImplicit = rawList.exists(_.isImplicit)
        val hasDependency = idx > 0 && rawList.exists { param =>
          containsTermRef(param.typeSignature, allPrecedingParamSymbols.toSet)
        }
        if (idx > 0 && (hasDependency || isImplicit || previousWasImplicit)) {
          val built = currentGroup.result()
          if (built.nonEmpty) result += built
          currentGroup = List.newBuilder[ListMap[String, UntypedParameter]]
        }
        currentGroup += paramList
        allPrecedingParamSymbols ++= rawList
        previousWasImplicit = isImplicit
      }
      val lastGroup = currentGroup.result()
      if (lastGroup.nonEmpty) result += lastGroup
      result.result()
    }

    private def containsTermRef(tpe: c.universe.Type, precedingParams: Set[Symbol]): Boolean = tpe match {
      case SingleType(_, sym) if precedingParams.contains(sym) => true
      case TypeRef(pre, _, args)                               =>
        containsTermRef(pre, precedingParams) || args.exists(containsTermRef(_, precedingParams))
      case _ =>
        tpe.typeArgs.exists(containsTermRef(_, precedingParams))
    }

    override lazy val parameters: UntypedParameters = {
      val paramss =
        parametersOfUninferredDef.getOrElse {
          if (symbol.isMethod && !isValueAccessor) symbol.asMethod.paramLists else Nil
        }
      val indices = paramss.flatten.zipWithIndex.toMap
      paramss
        .map(inner =>
          ListMap.from(inner.map { param =>
            symbolName(param.asTerm) -> UntypedParameter
              .parse(this, param.asTerm, indices(param))
              .fold(hearthAssertionFailed(_), identity)
          })
        )
    }

    override lazy val name: String = symbolName(symbol)
    override def position: Option[Position] = positionOf(symbol)

    private lazy val completedAnnotations: List[Annotation] = sourceAnnotations(symbol)
    override def annotations: List[UntypedExpr] =
      completedAnnotations.map(ann => c.untypecheck(ann.tree))
    override def annotationTypes: List[UntypedType] =
      completedAnnotations.map(_.tree.tpe)

    private lazy val overridden: List[Symbol] = if (symbol.isMethod) symbol.asMethod.overrides else Nil
    override def inheritedAnnotations: List[UntypedExpr] =
      overridden.flatMap(sourceAnnotations).map(ann => c.untypecheck(ann.tree))
    override def inheritedAnnotationTypes: List[UntypedType] =
      overridden.flatMap(sourceAnnotations).map(_.tree.tpe)

    override def isConstructor: Boolean = symbol.isConstructor

    // A stable deferred accessor (e.g. the `value` member of a structural refinement `{ val value: String }`) is a
    // method symbol with no accessed field and `symbol.isVal == false`, yet scalac's `MethodSymbol.isStable` is the
    // authoritative "this reads like a val" signal - without it such accessors are misclassified as plain methods.
    override def isVal: Boolean =
      symbol.isVal || accessedOf(symbol).exists(_.isVal) || isLazy ||
        (symbol.isMethod && symbol.asMethod.isStable && !symbol.isConstructor)
    override def isVar: Boolean = symbol.isVar || accessedOf(symbol).exists(_.isVar)
    override def isLazy: Boolean = symbol.isLazy || accessedOf(symbol).exists(_.isLazy)
    override def isDef: Boolean = !isVal && (!isVar || name.endsWith("_=")) // var's setter should both var AND def
    override def isImplicit: Boolean = symbol.isImplicit
    override private[hearth] def isReceiverWrapper: Boolean = UntypedMethod.isReceiverWrapper(symbol)
    override def isSynthetic: Boolean = symbol.isSynthetic || UntypedMethod.methodsConsideredSynthetic(symbol)

    override def isFinal: Boolean = symbol.isFinal
    // `abstract override` members are not `isAbstract`, as they have an implementation (which calls `super`).
    override def isAbstract: Boolean =
      (symbol: Symbol).isAbstract || symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].isAbstractOverride
    override def isOverride: Boolean = if (symbol.isMethod) symbol.asMethod.overrides.nonEmpty else false

    // The declared visibility, also of a non-public case field read through its public synthetic accessor.
    private lazy val declared: Symbol = visibilitySymbol(symbol)
    override def isPrivate: Boolean =
      (declared.isPrivate || declared.isPrivateThis) &&
        Option(declared.privateWithin).forall(_ == NoSymbol)
    override def isProtected: Boolean =
      (declared.isProtected || declared.isProtectedThis) &&
        Option(declared.privateWithin).forall(_ == NoSymbol)
    override def privateWithin: Option[String] = {
      val pw = Option(declared.privateWithin).filterNot(_ == NoSymbol)
      // `private[pkg]` sets only `privateWithin`, without the PRIVATE flag that a plain `private` has.
      pw.filter(_ => !declared.isProtected).map(_.name.toString)
    }
    override def protectedWithin: Option[String] = {
      val pw = Option(declared.privateWithin).filterNot(_ == NoSymbol)
      pw.filter(_ => declared.isProtected).map(_.name.toString)
    }
    override def isAvailable(scope: Accessible): Boolean = symbolAvailable(symbol, scope)

    private def paramTypePrintsImpl(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): (List[List[(String, String)]], String) = {
      val typeParamSymbols = typeParameters.flatten.toSet
      def safePrint(tpe: c.universe.Type): String = {
        def isTP(sym: Symbol): Boolean =
          typeParamSymbols.contains(sym) || (sym.isType && (sym.asType.isParameter || sym.owner.isMethod))
        def containsTypeParam(t: c.universe.Type): Boolean = t.dealias match {
          case TypeRef(_, sym, _) if isTP(sym) => true
          case TypeRef(_, _, args)             => args.exists(containsTypeParam)
          case _                               => false
        }
        def printType(t: c.universe.Type): String = t.dealias match {
          case TypeRef(_, sym, List(arg))
              if sym == definitions.RepeatedParamClass || sym == definitions.JavaRepeatedParamClass =>
            s"${printType(arg)}*"
          case TypeRef(_, sym, List(arg)) if sym == definitions.ByNameParamClass => s"=> ${printType(arg)}"
          case TypeRef(_, sym, Nil) if isTP(sym)                                 => symbolName(sym)
          case TypeRef(_, sym, Nil) if sym.isType && sym.owner.isClass && !sym.owner.isPackageClass =>
            s"${sym.owner.fullName}#${symbolName(sym)}"
          case TypeRef(_, sym, args) if isTP(sym) || args.exists(containsTypeParam) =>
            val base =
              if (isTP(sym)) symbolName(sym)
              else sym.fullName
            s"$base[${args.map(printType).mkString(", ")}]"
          case ExistentialType(_, underlying) => printType(underlying)
          case _                              => scala.util.Try(UntypedType.plainPrint(t)).getOrElse(t.toString)
        }
        val raw = printType(tpe)
        if (hl.TypeDefColor.isEmpty) raw else hl.highlightTypeDef(raw)
      }

      // A nested `object` is a member too, but not a method.
      val sig = UntypedParameters.withoutExistentials(symbol.typeSignatureIn(instanceTpe))
      @scala.annotation.tailrec
      def collect(
          tpe: c.universe.Type,
          acc: List[List[(String, String)]]
      ): (List[List[(String, String)]], String) = tpe match {
        case NullaryMethodType(res) => collect(res, acc)
        case PolyType(_, res)       => collect(res, acc)
        case mt: MethodType         =>
          val internalMt = mt.asInstanceOf[scala.reflect.internal.SymbolTable#MethodType]
          val paramPairs = mt.params
            .map(symbolName(_))
            .zip(
              internalMt.paramTypes.asInstanceOf[List[c.universe.Type]].map(safePrint)
            )
          collect(mt.resultType, acc :+ paramPairs)
        case other => (acc, safePrint(other))
      }
      collect(sig, Nil)
    }

    override def paramTypePrints(instanceTpe: UntypedType): (List[List[(String, String)]], String) =
      paramTypePrintsImpl(instanceTpe, hearth.treeprinter.SyntaxHighlight.plain)

    override def paramTypePrints(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): (List[List[(String, String)]], String) =
      paramTypePrintsImpl(instanceTpe, hl)

    private def signatureSegmentsImpl(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): List[String] = {
      val (paramListsWithTypes, _) = paramTypePrintsImpl(instanceTpe, hl)

      def renderTypeParam(tp: UntypedTypeParameter): String = {
        val tpName = UntypedTypeParameter.name(tp)
        val coloredName = if (hl.TypeDefColor.isEmpty) tpName else hl.highlightTypeDef(tpName)
        val upper = UntypedTypeParameter.upperBoundPrint(tp)
        val lower = UntypedTypeParameter.lowerBoundPrint(tp)
        val isTopBound =
          upper == "scala.Any" || upper.startsWith("scala.Any[") || upper.contains("@") || upper.startsWith("[")
        val isBottomBound = lower == "scala.Nothing" || lower.contains("@") || lower.startsWith("[")
        val coloredUpper = if (hl.TypeDefColor.isEmpty) upper else hl.highlightTypeDef(upper)
        val coloredLower = if (hl.TypeDefColor.isEmpty) lower else hl.highlightTypeDef(lower)
        if (!isTopBound && !isBottomBound) s"$coloredName >: $coloredLower <: $coloredUpper"
        else if (!isTopBound) s"$coloredName <: $coloredUpper"
        else if (!isBottomBound) s"$coloredName >: $coloredLower"
        else coloredName
      }

      val segments = List.newBuilder[String]
      // Scala 2 doesn't support clause interleaving — type params first, then value params
      if (!isConstructor && hasTypeParameters) {
        segments += typeParameters.map(_.map(renderTypeParam).mkString(", ")).mkString("[", "][", "]")
      }
      paramListsWithTypes.zip(parameters).foreach { case (typedList, untypedList) =>
        segments += "(" + typedList
          .map { case (pName, pType) =>
            val default = untypedList.get(pName).filter(_.hasDefault).map(_ => " = <default>").getOrElse("")
            s"${hl.highlightValDef(pName)}: $pType$default"
          }
          .mkString(", ") + ")"
      }
      segments.result()
    }

    override def signatureSegments(instanceTpe: UntypedType): List[String] =
      signatureSegmentsImpl(instanceTpe, hearth.treeprinter.SyntaxHighlight.plain)

    override def signatureSegments(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): List[String] =
      signatureSegmentsImpl(instanceTpe, hl)

    // A val/var is not just one symbol: there is a `TermSymbol` for the field `fieldName`, a separate getter
    // `MethodSymbol` `def fieldName` and - for a var - a setter `MethodSymbol` `def fieldName_=` (and possibly another
    // one for a class constructor argument). These symbols are not equal, so checking .isVal, .isVar, .isLazy, etc.
    // requires checking both the symbol itself and the accessed symbol.

    private def accessedOf(symbol: TermSymbol): Option[TermSymbol] =
      scala.util.Try(symbol.accessed).toOption.filterNot(_ == NoSymbol).collectFirst {
        case s if s.isTerm => s.asTerm
      }
    private def getterOf(symbol: TermSymbol): Option[MethodSymbol] =
      scala.util.Try(symbol.getter).toOption.filterNot(_ == NoSymbol).collectFirst {
        case s if s.isMethod => s.asMethod
      }
    private def setterOf(symbol: TermSymbol): Option[MethodSymbol] =
      scala.util.Try(symbol.setter).toOption.filterNot(_ == NoSymbol).collectFirst {
        case s if s.isMethod => s.asMethod
      }

    // Each lookup builds a fresh wrapper, so reference equality would make the same member unequal to itself.
    override def equals(that: Any): Boolean = that match {
      case that: UntypedMethod => symbol == that.symbol
      case _                   => false
    }
    override def hashCode: Int = symbol.hashCode
  }

  object UntypedMethod extends UntypedMethodModule {

    /** [[UntypedMethodMethods.isReceiverWrapper]] of a method symbol - also for `Expr.macroReceiver`, which reads the
      * wrapper from the macro's prefix tree rather than from a parsed [[UntypedMethod]].
      */
    private[hearth] def isReceiverWrapper(symbol: Symbol): Boolean =
      symbol != null && symbol != NoSymbol && (symbol.isImplicit || (symbol.isConstructor && symbol.owner.isImplicit))

    /** Parameters of a def declared without a result type and not typed yet, created from its definition in an
      * enclosing class, so that listing the def does not complete its signature (typing its body). `None` when the def
      * is not such a def, or when its parameters need more than typing their types at the call site (type parameters, a
      * parameter type depending on another parameter), and then the signature is completed as before. The parameters
      * have no defaults, since the compiler creates the default getters while completing the signature.
      */
    private[hearth] def parametersOfUninferredDef(method: Symbol): Option[List[List[Symbol]]] = {
      val internalMethod = method.asInstanceOf[scala.reflect.internal.Symbols#Symbol]
      if (!method.isMethod || method.isConstructor || internalMethod.rawInfo.isComplete || isBeingTyped(method)) None
      else
        Environment.enclosingDefinitions.iterator
          .collect { case (template: Template, owner) if owner == method.owner => template.body }
          .flatten
          .collectFirst { case definition: DefDef if definition.symbol == method => definition }
          .filter(definition => definition.tpt.isEmpty && definition.tparams.isEmpty)
          .flatMap { definition =>
            val paramss = definition.vparamss.map(_.map(parameterOfUninferredDef(method, _)))
            if (paramss.flatten.forall(_.isDefined)) Some(paramss.map(_.flatten)) else None
          }
    }

    private def parameterOfUninferredDef(method: Symbol, param: ValDef): Option[Symbol] = {
      val (wrapper, underlying) = param.tpt match {
        case AppliedTypeTree(Select(_, name), List(arg)) if name == definitions.ByNameParamClass.name =>
          (Some(definitions.ByNameParamClass), arg)
        case AppliedTypeTree(Select(_, name), List(arg)) if name == definitions.RepeatedParamClass.name =>
          (Some(definitions.RepeatedParamClass), arg)
        case tpt => (None, tpt)
      }
      scala.util
        .Try(c.typecheck(underlying.duplicate, c.TYPEmode, silent = true))
        .toOption
        .flatMap(typed => Option(typed.tpe))
        .filter(tpe => tpe != NoType && !tpe.asInstanceOf[scala.reflect.internal.Types#Type].isErroneous)
        .map { tpe =>
          val isByName = wrapper.contains(definitions.ByNameParamClass)
          val flags =
            if (param.mods.hasFlag(Flag.IMPLICIT)) Flag.PARAM | Flag.IMPLICIT
            else if (isByName) Flag.PARAM | Flag.BYNAMEPARAM
            else Flag.PARAM
          val symbol = c.internal.newTermSymbol(method, param.name, param.pos, flags)
          c.internal.setInfo(symbol, wrapper.fold(tpe)(cls => appliedType(cls, tpe)))
        }
    }

    private val declarationsByOwner = scala.collection.mutable.Map.empty[Symbol, Map[Symbol, Int]]
    // Scala 3 does not read a Java class's bridges (`compareTo(Object)` of an enum) into its declarations, so ordering
    // them by their position there would order such overloads differently on the two versions.
    override protected def declarationOrder(method: UntypedMethod): Option[(String, Int)] =
      if (method.symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].isBridge) None
      else Some(declarationIndex(method)).filter(_ != Int.MaxValue).map(method.symbol.owner.fullName -> _)

    override protected def declarationIndex(method: UntypedMethod): Int = {
      val owner = method.symbol.owner
      declarationsByOwner
        .getOrElseUpdate(owner, owner.info.decls.toList.zipWithIndex.toMap)
        .getOrElse(method.symbol, Int.MaxValue)
    }

    private def parse(
        isDeclared: Boolean,
        isConstructorArgument: Boolean,
        constructorArgumentIndex: Option[Int],
        isCaseField: Boolean,
        module: Option[UntypedExpr]
    )(
        symbol: Symbol
    ): Either[String, UntypedMethod] =
      if (symbol.isTerm)
        Right(
          new UntypedMethod(
            symbol = symbol.asTerm,
            invocation =
              if (symbol.isConstructor) Invocation.Constructor
              else module.map(Invocation.OnModule).getOrElse(Invocation.OnInstance),
            isDeclared = isDeclared,
            isConstructorArgument = isConstructorArgument,
            constructorArgumentIndex = constructorArgumentIndex,
            isCaseField = isCaseField
          )
        )
      else Left(s"Expected method Symbol, got $symbol")
    private def parseOption(
        isDeclared: Boolean,
        isConstructorArgument: Boolean,
        constructorArgumentIndex: Option[Int],
        isCaseField: Boolean,
        module: Option[UntypedExpr]
    )(symbol: Symbol): Option[UntypedMethod] =
      parse(isDeclared, isConstructorArgument, constructorArgumentIndex, isCaseField, module)(symbol).toOption

    private val parseCtorOption =
      parseOption(
        isDeclared = true,
        isConstructorArgument = false,
        constructorArgumentIndex = None,
        isCaseField = false,
        module = None
      )

    override def toTyped[Instance: Type](untyped: UntypedMethod): Method = {
      val instanceTpe = UntypedType.fromTyped[Instance]

      val untypedExpectations = untyped.methodExpectations(instanceTpe)

      // The map covers ALL value clauses, so resolve it once and share it between the per-clause expectations and
      // `totalParameters` below.
      lazy val sharedTypesByParamName = UntypedParameters.resolveTypesByParamName(instanceTpe, untyped)

      // A value/implicit clause that FOLLOWS a type-parameter clause references the method's own type parameters
      // (`(implicit ev: Sync[F])`); resolving it against `Instance` conflates method and class type parameters. So the
      // parameter types are read straight from the member signature (class type parameters resolved as-seen-from
      // `Instance`, method type parameters left abstract) and the applied type arguments are substituted later.
      val methodTypeParamSyms: List[Symbol] = untyped.typeParameters.flatten
      // A companion's member listed among the class's methods (`andThen` of a case class companion extending
      // `Function1`) has to be seen from the companion, or its owner's type parameters stay unresolved.
      lazy val signatureOwner: c.universe.Type = untyped.invocation match {
        case Invocation.OnModule(_) if !instanceTpe.baseClasses.contains(untyped.symbol.owner) =>
          instanceTpe.companionObject.map(_._1).getOrElse(instanceTpe)
        case _ => instanceTpe
      }
      def collectParamTypes(tpe: c.universe.Type): Map[String, c.universe.Type] = tpe match {
        case MethodType(params, res) =>
          params.map(p => symbolName(p) -> p.typeSignature).toMap ++ collectParamTypes(res)
        case NullaryMethodType(res) => collectParamTypes(res)
        case PolyType(_, res)       => collectParamTypes(res)
        case _                      => Map.empty
      }
      lazy val rawParamTypesByName: Map[String, c.universe.Type] =
        collectParamTypes(UntypedParameters.withoutExistentials(untyped.symbol.typeSignatureIn(signatureOwner)))
      def resolveTypeParamClauseValues(up: UntypedParameters, typeArgs: UntypedTypeArguments): Parameters = {
        // Unapplied method type parameters are kept abstract as a BARE `NoPrefix` ref: `internal.typeRef(NoPrefix, ...)`
        // both avoids eta-applying a higher-kinded param (`tp.asType.toType` would turn `F` into `F[_$1]`) and prints
        // without an owner prefix (`A`, not `Owner.A`), matching Scala 3's rendering.
        val toReprs = methodTypeParamSyms.map(tp =>
          typeArgs.get(tp).fold(internal.typeRef(NoPrefix, tp, Nil))(_.Underlying.asUntyped)
        )
        up.map(_.flatMap { case (name, param) =>
          rawParamTypesByName.get(name).map { raw =>
            val substituted =
              if (methodTypeParamSyms.isEmpty) raw else raw.substituteTypes(methodTypeParamSyms, toReprs)
            name -> new Parameter(
              asUntyped = param,
              untypedInstanceType = instanceTpe,
              tpe = normalizeRepeatedParamType(substituted).as_??
            )
          }
        })
      }
      def resolveExpectations(typeArgs: UntypedTypeArguments): List[MethodExpectation] = {
        var seenTypeParams = false
        untypedExpectations.map {
          case UntypedMethodExpectation.NeedsInstance   => MethodExpectation.NeedsInstance
          case UntypedMethodExpectation.NeedsTypes(utp) =>
            seenTypeParams = true
            MethodExpectation.NeedsTypes(utp.map(_.map { sym =>
              new TypeParameter(
                asUntyped = sym,
                upperBound = UntypedTypeParameter.upperBound(sym).as_??,
                lowerBound = UntypedTypeParameter.lowerBound(sym).as_??
              )
            }))
          case UntypedMethodExpectation.NeedsValues(up) =>
            if (seenTypeParams) MethodExpectation.NeedsValues(resolveTypeParamClauseValues(up, typeArgs))
            else
              MethodExpectation.NeedsValues(UntypedParameters.toTypedWith[Instance](up, () => sharedTypesByParamName))
        }
      }
      val typedExpectations: List[MethodExpectation] = resolveExpectations(Map.empty)

      val hasUnresolvedTypeParams = untyped.hasTypeParameters && !untyped.isConstructor
      val totalParams: Parameters =
        if (hasUnresolvedTypeParams)
          // Resolving the parameters against the instance type cannot substitute the method's own type parameters; the
          // expectations already have the parameters with those type parameters left abstract.
          typedExpectations.flatMap {
            case MethodExpectation.NeedsValues(parameters) => parameters
            case _                                         => Nil
          }
        else UntypedParameters.toTypedWith[Instance](untyped.parameters, () => sharedTypesByParamName)

      // Option-ness is decided by cheap flags; the expensive `typeSignatureIn` resolution inside `Some` is deferred
      // (memoized via the local lazy val) until someone actually asks the chain for `knownReturning`.
      lazy val resolvedReturnTypeRepr: c.Type = {
        val sig = UntypedParameters.withoutExistentials(untyped.symbol.typeSignatureIn(instanceTpe))
        // `typeSignatureIn` (as-seen-from applied to the whole NullaryMethodType) DROPS type-position annotations
        // (`AnnotatedType`, e.g. `String @Ann` on a case-field getter) from the result on Scala 2.13. The raw
        // `typeSignature` keeps them, so we recover the annotations from ITS result type and re-apply `asSeenFrom` to
        // the underlying.
        // The compiler marks the result of every default-argument getter `@uncheckedVariance`, which the user never wrote.
        val resultType = untyped.symbol.typeSignature.finalResultType match {
          case AnnotatedType(annots, underlying) =>
            val userAnnots = annots.filterNot(_.tree.tpe =:= uncheckedVarianceType)
            val seenFrom = underlying.asSeenFrom(instanceTpe, untyped.symbol.owner)
            if (userAnnots.isEmpty) seenFrom else internal.annotatedType(userAnnots, seenFrom)
          case _ => sig.finalResultType
        }
        resultType
      }
      // E.g. the case-field accessor of a vararg parameter would otherwise return `scala.<repeated>[A]`.
      lazy val resolvedReturnType: ?? = normalizeRepeatedParamType(resolvedReturnTypeRepr.dealias).as_??
      val returnType: Option[() => ??] =
        if (hasUnresolvedTypeParams) None
        else if (untyped.isConstructor) Some(() => instanceTpe.as_??)
        else Some(() => resolvedReturnType)
      // A generic method's return type references its own type parameters - substitute them once ALL are applied
      // (the same substitution as `resolveTypeParamClauseValues`).
      def resolveReturnType(typeArgs: UntypedTypeArguments): Option[() => ??] =
        if (!hasUnresolvedTypeParams || !methodTypeParamSyms.forall(typeArgs.contains)) None
        else
          Some { () =>
            val toReprs = methodTypeParamSyms.map(tp => typeArgs(tp).Underlying.asUntyped)
            normalizeRepeatedParamType(
              resolvedReturnTypeRepr.substituteTypes(methodTypeParamSyms, toReprs).dealias
            ).as_??
          }

      // The signature of a method whose later parameter types or result type mention its earlier parameters
      // (`def m(f: DepFn)(out: f.Out): f.Out`); such a type is expected of the argument passed for that parameter, not
      // of the parameter itself.
      lazy val dependentSignature: Option[c.universe.Type] =
        if (untyped.isConstructor || untyped.symbol == NoSymbol) None
        else {
          val signature = UntypedParameters.withoutExistentials(untyped.symbol.typeSignatureIn(signatureOwner))
          val params = signature.paramLists.flatten.toSet
          def mentionsParams(tpe: c.universe.Type): Boolean = tpe.exists {
            case SingleType(_, sym) => params(sym)
            case _                  => false
          }
          val isDependent = params.exists(p => mentionsParams(p.typeSignature)) ||
            (params.nonEmpty && mentionsParams(signature.finalResultType))
          if (isDependent) Some(signature) else None
        }
      def resolveForValueArgs(
          typeArgs: UntypedTypeArguments,
          args: UntypedArguments,
          argTypes: Map[String, ??]
      ): Option[(List[MethodExpectation], Option[() => ??])] = dependentSignature.map { signature =>
        // A stable argument (a path such as `f` or `Foo.f`) is substituted for its parameter, as the compiler does.
        // Any other argument (or one whose tree is not typed yet) only tells the type of the parameter, so `f.Out`
        // becomes the projection `DepFn#Out`, which every `f.Out` conforms to.
        def stableTypeOf(name: String): Option[c.universe.Type] = {
          val declared = argTypes.get(name).map(_.Underlying.asUntyped).filter(_.isInstanceOf[SingletonTypeApi])
          def ofTypedTree(tree: Tree): Option[c.universe.Type] = {
            val sym = tree.symbol
            if (sym == null || sym == NoSymbol || !sym.isTerm || !sym.asTerm.isStable) None
            else
              tree match {
                case Ident(_) if sym.owner.isClass => Some(internal.singleType(sym.owner.asClass.thisPrefix, sym))
                case Ident(_)                      => Some(internal.singleType(NoPrefix, sym))
                case Select(qualifier, _) if qualifier.tpe != null && qualifier.tpe.isInstanceOf[SingletonTypeApi] =>
                  Some(internal.singleType(qualifier.tpe, sym))
                case _ => None
              }
          }
          def isPath(tree: Tree): Boolean = tree match {
            case Ident(_)          => true
            case This(_)           => true
            case Select(prefix, _) => isPath(prefix)
            case _                 => false
          }
          // An argument quoted by Hearth is untyped until the expansion is typechecked. A path (`Instances.f`) is
          // typechecked here on its own, which cannot have effects, to tell whether it is stable.
          def ofTree: Option[c.universe.Type] = args.get(name).flatMap {
            case tree if tree.tpe != null => ofTypedTree(tree)
            case tree if isPath(tree)     =>
              Option(c.typecheck(tree.duplicate, silent = true)).filter(_ != EmptyTree).flatMap(ofTypedTree)
            case _ => None
          }
          declared.orElse(ofTree)
        }
        val toReprs = methodTypeParamSyms.map(tp =>
          typeArgs.get(tp).fold(internal.typeRef(NoPrefix, tp, Nil))(_.Underlying.asUntyped)
        )
        def substituteTypeArgs(tpe: c.universe.Type): c.universe.Type =
          if (methodTypeParamSyms.isEmpty) tpe else tpe.substituteTypes(methodTypeParamSyms, toReprs)

        val clauses = signature.paramLists
        val (appliedClauses, remainingClauses) =
          clauses.span(clause => clause.isEmpty || clause.exists(p => args.contains(symbolName(p))))
        val applied = appliedClauses.flatten
        val actualTypes = applied.map { p =>
          val name = symbolName(p)
          stableTypeOf(name)
            .orElse(argTypes.get(name).map(_.Underlying.asUntyped).filterNot(_ =:= c.universe.definitions.NothingTpe))
            .getOrElse(substituteTypeArgs(p.typeSignature))
        }
        def resolve(tpe: c.universe.Type): c.universe.Type =
          substituteTypeArgs(tpe).substituteTypes(applied, actualTypes)
        val remainingTypesByName: Map[String, c.universe.Type] =
          remainingClauses.flatten.map(p => symbolName(p) -> resolve(p.typeSignature)).toMap
        val expectations = resolveExpectations(typeArgs).map {
          case MethodExpectation.NeedsValues(parameters) =>
            MethodExpectation.NeedsValues(parameters.map(_.map { case (name, param) =>
              name -> remainingTypesByName.get(name).fold(param) { tpe =>
                new Parameter(
                  asUntyped = param.asUntyped,
                  untypedInstanceType = instanceTpe,
                  tpe = normalizeRepeatedParamType(tpe).as_??
                )
              }
            }))
          case other => other
        }
        val returnType: Option[() => ??] =
          if (remainingClauses.nonEmpty) None
          else Some(() => normalizeRepeatedParamType(resolve(signature.finalResultType).dealias).as_??)
        (expectations, returnType)
      }

      val buildExpr: (Option[UntypedExpr], UntypedTypeArguments, UntypedArguments) => Either[String, UntypedExpr] =
        (instance, typeArgs, args) => Right(untyped.unsafeApplyWithTypes(instanceTpe)(typeArgs, instance, args))

      Method.buildChain(
        asUntyped = untyped,
        untypedInstanceType = instanceTpe,
        instanceEvidence = Type[Instance].as_??,
        expectations = typedExpectations,
        totalParameters = totalParams,
        returnType = returnType,
        buildExpr = buildExpr,
        pathDepResolvers = Map.empty,
        resolveExpectationsForTypeArgs = resolveExpectations,
        resolveReturnTypeForTypeArgs = resolveReturnType,
        resolveForValueArgs = resolveForValueArgs
      )
    }

    override def primaryConstructor(instanceTpe: UntypedType): Option[UntypedMethod] =
      Option(instanceTpe.typeSymbol)
        .filter(_.isClass)
        .map(_.asClass.primaryConstructor)
        .filter(_.isConstructor)
        .flatMap(parseCtorOption)
    override def constructors(instanceTpe: UntypedType): List[UntypedMethod] =
      instanceTpe.decls.filter(_.isConstructor).flatMap(parseCtorOption).toList
    override def methods(instanceTpe: UntypedType): List[UntypedMethod] =
      sortMethods(unsortedMethods(instanceTpe))

    override def unsortedMethods(instanceTpe: UntypedType): List[UntypedMethod] =
      unsortedMethodsAmong(instanceTpe)(_.members)

    override private[hearth] def implicitMethods(instanceTpe: UntypedType): List[UntypedMethod] =
      unsortedMethodsAmong(instanceTpe)(implicitMembersOf).filter(_.isImplicit)

    override private[hearth] def unsortedMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod] = {
      val isNamed = symbolNamed(name)
      // Not `member(name)`: it leaves out what `members` lists, e.g. the bridge `compareTo(Object)` of a Java class.
      unsortedMethodsAmong(instanceTpe)(_.members.filter(isNamed)).filter(_.name == name)
    }

    override private[hearth] def implicitMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod] = {
      val isNamed = symbolNamed(name)
      unsortedMethodsAmong(instanceTpe)(implicitMembersOf(_).filter(isNamed)).filter(m =>
        m.isImplicit && m.name == name
      )
    }

    // The compiler keeps the implicit members apart (and caches them for objects), so asking for them does not build
    // the scope of every member, which is what makes `members` costly on a companion with many instances.
    private def implicitMembersOf(tpe: UntypedType): List[Symbol] =
      tpe.asInstanceOf[scala.reflect.internal.Types#Type].implicitMembers.toList.asInstanceOf[List[Symbol]]

    private def symbolNamed(name: String): Symbol => Boolean = {
      val encoded = TermName(name).encodedName.toTermName
      // A non-public case field `b` is listed through its public accessor `b$access$1`, which has another name.
      val caseAccessorOfName = (java.util.regex.Pattern.quote(name) + "\\$access\\$\\d+").r
      s => s.name == encoded || (s.isMethod && caseAccessorOfName.pattern.matcher(symbolName(s)).matches())
    }

    /** What `unsortedMethods(instanceTpe).filter(_.symbol == symbol)` gives, without describing every other member. */
    private[hearth] def unsortedMethodsOfSymbol(instanceTpe: UntypedType, symbol: Symbol): List[UntypedMethod] = {
      // An instance member is never a member of the companion, which is costly to find.
      val found = unsortedMethodsAmong(instanceTpe, withCompanion = symbol.owner.isModuleClass) { tpe =>
        tpe.member(symbol.name).alternatives.filter(_ == symbol)
      }
      // `member` leaves out some of what `members` lists, e.g. the bridge `compareTo(Object)` of a Java class.
      if (found.nonEmpty) found else unsortedMethods(instanceTpe).filter(_.symbol == symbol)
    }

    override private[hearth] def unsortedCaseFields(instanceTpe: UntypedType): List[UntypedMethod] =
      unsortedMethodsAmong(instanceTpe)(_.members.filter(s => s.isMethod && s.asMethod.isCaseAccessor))
        .filter(_.isCaseField)

    private def unsortedMethodsAmong(instanceTpe: UntypedType, withCompanion: Boolean = true)(
        membersOf: UntypedType => Iterable[Symbol]
    ): List[UntypedMethod] = {
      // Defined in the type or its parent, or synthetic
      val classMembers = membersOf(instanceTpe)
      // Defined exactly in the type. The `this` type of a self-typed class (`C with Self`) is a refinement which
      // declares nothing of its own: what it declares is what `C` declares.
      val declaringType = instanceTpe match {
        case RefinedType(cls :: _, decls) if decls.isEmpty && isThisTypeOf(cls.typeSymbol, instanceTpe) => cls
        case _                                                                                          => instanceTpe
      }
      // Looked up by name only for the members that are kept, rather than collecting every declaration into a set.
      def isDeclaredIn(owner: UntypedType)(s: Symbol): Boolean = owner.decl(s.name).alternatives.contains(s)
      val classDeclared: Symbol => Boolean = isDeclaredIn(declaringType)

      val (members, declared, moduleBySymbol) = (if (withCompanion) instanceTpe.companionObject else None)
        .map { case (companionTpe, companionRef) =>
          // Defined in the companion object or its parent, or synthetic
          val companionMembers = membersOf(companionTpe).filterNot(methodsSkippedInCompanion)
          // Defined exactly in the companion object
          val companionDeclared: Symbol => Boolean =
            s => !methodsSkippedInCompanion(s) && isDeclaredIn(companionTpe)(s)

          val allMembers = classMembers ++ companionMembers
          val allDeclared: Symbol => Boolean = s => classDeclared(s) || companionDeclared(s)
          val moduleBySymbol = companionMembers.iterator.map(_ -> companionRef).toMap[Symbol, UntypedExpr]
          (allMembers, allDeclared, moduleBySymbol)
        }
        .getOrElse((classMembers, classDeclared, Map.empty[Symbol, UntypedExpr]))

      val syntheticCaseAccessorName = "(.+)\\$access\\$\\d+".r

      val constructorArguments: Map[String, Int] = (for {
        symbol <- List(instanceTpe.typeSymbol)
        if symbol.isClass
        primaryConstructor = symbol.asClass.primaryConstructor
        if primaryConstructor.isConstructor
        (argument, idx) <- primaryConstructor.asMethod.paramLists.flatten.zipWithIndex
      } yield symbolName(argument) -> idx).toMap

      members
        .filterNot(_.isConstructor) // Constructors are handled by `primaryConstructor` and `constructors`
        // A member being typed right now (the one holding the macro call) has no signature yet.
        .filterNot(isBeingTyped)
        .filterNot { s =>
          val name = symbolName(s)
          // val/vars create both term and method symbols - one of them is redundant, but we have to allow terms to not lose ctor arguments.
          // We can recognize extra term symbols by checking if the name ends with " " (for term) or not (for method).
          // A back-quoted name can end with a space itself (`` ` x ` ``), so only a non-method (the field) is dropped.
          (!s.isMethod && name.endsWith(" ")) ||
          // Default parameters are methods, but we don't want them
          name.contains("$default$") ||
          // Class static initializer is a method, but we don't want it
          name == "<clinit>"
        }
        .flatMap { s =>
          // The case accessor of a non-public constructor field `b` is the public synthetic `b$access$1`, which has to
          // take the field's place among the constructor arguments.
          val isCaseAccessor = s.isMethod && s.asMethod.isCaseAccessor
          val name =
            if (isCaseAccessor) symbolName(s) match {
              case syntheticCaseAccessorName(fieldName) => fieldName
              case other                                => other
            }
            else symbolName(s)
          val fieldNames = Set(name, name + "_=")
          val module = moduleBySymbol.get(s)
          parseOption(
            isDeclared = declared(s) && !methodsConsideredSynthetic(s),
            isConstructorArgument = module.isEmpty && (constructorArguments.keySet & fieldNames).nonEmpty,
            constructorArgumentIndex =
              if (module.isEmpty) fieldNames.flatMap(constructorArguments.get).headOption else None,
            isCaseField = isCaseAccessor,
            module = module
          )(s)
        }
        .toList
    }

    override def defaultValue(instanceTpe: UntypedType)(param: UntypedParameter): Option[UntypedMethod] = if (
      param.hasDefault
    )
      Some {
        val (names, invocation, decls) = param.method.invocation match {
          case Invocation.Constructor =>
            val (companionTpe, companionRef) = instanceTpe.companionObject.getOrElse {
              // $COVERAGE-OFF$ Should never happen unless someone mess around with type-level representation
              hearthAssertionFailed(s"Expected that ${instanceTpe.prettyPrint} would have a companion object")
              // $COVERAGE-ON$
            }
            val names = possibleConstructorNames
            val invocation = Invocation.OnModule(companionRef)
            val decls = companionTpe.decls
            (names, invocation, decls)
          case Invocation.OnInstance =>
            val names = List(param.method.name)
            val invocation = Invocation.OnInstance
            val decls = instanceTpe.decls
            (names, invocation, decls)
          case Invocation.OnModule(module) =>
            // For `apply` on case class companions, also try constructor names since they may share defaults
            val names =
              if (param.method.name == "apply") possibleConstructorNames
              else List(param.method.name)
            val invocation = Invocation.OnModule(module)
            // Use companionObject for proper type resolution - module.as_?? may fail for synthetic companions
            val decls = instanceTpe.companionObject
              .map(_._1.decls)
              .getOrElse(module.as_??.Underlying.tpe.decls)
            (names, invocation, decls)
        }

        val possibleDefaultNames = names.map(defaultValueMethodName(_, param.index + 1))
        // Looked up in the order of `possibleDefaultNames`, not of the declarations: in the run that compiles a case
        // class its companion's `apply$default$N` getters can still have an erroneous type, while the constructor's own
        // `<init>$default$N` is the one the compiler itself calls.
        val declsByName = decls.to(List).map(method => method.name.decodedName.toString -> method).toMap
        val defaultMethod = possibleDefaultNames
          .collectFirst(declsByName)
          .map(_.asMethod)
          .getOrElse {
            // $COVERAGE-OFF$ Should never happen unless someone mess around with type-level representation
            hearthAssertionFailed(
              s"Expected that ${instanceTpe.prettyPrint}'s constructor parameter `${param.name}` would have default value: attempted `${possibleDefaultNames.mkString(", ")}`, found: ${decls.to(List).mkString(", ")}"
            )
            // $COVERAGE-ON$
          }
        new UntypedMethod(
          symbol = defaultMethod,
          invocation = invocation,
          isDeclared = param.method.isDeclared,
          isConstructorArgument = false,
          constructorArgumentIndex = None,
          isCaseField = false
        )
      }
    else None

    override def enclosing: Option[UntypedMethod] = {
      @scala.annotation.tailrec
      def enclosingOf(symbol: Symbol): Option[UntypedMethod] =
        if (symbol == NoSymbol) None
        else if (symbol.isMethod)
          parseCtorOption(symbol) // not ctor, but we don't want to call it, so it doesn't matter
        else if (symbol.isClass) parseCtorOption(symbol.asClass.primaryConstructor)
        else enclosingOf(symbol.owner)
      enclosingOf(c.internal.enclosingOwner)
    }

    // When behavior between Scala 2 and 3 is different, and it makes sense to align them, we have to decide which behavior is
    // "saner" and which one needs adjustment. Below are methods used to adjust behavior on Scala 2 side.

    private[UntypedMethodsScala2] lazy val uncheckedVarianceType: c.Type =
      c.weakTypeOf[scala.annotation.unchecked.uncheckedVariance]

    // Both filter sets below derive from java.lang.Object's members; the walk is done once (lazily - module init
    // runs on every macro expansion) and shared, instead of once per set.
    private lazy val objectMembers = c.weakTypeOf[java.lang.Object].members.toList

    // For these symbol.isSynthetic flag is false, but we want to consider them synthetic.
    private lazy val methodsConsideredSynthetic = {
      val names = Set("asInstanceOf", "isInstanceOf", "getClass", "synchronized", "==", "!=", "eq", "ne", "##")
      objectMembers.filter(symbol => names(symbolName(symbol))).toSet
    }

    // We do not want to include methods and fields from java.lang.Object in the companion object.
    // Because the companion class has them and we don't want to mix them when listing methods for companion class.
    private def isThisTypeOf(cls: Symbol, tpe: UntypedType): Boolean =
      cls.isClass && cls
        .asInstanceOf[scala.reflect.internal.Symbols#Symbol]
        .typeOfThis
        .asInstanceOf[UntypedType] =:= tpe

    private lazy val methodsSkippedInCompanion: Set[Symbol] =
      objectMembers.toSet
  }
}
