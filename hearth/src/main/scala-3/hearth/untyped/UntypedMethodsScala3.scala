package hearth
package untyped

import scala.collection.immutable.ListMap
import scala.util.chaining.*

trait UntypedMethodsScala3 extends UntypedMethods { this: MacroCommonsScala3 =>

  import quotes.*, quotes.reflect.*

  import UntypedType.platformSpecific.{
    annotationType,
    dealiasRecursive,
    positionOf,
    repositionAnnotation,
    sourceAnnotations,
    symbolAvailable,
    typeReprBaseClasses,
    unfoldRecursiveAlias
  }

  // Repeated (vararg) parameters appear in two shapes on Scala 3:
  //   - `scala.<repeated>[A]` (an `AppliedType` of `defn.RepeatedParamClass`) in method signatures,
  //   - `Seq[A] @scala.annotation.internal.Repeated` (an `AnnotatedType`) when widening the parameter's term ref.
  private lazy val repeatedAnnotationSymbol: Symbol = Symbol.requiredClass("scala.annotation.internal.Repeated")
  private lazy val immutableSeqTypeConstructor: TypeRepr = TypeRepr.of[scala.collection.immutable.Seq[Any]] match {
    case AppliedType(tycon, _) => tycon
    // $COVERAGE-OFF$ Should never happen - Seq[Any] is always an AppliedType
    case other => other
    // $COVERAGE-ON$
  }

  private def isRepeatedParamType(tpe: TypeRepr): Boolean = tpe match {
    case AppliedType(tycon, _) => tycon.typeSymbol == defn.RepeatedParamClass
    case AnnotatedType(_, ann) => ann.tpe.typeSymbol == repeatedAnnotationSymbol
    case _                     => false
  }

  /** Normalizes the raw repeated-parameter marker type (`scala.<repeated>[A]` or `Seq[A] @Repeated`) to
    * `scala.collection.immutable.Seq[A]`, so that [[Parameter.tpe]] is a real, usable type, consistent between Scala 2
    * and Scala 3. Non-repeated types are returned unchanged.
    */
  private def normalizeRepeatedParamType(tpe: TypeRepr): TypeRepr = tpe match {
    case AppliedType(tycon, List(elem)) if tycon.typeSymbol == defn.RepeatedParamClass =>
      immutableSeqTypeConstructor.appliedTo(elem)
    case AnnotatedType(underlying, ann) if ann.tpe.typeSymbol == repeatedAnnotationSymbol => underlying
    case other                                                                            => other
  }

  override protected def adaptVarargArgument(expr: UntypedExpr): UntypedExpr = {
    val argTpe = expr.tpe.widenTermRefByName.dealias
    val elementType = argTpe.baseType(immutableSeqTypeConstructor.typeSymbol) match {
      case AppliedType(_, List(elem)) => elem
      case _                          => argTpe.typeArgs.headOption.getOrElse(TypeRepr.of[Any])
    }
    Typed(expr, Inferred(defn.RepeatedParamClass.typeRef.appliedTo(elementType)))
  }

  class UntypedParameter private[UntypedMethodsScala3] (val method: UntypedMethod, val symbol: Symbol, val index: Int)
      extends UntypedParameterMethods {

    override def name: String = symbol.name
    override def position: Option[Position] = positionOf(symbol)

    // The field and the accessor of a constructor parameter that is a `val` (e.g. a case class field).
    private lazy val fieldAndAccessor: List[Symbol] =
      if !method.symbol.isClassConstructor then Nil
      else {
        val cls = method.symbol.owner
        (cls.fieldMember(symbol.name) :: cls.methodMember(symbol.name).filter(_.flags.is(Flags.ParamAccessor)))
          .filterNot(_.isNoSymbol)
      }

    // An annotation whose meta-annotations target the field or the accessor (`@transient`, `@(A @field)`) is moved off
    // the parameter, and one targeting several of them is copied to each. (Annotation trees have no positions to tell
    // the copies apart by, and asking for one is an error.)
    private lazy val ownAnnotations: List[Term] = {
      val onParameter = sourceAnnotations(symbol)
      onParameter ++ fieldAndAccessor.flatMap(sourceAnnotations).filterNot { moved =>
        onParameter.exists(written => (written eq moved) || written.show == moved.show)
      }
    }
    override def annotations: List[UntypedExpr] = ownAnnotations.map(repositionAnnotation)
    override def annotationTypes: List[UntypedType] = ownAnnotations.map(annotationType)

    // The parameter at the same position of each method this one overrides; for a constructor parameter, the members
    // that its field or accessor overrides.
    private lazy val inheritedFrom: List[Symbol] =
      if method.symbol.isClassConstructor then fieldAndAccessor.flatMap(_.allOverriddenSymbols.toList).distinct
      else
        method.symbol.allOverriddenSymbols.toList.flatMap { overridden =>
          overridden.paramSymss.filterNot(_.exists(_.isType)).flatten.lift(index)
        }
    override def inheritedAnnotations: List[UntypedExpr] =
      inheritedFrom.flatMap(sourceAnnotations).map(repositionAnnotation)
    override def inheritedAnnotationTypes: List[UntypedType] =
      inheritedFrom.flatMap(sourceAnnotations).map(annotationType)

    // By-name-ness is not visible on the parameter symbol itself (its termRef widens the ByNameType away),
    // so we look the parameter up in the owning method's signature, where it appears as `ByNameType`.
    override def isByName: Boolean = {
      def loop(tpe: TypeRepr): Boolean = tpe match {
        case MethodType(names, types, returnType) =>
          names.zip(types).collectFirst { case (n, t) if n == symbol.name => t } match {
            case Some(ByNameType(_)) => true
            case Some(_)             => false
            case None                => loop(returnType)
          }
        case PolyType(_, _, returnType) => loop(returnType)
        case _                          => false
      }
      loop(safeMemberType(method.symbol.owner.typeRef, method.symbol))
    }
    override def isVararg: Boolean = isRepeatedParamType(symbol.termRef.widenTermRefByName)
    override def isImplicit: Boolean = symbol.flags.is(Flags.Implicit) || symbol.flags.is(Flags.Given)
    override def hasDefault: Boolean = symbol.flags.is(Flags.HasDefault)

    // The underlying `A` of a by-name parameter `a: => A`. Like `isByName`, by-name-ness is only visible in the owning
    // method's signature (the parameter's own termRef widens the `ByNameType` away), so we read `ByNameType(u)` there.
    override def byNameUnderlying: Option[TypeRepr] = {
      def loop(tpe: TypeRepr): Option[TypeRepr] = tpe match {
        case MethodType(names, types, returnType) =>
          names.zip(types).collectFirst { case (n, t) if n == symbol.name => t } match {
            case Some(ByNameType(u)) => Some(u)
            case Some(_)             => None
            case None                => loop(returnType)
          }
        case PolyType(_, _, returnType) => loop(returnType)
        case _                          => None
      }
      loop(safeMemberType(method.symbol.owner.typeRef, method.symbol))
    }
  }

  object UntypedParameter extends UntypedParameterModule {

    private def isExtensionReceiver(method: UntypedMethod, symbol: Symbol): Boolean =
      method.symbol.flags.is(Flags.ExtensionMethod) &&
        method.symbol.paramSymss.find(!_.exists(_.isType)).exists(_.contains(symbol))

    def parse(method: UntypedMethod, symbol: Symbol, index: Int): Either[String, UntypedParameter] =
      // The receiver of an extension method is a parameter of the method, but it does not carry `Flags.Param`.
      if symbol.flags.is(Flags.Param) || isExtensionReceiver(method, symbol) then Right(
        new UntypedParameter(method, symbol, index)
      )
      else Left(s"Expected param Symbol, got $symbol")
  }

  /** Type arguments of `tpe` as seen by its class' type parameters.
    *
    * A type alias can take different type arguments than the class it aliases (`type U[A] = P[Any, Nothing, A]`,
    * `type Swapped[A, B] = GenericClass[B, A]`, `type Fixed = P[Any, Nothing, String]`), so `tpe.typeArgs` cannot be
    * zipped with or applied to the class' (constructor's) type parameters before dealiasing.
    */
  private[hearth] def classTypeArgs(tpe: TypeRepr): List[TypeRepr] = dealiasRecursive(tpe).typeArgs

  private[hearth] def safeMemberType(tpe: TypeRepr, symbol: Symbol): TypeRepr = {
    val owner = unfoldRecursiveAlias(tpe).getOrElse(tpe)
    try owner.memberType(symbol)
    catch { case _: AssertionError => symbol.owner.typeRef.memberType(symbol) }
  }

  object UntypedParameters extends UntypedParametersModule {

    /** The type of the constructor of `instanceTpe` with the type arguments of `instanceTpe` in place of its type
      * params.
      *
      * A wildcard cannot be put everywhere where a type param can: the compiler rejects `Box[? <: X]` and `Box[X & Y]`
      * with `?` for `X`. `X` of `instanceTpe` itself is used then, as in the types of its fields.
      */
    private[hearth] def applyClassTypeArgs(
        instanceTpe: TypeRepr,
        constructorTpe: TypeRepr,
        typeArgs: List[TypeRepr]
    ): TypeRepr =
      try constructorTpe.appliedTo(typeArgs)
      catch {
        case error: AssertionError =>
          constructorTpe match {
            case PolyType(paramNames, _, _) if typeArgs.exists { case _: TypeBounds => true; case _ => false } =>
              val cls = dealiasRecursive(instanceTpe)
              constructorTpe.appliedTo(typeArgs.zip(paramNames).map {
                case (_: TypeBounds, name) => cls.select(cls.typeSymbol.typeMember(name))
                case (arg, _)              => arg
              })
            case _ => throw error
          }
      }

    override def toTyped[Instance: Type](untyped: UntypedParameters): Parameters =
      toTypedWith[Instance](
        untyped,
        // If params are empty, `.head` would throw... unless we don't use it (the thunk is forced per-param only).
        () => resolveTypesByParamName(UntypedType.fromTyped[Instance], untyped.head.head._2.method)
      )

    /** Resolves the parameter-name -> parameter-type map for ALL value clauses of `method` as seen from `instanceTpe`.
      * Since the map covers every clause, `UntypedMethod.toTyped` computes it ONCE and shares it between the per-clause
      * expectations and `totalParameters`.
      */
    private[hearth] def resolveTypesByParamName(
        instanceTpe: UntypedType,
        method: UntypedMethod
    ): Map[String, TypeRepr] = {
      val instanceTypeArgs = classTypeArgs(instanceTpe)
      // Constructor methods still have to have their type parameters manually applied, even if we know the exact type of their class.
      val appliedIfNecessary = {
        val raw =
          if instanceTypeArgs.isEmpty && method.symbol.isClassConstructor then safeMemberType(
            instanceTpe,
            method.symbol
          )
          else applyClassTypeArgs(instanceTpe, safeMemberType(instanceTpe, method.symbol), instanceTypeArgs)
        raw
      }
      def collectAllParamTypes(tpe: TypeRepr): Map[String, TypeRepr] = tpe match {
        case MethodType(names, types, res) => names.zip(types).toMap ++ collectAllParamTypes(res)
        case PolyType(_, _, res)           => collectAllParamTypes(res)
        case _                             => Map.empty
      }
      def applyTypeAliases(params: Map[String, TypeRepr], aliases: Map[TypeRepr, TypeRepr]): Map[String, TypeRepr] =
        if aliases.isEmpty then params
        else params.view.mapValues(tpe => aliases.getOrElse(tpe, tpe)).toMap

      appliedIfNecessary match {
        case mt: MethodType =>
          collectAllParamTypes(mt)
        case PolyType(_, _, inner) =>
          val rawParams = collectAllParamTypes(inner)
          inner match {
            case MethodType(_, _, AppliedType(_, typeRefs)) =>
              applyTypeAliases(rawParams, typeRefs.zip(instanceTypeArgs).toMap)
            case _ => rawParams
          }
        case AppliedType(inner, typeRefs) =>
          val rawParams = collectAllParamTypes(inner)
          applyTypeAliases(rawParams, typeRefs.zip(instanceTypeArgs).toMap)
        // $COVERAGE-OFF$
        case out =>
          val methodName = if method.isConstructor then "Constructor" else s"Method ${method.name}"
          val typeName = instanceTpe.prettyPrint
          val outTypeName = out.prettyPrint
          hearthAssertionFailed(s"$methodName of $typeName has unrecognized/unsupported format of type: $outTypeName")
        // $COVERAGE-ON$
      }
    }

    private[hearth] def toTypedWith[Instance: Type](
        untyped: UntypedParameters,
        typesByParamName0: () => Map[String, TypeRepr]
    ): Parameters = {
      lazy val instanceTpe = UntypedType.fromTyped[Instance]

      // Synthetic tuple parameters carry their types directly — no symbol-based resolution needed.
      val isSyntheticTuple = untyped.exists(_.exists(_._2.isInstanceOf[SyntheticTupleParameter]))
      if isSyntheticTuple then return untyped.map { params =>
        params.map { case (paramName, param) =>
          val synParam = param.asInstanceOf[SyntheticTupleParameter]
          paramName -> Parameter(asUntyped = param, untypedInstanceType = instanceTpe, tpe = synParam.fieldType.as_??)
        }
      }

      lazy val typesByParamName = typesByParamName0()

      untyped.map { params =>
        params.flatMap { case (paramName, untyped) =>
          typesByParamName.get(paramName).map { tpe =>
            val param = Parameter(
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
    override def name(param: UntypedTypeParameter): String = param.name
    override def upperBound(param: UntypedTypeParameter): UntypedType = param.typeRef.translucentSuperType match {
      case TypeBounds(_, hi) => hi
      case other             => other
    }
    override def lowerBound(param: UntypedTypeParameter): UntypedType = param.typeRef.translucentSuperType match {
      case TypeBounds(lo, _) => lo
      case _                 => lowerBoundFromOwnerSignature(param).getOrElse(TypeRepr.of[Nothing])
    }

    // A method type parameter's `typeRef` only exposes its upper bound, and `Symbol.info` (which has both bounds) is
    // @experimental on 3.3, so the lower bound is read from the `PolyType` of the method's signature instead.
    private def lowerBoundFromOwnerSignature(param: UntypedTypeParameter): Option[TypeRepr] = scala.util
      .Try {
        val method = param.owner
        def find(tpe: TypeRepr): Option[TypeRepr] = tpe match {
          case pt: PolyType =>
            val idx = pt.paramNames.indexOf(param.name)
            if idx >= 0 then Some(pt.paramBounds(idx).low) else find(pt.resType)
          case mt: MethodType => find(mt.resType)
          case _              => None
        }
        if method.isDefDef then find(method.owner.typeRef.memberType(method)) else None
      }
      .toOption
      .flatten
  }

  class UntypedMethod private[UntypedMethodsScala3] (
      val symbol: Symbol,
      val invocation: Invocation,
      val isDeclared: Boolean,
      val isConstructorArgument: Boolean,
      val constructorArgumentIndex: Option[Int],
      val isCaseField: Boolean
  ) extends UntypedMethodMethods {

    override def unsafeApply(
        instanceTpe: UntypedType
    )(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr = {
      type Instance
      given Instance: Type[Instance] = instanceTpe.asTyped[Instance]
      lazy val adaptedArguments = arguments.adaptToParams(instanceTpe, instance, this)
      invocation match {
        case Invocation.Constructor =>
          val select = New(TypeTree.of[Instance]).select(symbol)
          val instanceTypeArgs = classTypeArgs(instanceTpe)
          val tree = if instanceTypeArgs.nonEmpty then select.appliedToTypes(instanceTypeArgs) else select
          tree.appliedToArgss(adaptedArguments)
        case Invocation.OnInstance =>
          instance match {
            // $COVERAGE-OFF$
            case None =>
              hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
            // $COVERAGE-ON$
            case Some(instance) =>
              instance.select(symbol).appliedToArgss(adaptedArguments)
          }
        case Invocation.OnModule(module) =>
          module.select(symbol).appliedToArgss(adaptedArguments)
      }
    }

    override lazy val hasTypeParameters: Boolean = typeParameters.flatten.nonEmpty

    override lazy val typeParameters: UntypedTypeParameters =
      symbol.paramSymss.filter(_.exists(_.isType))

    override def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr = {
      type Instance
      given Instance: Type[Instance] = instanceTpe.asTyped[Instance]
      lazy val adaptedArguments = arguments.adaptToParams(instanceTpe, instance, this)
      lazy val typeArgTypes: List[TypeRepr] =
        if typeArgs.isEmpty then Nil
        else typeParameters.flatten.map(tp => typeArgs.get(tp).fold(tp.typeRef: TypeRepr)(_.Underlying.asUntyped))
      invocation match {
        case Invocation.Constructor =>
          val select = New(TypeTree.of[Instance]).select(symbol)
          val tree =
            if typeArgTypes.nonEmpty then select.appliedToTypes(typeArgTypes)
            else if classTypeArgs(instanceTpe).nonEmpty then select.appliedToTypes(classTypeArgs(instanceTpe))
            else select
          tree.appliedToArgss(adaptedArguments)
        case Invocation.OnInstance =>
          instance match {
            case None =>
              hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
            case Some(instance) =>
              val select = instance.select(symbol)
              val applied = if typeArgTypes.nonEmpty then select.appliedToTypes(typeArgTypes) else select
              applied.appliedToArgss(adaptedArguments)
          }
        case Invocation.OnModule(module) =>
          val select = module.select(symbol)
          val applied = if typeArgTypes.nonEmpty then select.appliedToTypes(typeArgTypes) else select
          applied.appliedToArgss(adaptedArguments)
      }
    }

    override def methodExpectations(instanceTpe: UntypedType): List[UntypedMethodExpectation] = {
      val steps = List.newBuilder[UntypedMethodExpectation]
      if invocation == Invocation.OnInstance then steps += UntypedMethodExpectation.NeedsInstance

      if isConstructor then {
        val valueParamLists = parameters
        if valueParamLists.nonEmpty then {
          val groups = groupParamListsIntoSteps(instanceTpe, valueParamLists)
          groups.foreach(group => steps += UntypedMethodExpectation.NeedsValues(group))
        }
      } else {
        // Walk paramSymss in order to preserve clause interleaving
        val paramss = symbol.paramSymss
        var valueParamAccum = List.newBuilder[ListMap[String, UntypedParameter]]
        val indices = paramss.filterNot(_.exists(_.isType)).flatten.zipWithIndex.toMap

        def flushValues(): Unit = {
          val accumulated = valueParamAccum.result()
          if accumulated.nonEmpty then {
            val groups = groupParamListsIntoSteps(instanceTpe, accumulated)
            groups.foreach(group => steps += UntypedMethodExpectation.NeedsValues(group))
          }
          valueParamAccum = List.newBuilder[ListMap[String, UntypedParameter]]
        }

        paramss.foreach { paramList =>
          if paramList.exists(_.isType) then {
            flushValues()
            steps += UntypedMethodExpectation.NeedsTypes(List(paramList))
          } else {
            val parsed = ListMap.from(paramList.flatMap { param =>
              UntypedParameter.parse(this, param, indices.getOrElse(param, 0)).toOption.map(p => param.name -> p)
            })
            valueParamAccum += parsed
          }
        }
        flushValues()
      }
      steps.result()
    }

    private def groupParamListsIntoSteps(
        instanceTpe: UntypedType,
        paramLists: UntypedParameters
    ): List[UntypedParameters] = {
      if paramLists.sizeIs <= 1 then return List(paramLists)
      if symbol.isNoSymbol then return List(paramLists)

      val methodType = safeMemberType(instanceTpe, symbol).widenByName match {
        case poly: PolyType => poly.resType
        case other          => other
      }

      val paramListTypes = collectMethodTypeParamLists(methodType)
      if paramListTypes.isEmpty then return List(paramLists)

      val allPrecedingParamNames = scala.collection.mutable.Set.empty[String]
      val result = List.newBuilder[UntypedParameters]
      var currentGroup = List.newBuilder[ListMap[String, UntypedParameter]]

      var previousWasImplicit = false
      paramLists.zip(paramListTypes).zipWithIndex.foreach { case ((paramList, paramTypeList), idx) =>
        val isImplicit = paramList.values.exists(_.isImplicit)
        val hasDependency = idx > 0 && paramTypeList.exists { case (_, tpe) =>
          containsTermParamRef(tpe, allPrecedingParamNames.toSet)
        }
        if idx > 0 && (hasDependency || isImplicit || previousWasImplicit) then {
          val built = currentGroup.result()
          if built.nonEmpty then result += built
          currentGroup = List.newBuilder[ListMap[String, UntypedParameter]]
        }
        currentGroup += paramList
        allPrecedingParamNames ++= paramList.keys
        previousWasImplicit = isImplicit
      }
      val lastGroup = currentGroup.result()
      if lastGroup.nonEmpty then result += lastGroup
      result.result()
    }

    private def collectMethodTypeParamLists(tpe: TypeRepr): List[List[(String, TypeRepr)]] = tpe match {
      case mt: MethodType => mt.paramNames.zip(mt.paramTypes) :: collectMethodTypeParamLists(mt.resType)
      case _              => Nil
    }

    private def containsTermParamRef(tpe: TypeRepr, precedingParamNames: Set[String]): Boolean = {
      def check(t: TypeRepr): Boolean = t match {
        case TermRef(_, name) if precedingParamNames.contains(name) => true
        case TermRef(qualifier, _)                                  => check(qualifier)
        case TypeRef(prefix, _)                                     => check(prefix)
        case ref: ParamRef                                          =>
          ref.binder match {
            case mt: MethodType => precedingParamNames.contains(mt.paramNames(ref.paramNum))
            case _              => false
          }
        case AppliedType(tycon, args) => check(tycon) || args.exists(check)
        case AndType(left, right)     => check(left) || check(right)
        case OrType(left, right)      => check(left) || check(right)
        case TypeBounds(lo, hi)       => check(lo) || check(hi)
        case AnnotatedType(tp, _)     => check(tp)
        case ByNameType(tp)           => check(tp)
        case _                        => false
      }
      check(tpe)
    }

    override lazy val parameters: UntypedParameters = {
      val paramss = symbol.paramSymss.filterNot(_.exists(_.isType))
      val indices = paramss.flatten.zipWithIndex.toMap
      paramss
        .map(inner =>
          ListMap.from(inner.map { param =>
            param.name -> UntypedParameter.parse(this, param, indices(param)).fold(hearthAssertionFailed(_), identity)
          })
        )
    }

    override lazy val name: String = symbol.name
    override def position: Option[Position] = positionOf(symbol)

    override def annotations: List[UntypedExpr] = sourceAnnotations(symbol).map(repositionAnnotation)
    override def annotationTypes: List[UntypedType] = sourceAnnotations(symbol).map(annotationType)

    override def inheritedAnnotations: List[UntypedExpr] =
      symbol.allOverriddenSymbols.toList.flatMap(sourceAnnotations).map(repositionAnnotation)
    override def inheritedAnnotationTypes: List[UntypedType] =
      symbol.allOverriddenSymbols.toList.flatMap(sourceAnnotations).map(annotationType)

    override def isConstructor: Boolean = symbol.isClassConstructor

    override def isVal: Boolean = symbol.isValDef && !symbol.flags.is(Flags.Mutable)
    override def isVar: Boolean = symbol.flags.is(Flags.Mutable)
    override def isLazy: Boolean = symbol.flags.is(Flags.Lazy)
    override def isDef: Boolean = symbol.isDefDef
    override def isImplicit: Boolean = symbol.flags.is(Flags.Implicit) || symbol.flags.is(Flags.Given)
    override private[hearth] def isReceiverWrapper: Boolean =
      isImplicit || (symbol.isClassConstructor && symbol.owner.flags.is(Flags.Implicit))
    override def isSynthetic: Boolean =
      symbol.flags.is(Flags.Synthetic) || UntypedMethod.methodsConsideredSynthetic(symbol)

    override def isFinal: Boolean = symbol.flags.is(Flags.Final)
    // `abstract override` members carry only `AbsOverride`, neither `Deferred` nor `Override`.
    override def isAbstract: Boolean = symbol.flags.is(Flags.Deferred) || symbol.flags.is(UntypedMethod.absOverrideFlag)
    override def isOverride: Boolean = symbol.flags.is(Flags.Override) || symbol.flags.is(UntypedMethod.absOverrideFlag)

    override def isPrivate: Boolean =
      (symbol.flags.is(Flags.Private) || symbol.flags.is(Flags.PrivateLocal)) &&
        symbol.privateWithin.isEmpty
    override def isProtected: Boolean =
      symbol.flags.is(Flags.Protected) &&
        symbol.protectedWithin.isEmpty
    // The qualifier of `private[SomeObject]` is the object's module class, named `SomeObject$`.
    override def privateWithin: Option[String] = symbol.privateWithin.map(_.typeSymbol.name.stripSuffix("$"))
    override def protectedWithin: Option[String] = symbol.protectedWithin.map(_.typeSymbol.name.stripSuffix("$"))
    override def isAvailable(scope: Accessible): Boolean = symbolAvailable(symbol, scope)

    private def paramTypePrintsImpl(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): (List[List[(String, String)]], String) = {
      if symbol.isNoSymbol then {
        val params = parameters.map(_.toList.map { case (n, _) => (n, "?") })
        return (
          params,
          if hl.TypeDefColor.isEmpty then instanceTpe.plainPrint else hl.highlightTypeDef(instanceTpe.plainPrint)
        )
      }
      val rawMemberType = safeMemberType(instanceTpe, symbol).widenByName
      val memberType =
        if isConstructor && classTypeArgs(instanceTpe).nonEmpty then UntypedParameters.applyClassTypeArgs(
          instanceTpe,
          rawMemberType,
          classTypeArgs(instanceTpe)
        )
        else rawMemberType
      def typePrint(t: TypeRepr): String = {
        val raw = t match {
          case AppliedType(tycon, List(elem)) if tycon.typeSymbol == defn.RepeatedParamClass =>
            s"${elem.plainPrint}*"
          case ByNameType(underlying) => s"=> ${underlying.plainPrint}"
          case AnnotatedType(underlying, ann) if ann.tpe.typeSymbol == repeatedAnnotationSymbol =>
            underlying.typeArgs.headOption.map(elem => s"${elem.plainPrint}*").getOrElse(underlying.plainPrint)
          case _ => t.plainPrint
        }
        if hl.TypeDefColor.isEmpty then raw else hl.highlightTypeDef(raw)
      }
      def collectParamLists(tpe: TypeRepr): (List[List[(String, String)]], String) = tpe match {
        case mt: MethodType =>
          val paramPairs = mt.paramNames.zip(mt.paramTypes).map { case (n, t) => (n, typePrint(t)) }
          val (rest, ret) = collectParamLists(mt.resType)
          (paramPairs :: rest, ret)
        case pt: PolyType => collectParamLists(pt.resType)
        case other        => (Nil, typePrint(other))
      }
      collectParamLists(memberType)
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
      if symbol.isNoSymbol then {
        return parameters.map { pl =>
          "(" + pl.map { case (n, _) => s"${hl.highlightValDef(n)}: ?" }.mkString(", ") + ")"
        }
      }
      val (paramListsWithTypes, _) = paramTypePrintsImpl(instanceTpe, hl)

      def renderTypeParam(tp: Symbol): String = {
        val tpName = UntypedTypeParameter.name(tp)
        val coloredName = if hl.TypeDefColor.isEmpty then tpName else hl.highlightTypeDef(tpName)
        val upper = UntypedTypeParameter.upperBoundPrint(tp)
        val lower = UntypedTypeParameter.lowerBoundPrint(tp)
        val isTopBound =
          upper == "scala.Any" || upper.startsWith("scala.Any[") || upper.contains("@") || upper.startsWith("[")
        val isBottomBound = lower == "scala.Nothing" || lower.contains("@") || lower.startsWith("[")
        val coloredUpper = if hl.TypeDefColor.isEmpty then upper else hl.highlightTypeDef(upper)
        val coloredLower = if hl.TypeDefColor.isEmpty then lower else hl.highlightTypeDef(lower)
        if !isTopBound && !isBottomBound then s"$coloredName >: $coloredLower <: $coloredUpper"
        else if !isTopBound then s"$coloredName <: $coloredUpper"
        else if !isBottomBound then s"$coloredName >: $coloredLower"
        else coloredName
      }

      if isConstructor then {
        paramListsWithTypes.zip(parameters).map { case (typedList, untypedList) =>
          "(" + typedList
            .map { case (pName, pType) =>
              val default = untypedList.get(pName).filter(_.hasDefault).map(_ => " = <default>").getOrElse("")
              s"${hl.highlightValDef(pName)}: $pType$default"
            }
            .mkString(", ") + ")"
        }
      } else {
        val paramss = symbol.paramSymss
        var valueListIdx = 0
        val segments = List.newBuilder[String]

        paramss.foreach { paramList =>
          if paramList.exists(_.isType) then {
            segments += "[" + paramList.map(renderTypeParam).mkString(", ") + "]"
          } else {
            if valueListIdx < paramListsWithTypes.length then {
              val typedList = paramListsWithTypes(valueListIdx)
              val untypedList =
                if valueListIdx < parameters.length then parameters(valueListIdx)
                else ListMap.empty[String, UntypedParameter]
              segments += "(" + typedList
                .map { case (pName, pType) =>
                  val default = untypedList.get(pName).filter(_.hasDefault).map(_ => " = <default>").getOrElse("")
                  s"${hl.highlightValDef(pName)}: $pType$default"
                }
                .mkString(", ") + ")"
            } else {
              segments += "(" + paramList.map(p => hl.highlightValDef(p.name)).mkString(", ") + ")"
            }
            valueListIdx += 1
          }
        }
        segments.result()
      }
    }

    override def signatureSegments(instanceTpe: UntypedType): List[String] =
      signatureSegmentsImpl(instanceTpe, hearth.treeprinter.SyntaxHighlight.plain)

    override def signatureSegments(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): List[String] =
      signatureSegmentsImpl(instanceTpe, hl)

    // Each lookup builds a fresh wrapper, so reference equality would make the same member unequal to itself.
    override def equals(that: Any): Boolean = that match {
      case that: UntypedMethod => symbol == that.symbol
      case _                   => false
    }
    override def hashCode: Int = symbol.hashCode
  }

  // NamedTuples (Scala 3.7+) are opaque type aliases, and generic tuples (`Int *: String *: EmptyTuple`, tuples of more
  // than 22 elements) are typed with the abstract class `*:`, so neither has a constructor symbol we could call: we
  // synthesize one that builds the runtime tuple and casts it to the tuple's type.

  /** Synthetic parameter of a synthetic tuple constructor — carries its type directly instead of using a Symbol. */
  final private class SyntheticTupleParameter(
      override val method: UntypedMethod,
      override val index: Int,
      val fieldName: String,
      val fieldType: TypeRepr
  ) extends UntypedParameter(method, Symbol.noSymbol, index) {
    override def name: String = fieldName
    override def position: Option[Position] = None
    override def annotations: List[UntypedExpr] = Nil
    override def annotationTypes: List[UntypedType] = Nil
    override def isByName: Boolean = false
    override def isVararg: Boolean = false
    override def isImplicit: Boolean = false
    override def hasDefault: Boolean = false
    override def byNameUnderlying: Option[TypeRepr] = None
  }

  /** Synthetic constructor of a tuple type without a callable constructor symbol. */
  abstract private class SyntheticTupleConstructor(
      val fieldNames: List[String],
      val fieldTypes: List[TypeRepr]
  ) extends UntypedMethod(
        symbol = Symbol.noSymbol,
        invocation = Invocation.Constructor,
        isDeclared = true,
        isConstructorArgument = false,
        constructorArgumentIndex = None,
        isCaseField = false
      ) {

    /** Builds the tuple of type `instanceTpe` out of its elements, in order. */
    protected def buildTuple(instanceTpe: UntypedType, elements: List[UntypedExpr]): UntypedExpr

    override lazy val hasTypeParameters: Boolean = false
    override lazy val typeParameters: UntypedTypeParameters = Nil

    override lazy val parameters: UntypedParameters = {
      val params = ListMap.from(fieldNames.zip(fieldTypes).zipWithIndex.map { case ((fname, ftype), idx) =>
        fname -> new SyntheticTupleParameter(
          method = this,
          index = idx,
          fieldName = fname,
          fieldType = ftype
        )
      })
      List(params)
    }

    override def methodExpectations(instanceTpe: UntypedType): List[UntypedMethodExpectation] =
      if parameters.nonEmpty then List(UntypedMethodExpectation.NeedsValues(parameters))
      else Nil

    override def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr = unsafeApply(instanceTpe)(instance, arguments)

    override def unsafeApply(
        instanceTpe: UntypedType
    )(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr =
      buildTuple(
        instanceTpe,
        fieldNames.map { fname =>
          arguments.getOrElse(fname, hearthRequirementFailed(s"Missing argument for field '$fname'"))
        }
      )

    /** `expr.asInstanceOf[instanceTpe]` */
    final protected def castTo(instanceTpe: UntypedType, expr: scala.quoted.Expr[Any]): UntypedExpr = {
      type T
      given scala.quoted.Type[T] = instanceTpe.asType.asInstanceOf[scala.quoted.Type[T]]
      '{ $expr.asInstanceOf[T] }.asTerm
    }

    // TupleXXL (arity >= 23) has no public N-ary constructor - the runtime tuple is built via Tuple.fromArray, boxing
    // each element to Object.
    final protected def tupleFromArray(elements: List[UntypedExpr]): scala.quoted.Expr[Tuple] = {
      val boxed = elements.map(element => '{ ${ element.asExpr }.asInstanceOf[Object] })
      '{ scala.Tuple.fromArray(scala.Array[Object](${ scala.quoted.Varargs(boxed) }*)) }
    }

    override lazy val name: String = "<init>"
    override def position: Option[Position] = None
    override def annotations: List[UntypedExpr] = Nil
    override def annotationTypes: List[UntypedType] = Nil

    override def isConstructor: Boolean = true

    override def isVal: Boolean = false
    override def isVar: Boolean = false
    override def isLazy: Boolean = false
    override def isDef: Boolean = true
    override def isSynthetic: Boolean = true
    override def isImplicit: Boolean = false

    override def isFinal: Boolean = false
    override def isAbstract: Boolean = false
    override def isOverride: Boolean = false

    override def isPrivate: Boolean = false
    override def isProtected: Boolean = false
    override def privateWithin: Option[String] = None
    override def protectedWithin: Option[String] = None
    override def isAvailable(scope: Accessible): Boolean = true

    override def signatureSegments(instanceTpe: UntypedType): List[String] =
      parameters.map(pl => "(" + pl.map { case (n, _) => s"$n: ?" }.mkString(", ") + ")")
    override def signatureSegments(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): List[String] =
      parameters.map(pl => "(" + pl.map { case (n, _) => s"${hl.highlightValDef(n)}: ?" }.mkString(", ") + ")")
  }

  /** Synthetic constructor for NamedTuple types.
    *
    * Constructs the underlying regular tuple and type-ascribes it to the NamedTuple type. E.g. for
    * `(name: String, age: Int)` which is `NamedTuple[("name", "age"), (String, Int)]`, the constructor builds a
    * `Tuple2[String, Int]` and ascribes it to the NamedTuple type.
    */
  final private class SyntheticNamedTupleConstructor(
      fieldNames: List[String],
      fieldTypes: List[TypeRepr]
  ) extends SyntheticTupleConstructor(fieldNames, fieldTypes) {

    // A NamedTuple is represented at runtime by its underlying value tuple, so casting the tuple to the named-tuple
    // type is sound. We use a cast (rather than a type ascription) for the EmptyTuple/TupleXXL shapes because they
    // are not statically seen as subtypes of the (opaque) NamedTuple type.
    override protected def buildTuple(instanceTpe: UntypedType, elements: List[UntypedExpr]): UntypedExpr =
      elements.length match {
        case 0 =>
          castTo(instanceTpe, '{ scala.EmptyTuple })
        case n if n < 23 =>
          // The values type argument is a TupleN for literal named tuples, but a `*:` cons chain for
          // type-computed ones (NamedTuple.From, Tuple.Map, ...), and the `*:` class has only a nullary
          // constructor - so the runtime TupleN is built from the extracted field types, the same way
          // SyntheticGenericTupleConstructor does it, not from the values type's own constructor symbol.
          type NT
          given scala.quoted.Type[NT] = instanceTpe.asType.asInstanceOf[scala.quoted.Type[NT]]
          val tupleClass = defn.TupleClass(n)
          val tupleN = New(Inferred(tupleClass.typeRef.appliedTo(fieldTypes)))
            .select(tupleClass.primaryConstructor)
            .appliedToTypes(fieldTypes)
            .appliedToArgs(elements)
          Typed(tupleN, TypeTree.of[NT])
        case _ =>
          castTo(instanceTpe, tupleFromArray(elements))
      }
  }

  /** Synthetic constructor for generic tuples (`H *: T` chains), with parameters `_1`..`_N` as on `TupleN`.
    *
    * At runtime such a tuple is a `TupleN` up to 22 elements (built with `new TupleN(...)`) and a `TupleXXL` above
    * (built with `Tuple.fromArray`); the result is cast to the `*:` chain type.
    */
  final private class SyntheticGenericTupleConstructor(elementTypes: List[TypeRepr])
      extends SyntheticTupleConstructor(List.tabulate(elementTypes.length)(idx => s"_${idx + 1}"), elementTypes) {

    override protected def buildTuple(instanceTpe: UntypedType, elements: List[UntypedExpr]): UntypedExpr =
      if elements.length <= 22 then {
        val tupleClass = defn.TupleClass(elements.length)
        val tupleN = New(Inferred(tupleClass.typeRef.appliedTo(fieldTypes)))
          .select(tupleClass.primaryConstructor)
          .appliedToTypes(fieldTypes)
          .appliedToArgs(elements)
        castTo(instanceTpe, tupleN.asExpr)
      } else castTo(instanceTpe, tupleFromArray(elements))
  }

  /** Synthetic case field `_N` of a generic tuple.
    *
    * `TupleXXL` has no `_23` accessor (and the `*:` type exposes none at all), so the element is read with
    * `Product.productElement` and cast to its type.
    */
  final private class SyntheticGenericTupleElement(val elementIndex: Int, val elementType: TypeRepr)
      extends UntypedMethod(
        symbol = Symbol.noSymbol,
        invocation = Invocation.OnInstance,
        isDeclared = true,
        isConstructorArgument = true,
        constructorArgumentIndex = Some(elementIndex),
        isCaseField = true
      ) {

    override lazy val hasTypeParameters: Boolean = false
    override lazy val typeParameters: UntypedTypeParameters = Nil
    override lazy val parameters: UntypedParameters = Nil

    override def methodExpectations(instanceTpe: UntypedType): List[UntypedMethodExpectation] =
      List(UntypedMethodExpectation.NeedsInstance)

    override def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr = unsafeApply(instanceTpe)(instance, arguments)

    override def unsafeApply(
        instanceTpe: UntypedType
    )(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr = instance match {
      // $COVERAGE-OFF$
      case None => hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
      // $COVERAGE-ON$
      case Some(instance) =>
        type Element
        given scala.quoted.Type[Element] = elementType.asType.asInstanceOf[scala.quoted.Type[Element]]
        val index = scala.quoted.Expr(elementIndex)
        '{ ${ instance.asExprOf[Product] }.productElement($index).asInstanceOf[Element] }.asTerm
    }

    override lazy val name: String = s"_${elementIndex + 1}"
    override def position: Option[Position] = None
    override def annotations: List[UntypedExpr] = Nil
    override def annotationTypes: List[UntypedType] = Nil

    override def isConstructor: Boolean = false

    override def isVal: Boolean = true
    override def isVar: Boolean = false
    override def isLazy: Boolean = false
    override def isDef: Boolean = false
    override def isSynthetic: Boolean = false
    override def isImplicit: Boolean = false

    override def isFinal: Boolean = false
    override def isAbstract: Boolean = false
    override def isOverride: Boolean = false

    override def isPrivate: Boolean = false
    override def isProtected: Boolean = false
    override def privateWithin: Option[String] = None
    override def protectedWithin: Option[String] = None
    override def isAvailable(scope: Accessible): Boolean = true

    override def paramTypePrints(instanceTpe: UntypedType): (List[List[(String, String)]], String) =
      (Nil, elementType.plainPrint)
    override def paramTypePrints(
        instanceTpe: UntypedType,
        hl: hearth.treeprinter.SyntaxHighlight
    ): (List[List[(String, String)]], String) =
      (Nil, if hl.TypeDefColor.isEmpty then elementType.plainPrint else hl.highlightTypeDef(elementType.plainPrint))
    override def signatureSegments(instanceTpe: UntypedType): List[String] = Nil
    override def signatureSegments(instanceTpe: UntypedType, hl: hearth.treeprinter.SyntaxHighlight): List[String] =
      Nil

    // All synthetic members share `Symbol.noSymbol`, so the symbol-based equality would make every element equal.
    override def equals(that: Any): Boolean = that match {
      case that: SyntheticGenericTupleElement => elementIndex == that.elementIndex && elementType =:= that.elementType
      case _                                  => false
    }
    override def hashCode: Int = elementIndex
  }

  private def genericTupleElements(instanceTpe: UntypedType): Option[List[SyntheticGenericTupleElement]] =
    UntypedType
      .genericTupleElements(instanceTpe)
      .map(_.zipWithIndex.map { case (elementType, idx) =>
        new SyntheticGenericTupleElement(idx, elementType)
      })

  /** Extracts field names and types from a NamedTuple type.
    *
    * NamedTuple[("name", "age"), (String, Int)] has:
    *   - type args(0) = ("name", "age") — tuple of string literal types
    *   - type args(1) = (String, Int) — tuple of value types
    *
    * Returns Some((names, types)) if the type is a recognized NamedTuple, None otherwise.
    */
  private def namedTupleComponents(instanceTpe: UntypedType): Option[(List[String], List[TypeRepr])] = {
    def extractTupleElements(tpe: TypeRepr): List[TypeRepr] = tpe.dealias.simplified match {
      case AppliedType(_, args) if tpe.dealias <:< TypeRepr.of[Tuple] =>
        // For Tuple2[A, B], args = List(A, B)
        // For *:[H, T], args = List(H, T) where T is another tuple
        val base = tpe.dealias.simplified
        base match {
          case AppliedType(tycon, List(head, tail)) if tycon.typeSymbol.name == "*:" =>
            head :: extractTupleElements(tail)
          case AppliedType(_, args) =>
            args // For TupleN types, all args are the elements
        }
      case _ => Nil // EmptyTuple or unrecognized
    }

    def extractStringLiterals(tpe: TypeRepr): List[String] =
      extractTupleElements(tpe).collect { case ConstantType(StringConstant(name)) =>
        name
      }

    // Dealias so that alias forms such as `scala.NamedTuple.Empty` (= `NamedTuple[EmptyTuple, EmptyTuple]`) are
    // recognized. The empty named tuple has zero fields, so we must allow `names.length == 0`.
    dealiasRecursive(instanceTpe) match {
      case applied @ AppliedType(_, List(namesTpe, valuesTpe)) if UntypedType.isNamedTuple(applied) =>
        val names = extractStringLiterals(namesTpe)
        val types = extractTupleElements(valuesTpe)
        if names.length == types.length then Some((names, types))
        else None
      case _ => None
    }
  }

  /** A member of an opaque type's representation which is not reachable through the opaque type's upper bound -
    * callable only within `transparentWithin` (the opaque type's owner), where the opaque type is seen as its
    * representation.
    */
  final private class OpaqueRepresentationMethod(method: UntypedMethod, transparentWithin: Symbol)
      extends UntypedMethod(
        symbol = method.symbol,
        invocation = method.invocation,
        isDeclared = method.isDeclared,
        isConstructorArgument = method.isConstructorArgument,
        constructorArgumentIndex = method.constructorArgumentIndex,
        isCaseField = method.isCaseField
      ) {

    private def isCalledWithinDefiningScope: Boolean =
      Iterator.iterate(Symbol.spliceOwner)(_.owner).takeWhile(!_.isNoSymbol).contains(transparentWithin)

    override def isAvailable(scope: Accessible): Boolean = scope match {
      case Everywhere => false
      case AtCallSite => isCalledWithinDefiningScope && super.isAvailable(AtCallSite)
      case Anywhere   => true
    }
  }

  /** The `apply` of a polymorphic function type `[A] => A => R`, a member of the `PolyFunction { def apply... }`
    * refinement.
    *
    * Refinement members have no symbol, so one is synthesized from the refinement (always with a `[A](x$1: A): R`
    * signature, also on Scala 3.10+ where the refinement's `apply` returns a function instead). Its calls are emitted
    * as the typer emits them (`f.apply[A](a)`, on 3.10+ `f.apply[A].apply(a)`), since the synthesized symbol is not a
    * member of the refinement as far as the compiler is concerned.
    */
  final private class PolyFunctionApply(symbol: Symbol)
      extends UntypedMethod(
        symbol = symbol,
        invocation = Invocation.OnInstance,
        isDeclared = true,
        isConstructorArgument = false,
        constructorArgumentIndex = None,
        isCaseField = false
      ) {

    override def position: Option[Position] = None

    override def unsafeApply(
        instanceTpe: UntypedType
    )(instance: Option[UntypedExpr], arguments: UntypedArguments): UntypedExpr =
      unsafeApplyWithTypes(instanceTpe)(Map.empty, instance, arguments)

    override def unsafeApplyWithTypes(instanceTpe: UntypedType)(
        typeArgs: UntypedTypeArguments,
        instance: Option[UntypedExpr],
        arguments: UntypedArguments
    ): UntypedExpr = instance match {
      // $COVERAGE-OFF$
      case None => hearthAssertionFailed(s"Expected an instance for method $name that is called on an instance")
      // $COVERAGE-ON$
      case Some(instance) =>
        val select = Select.unique(instance, "apply")
        val typeArgTypes =
          if typeArgs.isEmpty then Nil
          else typeParameters.flatten.map(tp => typeArgs.get(tp).fold(tp.typeRef: TypeRepr)(_.Underlying.asUntyped))
        val withTypes = if typeArgTypes.nonEmpty then select.appliedToTypes(typeArgTypes) else select
        arguments.adaptToParams(instanceTpe, Some(instance), this).foldLeft(withTypes) { (function, args) =>
          function.tpe.widen match {
            case _: MethodType => function.appliedToArgs(args)
            case _             => Select.unique(function, "apply").appliedToArgs(args)
          }
        }
    }
  }

  object UntypedMethod extends UntypedMethodModule {

    private val polyFunctionApplies = scala.collection.mutable.ListBuffer.empty[(TypeRepr, UntypedMethod)]

    /** `apply` of a polymorphic function type, the same instance for the same type (methods are compared by symbol). */
    private def polyFunctionApply(instanceTpe: UntypedType): Option[UntypedMethod] =
      UntypedType.polyFunctionSignature(instanceTpe).map { case (poly, _, _, _) =>
        polyFunctionApplies.collectFirst { case (tpe, method) if tpe =:= instanceTpe => method }.getOrElse {
          val method = new PolyFunctionApply(
            Symbol.newMethod(
              Symbol.requiredClass("scala.PolyFunction"),
              "apply",
              polyFunctionApplySignature(poly),
              Flags.Method | Flags.Deferred,
              Symbol.noSymbol
            )
          )
          polyFunctionApplies += (instanceTpe -> method)
          method
        }
      }

    // `[A]: (A, B) => R` (Scala 3.10+) becomes `[A](x$1: A, x$2: B): R`, the signature of the same type on earlier
    // versions, so that the method has the same parameters and the same result on every version.
    private def polyFunctionApplySignature(poly: PolyType): PolyType = poly.resType match {
      case _: MethodType => poly
      case _             =>
        PolyType(poly.paramNames)(
          newPoly => {
            // The bounds can refer to the other type parameters (`[A, B <: A]`), which have to be rebound.
            def rebind(tpe: TypeRepr): TypeRepr = tpe match {
              case ref: ParamRef if ref.binder == poly => newPoly.param(ref.paramNum)
              case AppliedType(tycon, args)            => AppliedType(rebind(tycon), args.map(rebind))
              case AndType(left, right)                => AndType(rebind(left), rebind(right))
              case OrType(left, right)                 => OrType(rebind(left), rebind(right))
              case other                               => other
            }
            poly.paramBounds.map(bounds => TypeBounds(rebind(bounds.low), rebind(bounds.hi)))
          },
          newPoly =>
            poly.appliedTo(poly.paramNames.indices.toList.map(newPoly.param)) match {
              case AppliedType(_, args) =>
                MethodType(args.init.indices.toList.map(idx => s"x$$${idx + 1}"))(_ => args.init, _ => args.last)
              // $COVERAGE-OFF$
              case other => other
              // $COVERAGE-ON$
            }
        )
    }

    private val declarationsByOwner = scala.collection.mutable.Map.empty[Symbol, Map[Symbol, Int]]
    override protected def declarationOrder(method: UntypedMethod): Option[(String, Int)] =
      Some(declarationIndex(method)).filter(_ != Int.MaxValue).map(method.symbol.owner.fullName -> _)

    override protected def declarationIndex(method: UntypedMethod): Int = {
      val owner = if method.symbol.isNoSymbol then Symbol.noSymbol else method.symbol.owner
      if owner.isNoSymbol then Int.MaxValue
      else
        declarationsByOwner
          .getOrElseUpdate(owner, owner.declarations.zipWithIndex.toMap)
          .getOrElse(method.symbol, Int.MaxValue)
    }

    /** Whether a later parameter type or the result type of `memberType` mentions an earlier parameter (`def m(f:
      * DepFn)(out: f.Out): f.Out`).
      */
    private[untyped] def dependsOnEarlierParams(memberType: TypeRepr): Boolean = {
      // The reflection API has no type traversal, so the type shapes a parameter reference can hide in are walked here.
      def mentions(binder: TypeRepr)(tpe: TypeRepr): Boolean = {
        val loop = mentions(binder)
        tpe match {
          case ParamRef(paramBinder, _)           => paramBinder == binder
          case TermRef(qualifier, _)              => loop(qualifier)
          case TypeRef(qualifier, _)              => loop(qualifier)
          case AppliedType(tycon, args)           => loop(tycon) || args.exists(loop)
          case AndType(left, right)               => loop(left) || loop(right)
          case OrType(left, right)                => loop(left) || loop(right)
          case Refinement(parent, _, info)        => loop(parent) || loop(info)
          case AnnotatedType(underlying, _)       => loop(underlying)
          case ByNameType(underlying)             => loop(underlying)
          case TypeBounds(low, high)              => loop(low) || loop(high)
          case MethodType(_, paramTypes, result)  => paramTypes.exists(loop) || loop(result)
          case PolyType(_, bounds, result)        => bounds.exists(loop) || loop(result)
          case TypeLambda(_, bounds, result)      => bounds.exists(loop) || loop(result)
          case MatchType(bound, scrutinee, cases) => loop(bound) || loop(scrutinee) || cases.exists(loop)
          case recursive: RecursiveType           => loop(recursive.underlying)
          case _                                  => false
        }
      }
      memberType match {
        case mt: MethodType => mentions(mt)(mt.resType) || dependsOnEarlierParams(mt.resType)
        case pt: PolyType   => dependsOnEarlierParams(pt.resType)
        case _              => false
      }
    }

    // Workaround to contain @experimental (`Flags.AbsOverride` on 3.3) from polluting the whole codebase
    private[UntypedMethodsScala3] lazy val absOverrideFlag: Flags =
      Flags.getClass.getMethod("AbsOverride").invoke(Flags).asInstanceOf[Flags]

    private def parse(
        isDeclared: Boolean,
        isConstructorArgument: Boolean,
        constructorArgumentIndex: Option[Int],
        isCaseField: Boolean,
        module: Option[UntypedExpr]
    )(
        symbol: Symbol
    ): Either[String, UntypedMethod] =
      if symbol.isValDef || symbol.isDefDef then Right(
        new UntypedMethod(
          symbol = symbol,
          invocation =
            if symbol.isClassConstructor then Invocation.Constructor
            else module.map(Invocation.OnModule.apply).getOrElse(Invocation.OnInstance),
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
      // (`(implicit ev: Sync[F])`). `up.asTyped[Instance]` cannot resolve those against `Instance` (it conflates method
      // and class type parameters and can even crash), so we read the parameter types straight from the member
      // signature (class type parameters already resolved as-seen-from `Instance`, method type parameters left
      // abstract) and substitute the applied type arguments for the method's type parameters.
      val methodTypeParamSyms: List[Symbol] = untyped.typeParameters.flatten
      // Resolve parameter types with the method's own type parameters instantiated to `typeArgs` — applied arguments
      // become concrete, un-applied ones become the type parameter's own (bare) ref. We `appliedTo` the member
      // `PolyType` rather than `substituteTypes` on its inner `MethodType`, because the parameter types reference the
      // type parameters as PolyType-BOUND refs, which `substituteTypes(symbols, …)` would not touch.
      def resolvedParamTypesByName(typeArgs: UntypedTypeArguments): Map[String, TypeRepr] = {
        def collect(tpe: TypeRepr): Map[String, TypeRepr] = tpe match {
          case mt: MethodType => mt.paramNames.zip(mt.paramTypes).toMap ++ collect(mt.resType)
          case pt: PolyType   => collect(pt.resType)
          case _              => Map.empty
        }
        // When nothing is applied yet, keep the `PolyType` untouched: its BOUND parameter refs print bare (`A`, `F`),
        // matching Scala 2. Only instantiate once there are real arguments (then the applied slots become concrete).
        val applied = safeMemberType(instanceTpe, untyped.symbol) match {
          case pt: PolyType if methodTypeParamSyms.nonEmpty && typeArgs.nonEmpty =>
            pt.appliedTo(
              methodTypeParamSyms.map(tp => typeArgs.get(tp).fold(tp.typeRef: TypeRepr)(_.Underlying.asUntyped))
            )
          case other => other
        }
        collect(applied)
      }
      def resolveTypeParamClauseValues(up: UntypedParameters, typeArgs: UntypedTypeArguments): Parameters = {
        val byName = resolvedParamTypesByName(typeArgs)
        up.map(_.flatMap { case (name, param) =>
          byName.get(name).map { tpe =>
            name -> Parameter(
              asUntyped = param,
              untypedInstanceType = instanceTpe,
              tpe = normalizeRepeatedParamType(tpe).as_??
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
            if seenTypeParams then MethodExpectation.NeedsValues(resolveTypeParamClauseValues(up, typeArgs))
            else
              MethodExpectation.NeedsValues(UntypedParameters.toTypedWith[Instance](up, () => sharedTypesByParamName))
        }
      }

      val typedExpectations: List[MethodExpectation] = resolveExpectations(Map.empty)

      val hasUnresolvedTypeParams = untyped.hasTypeParameters && !untyped.isConstructor
      val totalParams: Parameters =
        if hasUnresolvedTypeParams then
        // Resolving the parameters against the instance type cannot substitute the method's own type parameters; the
        // expectations already have the parameters with those type parameters left abstract.
        typedExpectations.flatMap {
          case MethodExpectation.NeedsValues(parameters) => parameters
          case _                                         => Nil
        }
        else UntypedParameters.toTypedWith[Instance](untyped.parameters, () => sharedTypesByParamName)

      // Option-ness is decided by cheap flags; the expensive `safeMemberType` resolution inside `Some` is deferred
      // (memoized via the local lazy val) until someone actually asks the chain for `knownReturning`.
      lazy val resolvedReturnType: ?? = {
        def finalResultType(tpe: TypeRepr): TypeRepr = tpe match {
          case mt: MethodType => finalResultType(mt.resType)
          case pt: PolyType   => finalResultType(pt.resType)
          case other          => other
        }
        val memberType = safeMemberType(instanceTpe, untyped.symbol).widenByName
        // E.g. the case-field accessor of a vararg parameter would otherwise return `scala.<repeated>[A]`.
        normalizeRepeatedParamType(finalResultType(memberType)).as_??
      }
      val returnType: Option[() => ??] =
        if hasUnresolvedTypeParams then None
        else
          untyped match {
            case element: SyntheticGenericTupleElement => Some(() => element.elementType.as_??)
            case _ if untyped.symbol.isNoSymbol        => Some(() => instanceTpe.as_??)
            case _ if untyped.isConstructor            => Some(() => instanceTpe.as_??)
            case _                                     => Some(() => resolvedReturnType)
          }
      // A generic method's return type references its own type parameters - instantiate them once ALL are applied.
      // Each `PolyType` (several with clause interleaving: `def f[A](a: A)[B]: ...`) is applied to its own
      // parameters, taken in declaration order (the order of `methodTypeParamSyms`).
      def resolveReturnType(typeArgs: UntypedTypeArguments): Option[() => ??] =
        if !hasUnresolvedTypeParams || !methodTypeParamSyms.forall(typeArgs.contains) then None
        else
          Some { () =>
            def instantiate(tpe: TypeRepr, args: List[TypeRepr]): TypeRepr = tpe match {
              case mt: MethodType => instantiate(mt.resType, args)
              case pt: PolyType   =>
                val (own, rest) = args.splitAt(pt.paramNames.size)
                instantiate(pt.appliedTo(own), rest)
              case other => other.widenByName
            }
            val args = methodTypeParamSyms.map(tp => typeArgs(tp).Underlying.asUntyped: TypeRepr)
            val memberType = safeMemberType(instanceTpe, untyped.symbol).widenByName
            normalizeRepeatedParamType(instantiate(memberType, args)).as_??
          }

      // Whether the later parameter types or the result type of the method mention its earlier parameters
      // (`def m(f: DepFn)(out: f.Out): f.Out`); such a type is expected of the argument passed for that parameter, not
      // of the parameter itself.
      lazy val hasDependentTypes: Boolean =
        !untyped.isConstructor && !untyped.symbol.isNoSymbol &&
          UntypedMethod.dependsOnEarlierParams(safeMemberType(instanceTpe, untyped.symbol))
      // The argument trees are always typed on Scala 3, so the separately passed argument types are not needed.
      val resolveForValueArgs: (
          UntypedTypeArguments,
          UntypedArguments,
          Map[String, ??]
      ) => Option[(List[MethodExpectation], Option[() => ??])] = (typeArgs, args, _) =>
        Option.when(hasDependentTypes) {
          // The compiler types an application by substituting the arguments for the parameters (a stable argument as
          // its path, any other approximated by its type), so typing a never-emitted application of the method
          // resolves the clauses that follow the applied ones.
          def standIn(tpe: TypeRepr): Term = Typed(Literal(NullConstant()), Inferred(tpe))
          val receiver = untyped.invocation match {
            case Invocation.OnModule(module) => module
            case _                           => standIn(instanceTpe)
          }
          def applyClauses(fn: Term, remainingTypeParams: List[Symbol]): TypeRepr = fn.tpe.widen match {
            case pt: PolyType =>
              val (own, rest) = remainingTypeParams.splitAt(pt.paramNames.size)
              if own.forall(typeArgs.contains) then applyClauses(
                fn.appliedToTypes(own.map(tp => typeArgs(tp).Underlying.asUntyped: TypeRepr)),
                rest
              )
              else pt
            case mt: MethodType if mt.paramNames.isEmpty || mt.paramNames.exists(args.contains) =>
              val argTerms = mt.paramNames.zip(mt.paramTypes).map { case (name, paramType) =>
                args.getOrElse(name, standIn(paramType))
              }
              applyClauses(Apply(fn, argTerms), remainingTypeParams)
            case other => other
          }
          val remaining = applyClauses(receiver.select(untyped.symbol), methodTypeParamSyms)
          def collect(tpe: TypeRepr): Map[String, TypeRepr] = tpe match {
            case mt: MethodType => mt.paramNames.zip(mt.paramTypes).toMap ++ collect(mt.resType)
            case pt: PolyType   => collect(pt.resType)
            case _              => Map.empty
          }
          val remainingTypesByName = collect(remaining)
          val expectations = resolveExpectations(typeArgs).map {
            case MethodExpectation.NeedsValues(parameters) =>
              MethodExpectation.NeedsValues(parameters.map(_.map { case (name, param) =>
                name -> remainingTypesByName.get(name).fold(param) { tpe =>
                  Parameter(
                    asUntyped = param.asUntyped,
                    untypedInstanceType = instanceTpe,
                    tpe = normalizeRepeatedParamType(tpe).as_??
                  )
                }
              }))
            case other => other
          }
          val returnType: Option[() => ??] = remaining match {
            case _: MethodType | _: PolyType => None
            case result                      => Some(() => normalizeRepeatedParamType(result.widenByName).as_??)
          }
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

    // A Scala 3 trait has a constructor symbol (for trait parameters), but it cannot be called with `new`.
    private def isTraitConstructor(ctor: Symbol): Boolean = ctor.owner.flags.is(Flags.Trait)

    override def primaryConstructor(instanceTpe: UntypedType): Option[UntypedMethod] =
      namedTupleComponents(instanceTpe) match {
        case Some((names, types)) => Some(new SyntheticNamedTupleConstructor(names, types))
        case None                 =>
          UntypedType.genericTupleElements(instanceTpe) match {
            case Some(elementTypes) => Some(new SyntheticGenericTupleConstructor(elementTypes))
            case None               =>
              // Dealias so that an `export`-created alias (`export Inner.Foo`) resolves to the underlying class symbol -
              // otherwise `typeSymbol` is the alias and reports no constructors. Scala 2's `typeSymbol` auto-dealiases.
              Option(dealiasRecursive(instanceTpe).typeSymbol.primaryConstructor)
                .filterNot(ctor => ctor.isNoSymbol || isTraitConstructor(ctor))
                .flatMap(
                  UntypedMethod
                    .parseOption(
                      isDeclared = true,
                      isConstructorArgument = false,
                      constructorArgumentIndex = None,
                      isCaseField = false,
                      module = None
                    )
                )
          }
      }
    override def constructors(instanceTpe: UntypedType): List[UntypedMethod] =
      namedTupleComponents(instanceTpe) match {
        case Some((names, types)) => List(new SyntheticNamedTupleConstructor(names, types))
        case None if UntypedType.genericTupleElements(instanceTpe).isDefined => primaryConstructor(instanceTpe).toList
        // Outside of its defining scope an opaque type has no constructors, but its symbol's `declarations` are those of
        // the underlying class (`opaque type Name = String` would report all `java.lang.String` constructors, which
        // `CtorLikes` would then use to emit an uncompilable `new Name(...)`).
        case None if UntypedType.isOpaqueType(instanceTpe) => Nil
        case None                                          =>
          dealiasRecursive(instanceTpe).typeSymbol.declarations // dealias for `export`-created aliases
            .filterNot(_.isNoSymbol)
            .filter(ctor => ctor.isClassConstructor && !isTraitConstructor(ctor))
            .flatMap(
              UntypedMethod
                .parseOption(
                  isDeclared = true,
                  isConstructorArgument = false,
                  constructorArgumentIndex = None,
                  isCaseField = false,
                  module = None
                )
            )
      }
    override def methods(instanceTpe: UntypedType): List[UntypedMethod] =
      sortMethods(unsortedMethods(instanceTpe))

    override def unsortedMethods(instanceTpe: UntypedType): List[UntypedMethod] =
      unsortedMethodsMatching(instanceTpe)(_ => true)

    override private[hearth] def implicitMethods(instanceTpe: UntypedType): List[UntypedMethod] =
      unsortedMethodsMatching(instanceTpe, fromDeclarations = true)(isImplicitSymbol).filter(_.isImplicit)

    override private[hearth] def unsortedMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod] =
      unsortedMethodsMatching(instanceTpe, fromDeclarations = true)(_.name == name).filter(_.name == name)

    override private[hearth] def implicitMethodsNamed(instanceTpe: UntypedType, name: String): List[UntypedMethod] =
      // The name is compared first: reading the flags completes the symbol, the name does not.
      unsortedMethodsMatching(instanceTpe, fromDeclarations = true)(s => s.name == name && isImplicitSymbol(s))
        .filter(m => m.isImplicit && m.name == name)

    private def isImplicitSymbol(s: Symbol): Boolean = s.flags.is(Flags.Implicit) || s.flags.is(Flags.Given)

    /** What `unsortedMethods(instanceTpe).filter(_.symbol == symbol)` gives, without describing every other member. */
    private[hearth] def unsortedMethodsOfSymbol(instanceTpe: UntypedType, symbol: Symbol): List[UntypedMethod] = {
      val found = unsortedMethodsMatching(instanceTpe, fromDeclarations = true)(_ == symbol).filter(_.symbol == symbol)
      if found.nonEmpty then found else unsortedMethods(instanceTpe).filter(_.symbol == symbol)
    }

    override private[hearth] def unsortedCaseFields(instanceTpe: UntypedType): List[UntypedMethod] = {
      val cls = dealiasRecursive(instanceTpe).typeSymbol
      val caseFieldNames = cls.caseFields.iterator.map(_.name).toSet
      // The owner is checked before anything else: reading the flags of a companion's `val` completes it, and one
      // whose type is inferred from this very expansion cannot be completed yet.
      unsortedMethodsMatching(instanceTpe, fromDeclarations = true)(s => s.owner == cls && caseFieldNames(s.name))
        .filter(_.isCaseField)
    }

    // `wanted` drops member symbols before they are described, as a cheaper equivalent of filtering the result.
    private def unsortedMethodsMatching(instanceTpe: UntypedType, fromDeclarations: Boolean = false)(
        wanted: Symbol => Boolean
    ): List[UntypedMethod] =
      instanceTpe match {
        // An intersection `A & B` (an `AndType`) has `NoSymbol` as its `typeSymbol`, so the single-symbol member walk in
        // `unsortedMethodsOfSingleSymbol` reads nothing and the accessors declared by the parts (`name`, `age`, ...)
        // vanish entirely. A value of `A & B` exposes the members of BOTH parts, so union them,
        // deduplicating members shared via a common parent (e.g. `Object`'s methods) by their underlying symbol. Mirrors
        // the `AndType` branch already in `parents`/`baseClasses`.
        case AndType(left, right) =>
          val seen = scala.collection.mutable.Set.empty[Symbol]
          (unsortedMethodsMatching(left, fromDeclarations)(wanted) ++
            unsortedMethodsMatching(right, fromDeclarations)(wanted)).filter(m => seen.add(m.symbol))
        case _ if UntypedType.isOpaqueType(instanceTpe) =>
          gateOpaqueRepresentationMembers(
            instanceTpe,
            unsortedMethodsOfSingleSymbol(instanceTpe, wanted, fromDeclarations)
          )
        case _ =>
          unsortedMethodsOfSingleSymbol(instanceTpe, wanted, fromDeclarations) ++
            genericTupleElements(instanceTpe).getOrElse(Nil) ++
            polyFunctionApply(instanceTpe)
      }

    // Outside of its defining scope an opaque type is NOT its representation: on `opaque type Name = String` one cannot
    // call `name.toLowerCase` - only the members of its declared upper bound (`opaque type Name <: String = String`
    // exposes all of `String`'s members, `opaque type Name = String` only `Any`'s). Yet the opaque type's symbol reports
    // the representation's members. We keep listing them (they ARE callable within the defining scope), but members not
    // reachable through the bound become available only at call sites within the opaque type's owner (where the opaque
    // type is transparent) - so `isAvailable(Everywhere)`/`isAvailable(AtCallSite)` filter them out.
    private def gateOpaqueRepresentationMembers(
        instanceTpe: UntypedType,
        members: List[UntypedMethod]
    ): List[UntypedMethod] = {
      // Seen from outside the defining scope, the base classes of an opaque type are those of its upper bound.
      val boundClasses = typeReprBaseClasses(instanceTpe).toSet
      def reachableThroughBound(symbol: Symbol): Boolean =
        boundClasses(symbol.owner) || symbol.allOverriddenSymbols.exists(overridden => boundClasses(overridden.owner))
      val transparentWithin = instanceTpe.dealias.typeSymbol.owner
      members.map {
        case method if method.invocation == Invocation.OnInstance && !reachableThroughBound(method.symbol) =>
          new OpaqueRepresentationMethod(method, transparentWithin)
        case method => method
      }
    }

    // `methodMembers`/`fieldMembers` compute the denotation of every member of the type (also of the ones filtered out)
    // on every call, which costs the most on the companions with an instance for every type, whose implicits searches
    // ignore. A few members are found faster in the declarations of the base classes, with the rules that make them
    // members: an inherited private one is not, and an overriding member hides the overridden one.
    private def declaredMembersMatching(cls: Symbol, wanted: Symbol => Boolean): List[Symbol] = {
      val kept = scala.collection.mutable.ListBuffer.empty[Symbol]
      UntypedType.baseClasses(cls.typeRef).iterator.map(_.typeSymbol).foreach { baseClass =>
        baseClass.declarations.foreach { member =>
          if member.isTerm && !member.isNoSymbol && wanted(member) &&
          (baseClass == cls || !member.flags.is(Flags.Private))
          then kept.indexWhere(other => other.name == member.name && hides(cls, other, member)) match {
            case -1 => kept += member
            // An abstract member and a concrete one of the same signature are one member: the concrete one.
            case index if kept(index).flags.is(Flags.Deferred) && !member.flags.is(Flags.Deferred) =>
              kept(index) = member
            case _ => ()
          }
        }
      }
      // As in the listing of all members: a re-taken constructor parameter gives way to the inherited accessor.
      kept.filterNot { member =>
        member.owner == cls && member.flags.is(Flags.ParamAccessor) && member.flags.is(Flags.Private) &&
        kept.exists(other => other.owner != cls && other.name == member.name)
      }.toList
    }

    // `List`'s `apply(n: Int)` (from `LinearSeqOps`) does not override `Function1`'s `apply(v1: T1)` where it is
    // declared, but in `List` it implements both: members of the same signature in the class are one member.
    private def hides(cls: Symbol, member: Symbol, other: Symbol): Boolean =
      member.allOverriddenSymbols.contains(other) || (!member.flags.is(Flags.Private) &&
        scala.util.Try(cls.typeRef.memberType(member) =:= cls.typeRef.memberType(other)).getOrElse(false))

    private def unsortedMethodsOfSingleSymbol(
        instanceTpe: UntypedType,
        wanted: Symbol => Boolean,
        fromDeclarationsIfScala: Boolean
    ): List[UntypedMethod] = {
      // An alias's own symbol has no case fields nor primary constructor; those of the aliased class do.
      val symbol = dealiasRecursive(instanceTpe).typeSymbol
      // Java classes also see the static members of their superclasses, which are not among their declarations.
      val fromDeclarations = fromDeclarationsIfScala && !symbol.flags.is(Flags.JavaDefined)
      // `fieldMembers` only returns the type's OWN fields, so `val` fields inherited from parent CLASSES (e.g. the
      // constructor vals of an abstract parent) are neither methods nor own fields and would vanish entirely. Walk the
      // base classes and pick up their public, non-synthetic fields, deduplicating by name (closest class wins, since
      // `baseClasses` is ordered subclass-first) and never shadowing an own member. Scala 2's `.members` already sees
      // them. `UntypedType.baseClasses` is used explicitly to avoid the extension-shadowing footgun.
      // `fieldMembers` computes member denotations, which is expensive, so skip the base classes that cannot
      // contribute: the type itself (its fields are already in `ownMembers` and would be deduplicated by `seenNames`
      // below) and the universal parents, which declare no public fields.
      val inheritedPublicFieldCandidates =
        if fromDeclarations then Nil
        else
          UntypedType
            .baseClasses(instanceTpe)
            .iterator
            .map(_.typeSymbol)
            .filterNot(bc => bc == symbol || fieldlessUniversalParents(bc))
            .flatMap(_.fieldMembers)
            .filter(f => !f.isNoSymbol && !f.flags.is(Flags.Private) && !f.flags.is(Flags.Synthetic))
            .toList
      val inheritedPublicFieldNames = inheritedPublicFieldCandidates.iterator.map(_.name).toSet
      // When a subclass re-takes a constructor param and only passes it to `super` (e.g. `class
      // IdStatusEntity(id: Long, ...) extends AbstractIdStatusEntity(id, ...)`), Scala 3 keeps it as a `private[this]`
      // `ParamAccessor` field. Such a field would `seenNames`-shadow the genuine PUBLIC inherited accessor of the same
      // name, leaving the listing with an unavailable, "declared" member (isAvailable=false, isInherited=false). Drop it
      // ONLY in that shadowing case — a private param-accessor that is NOT hiding an inherited accessor (an ordinary
      // constructor argument) must still be listed. Scala 2 never retains these, so this also aligns the platforms.
      def shadowsInheritedAccessor(f: Symbol): Boolean =
        f.flags.is(Flags.ParamAccessor) && f.flags.is(Flags.Private) && inheritedPublicFieldNames(f.name)
      val ownMembers =
        if fromDeclarations then declaredMembersMatching(symbol, wanted)
        else symbol.methodMembers ++ symbol.fieldMembers.filterNot(shadowsInheritedAccessor)
      val seenNames = scala.collection.mutable.Set.from(ownMembers.iterator.map(_.name))
      val inheritedFields = inheritedPublicFieldCandidates.filter(f => seenNames.add(f.name))
      // Defined in the type or its parent, or synthetic
      val classMembers = ownMembers ++ inheritedFields
      // Defined exactly in the type
      val classDeclared = symbol.declaredMethods.toSet ++ symbol.declaredFields.toSet ++ declaredByJvmOrScala(symbol)

      val (members, declared, moduleBySymbol) = instanceTpe.companionObject
        .map { case (companionTpe, companionRef) =>
          val companionSymbol = companionTpe.typeSymbol
          // Defined in the companion object or its parent, or synthetic
          val companionMembers =
            (if fromDeclarations then declaredMembersMatching(companionSymbol, wanted)
             else companionSymbol.methodMembers ++ companionSymbol.fieldMembers).filterNot(methodsSkippedInCompanion)
          // Defined exactly in the companion object
          val companionDeclared =
            (companionSymbol.declaredMethods.toSet ++ companionSymbol.declaredFields.toSet ++ declaredByJvmOrScala(
              companionSymbol
            )).filterNot(methodsSkippedInCompanion)

          val allMembers = classMembers ++ companionMembers
          val allDeclared = classDeclared ++ companionDeclared
          val moduleBySymbol = companionMembers.iterator.map(_ -> companionRef).toMap[Symbol, UntypedExpr]
          (allMembers, allDeclared, moduleBySymbol)
        }
        .getOrElse((classMembers, classDeclared, Map.empty[Symbol, UntypedExpr]))

      val constructorArguments: Map[String, Int] = (for {
        primaryConstructor <- Option(symbol.primaryConstructor).toList
        if !primaryConstructor.isNoSymbol
        (argument, idx) <- primaryConstructor.paramSymss.filterNot(_.exists(_.isType)).flatten.zipWithIndex
      } yield argument.name -> idx).toMap
      val caseFields = (for {
        field <- symbol.caseFields
        if !field.isNoSymbol
      } yield field.name).toSet

      members
        .filterNot(_.isNoSymbol)
        .filter(wanted)
        .filterNot(_.isClassConstructor) // Constructors are handled by `primaryConstructor` and `constructors`
        .filterNot { s =>
          val name = s.name
          // A generated `apply` only forwards to the constructor, so it is noise among the methods of the CLASS (where
          // the companion's members are merged in). On the companion object's own type it is a genuine member, though:
          // what `Tuple2(a, b)` and `(a, b)` call, and what Scala 2 lists there too.
          (name == "apply" && s.flags.is(Flags.Synthetic) && moduleBySymbol.contains(s)) ||
          name.contains("$default$") || // Default parameters are methods, but we don't want them
          name == "<clinit>" || // Class static initializer is a method, but we don't want it
          isScala2LocalField(s)
        }
        .filterNot(excludedMethods)
        .flatMap { s =>
          val isSetter = s.name.endsWith("_=")
          val fieldName = if isSetter then s.name.dropRight(2) else s.name
          // Fields are matched by name, and a method can overload a field's name (`def paths(p: Paths)` next to the
          // field `paths`): only the member without value parameters is the field itself.
          val isField = !isSetter && !(s.isDefDef && s.paramSymss.exists(_.exists(_.isTerm)))
          val module = moduleBySymbol.get(s)
          // A companion member can be named like a constructor argument, but it is not one.
          val isOwnField = isField && module.isEmpty
          UntypedMethod.parseOption(
            isDeclared = declared(s) && !methodsConsideredSynthetic(s),
            isConstructorArgument = constructorArguments.contains(fieldName) && isOwnField,
            constructorArgumentIndex = if isOwnField then constructorArguments.get(fieldName) else None,
            isCaseField = caseFields(fieldName) && isOwnField,
            module = module
          )(s)
        }
    }

    // A class compiled by Scala 2 (e.g. `TupleN` of the Scala 2.13 standard library, used up to Scala 3.7) stores each
    // `val` in a private field named with a trailing space, next to the accessor, and marks both as case accessors - so
    // without skipping it every case field would be listed twice. Scala 2 itself never lists these fields.
    private def isScala2LocalField(symbol: Symbol): Boolean =
      symbol.isValDef && symbol.name.endsWith(" ") && symbol.flags.is(Flags.Private) &&
        symbol.owner.methodMember(symbol.name.dropRight(1)).nonEmpty

    override def defaultValue(instanceTpe: UntypedType)(param: UntypedParameter): Option[UntypedMethod] =
      if param.hasDefault
      then Some {
        val (names, invocation, decls) = param.method.invocation match {
          case Invocation.Constructor =>
            val (companionTpe, companionRef) = instanceTpe.companionObject.getOrElse {
              // $COVERAGE-OFF$ Should never happen unless someone mess around with type-level representation
              hearthAssertionFailed(s"Expected that ${instanceTpe.prettyPrint} would have a companion object")
              // $COVERAGE-ON$
            }
            val names = possibleConstructorNames
            val invocation = Invocation.OnModule(companionRef)
            val decls = companionTpe.typeSymbol
            (names, invocation, decls)
          case Invocation.OnInstance =>
            val names = List(param.method.name)
            val invocation = Invocation.OnInstance
            val decls = instanceTpe.typeSymbol
            (names, invocation, decls)
          case Invocation.OnModule(module) =>
            // For `apply` on case class companions, also try constructor names since they may share defaults
            val names =
              if param.method.name == "apply" then possibleConstructorNames
              else List(param.method.name)
            val invocation = Invocation.OnModule(module)
            // Use companionObject for proper type resolution - module.as_?? may fail for synthetic companions
            val decls = instanceTpe.companionObject
              .map(_._1.typeSymbol)
              .getOrElse(module.as_??.Underlying.asUntyped.typeSymbol)
            (names, invocation, decls)
        }

        val possibleDefaultNames = names.map(defaultValueMethodName(_, param.index + 1))
        val defaultMethod = possibleDefaultNames.flatMap(decls.declaredMethod).headOption.getOrElse {
          // $COVERAGE-OFF$ Should never happen unless someone mess around with type-level representation
          hearthAssertionFailed(
            s"Expected that ${instanceTpe.prettyPrint}'s constructor parameter `${param.name}` would have default value: attempted `${possibleDefaultNames.mkString(", ")}`, found: ${decls.declarations.mkString(", ")}"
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
      // TODO: figure out somehow if it's inherited and if it's a module
      @scala.annotation.tailrec
      def enclosingOf(symbol: Symbol): Option[UntypedMethod] =
        // not ctor, but we don't want to call it, so it doesn't matter
        if symbol.isNoSymbol then None
        // A lambda is a `$anonfun` DefDef on Scala 3, while on Scala 2 it is not a method at all.
        else if symbol.isDefDef && !symbol.isAnonymousFunction then parseCtorOption(symbol)
        else if symbol.isClassDef then parseCtorOption(symbol.primaryConstructor)
        else enclosingOf(symbol.owner)
      enclosingOf(Symbol.spliceOwner)
    }

    // When behavior between Scala 2 and 3 is different, and it makes sense to align them, we have to decide which behavior is
    // "saner" and which one needs adjustment. Below are methods used to adjust behavior on Scala 3 side.

    // Universal parents that appear in almost every type's `baseClasses` but declare no public fields,
    // so the inherited-public-field walk in `unsortedMethods` can skip their (expensive) `fieldMembers` call.
    private lazy val fieldlessUniversalParents: Set[Symbol] = Set(
      defn.ObjectClass,
      defn.AnyClass,
      defn.AnyValClass,
      Symbol.requiredClass("scala.Matchable"),
      Symbol.requiredClass("scala.Product"),
      Symbol.requiredClass("scala.Equals"),
      Symbol.requiredClass("java.io.Serializable"),
      Symbol.requiredClass("scala.reflect.Enum")
    )

    // The filter sets below all derive from java.lang.Object's members; the walk is done once (lazily - module init
    // runs on every macro expansion) and shared, instead of once per set.
    private lazy val objectClassSymbol = TypeRepr.of[java.lang.Object].typeSymbol
    private lazy val objectMethodMembers = objectClassSymbol.methodMembers

    // These methods are only available on Scala 3, and we want to align behavior with Scala 2.
    // For now we just exclude them, but in the future we might want to implement them in Scala 2.
    private lazy val excludedMethods = objectMethodMembers.filter { symbol =>
      // Both "asInstanceOf" and "isInstanceOf" exist on both Scala 2 and 3, so I am not sure why we ALSO have these on Scala 3.
      symbol.name == "$asInstanceOf$" || symbol.name == "$isInstanceOf$"
    }.toSet

    // We check if something is inherited by comparing declared methods with all methods of the type. But some methods are
    // ensured to exist, even when they do not appear in the source code, and they should not be considered "inherited".
    private lazy val declaredByJvmOrScala = Map {
      val objectExceptionNames = Set("toString", "equals", "hashCode")
      objectClassSymbol -> objectMethodMembers.filter(symbol => objectExceptionNames(symbol.name)).toSet
    }.withDefaultValue(Set.empty)

    // For these symbol.isSynthetic flag is false, but we want to consider them synthetic.
    private lazy val methodsConsideredSynthetic = {
      val names = Set("asInstanceOf", "isInstanceOf", "getClass", "synchronized", "==", "!=", "eq", "ne", "##")
      objectMethodMembers.filter(symbol => names(symbol.name)).toSet
    }

    // We do not want to include methods and fields from java.lang.Object in the companion object.
    // Because the companion class has them and we don't want to mix them when listing methods for companion class.
    private lazy val methodsSkippedInCompanion =
      (objectMethodMembers ++ objectClassSymbol.fieldMembers).toSet
  }
}
