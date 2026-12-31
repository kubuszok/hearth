package hearth
package untyped

import hearth.fp.data.*
import scala.collection.immutable.ListMap

trait UntypedTypesScala2 extends UntypedTypes { this: MacroCommonsScala2 =>

  import c.universe.*
  import Type.platformSpecific.*

  final override type UntypedType = c.Type

  object UntypedType extends UntypedTypeModule {

    object platformSpecific {

      /** Finds the actual companion symbol for the given type.
        *
        * Borrowed from Jsoniter-Scala:
        * https://github.com/plokhotnyuk/jsoniter-scala/blob/b14dbe51d3ae6752e5a9f90f1f3caf5bceb5e4b0/jsoniter-scala-macros/shared/src/main/scala/com/github/plokhotnyuk/jsoniter_scala/macros/JsonCodecMaker.scala#L462
        * which in turn Borrowed from Magnolia:
        * https://github.com/propensive/magnolia/blob/f21f2aabb49e43b372240e98ec77981662cc570c/core/shared/src/main/scala/magnolia.scala#L123-L155
        * which I believe borrowed it from AVSystem/scala-commons (?) (the first version of ownerChain that I found):
        * https://github.com/AVSystem/scala-commons/blob/51776d33d48050fc201357a83ed469da5a60dbf2/commons-macros/src/main/scala/com/avsystem/commons/macros/MacroCommons.scala#L19
        *
        * Basically, the issue is that: when you ask for a symbol of a companion object, you'll get some symbol... but
        * it might not be an object.
        *
        * When you have things like:
        * {{{
        * object Foo {
        *   object Bar {
        *     object Baz {
        *       ...
        *     }
        *   }
        * }
        * }}}
        *
        * only the outermost object is an actual object, the inner ones are not necessarily treated modules: they might
        * not contains the default values definitions, etc.
        *
        * Similarly messed up situation with classes containing objects containing classes, etc.
        *
        * This function basically finds the Symbol that can be used as an actual companion object.
        */
      def companionSymbol(untyped: UntypedType): scala.util.Try[Symbol] = {
        val sym = untyped.typeSymbol
        val comp = sym.companion
        if (comp.isModule) scala.util.Success(comp)
        // Only a local class's companion is missing from its owner's declarations, where `companion` looks; a static
        // class without one (e.g. a trait) has none, and typechecking its path to find out costs as much as a failed
        // implicit search.
        else if (sym.isStatic) scala.util.Success(NoSymbol)
        else {
          val ownerChainOf: Symbol => Iterator[Symbol] =
            s => Iterator.iterate(s)(_.owner).takeWhile(x => x != null && x != NoSymbol).toVector.reverseIterator
          val path = ownerChainOf(sym)
            .zipAll(ownerChainOf(c.internal.enclosingOwner), NoSymbol, NoSymbol)
            .dropWhile { case (x, y) => x == y }
            .takeWhile(_._1 != NoSymbol)
            .map(_._1.name.toTermName)
          // $COVERAGE-OFF$ Should never happen unless someone mess around with type-level representation
          scala.util.Try {
            if (path.isEmpty) hearthAssertionFailed(s"Cannot find a companion for ${untyped.prettyPrint}")
            else c.typecheck(path.foldLeft[Tree](Ident(path.next()))(Select(_, _)), silent = true).symbol
          }
          // $COVERAGE-ON$
        }
      }

      def subtypeName(typeSymbol: TypeSymbol): String = typeSymbol.name.decodedName.toString

      /** Applies type arguments from supertype to subtype if there are any */
      def subtypeTypeOf(instanceTpe: UntypedType, subtypeSymbol: TypeSymbol): UntypedType = {
        // Applied to its own type params, which are the same each time: `etaExpand` would create new ones, so the types
        // mentioning a param that stays undetermined could not be compared.
        val typeParams = subtypeSymbol.typeParams.toSet
        // `toTypeConstructor`, because `toType` of a higher-kinded param is `F[_]`, not `F`.
        val subtype =
          appliedType(subtypeSymbol.toType.typeConstructor, subtypeSymbol.typeParams.map(_.asType.toTypeConstructor))

        // What the type params are when `inSubtype`, a type mentioning them, is `actual`, e.g. that `X` is `Int` when
        // `List[X]` is `List[Int]`.
        def inferTypeParams(
            inSubtype: UntypedType,
            actual: UntypedType,
            found: ListMap[Symbol, UntypedType]
        ): ListMap[Symbol, UntypedType] = inSubtype.dealias match {
          case TypeRef(_, sym, args) if args.nonEmpty =>
            actual.dealias match {
              case actualRef @ TypeRef(_, actualSym, actualArgs)
                  if args.sizeIs == actualArgs.size && (typeParams(sym) || sym == actualSym) =>
                val withConstructor =
                  if (typeParams(sym) && !found.contains(sym)) found.updated(sym, actualRef.typeConstructor) else found
                args.zip(actualArgs).foldLeft(withConstructor) { case (found, (inSubtype, actual)) =>
                  inferTypeParams(inSubtype, actual, found)
                }
              case _ => found
            }
          case param if typeParams(param.typeSymbol) && !found.contains(param.typeSymbol) =>
            found.updated(param.typeSymbol, actual)
          case _ => found
        }
        val inferred = subtype
          .baseType(instanceTpe.typeSymbol)
          .typeArgs
          // dealiased: an alias' type arguments need not line up with the parent's type parameters
          .zip(instanceTpe.dealias.typeArgs)
          .foldLeft(ListMap.empty[Symbol, UntypedType]) { case (found, (inSubtype, inParent)) =>
            inferTypeParams(inSubtype, inParent, found)
          }

        throughModulePaths(
          throughInstancePrefix(
            instanceTpe,
            subtype.substituteTypes(inferred.keys.toList, inferred.values.toList)
          )
        )
      }

      /** Re-anchors a subtype's prefix at the prefix of the type asked about. A member of a trait used through a stable
        * path to an object extending it (`Obj.Member`) must be seen from that path, not from the trait's `this`
        * (`Trait.this.Member`), which is not a subtype of `Obj.Member` - so `Expr.singletonOf(child).upcast[Parent]`
        * would fail for children of a sealed type declared in a trait and asked about through a mixing-in object.
        */
      def throughInstancePrefix(instanceTpe: UntypedType, tpe: UntypedType): UntypedType = {
        // `dealias` until a fixed point: aliases of aliases (`type A = B; type B = Obj.Type`)
        def dealiasAll(t: UntypedType): UntypedType = {
          val d = t.dealias
          if (d eq t) t else dealiasAll(d)
        }
        // Only a stable value path (an object, or a val) can name the members of the type asked about from outside
        def isStableValuePath(qual: UntypedType): Boolean = qual match {
          case SingleType(_, sym) => sym != NoSymbol && !sym.isPackage && !sym.isPackageClass
          case ThisType(sym)      => sym.isModuleClass && sym.isStatic
          case _                  => false
        }
        dealiasAll(instanceTpe) match {
          case TypeRef(qual, _, _) if isStableValuePath(qual) =>
            val asked = dealiasAll(instanceTpe)
            // Symbols selected along the path from `qual` to the asked type, each paired with the prefix selecting it
            // (e.g. for `Obj.Outer.Inner` and `qual = Obj.type`: `(Outer, Obj.Outer)`, `(Inner, Obj.Outer.Inner)`).
            def pathOf(t: UntypedType, acc: List[(Symbol, UntypedType)]): List[(Symbol, UntypedType)] = t match {
              case TypeRef(pre, sym, _) => pathOf(pre, (sym, t) :: acc)
              case SingleType(pre, sym) => pathOf(pre, (sym, t) :: acc)
              case _                    => acc
            }
            val path = pathOf(asked, Nil)
            // Whether `cls.this` (the root of the child's prefix) can be named from outside at all: a class nested
            // (possibly through objects) in an instance - a trait or class - has no stable path, unlike a top-level
            // class or a member of a static object.
            def isStaticallyAddressable(cls: Symbol): Boolean = {
              def loop(s: Symbol): Boolean =
                if (s == NoSymbol || s.isPackage || s.isPackageClass) true
                else if (s.isModuleClass) loop(s.owner)
                else false
              loop(cls.owner)
            }
            // What to put in place of `ThisType(cls)` at the root of the child's prefix: `qual` itself when it is
            // already a subtype of `cls` (a member of a trait used through an object extending it), otherwise - only
            // when `cls` is not statically addressable on its own - the prefix selecting `cls` (or its companion
            // module) from `qual`.
            def replacement(cls: Symbol): Option[UntypedType] =
              if (cls.isClass && qual <:< cls.asClass.toType) Some(qual)
              else if (isStaticallyAddressable(cls)) None
              else
                path.find(_._1 == cls).map(_._2).orElse {
                  if (cls.isModuleClass)
                    path
                      .find(p =>
                        p._1.isClass && p._1.companion != NoSymbol && p._1.companion.isModule &&
                          p._1.companion.asModule.moduleClass == cls
                      )
                      .map(p => c.internal.singleType(qual, p._1.companion))
                  else None
                }
            def rewrite(t: UntypedType): UntypedType = t match {
              case ThisType(cls)           => replacement(cls).getOrElse(t)
              case TypeRef(pre, sym, args) =>
                val rewritten = rewrite(pre)
                if (rewritten eq pre) t else c.internal.typeRef(rewritten, sym, args)
              case SingleType(pre, sym) =>
                val rewritten = rewrite(pre)
                if (rewritten eq pre) t else c.internal.singleType(rewritten, sym)
              case _ => t
            }
            rewrite(tpe)
          case _ => tpe
        }
      }

      /** A type built from a symbol refers to a member of an object through the object's `this` (`Shape.this.Empty`),
        * which is valid only inside that object. For an object nested in a class, its own path (`Suite.this.Shape`) is
        * valid wherever the class is - e.g. where a macro expands for a sealed trait declared inside a class.
        */
      def throughModulePaths(tpe: UntypedType): UntypedType = tpe match {
        // A local object (owned by a method or a block) has no path through its owner, and naming it from inside its
        // own initializer would re-enter its initialization - so its `this` stays.
        case ThisType(cls) if cls.isModuleClass && !cls.isStatic && cls.owner.isClass =>
          c.internal.singleType(throughModulePaths(c.internal.thisType(cls.owner)), cls.asClass.module)
        case TypeRef(prefix, sym, args) =>
          val rewritten = throughModulePaths(prefix)
          if (rewritten eq prefix) tpe else c.internal.typeRef(rewritten, sym, args)
        case SingleType(prefix, sym) =>
          val rewritten = throughModulePaths(prefix)
          if (rewritten eq prefix) tpe else c.internal.singleType(rewritten, sym)
        case _ => tpe
      }

      def symbolName(symbol: Symbol): String = symbol.name.decodedName.toString

      /** Whether the compiler is computing the signature of `symbol` right now - e.g. a member without a type
        * ascription whose right-hand side contains the expanded macro call. Reading its signature would be a cyclic
        * reference ("recursive value x needs type").
        */
      def isBeingTyped(symbol: Symbol): Boolean =
        symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].hasFlag(scala.reflect.internal.Flags.LOCKED)

      private val syntheticCaseAccessorName = "(.+)\\$access\\$\\d+".r

      /** The symbol whose visibility is the declared one of `symbol0`.
        *
        * For a non-public case field `b`, Scala 2 marks the public synthetic accessor `b$access$1` as the case
        * accessor, while the user-declared member keeps its declared visibility (Scala 3 has no such synthetic accessor
        * and keeps the restricted `b` as the case accessor). To report visibility consistently between the platforms,
        * we answer for the underlying user-declared member instead of the synthetic accessor.
        */
      def visibilitySymbol(symbol0: Symbol): Symbol =
        // The flag is checked first, as it is much cheaper than matching every member's name.
        if (symbol0.isMethod && symbol0.asMethod.isCaseAccessor) symbolName(symbol0) match {
          case syntheticCaseAccessorName(fieldName) =>
            symbol0.owner.typeSignature.member(TermName(fieldName)) match {
              case NoSymbol   => symbol0
              case underlying => underlying
            }
          case _ => symbol0
        }
        else symbol0

      def symbolAvailable(symbol0: Symbol, scope: Accessible): Boolean = {
        val symbol = visibilitySymbol(symbol0)

        val owner = symbol.owner
        val enclosing = c.internal.enclosingOwner

        def privateWithin: Option[Symbol] = Option(symbol.privateWithin).filterNot(_ == NoSymbol)

        def enclosings = Iterator.iterate(enclosing)(_.owner).takeWhile(_ != NoSymbol)

        // `private` (and `protected`) members can be referred to from anywhere inside the owner - its methods, vals and
        // nested definitions, which is what the enclosing owner usually is - and from the owner's companion.
        def withItsCompanions(sym: Symbol): Set[Symbol] = {
          val companions =
            if (sym.isModuleClass) {
              val module = sym.asClass.module
              List(module, module.companion)
            } else if (sym.isModule) List(sym.asModule.moduleClass, sym.companion)
            else if (sym.isClass) {
              val module = sym.companion
              List(module, if (module == NoSymbol) NoSymbol else module.asModule.moduleClass)
            } else Nil
          (sym :: companions).filter(_ != NoSymbol).toSet
        }
        def isInsideOwnerOrItsCompanion: Boolean = {
          val candidates = withItsCompanions(owner)
          enclosings.exists(candidates)
        }

        def isPublic: Boolean = symbol.isPublic
        // `private[this]` is treated like `private`, as on Scala 3, which infers it for plain `private` definitions.
        // `protected` is not extended to subclasses: there a member can be selected only on a value of the subclass'
        // type, and we do not know which value the macro will select it on.
        def isPrivateButInTheSameClass: Boolean = symbol.isPrivate && isInsideOwnerOrItsCompanion
        def isProtectedButInTheSameClass: Boolean = symbol.isProtected && isInsideOwnerOrItsCompanion
        def isPrivateWithinButInTheRightPlace: Boolean = privateWithin.exists { pw =>
          def isPackagePrivateButInTheRightPackage: Boolean = pw.isPackage && {
            val en = enclosing.fullName.toString
            val pn = pw.fullName.toString
            en == pn || en.startsWith(pn + ".")
          }
          def isClassPrivateButInsideTheClass: Boolean = !pw.isPackage && {
            val qualifiers = withItsCompanions(pw)
            enclosings.exists(qualifiers)
          }
          isPackagePrivateButInTheRightPackage || isClassPrivateButInsideTheClass
        }

        scope match {
          case Everywhere => isPublic
          case AtCallSite =>
            isPublic || isPrivateButInTheSameClass || isProtectedButInTheSameClass || isPrivateWithinButInTheRightPlace
          case Anywhere                          => true
          case Accessible.ReservedForFutureCases => false
        }
      }

      def positionOf(symbol: Symbol): Option[Position] =
        Option(symbol.pos)
          .filter(_ != NoPosition)
          // Prevent crash in case of https://github.com/scala/scala3/issues/21672
          .filter(pos => scala.util.Try(pos.start).isSuccess)

      implicit val symbolOrdering: Ordering[Symbol] = {
        val stringSorting = hearth.fp.NaturalLanguageOrdering.caseSensitive
        Ordering.by(positionOf).orElse(stringSorting.on(symbolName))
      }
    }
    import platformSpecific.*

    override def fromTyped[A: Type]: UntypedType = c.weakTypeOf[A]
    override def toTyped[A](untyped: UntypedType): Type[A] = c.WeakTypeTag(withLiteralTypes(untyped))

    // Scala 2.13 has 2 kinds of constant types: a literal type (`x: "a"`) and a foldable one (the type of a
    // `final val x = "a"`, which every reference is replaced with). Signatures read from class files and
    // `internal.constantType` give the foldable kind, so a `var` of such type spliced into the generated code would
    // have each of its uses (including the left side of an assignment) replaced with the constant.
    private def withLiteralTypes(untyped: UntypedType): UntypedType =
      if (!untyped.exists(isFoldableConstantType)) untyped
      else {
        val symbolTable = c.universe.asInstanceOf[scala.reflect.internal.SymbolTable]
        untyped.map {
          case constantType: ConstantType if isFoldableConstantType(constantType) =>
            symbolTable.LiteralType(constantType.value.asInstanceOf[symbolTable.Constant]).asInstanceOf[UntypedType]
          case other => other
        }
      }

    private def isFoldableConstantType(untyped: UntypedType): Boolean = untyped match {
      case constantType: ConstantType =>
        !constantType.isInstanceOf[scala.reflect.internal.Types#LiteralType] && (constantType.value.value match {
          case _: String | _: Boolean | _: Char | _: Byte | _: Short | _: Int | _: Long | _: Float | _: Double => true
          case _                                                                                               => false
        })
      case _ => false
    }

    override def position(untyped: UntypedType): Option[Position] =
      positionOf(untyped.typeSymbol)

    override def fromClassName(fullyQualifiedName: String): UntypedType =
      c.mirror.staticClass(fullyQualifiedName).toType

    override def fromClass(clazz: java.lang.Class[?]): UntypedType = {
      val staticClass = c.mirror.staticClass(clazz.getName)
      scala.util.Try(staticClass.toType).filter(_ != NoType).getOrElse {
        val typeSignature = staticClass.typeSignature
        if (typeSignature != NoType) typeSignature
        else {
          // $COVERAGE-OFF$
          hearthAssertionFailed(
            s"""Cannot find a type for Class ${clazz.getName}.""".stripMargin
          )
          // $COVERAGE-ON$
        }
      }
    }

    override def isInJavaLangPackage(instanceTpe: UntypedType): Boolean = {
      val sym = instanceTpe.typeSymbol
      sym != NoSymbol && sym.owner.isPackage && sym.owner.fullName == "java.lang"
    }

    override def isOpaqueType(instanceTpe: UntypedType): Boolean = false

    // Scala 2 has no opaque types, so there is never an underlying type to resolve.
    override def opaqueUnderlyingType(instanceTpe: UntypedType): Option[UntypedType] = None

    override private[hearth] def byNameUnderlying(paramTpe: UntypedType): Option[UntypedType] =
      if (paramTpe.typeSymbol == c.universe.definitions.ByNameParamClass) paramTpe.typeArgs.headOption else None

    private val overrideParameterTypesInProgress = scala.collection.mutable.Map.empty[Symbol, List[UntypedType]]
    override private[hearth] def generatedOverrideParameterTypes(method: UntypedMethod): Option[List[UntypedType]] =
      overrideParameterTypesInProgress.get(method.symbol)

    override def isProperType(instanceTpe: UntypedType): Boolean = instanceTpe.dealias match {
      case _: TypeBoundsApi | _: BoundedWildcardTypeApi => false
      case tpe                                          => !tpe.takesTypeArgs
    }

    override def isTuple(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A != NoSymbol && {
        val fullName = A.fullName
        fullName.startsWith("scala.Tuple") && {
          val suffix = fullName.stripPrefix("scala.Tuple")
          suffix.nonEmpty && suffix.forall(_.isDigit) && {
            val n = suffix.toInt
            n >= 1 && n <= 22
          }
        }
      }
    }

    override def isAbstract(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      // We use =:= to check whether A is known to be exactly of the built-in type or is it some upper bound.
      // Also exclude enumeration Value types (they're not abstract)
      A != NoSymbol &&
      (isJavaEnum(instanceTpe) || (A.isAbstract && !Type.jvmBuiltInTypes
        .exists(tpe => instanceTpe =:= tpe.Underlying.asUntyped))) &&
      !isEnumeration(instanceTpe)
    }
    override def isFinal(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A != NoSymbol && (A.isFinal || A.isModuleClass || isArray(instanceTpe))
    }
    override def isTrait(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A != NoSymbol && A.isClass && A.asClass.isTrait
    }

    override def isClass(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A != NoSymbol && (A.isClass && !isArray(instanceTpe))
    }

    override def isSealed(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      // The flags of a class which the compiler has not loaded yet do not say that it is sealed.
      if (A != NoSymbol) forceTypeSymbolInitialization(A)
      A != NoSymbol && A.isClass && A.asClass.isSealed && !isJavaEnumValue(instanceTpe)
    }
    override def isJavaEnum(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A.isJavaEnum && !javaEnumRegexpFormat.matches(instanceTpe.toString)
    }
    override def isJavaEnumValue(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A.isJavaEnum && javaEnumRegexpFormat.matches(instanceTpe.toString)
    }
    override def isEnumeration(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      if (A == NoSymbol) false
      else {
        val enumClass = c.mirror.staticClass("scala.Enumeration")
        // See through aliases of aliases (`type P2 = Planet.Planet`): the check below needs the underlying
        // `Planet.Value` type, not the outermost alias.
        def dealiasAll(tpe: UntypedType): UntypedType = {
          val d = tpe.dealias
          if (d eq tpe) tpe else dealiasAll(d)
        }
        val dealiased = dealiasAll(instanceTpe)
        // Case (a): Object extending Enumeration (e.g. WeekDay.type)
        val isEnumerationObject = A.isModuleClass &&
          A.asClass.baseClasses.contains(enumClass)
        // Case (b): Value type member of an Enumeration object (e.g. WeekDay.Value)
        // Value's owner is scala.Enumeration (the class), not the specific enum object.
        // We check the type's prefix to see if it comes through an Enumeration-extending module.
        val isEnumerationValue = !isEnumerationObject && {
          dealiased match {
            case TypeRef(prefix, sym, _) if sym.name == TypeName("Value") =>
              prefix.typeSymbol != NoSymbol && prefix.typeSymbol.isModuleClass &&
              prefix.typeSymbol.asClass.baseClasses.contains(enumClass)
            case _ =>
              // Fallback: check if the type itself is or extends scala.Enumeration#Value
              // and is accessed through an Enumeration object
              val dA = dealiased.typeSymbol
              dA.isType && dA.owner == enumClass && {
                dealiased match {
                  case TypeRef(prefix, _, _) =>
                    prefix.typeSymbol != NoSymbol && prefix.typeSymbol.isModuleClass &&
                    prefix.typeSymbol.asClass.baseClasses.contains(enumClass)
                  case _ => false
                }
              }
          }
        }
        isEnumerationObject || isEnumerationValue
      }
    }

    override def isCase(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      // TODO: make it pass true for Scala 3 case val
      A != NoSymbol && A.isClass && A.asClass.isCaseClass
    }
    override def isObject(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      A != NoSymbol && A.isClass && (A.asClass.isModule || A.asClass.isModuleClass || A.name.decodedName.toString
        .endsWith("$"))
    }
    override def isVal(instanceTpe: UntypedType): Boolean = {
      val A = instanceTpe.typeSymbol
      (isObject(instanceTpe) && A.isStatic && A.isFinal) || isJavaEnumValue(instanceTpe)
    }

    // The symbol of a compound type is a synthetic refinement class, which is public even when its parents are not.
    override def isAvailable(instanceTpe: UntypedType, scope: Accessible): Boolean =
      widenSingletons(instanceTpe).dealias match {
        case RefinedType(parents, _) => parents.forall(isAvailable(_, scope))
        case _                       => symbolAvailable(instanceTpe.typeSymbol, scope)
      }

    override def parents(instanceTpe: UntypedType): List[UntypedType] =
      // scala-reflect's `Type` has no `parents` member (only `ClassInfoType` does), so `instanceTpe.parents` would
      // resolve to Hearth's own `UntypedTypeMethods.parents` extension and recurse infinitely. A generic class's
      // signature is a `PolyType` wrapping its `ClassInfoType`, so matching only the latter would miss it.
      instanceTpe.typeSymbol.typeSignatureIn(instanceTpe) match {
        case ci: ClassInfoTypeApi => ci.parents.map(_.asSeenFrom(instanceTpe, instanceTpe.typeSymbol))
        case PolyType(_, ci: ClassInfoTypeApi @unchecked) =>
          ci.parents.map(_.asSeenFrom(instanceTpe, instanceTpe.typeSymbol))
        case _ => Nil
      }

    // The gates of the standard extensions' providers ask for the base classes of the same type one after another.
    @volatile private var lastBaseClasses: (UntypedType, List[UntypedType]) = null
    override def baseClasses(instanceTpe: UntypedType): List[UntypedType] = {
      val last = lastBaseClasses
      if (last != null && (last._1 eq instanceTpe)) last._2
      else {
        // `baseType` resolves a generic base class's type parameters against `instanceTpe` (`sym.asType.toType` would
        // give the class applied to its own, unresolved type parameters).
        val result = instanceTpe.baseClasses.map(instanceTpe.baseType)
        lastBaseClasses = (instanceTpe, result)
        result
      }
    }

    override def intersectionMembers(instanceTpe: UntypedType): Option[List[UntypedType]] = {
      // `A with B` is a compound type without declarations; with declarations (or a single parent) it is a refinement.
      def members(tpe: UntypedType): List[UntypedType] = tpe.dealias match {
        case RefinedType(parents, decls) if decls.isEmpty && parents.sizeIs >= 2 => parents.flatMap(members)
        case _                                                                   => List(tpe)
      }
      instanceTpe.dealias match {
        case compound @ RefinedType(parents, decls) if decls.isEmpty && parents.sizeIs >= 2 => Some(members(compound))
        case _                                                                              => None
      }
    }

    override def intersectionOf(members: NonEmptyList[UntypedType]): UntypedType =
      c.universe.internal.intersectionType(members.toList)

    override def typeMember(instanceTpe: UntypedType, name: String): Option[UntypedType] = {
      val member = instanceTpe.member(TypeName(name))
      if (member == NoSymbol || !member.isType || member.isClass) None
      else
        member.typeSignatureIn(instanceTpe) match {
          case TypeBounds(_, _)              => None
          case PolyType(_, TypeBounds(_, _)) => None
          case alias                         => Some(alias)
        }
    }

    override def symbolFullName(instanceTpe: UntypedType): Option[String] = {
      def namedSymbol(tpe: UntypedType): Option[Symbol] = tpe.dealias match {
        case SingleType(_, term) if term.isModule                                => Some(term.asModule.moduleClass)
        case SingleType(_, term) if term.isJavaEnum                              => Some(term)
        case ConstantType(Constant(term: Symbol)) if term.isJavaEnum             => Some(term)
        case singleton @ (SingleType(_, _) | ConstantType(_))                    => namedSymbol(singleton.widen)
        case ThisType(cls)                                                       => Some(cls)
        case AnnotatedType(_, underlying)                                        => namedSymbol(underlying)
        case ExistentialType(_, underlying)                                      => namedSymbol(underlying)
        case RefinedType(parent :: Nil, _)                                       => namedSymbol(parent)
        case TypeRef(_, sym, _) if !sym.isParameter && !sym.asType.isExistential => Some(sym)
        case _                                                                   => None
      }
      def isSkippedOwner(owner: Symbol): Boolean = {
        val name = owner.name.decodedName.toString
        (owner.isTerm && !owner.isModule && !owner.isPackage) || name == "package" || name == "<root>" ||
        name == "<empty>" || name == "_root_"
      }
      def segmentName(sym: Symbol): String = {
        val name = sym.name.decodedName.toString
        if (sym.isModuleClass && name.endsWith("$")) name.dropRight(1) else name
      }
      def ownerSegments(owner: Symbol): List[String] =
        if (owner == NoSymbol) Nil
        else if (isSkippedOwner(owner)) ownerSegments(owner.owner)
        // A module and its module class are both owners of what is nested in the object: name it once.
        else if (owner.isModule) ownerSegments(owner.owner)
        else ownerSegments(owner.owner) :+ segmentName(owner)
      namedSymbol(instanceTpe).map(sym => (ownerSegments(sym.owner) :+ segmentName(sym)).mkString("."))
    }

    override private[hearth] def refinementParents(instanceTpe: UntypedType): List[UntypedType] =
      instanceTpe.dealias match {
        case RefinedType(parents, _) => parents.flatMap(refinementParents)
        case _                       => List(instanceTpe)
      }

    // The type members that refinements fix to an alias, outer refinements last (so they win when grouped by name).
    private def refinementAliases(tpe: UntypedType): List[c.universe.Symbol] = tpe.dealias match {
      case RefinedType(parents, decls) =>
        parents.flatMap(refinementAliases) ++ decls.toList.filter(decl => decl.isType && decl.asType.isAliasType)
      case _ => Nil
    }

    private def isAbstractTypeMember(member: c.universe.Symbol): Boolean =
      member.isType && !member.isClass && member.isAbstract && !member.isParameter && !member.asType.isExistential

    override private[hearth] def abstractTypeMembers(
        targetType: UntypedType,
        parentTypes: List[UntypedType]
    ): List[UntypedAbstractTypeMember] = {
      val parents = parentTypes.flatMap(refinementParents)
      val fixedNames = (targetType :: parentTypes).flatMap(refinementAliases).map(_.name.decodedName.toString).toSet
      val typeMembers = parents.flatMap(parent => parent.members.toList.filter(_.isType).map(parent -> _))
      typeMembers
        .groupBy(_._2.name.decodedName.toString)
        .toList
        .collect {
          // A member that some parent already implements needs no definition.
          case (name, members) if members.forall { case (_, member) => isAbstractTypeMember(member) } =>
            val (parent, member) = members.head
            UntypedAbstractTypeMember(
              name = name,
              declaredIn = parent.baseType(member.owner),
              isFixedByRefinement = fixedNames(name),
              isTypeConstructor = member.asType.typeParams.nonEmpty
            )
        }
    }

    // Overridden only to keep the method with this object's own (`c.Type`) signature in the bytecode, which code
    // compiled against an earlier version calls.
    override def unsafeNewSubtype(
        targetType: UntypedType,
        parentTypes: List[UntypedType],
        constructor: Option[UntypedMethod],
        constructorArgs: List[List[UntypedExpr]],
        overrides: List[UntypedOverride]
    ): Either[NonEmptyVector[String], UntypedExpr] =
      unsafeNewSubtype(targetType, parentTypes, constructor, constructorArgs, overrides, Nil)

    override def unsafeNewSubtype(
        targetType: UntypedType,
        parentTypes0: List[UntypedType],
        constructor: Option[UntypedMethod],
        constructorArgs: List[List[UntypedExpr]],
        overrides: List[UntypedOverride],
        typeMembers: List[UntypedTypeMemberDefinition]
    ): Either[NonEmptyVector[String], UntypedExpr] = {
      import c.universe.*

      val parentTypes = parentTypes0.flatMap(refinementParents)

      // Seen from the target type, a member mentioning an inner type of a parent (`this.Embedded`) gets an existential
      // signature (`(e: _1.Embedded)Int forSome { val _1 }`) or a projection (`Parent#Embedded`), neither of which
      // overrides it. Such a member is read relative to the parents' own `this`, and the types referring to it are
      // emitted through the new instance's `this` (`this.Embedded`).
      val parentClasses: Set[Symbol] = parentTypes.flatMap(_.baseClasses).toSet
      def isParentThis(tpe: UntypedType): Boolean = tpe match {
        case ThisType(cls) => parentClasses(cls)
        case _             => false
      }
      def mentionsParentThis(tpe: UntypedType): Boolean = tpe.exists(isParentThis)
      // The typer gives a `TypeTree` without an original in the function position of an `AppliedTypeTree` the type
      // `Any`, so the type constructor is referred to by its path instead - through the `TypeRef`'s own symbol, as
      // `tpe.typeConstructor.typeSymbol` would dealias an alias constructor (`type W[A] = Any` gives `Any`) while the
      // arguments stay. An alias without a path from outside its owner is applied (dealiased) first.
      def typeConstructorTree(tpe: UntypedType): Tree = tpe match {
        case TypeRef(prefix, typeSym, _) => c.internal.gen.mkAttributedRef(prefix, typeSym)
        case _                           => TypeTree(tpe.typeConstructor)
      }
      def isNonStaticAlias(tpe: UntypedType): Boolean = tpe match {
        case TypeRef(_, typeSym, _) =>
          typeSym.isType && typeSym.asType.isAliasType && !typeSym.isStatic && (tpe.dealias ne tpe)
        case _ => false
      }
      // A parameter or result type mentioning an earlier parameter (`(f: DepFn)(out: f.Out)`) refers to the abstract
      // member's parameter symbol, so emitted as is it would not mean the override's own parameter. Such a reference is
      // emitted by name, to be resolved against the override's parameters.
      def typeTreeInNewInstance(tpe: UntypedType, ownParams: Set[Symbol]): Tree = {
        def isOwnParam(prefix: UntypedType): Boolean = prefix match {
          case SingleType(NoPrefix, param) => ownParams(param)
          case _                           => false
        }
        def paramRef(prefix: UntypedType): Tree = Ident(TermName(prefix.termSymbol.name.toString))
        def loop(tpe: UntypedType): Tree = tpe match {
          case SingleType(NoPrefix, _) if isOwnParam(tpe)           => SingletonTypeTree(paramRef(tpe))
          case TypeRef(prefix, typeSym, args) if isOwnParam(prefix) =>
            val inner = Select(paramRef(prefix), typeSym.name.toTypeName)
            if (args.isEmpty) inner else AppliedTypeTree(inner, args.map(loop))
          case TypeRef(prefix, typeSym, args) if isParentThis(prefix) =>
            val inner = Select(This(typeNames.EMPTY), typeSym.name.toTypeName)
            if (args.isEmpty) inner else AppliedTypeTree(inner, args.map(loop))
          case TypeRef(_, _, args) if args.nonEmpty && (mentionsParentThis(tpe) || tpe.exists(isOwnParam)) =>
            if (isNonStaticAlias(tpe)) loop(tpe.dealias)
            else AppliedTypeTree(typeConstructorTree(tpe), args.map(loop))
          case _ => TypeTree(tpe)
        }
        loop(tpe)
      }

      val overrideDefs: List[Tree] = overrides.map { ovr =>
        val sym = ovr.method.symbol
        // Use the symbol's ORIGINAL (encoded) name, not `ovr.method.name` (which is decoded): a symbolic member like
        // `+` is encoded as `$plus`, and a freshly built `TermName("+")` would not match the abstract member.
        val methodName = sym.name.toTermName
        def mentionsInnerTypeOfParent(tpe: UntypedType): Boolean = tpe.exists {
          case TypeRef(prefix, _, _) => isParentThis(prefix)
          case _                     => false
        }
        // Read relative to the owner's own `this`, the signature still mentions the owner's type parameters, which
        // are then replaced with the owner's type arguments as one of the parents sees it.
        def signatureInOwnerThis: c.universe.Type = {
          val owner = sym.owner.asClass
          val inOwnerThis = sym.asMethod.typeSignatureIn(owner.thisPrefix)
          (targetType :: parentTypes).iterator.map(_.baseType(owner)).find(_ != NoType) match {
            case Some(ownerAsSeenFromParent) if owner.typeParams.nonEmpty =>
              inOwnerThis.substituteTypes(owner.typeParams, ownerAsSeenFromParent.typeArgs)
            case _ => inOwnerThis
          }
        }
        val rawSig =
          if (mentionsInnerTypeOfParent(sym.typeSignature)) signatureInOwnerThis
          else sym.asMethod.typeSignatureIn(targetType)
        val paramLists = rawSig.paramLists
        val ownParams: Set[Symbol] = paramLists.flatten.toSet

        // Reconstruct the method's type parameters (for generic / polymorphic methods like `def f[T](t: T): T`).
        // The parameter types and result type computed from `typeSignatureIn` still reference the ORIGINAL
        // type-parameter symbols, so we create matching TypeDefs and substitute old symbols -> new symbols, keeping
        // the override's signature in sync with the abstract method's polymorphic signature.
        val originalTypeParams: List[Symbol] = sym.asMethod.typeParams
        val typeParamDefs: List[TypeDef] = originalTypeParams.map(tp => c.internal.typeDef(tp))
        val newTypeParamSyms: List[Symbol] = typeParamDefs.map(_.symbol)

        def subst(tpe: c.universe.Type): c.universe.Type =
          if (originalTypeParams.isEmpty) tpe
          else tpe.substituteSymbols(originalTypeParams, newTypeParamSyms)

        val (paramDefs, paramRefs) = paramLists.map { paramList =>
          // Preserve an `implicit` parameter clause: every param of an implicit clause carries the IMPLICIT flag, and
          // the ValDefs of the override must carry it too, otherwise the trailing clause becomes a second explicit
          // clause and the member stays abstract (signature mismatch).
          val clauseFlags = if (paramList.headOption.exists(_.isImplicit)) Flag.PARAM | Flag.IMPLICIT else Flag.PARAM
          paramList.map { param =>
            val paramName = TermName(param.name.toString)
            val paramType = subst(param.typeSignature)
            val vd = ValDef(Modifiers(clauseFlags), paramName, typeTreeInNewInstance(paramType, ownParams), EmptyTree)
            val ref: UntypedExpr = Ident(paramName)
            (vd, ref)
          }.unzip
        }.unzip

        val resultType = subst(rawSig.finalResultType)
        // A `this.type` result (e.g. `def chain: this.type` in a fluent builder) resolves, via `typeSignatureIn`, to
        // the PARENT type — so emitting it verbatim makes the override return the parent, which does not conform to
        // `this.type`. Detect it from the symbol's own (un-as-seen-from) signature and emit `this.type` instead, so
        // the return is the synthesized subtype's `this.type`.
        val isThisTypeReturn = sym.typeSignature.finalResultType match {
          case ThisType(owner) => owner == sym.owner
          case _               => false
        }
        // The re-bound type parameters, surfaced to the override body so it can name `T` for casts. These are the
        // NEW symbols created above, hence in scope inside the generated DefDef.
        val typeParamTypes: List[UntypedType] = newTypeParamSyms.map(_.asType.toType)

        val selfIdent: UntypedExpr = q"this"
        // The body cannot name the parent's `this` (`Parent.this.Embedded`) inside the new instance, so it gets the
        // projection (`Parent#Embedded`) instead, and its result is cast to the member's own type (`this.Embedded`),
        // which is the same class after erasure.
        val resultMentionsParentThis = mentionsParentThis(resultType)
        // Likewise the override's own parameters exist only once the generated tree is typechecked, so a result type
        // mentioning them (`f.Out`) is given to the body mentioning the abstract member's parameters, as the body's
        // parameters are typed, and the body's result is cast to the member's own result type.
        val resultMentionsOwnParams = resultType.exists {
          case SingleType(NoPrefix, param) => ownParams(param)
          case _                           => false
        }
        val resultTypeForBody =
          if (!resultMentionsParentThis) resultType
          else
            resultType.map {
              case TypeRef(prefix, typeSym, args) if isParentThis(prefix) =>
                // A type member that a refinement of the target fixes is given as the type it is fixed to.
                val memberOfTarget = targetType.member(typeSym.name)
                if (memberOfTarget.isType && memberOfTarget.asType.isAliasType)
                  c.internal.typeRef(targetType, memberOfTarget, args).dealias
                else c.internal.typeRef(targetType, typeSym, args)
              case other => other
            }
        // The body gets the parameters as untyped references. A parameter that a later type refers to is typed as the
        // abstract member's parameter itself (`f.type`), and the types referring to it keep referring to it
        // (`out: f.Out`): typed with its declared type (`DepFn[A]`), `f` would not be a path, so a call forwarding the
        // parameters could only expect `out` to have the projection `DepFn[A]#Out`. The generated tree is untyped, so
        // the compiler checks it against the override's own parameters anyway.
        val dependedOnParams = paramLists.flatten.filter { param =>
          (paramLists.flatten.map(_.typeSignature) :+ rawSig.finalResultType).exists(_.exists {
            case SingleType(NoPrefix, referenced) => referenced == param
            case _                                => false
          })
        }.toSet
        if (dependedOnParams.nonEmpty)
          overrideParameterTypesInProgress(sym) = paramLists.flatten.map { param =>
            if (dependedOnParams(param)) c.internal.singleType(NoPrefix, param)
            else
              subst(param.typeSignature) match {
                case TypeRef(_, repeated, List(element)) if repeated == definitions.RepeatedParamClass =>
                  appliedType(typeOf[scala.collection.immutable.Seq[Any]].typeConstructor, element)
                case other => other
              }
          }
        val bodyExpr0 =
          try ovr.body(selfIdent, paramRefs.flatten, resultTypeForBody, typeParamTypes, isThisTypeReturn)
          finally overrideParameterTypesInProgress -= sym

        val returnTpt: Tree = if (isThisTypeReturn) tq"this.type" else typeTreeInNewInstance(resultType, ownParams)
        val bodyExpr: Tree =
          if ((resultMentionsParentThis || resultMentionsOwnParams) && !isThisTypeReturn)
            q"($bodyExpr0).asInstanceOf[$returnTpt]"
          else bodyExpr0

        // An abstract `val` must be overridden with a `val`, not a `def` ("stable, immutable value required"). A val
        // member has no parameter lists or type parameters, so emit a plain ValDef carrying the override's body.
        if (ovr.method.isVal && paramLists.isEmpty && originalTypeParams.isEmpty)
          ValDef(Modifiers(Flag.OVERRIDE), methodName, returnTpt, bodyExpr)
        else
          DefDef(Modifiers(Flag.OVERRIDE), methodName, typeParamDefs, paramDefs, returnTpt, bodyExpr)
      }

      def typeParamDef(typeParam: Symbol): TypeDef =
        TypeDef(
          Modifiers(Flag.PARAM),
          typeParam.name.toTypeName,
          typeParam.asType.typeParams.map(typeParamDef),
          TypeBoundsTree(EmptyTree, EmptyTree)
        )
      // The right-hand side of a type constructor alias refers to the alias's own type parameters, which are new
      // `TypeDef`s here, so they are referred to by name; the rest of the type stays a `TypeTree`.
      def aliasRhsTree(rhs: UntypedType, typeParams: List[Symbol]): Tree = {
        def mentionsTypeParams(tpe: UntypedType): Boolean = tpe.exists(t => typeParams.contains(t.typeSymbol))
        def loop(tpe: UntypedType): Tree = tpe match {
          case TypeRef(_, typeSym, args) if typeParams.contains(typeSym) =>
            val ref = Ident(typeSym.name.toTypeName)
            if (args.isEmpty) ref else AppliedTypeTree(ref, args.map(loop))
          case TypeRef(_, _, args) if args.nonEmpty && mentionsTypeParams(tpe) =>
            if (isNonStaticAlias(tpe)) loop(tpe.dealias)
            else AppliedTypeTree(typeConstructorTree(tpe), args.map(loop))
          case _ => TypeTree(tpe)
        }
        loop(rhs)
      }
      val fixedAliasDefs: List[Tree] = (targetType :: parentTypes0)
        .flatMap(refinementAliases)
        .groupBy(_.name.decodedName.toString)
        .toList
        .sortBy(_._1)
        .map { case (_, aliases) =>
          val alias = aliases.last
          // A type constructor alias's info is a `PolyType` over its type parameters.
          val rhs = if (alias.asType.typeParams.isEmpty) alias.info else alias.info.resultType
          TypeDef(
            Modifiers(),
            alias.name.toTypeName,
            alias.asType.typeParams.map(typeParamDef),
            aliasRhsTree(rhs, alias.asType.typeParams)
          )
        }
      val definedTypeMemberDefs: List[Tree] = typeMembers.map {
        case UntypedTypeMemberDefinition.AliasTo(name, tpe) =>
          TypeDef(Modifiers(), TypeName(name), Nil, TypeTree(tpe))
        case UntypedTypeMemberDefinition.SameAsIn(name, source) =>
          val typeParams = parentTypes.iterator
            .map(_.member(TypeName(name)))
            .find(_ != NoSymbol)
            .fold(List.empty[Symbol])(_.asType.typeParams)
          val memberOfSource = Select(source, TypeName(name))
          val rhs =
            if (typeParams.isEmpty) memberOfSource
            else AppliedTypeTree(memberOfSource, typeParams.map(tp => Ident(tp.name.toTypeName)))
          TypeDef(Modifiers(), TypeName(name), typeParams.map(typeParamDef), rhs)
      }
      val typeMemberDefs = fixedAliasDefs ++ definedTypeMemberDefs

      val classParentTypes = parentTypes.filterNot(pt => pt.typeSymbol.isClass && pt.typeSymbol.asClass.isTrait)
      val traitParentTypes = parentTypes.filter(pt => pt.typeSymbol.isClass && pt.typeSymbol.asClass.isTrait)

      val firstParent = classParentTypes.headOption.getOrElse(parentTypes.head)
      val mixinTraits = if (classParentTypes.nonEmpty) traitParentTypes else traitParentTypes.drop(1)

      val ctorArgTrees: List[Tree] = constructorArgs.flatten
      val mixinTrees: List[Tree] = mixinTraits.map(pt => tq"$pt")

      val result: Tree =
        if (mixinTrees.isEmpty)
          q"new $firstParent(..$ctorArgTrees) { ..$typeMemberDefs; ..$overrideDefs }"
        else
          q"new $firstParent(..$ctorArgTrees) with ..$mixinTrees { ..$typeMemberDefs; ..$overrideDefs }"

      Right(result)
    }

    // Cache for type comparison results, using identity-based lookup.
    // Type objects are typically reused for the same type within a macro expansion (e.g. lazy val Type.of[Int]),
    // so identity-based caching effectively deduplicates repeated comparisons across different provider/rule calls.
    private val subtypeCache =
      new java.util.IdentityHashMap[UntypedType, java.util.IdentityHashMap[UntypedType, java.lang.Boolean]]()
    private val sameTypeCache =
      new java.util.IdentityHashMap[UntypedType, java.util.IdentityHashMap[UntypedType, java.lang.Boolean]]()

    override def isSubtypeOf(subtype: UntypedType, supertype: UntypedType): Boolean = {
      if (subtype eq supertype) return true
      // Fast negative: if the dealiased subtype is a simple TypeRef (not a refinement, constant, or
      // existential type) and the supertype is final with a different symbol, they can't be in a subtype
      // relationship (except for bottom types Nothing/Null). We must dealias + match on TypeRef to avoid
      // false negatives for type aliases that expand to intersection types (e.g. `type Byte1 = 1 with Byte`).
      subtype.dealias match {
        case TypeRef(_, subSym, Nil) =>
          val supSym = supertype.typeSymbol
          if (
            subSym != supSym && supSym != NoSymbol &&
            (supSym.isFinal || supSym.isModuleClass) && supertype.typeArgs.isEmpty &&
            subSym != c.universe.definitions.NothingClass && subSym != c.universe.definitions.NullClass
          ) return false
        case _ =>
      }
      var inner = subtypeCache.get(subtype)
      if (inner == null) {
        inner = new java.util.IdentityHashMap()
        subtypeCache.put(subtype, inner)
      }
      val cached = inner.get(supertype)
      if (cached != null) return cached.booleanValue()
      val result = subtype <:< supertype
      inner.put(supertype, java.lang.Boolean.valueOf(result))
      result
    }

    override def isSameAs(a: UntypedType, b: UntypedType): Boolean = {
      if (a eq b) return true
      // dealias is cheap - it just follows the alias chain
      val ad = a.dealias
      val bd = b.dealias
      if (ad eq bd) return true
      val adSym = symbolIdentifyingType(ad)
      val bdSym = symbolIdentifyingType(bd)
      // Fast negative: different non-NoSymbol dealiased symbols means definitely different types.
      // We do NOT use a fast positive here because same symbol doesn't guarantee same type
      // (e.g. singleton/literal types like `true` vs `Boolean`, or path-dependent types like
      // `WeekDay.Value` vs `Planet.Value`).
      if (adSym != bdSym && adSym != NoSymbol && bdSym != NoSymbol) return false
      var inner = sameTypeCache.get(a)
      if (inner == null) {
        inner = new java.util.IdentityHashMap()
        sameTypeCache.put(a, inner)
      }
      val cached = inner.get(b)
      if (cached != null) return cached.booleanValue()
      val result = a =:= b
      inner.put(b, java.lang.Boolean.valueOf(result))
      result
    }

    override def companionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] =
      if (untyped.typeSymbol.isModuleClass) None
      else
        for {
          companion <- companionSymbol(untyped).toOption.flatMap(Option(_))
          if companion != NoSymbol && companion.isModule
          companionClass <- Option(companion.asModule.moduleClass)
          if companionClass != NoSymbol && companionClass.isType
        } yield (subtypeTypeOf(untyped, companionClass.asType), companionRef(untyped, companion))

    // `q"$companion"` goes through the companion's owner (`Trait.this.Companion`), which compiles only inside that
    // owner. A class declared in a trait and used through an object extending it (`Obj.Companion`) has to be reached
    // through the stable prefix of the type instead.
    private def companionRef(untyped: UntypedType, companion: Symbol): Tree =
      if (companion.isStatic) q"$companion"
      else
        untyped.dealias match {
          case TypeRef(prefix @ SingleType(_, _), _, _) => c.internal.gen.mkAttributedRef(prefix, companion)
          case _                                        => q"$companion"
        }

    override def pseudoCompanionObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] = {
      // `dealias` until a fixed point: aliases of aliases (`type A = B; type B = Obj.Type`)
      def dealiasAll(tpe: UntypedType): UntypedType = {
        val d = tpe.dealias
        if (d eq tpe) tpe else dealiasAll(d)
      }
      def isObjectModule(module: Symbol): Boolean =
        module.isModule && !module.isPackage && module.name.decodedName.toString != "package"
      def prefixObject: Option[(UntypedType, UntypedExpr)] = dealiasAll(untyped) match {
        case TypeRef(prefix, sym, _) if sym.isType && !sym.isClass =>
          prefix match {
            case SingleType(_, module) if isObjectModule(module) =>
              Some((prefix, c.internal.gen.mkAttributedQualifier(prefix)))
            case ThisType(moduleClass) if moduleClass.isModuleClass && isObjectModule(moduleClass.asClass.module) =>
              val module = moduleClass.asClass.module
              Some((prefix, q"$module"))
            case _ => None
          }
        case _ => None
      }
      // `companionObject` only for class-backed types: for an abstract type member its fallback could resolve some
      // unrelated object by the owner path
      val classBacked = dealiasAll(widenSingletons(untyped)).typeSymbol.isClass
      (if (classBacked) companionObject(untyped) else None).orElse(prefixObject)
    }

    override def directChildren(instanceTpe: UntypedType): Option[ListMap[String, UntypedType]] =
      directChildrenList(instanceTpe).map(ListMap.from)

    override def directChildrenList(instanceTpe: UntypedType): Option[List[(String, UntypedType)]] = {
      val A = instanceTpe.typeSymbol

      if (isEnumeration(instanceTpe)) {
        enumerationObjectType(instanceTpe).flatMap { enumObjectType =>
          val enumClass = c.mirror.staticClass("scala.Enumeration")
          val valueClassSymbol = enumClass.toType.decls.find(s => s.isClass && s.name == TypeName("Value"))

          valueClassSymbol.flatMap { valueSym =>
            // Use baseClasses check instead of <:< because path-dependent types
            // (Enumeration.this.Value vs WeekDay.Value) make <:< unreliable.
            // Use .resultType to unwrap NullaryMethodType (Enumeration vals are implemented as methods).
            // `sorted` is the declaration order, also for an enumeration read from the classpath, which has no
            // positions to sort by.
            val children = enumObjectType.decls.sorted
              .filter(_.isTerm)
              .map(_.asTerm)
              .filter(t => t.isStable && !t.isPrivate)
              .filter { term =>
                val tpe = term.typeSignature.resultType
                tpe.baseClasses.contains(valueSym)
              }
              .map { term =>
                // Create singleton type (e.g. WeekDay.Mon.type) for proper type representation
                symbolName(term) -> c.universe.internal.singleType(enumObjectType, term)
              }

            if (children.isEmpty) None
            else Some(children.toList)
          }
        }
      } else if (isJavaEnum(instanceTpe)) {
        Some(
          instanceTpe.companion.decls
            .filter(_.isJavaEnum)
            .map(termSymbol => termSymbol.name.toString -> termSymbol.asTerm.typeSignature)
            .toList
        )
      } else if (isJavaEnumValue(instanceTpe)) {
        None
      } else if (isSealed(instanceTpe)) {
        forceTypeSymbolInitialization(A)

        Some(
          // calling .distinct here as `knownDirectSubclasses` returns duplicates for multiply-inherited types
          A.asClass.knownDirectSubclasses.toVector
            .map(_.asType)
            .distinct
            .sorted(symbolOrdering)
            .map(subtypeSymbol => subtypeName(subtypeSymbol) -> subtypeTypeOf(instanceTpe, subtypeSymbol))
            .toList
        )
      } else None
    }

    // The type of the object of an `Enumeration` (or of its `Value` type).
    private def enumerationObjectType(instanceTpe: UntypedType): Option[UntypedType] = {
      // See through aliases of aliases (`type P2 = Planet.Planet`): the enum object is the prefix of the DEALIASED
      // type, not of the outermost alias (whose prefix would be an unrelated object).
      def dealiasAll(tpe: UntypedType): UntypedType = {
        val d = tpe.dealias
        if (d eq tpe) tpe else dealiasAll(d)
      }
      val enumTpe = dealiasAll(instanceTpe)
      val enumA = enumTpe.typeSymbol
      if (enumA.isModuleClass) Some(enumTpe)
      else
        enumTpe match {
          case TypeRef(prefix, _, _) if prefix.typeSymbol != NoSymbol && prefix.typeSymbol.isModuleClass =>
            Some(prefix)
          case _ =>
            val owner = enumA.owner
            if (owner == NoSymbol || !owner.isModuleClass) None
            else Some(owner.asClass.toType)
        }
    }

    override def prefixObject(untyped: UntypedType): Option[(UntypedType, UntypedExpr)] = {
      def dealiasAll(tpe: UntypedType): UntypedType = {
        val d = tpe.dealias
        if (d eq tpe) tpe else dealiasAll(d)
      }
      def isObjectModule(module: Symbol): Boolean =
        module.isModule && !module.isPackage && !module.isJava && module.name.decodedName.toString != "package"
      val prefix = dealiasAll(untyped) match {
        case TypeRef(prefix, _, _) => Some(prefix)
        case SingleType(prefix, _) => Some(prefix)
        case _                     => None
      }
      prefix.flatMap {
        case path @ SingleType(_, module) if isObjectModule(module) =>
          Some((path, c.internal.gen.mkAttributedQualifier(path)))
        // `Obj.this` (the prefix of a type written inside `Obj`) compiles only inside the object, and the dealiased type
        // can end up outside of it, so the object is referred to by its path.
        case ThisType(moduleClass) if moduleClass.isModuleClass && isObjectModule(moduleClass.asClass.module) =>
          val module = moduleClass.asClass.module
          Some(
            (
              c.internal.singleType(c.internal.thisType(module.owner), module),
              c.internal.gen.mkAttributedRef(module)
            )
          )
        case _ => None
      }
    }

    override def dealias(untyped: UntypedType): UntypedType =
      untyped.dealias

    // Singleton types of stable references (`x.type` where `val x: F[A]`) have no type arguments of their own, so the
    // type-constructor primitives look at the widened (and dealiased) type instead. Non-singletons are returned as-is.
    private def widenSingletons(untyped: UntypedType): UntypedType = untyped.dealias match {
      case singleton: SingletonType => widenSingletons(singleton.widen).dealias
      case _                        => untyped
    }

    override def functionComponents(instanceTpe: UntypedType): Option[(List[UntypedType], UntypedType)] = {
      val tpe = widenSingletons(instanceTpe).dealias
      val functionClasses = definitions.FunctionClass.seq.toSet[c.universe.Symbol]
      tpe.baseClasses.collectFirst {
        case base if functionClasses(base) => tpe.baseType(base).typeArgs
      } collect { case args if args.nonEmpty => (args.init, args.last) }
    }

    override def typeConstructor(untyped: UntypedType): UntypedType =
      widenSingletons(untyped).dealias.typeConstructor

    // Dealiased like `typeConstructor`, so that both together rebuild the type even for an alias reordering its parameters.
    override def typeArguments(untyped: UntypedType): List[UntypedType] =
      widenSingletons(untyped).dealias.typeArgs

    override def applyTypeArgs(untyped: UntypedType, args: List[UntypedType]): UntypedType =
      appliedType(widenSingletons(untyped).typeConstructor, args)

    override def lambdaOver(body: UntypedType, params: List[UntypedType]): Either[String, UntypedType] = {
      val symbols = params.map { param =>
        param.dealias match {
          case TypeRef(_, symbol, Nil) if symbol.isType => Right(symbol)
          case _ => Left(s"${plainPrint(param)} is not a named type without type arguments")
        }
      }
      symbols.collectFirst { case Left(error) => error } match {
        case Some(error)                                    => Left(error)
        case None if params.isEmpty                         => Left("no types to abstract over were given")
        case None if symbols.distinct.sizeIs < symbols.size =>
          Left(s"types to abstract over are not distinct: ${params.map(plainPrint).mkString(", ")}")
        case None =>
          val paramSymbols = symbols.collect { case Right(symbol) => symbol }
          val anyKind = c.internal.typeBounds(definitions.NothingTpe, definitions.AnyTpe)
          val lambdaParams = paramSymbols.map { symbol =>
            val lambdaParam =
              c.internal.newTypeSymbol(NoSymbol, symbol.name.toTypeName, NoPosition, Flag.PARAM | Flag.DEFERRED)
            val typeParams = symbol.asType.typeParams.indices.toList.map { i =>
              val typeParam =
                c.internal.newTypeSymbol(lambdaParam, TypeName(s"X$i"), NoPosition, Flag.PARAM | Flag.DEFERRED)
              c.internal.setInfo(typeParam, anyKind)
            }
            c.internal.setInfo(
              lambdaParam,
              if (typeParams.isEmpty) anyKind else c.internal.polyType(typeParams, anyKind)
            )
          }
          val replacements = paramSymbols.zip(lambdaParams).toMap
          // `substSym` would keep the prefix of the replaced reference (`pkg.Marker` -> `pkg.F`), which is not a valid
          // reference to a lambda parameter.
          val substituted = body.map {
            case TypeRef(_, symbol, args) if replacements.contains(symbol) =>
              c.internal.typeRef(NoPrefix, replacements(symbol), args)
            case other => other
          }
          Right(c.internal.polyType(lambdaParams, substituted))
      }
    }

    override def sameTypeConstructorAs(a: UntypedType, b: UntypedType): Boolean = (a, b) match {
      // A class is its own type constructor, so the symbols can be compared without building the type constructors.
      case (TypeRef(_, aSym, _), TypeRef(_, bSym, _)) if aSym.isClass && bSym.isClass => aSym == bSym
      case _ => typeConstructor(a).typeSymbol == typeConstructor(b).typeSymbol
    }

    private val noSymbolCacheBucket = new AnyRef
    override private[hearth] def cacheBucketKey(untyped: UntypedType): AnyRef = {
      val symbol = symbolIdentifyingType(untyped.dealias)
      if (symbol == c.universe.NoSymbol) noSymbolCacheBucket else symbol
    }

    // Every compound type (`A with B`, `A { type T = Int }`) gets a refinement class symbol of its own, so 2 equal
    // compound types created separately have different symbols, which say nothing about whether they are equal.
    private def symbolIdentifyingType(dealiased: UntypedType): Symbol = dealiased match {
      case RefinedType(_, _) => NoSymbol
      case _                 => dealiased.typeSymbol
    }

    override def annotations(untyped: UntypedType): List[UntypedExpr] =
      untyped.typeSymbol.annotations.map(ann => c.untypecheck(ann.tree))
    override def annotationTypes(untyped: UntypedType): List[UntypedType] =
      untyped.typeSymbol.annotations.map(_.tree.tpe)

    // Type-position annotations live on `AnnotatedType(annotations, underlying)` wrappers (`X @Ann`), not on the type
    // symbol; stacked annotations nest, so we walk them all. Dealias so alias forms (`type Y = X @Ann`) are seen
    // through.
    private def annotatedTypeAnnotations(untyped: UntypedType): List[c.universe.Annotation] = {
      def loop(tpe: c.Type): List[c.universe.Annotation] = tpe.dealias match {
        case AnnotatedType(annots, underlying) => annots ++ loop(underlying)
        case _                                 => Nil
      }
      loop(untyped)
    }
    override def typeAnnotations(untyped: UntypedType): List[UntypedExpr] =
      annotatedTypeAnnotations(untyped).map(ann => c.untypecheck(ann.tree))
    override def typeAnnotationTypes(untyped: UntypedType): List[UntypedType] =
      annotatedTypeAnnotations(untyped).map(_.tree.tpe)
  }
}
