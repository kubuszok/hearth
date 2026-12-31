package hearth
package cq

import scala.reflect.macros.whitebox

/** The Scala 2 implementation of `@hearth.CrossMacroBundle` and `@hearth.CrossMacro` (macro annotations) and of the
  * check of an entry point's body (a def macro). Its Scala 3 counterpart is `CrossMacroPhase` of the cross-quotes
  * plugin.
  *
  * {{{
  * @CrossMacroBundle trait ShowMacros { this: MacroCommons =>
  *   def deriveShow[A: Type](config: Expr[ShowConfig]): Expr[Show[A]] = ...
  * }
  * // generated:
  * object ShowMacros {
  *   class Bundle(val c: blackbox.Context) extends MacroCommonsScala2 with ShowMacros {
  *     def deriveShow$crossMacro[A](config: c.Tree)(implicit A$crossMacroTag: c.WeakTypeTag[A]): c.Tree = ...
  *   }
  *   final class WhiteboxBundle(override val c: whitebox.Context) extends Bundle(c)
  * }
  *
  * @CrossMacro def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
  * // becomes:
  * private def derived$crossMacroCheck[A](implicit config: ShowConfig): Show[A] =
  *   hearth.internal.CrossMacroCheck[ShowMacros, Show[A]](CrossMacroBundle[ShowMacros])(_.deriveShow[A](config))
  * def derived[A](implicit config: ShowConfig): Show[A] = macro ShowMacros.Bundle.deriveShow$crossMacro[A]
  * }}}
  */
final private[hearth] class CrossMacroMacros(val c: whitebox.Context) {
  import c.universe.*
  import CrossMacroRules.*

  private def bundlePrefix = s"@$bundleAnnotation"
  private val thisArgument = "this"
  private def entryPrefix = s"@$entryPointAnnotation"

  private def isRepeated(tpt: Tree): Boolean = tpt match {
    case AppliedTypeTree(Select(_, name), _) => name == definitions.RepeatedParamClass.name
    case _                                   => false
  }
  private def isByName(tpt: Tree): Boolean = tpt match {
    case AppliedTypeTree(Select(_, name), _) => name == definitions.ByNameParamClass.name
    case _                                   => false
  }

  // ------------------------------------------------------------------------------------------------ @CrossMacroBundle

  /** Hearth's `Expr[A]`, `VarArgs[A]`, ... written in the bundle trait: the annotation runs before the typer, so it can
    * only recognize them by how they are written.
    */
  private object Applied {
    def unapply(tree: Tree): Option[(String, Tree)] = tree match {
      case AppliedTypeTree(Ident(TypeName(name)), List(arg)) => Some((name, arg))
      // A bundle self-typed with the Scala 2 cake may write the context's types, which Hearth's are aliases of.
      case AppliedTypeTree(Select(Ident(TermName("c")), TypeName("Expr")), List(arg))        => Some(("Expr", arg))
      case AppliedTypeTree(Select(Ident(TermName("c")), TypeName("WeakTypeTag")), List(arg)) => Some(("Type", arg))
      case _                                                                                 => None
    }
  }

  sealed private trait Evidence
  final private case class TypeOf(tparam: TypeName) extends Evidence
  final private case class CtorOf(tparam: TypeName, ctor: String) extends Evidence

  private def ctorFor(tparam: TypeDef): Option[String] = tparam.tparams match {
    case Nil                                                                            => None
    case holes if holes.forall(_.tparams.isEmpty)                                       => Some(s"Ctor${holes.size}")
    case List(hole) if hole.tparams.size == 1 && hole.tparams.forall(_.tparams.isEmpty) => Some("CtorK1")
    case _                                                                              => Some("")
  }

  private def hasBoundedHoles(tparam: TypeDef): Boolean = tparam.tparams.exists { hole =>
    hole.rhs match {
      case TypeBoundsTree(lo, hi) => lo.nonEmpty || hi.nonEmpty
      case _                      => false
    }
  }

  private def evidence(param: ValDef, tparams: List[TypeDef]): Either[String, Evidence] = {
    def tparam(name: TypeName) = tparams.find(_.name == name)
    val written = showCode(param.tpt)
    param.tpt match {
      case Applied("Type", Ident(name: TypeName)) if tparam(name).exists(_.tparams.isEmpty) => Right(TypeOf(name))
      case AppliedTypeTree(Select(Ident(TermName("Type")), TypeName(ctor)), List(Ident(name: TypeName)))
          if tparam(name).exists(t => ctorFor(t).contains(ctor)) =>
        Right(CtorOf(name, ctor))
      case _ =>
        Left(
          s"its implicit parameter ${param.name.decodedName} is $written, but entry points can only provide Type[A], Type.Ctor1[F], Type.Ctor2[F], ..., Type.CtorK1[F] for its own type parameters (written exactly like that, @$bundleAnnotation reads them before they are type-checked)"
        )
    }
  }

  final private case class BundleMethod(
      dd: DefDef,
      explicit: List[List[(ValDef, Tree, Boolean)]], // parameter, the A of Expr[A]/VarArgs[A], whether VarArgs
      evidences: List[Evidence],
      result: Tree
  )

  private def readMethod(dd: DefDef): Either[String, BundleMethod] = {
    val DefDef(_, name, tparams, vparamss, tpt, _) = dd
    val (explicitLists, implicitList) = vparamss.lastOption match {
      case Some(last) if last.exists(_.mods.hasFlag(Flag.IMPLICIT)) => (vparamss.init, last)
      case _                                                        => (vparamss, Nil)
    }
    def notByName(p: ValDef): Either[String, ValDef] =
      if (isByName(p.tpt)) Left(s"its parameter ${p.name.decodedName} is by-name") else Right(p)
    for {
      result <- tpt match {
        case Applied("Expr", arg) => Right(arg)
        case _ => Left(s"its result type is ${if (tpt.isEmpty) "inferred" else showCode(tpt)}, not Expr[...]")
      }
      _ <- tparams.find(hasBoundedHoles).map(t => s"its type parameter ${t.name} has bounded holes").toLeft(())
      _ <- tparams
        .find(t => ctorFor(t).contains(""))
        .map(t =>
          s"the kind of its type parameter ${t.name} is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])"
        )
        .toLeft(())
      explicit <- traverse(explicitLists.zipWithIndex) { case (list, listIndex) =>
        traverse(list.zipWithIndex) { case (param, index) =>
          notByName(param).flatMap(_.tpt match {
            case Applied("Expr", arg) => Right((param, arg, false))
            case Applied("VarArgs", arg) if listIndex == explicitLists.size - 1 && index == list.size - 1 =>
              Right((param, arg, true))
            case Applied("VarArgs", _) =>
              Left(s"its parameter ${param.name.decodedName} is VarArgs, but not the last one")
            case other =>
              Left(
                s"its parameter ${param.name.decodedName} is ${showCode(other)}, not Expr[...] or VarArgs[...] (written exactly like that, @$bundleAnnotation reads them before they are type-checked)"
              )
          })
        }
      }
      evidences <- traverse(implicitList)(evidence(_, tparams))
    } yield BundleMethod(dd, explicit, evidences, result)
  }

  private def traverse[A, B](as: List[A])(f: A => Either[String, B]): Either[String, List[B]] =
    as.foldRight[Either[String, List[B]]](Right(Nil))((a, acc) => for { b <- f(a); bs <- acc } yield b :: bs)

  private val bundleThis = This(TypeName(bundleClass))
  private def ctxRef: Tree = Select(bundleThis, TermName("c"))

  // A macro implementation cannot take a `WeakTypeTag` of an unapplied type constructor, so a higher-kinded type
  // parameter gets a tag of the constructor applied to `Any` (or to a type lambda returning `Any`), from which the
  // constructor is read.
  private def appliedToAny(tparam: TypeDef): Tree =
    if (tparam.tparams.isEmpty) Ident(tparam.name)
    else AppliedTypeTree(Ident(tparam.name), tparam.tparams.map(anyOfKind))
  private def anyOfKind(hole: TypeDef): Tree =
    if (hole.tparams.isEmpty) tq"_root_.scala.Any"
    else {
      val params = hole.tparams.zipWithIndex.map { case (param, i) =>
        TypeDef(
          Modifiers(Flag.PARAM),
          TypeName(s"x$i"),
          param.tparams.map(_.duplicate),
          TypeBoundsTree(EmptyTree, EmptyTree)
        )
      }
      tq"({ type L[..$params] = _root_.scala.Any })#L"
    }

  // A forwarder takes a tag for every type parameter and a stub every parameter, used or not, and the macro library
  // may be compiled with -Wunused:params.
  private def unusedAnnotation: Tree = q"new _root_.scala.annotation.unused()"

  private def tagName(tparam: TypeName) = TermName(s"${tparam.encodedName.toString}$$crossMacroTag")

  /** `method$crossMacro`, or with `receiver` `method$crossMacroReceiver` (which reads the first argument from the
    * prefix). Its parameters are `c.Tree`s, so that the macro def is bound to it whatever the types of the entry point
    * are: they are checked once, by the check member, instead of twice.
    */
  private def forwarderOf(method: BundleMethod, receiver: Boolean): DefDef = {
    val BundleMethod(dd, explicit, evidences, _) = method
    val tparams = dd.tparams
    val treeType = tq"$ctxRef.Tree"
    def exprOf(arg: Tree, tree: Tree): Tree =
      q"$ctxRef.Expr[${arg.duplicate}]($tree)($ctxRef.WeakTypeTag[${arg.duplicate}]($tree.tpe))"
    val paramLists = explicit.map(_.map { case (param, _, isVarArgs) =>
      val tpe =
        if (isVarArgs)
          AppliedTypeTree(
            Select(Select(Ident(termNames.ROOTPKG), TermName("scala")), definitions.RepeatedParamClass.name.toTypeName),
            List(treeType)
          )
        else treeType
      ValDef(Modifiers(Flag.PARAM), param.name, tpe, EmptyTree)
    })
    val args = explicit.map(_.map { case (param, arg, isVarArgs) =>
      if (isVarArgs) {
        val tree = TermName("tree$crossMacro")
        q"${param.name}.toSeq.map(($tree: $treeType) => ${exprOf(arg, Ident(tree))})"
      } else exprOf(arg, Ident(param.name))
    })
    val (forwarderLists, forwarderArgs) =
      if (!receiver) (paramLists, args)
      else {
        val receiverType = explicit.head.head._2
        val (fromReceiver, fromPrefix) =
          if (isInheritedArgument(receiverType))
            (
              q"Expr.macroReceiver[_root_.scala.Any].asInstanceOf[$ctxRef.Expr[_root_.scala.Nothing]]",
              exprOf(inheritedArgument, q"$ctxRef.prefix.tree")
            )
          else (q"Expr.macroReceiver[${receiverType.duplicate}]", exprOf(receiverType, q"$ctxRef.prefix.tree"))
        // One forwarder serves both: an entry point in an implicit class passes its receiver (unwrapped from the
        // prefix), any other passes `this` (the prefix itself).
        val owner = TermName("owner$crossMacro")
        val receiverArg = q"""{
          val $owner = $ctxRef.macroApplication.symbol.owner
          if ($owner.isClass && $owner.isImplicit) $fromReceiver else $fromPrefix
        }"""
        val lists = paramLists.head.tail :: paramLists.tail
        (if (lists.head.isEmpty) lists.tail else lists, (receiverArg :: args.head.tail) :: args.tail)
      }
    val tags = tparams.map { tparam =>
      ValDef(
        Modifiers(Flag.PARAM | Flag.IMPLICIT, typeNames.EMPTY, List(unusedAnnotation)),
        tagName(tparam.name),
        tq"$ctxRef.WeakTypeTag[${appliedToAny(tparam)}]",
        EmptyTree
      )
    }
    val evidenceArgs = evidences.map {
      case TypeOf(name)       => Ident(tagName(name))
      case CtorOf(name, ctor) =>
        q"Type.${TermName(ctor)}.fromUntyped[$name](${tagName(name)}.tpe.typeConstructor.asInstanceOf[UntypedType])"
    }
    val call = {
      val select = q"${dd.name}[..${tparams.map(t => Ident(t.name))}]"
      val withLists = forwarderArgs.foldLeft[Tree](if (tparams.isEmpty) Ident(dd.name) else select)(Apply(_, _))
      if (evidenceArgs.isEmpty) withLists else Apply(withLists, evidenceArgs)
    }
    val name = TermName(
      if (receiver) receiverForwarder(dd.name.decodedName.toString) else forwarder(dd.name.decodedName.toString)
    )
    DefDef(
      Modifiers(),
      name.encodedName.toTermName,
      tparams.map(t => TypeDef(Modifiers(Flag.PARAM), t.name, t.tparams.map(_.duplicate), t.rhs.duplicate)),
      forwarderLists ++ (if (tags.isEmpty) Nil else List(tags)),
      treeType,
      q"$call.tree"
    )
  }

  private def returnsExpr(dd: DefDef): Boolean = Applied.unapply(dd.tpt).exists(_._1 == "Expr")

  /** A forwarder of a method that cannot have one, of the shape the entry points calling it are bound to: so that Scala
    * 2 reports only why it cannot be called (from the check member), not also that the forwarder is missing.
    */
  private def stubOf(dd: DefDef, receiver: Boolean): Option[DefDef] = {
    val explicitLists = dd.vparamss.filterNot(_.exists(_.mods.hasFlag(Flag.IMPLICIT)))
    val treeType = tq"$ctxRef.Tree"
    val lists = explicitLists.zipWithIndex.map { case (list, listIndex) =>
      list.zipWithIndex.map { case (param, index) =>
        val isVarArgs = Applied.unapply(param.tpt).exists(_._1 == "VarArgs") &&
          listIndex == explicitLists.size - 1 && index == list.size - 1
        val tpe =
          if (isVarArgs)
            AppliedTypeTree(
              Select(
                Select(Ident(termNames.ROOTPKG), TermName("scala")),
                definitions.RepeatedParamClass.name.toTypeName
              ),
              List(treeType)
            )
          else treeType
        ValDef(Modifiers(Flag.PARAM, typeNames.EMPTY, List(unusedAnnotation)), param.name, tpe, EmptyTree)
      }
    }
    val shaped =
      if (!receiver) Some(lists)
      else
        lists match {
          case (_ :: rest) :: others => Some(if (rest.isEmpty) others else rest :: others)
          case _                     => None
        }
    val name = dd.name.decodedName.toString
    shaped.map { paramLists =>
      DefDef(
        Modifiers(),
        TermName(if (receiver) receiverForwarder(name) else forwarder(name)).encodedName.toTermName,
        dd.tparams.map(t =>
          TypeDef(Modifiers(Flag.PARAM), t.name, t.tparams.map(_.duplicate), TypeBoundsTree(EmptyTree, EmptyTree))
        ),
        paramLists,
        treeType,
        q"$ctxRef.abort($ctxRef.enclosingPosition, ${s"$name cannot be called by an entry point"})"
      )
    }
  }

  private val inheritedArgument = tq"_root_.scala.Nothing"
  private def isInheritedArgument(tree: Tree): Boolean = tree.equalsStructure(inheritedArgument)

  /** The public methods that the trait inherits from its parents (other than Hearth's cake), as the defs that
    * `readMethod` reads: the annotation runs before the trait is typed, but its parents can already be typed.
    *
    * The `A` of their `Expr[A]`/`VarArgs[A]` is `Nothing`, which their forwarders pass (`Expr` and `Seq` are
    * covariant), so that a type mentioning the parent's own type parameters does not have to be written in the bundle
    * class.
    */
  private def inheritedMethods(cd: ClassDef, declared: Set[TermName]): List[(DefDef, Option[String])] = {
    val cake =
      scala.util.Try(c.mirror.staticClass("hearth.MacroCommonsScala2").baseClasses.toSet).getOrElse(Set.empty[Symbol])
    val ignoredOwners = cake ++ Set(definitions.AnyClass, definitions.AnyRefClass, definitions.ObjectClass)
    def isHearth(symbol: Symbol, name: String) =
      symbol != NoSymbol && symbol.name.decodedName.toString == name && symbol.owner.fullName.startsWith("hearth")
    def typeTreeOf(tpe: Type, tparams: Map[Symbol, TypeName]): Tree = {
      val symbol = tpe match {
        case TypeRef(_, direct, _) => direct
        case other                 => other.typeSymbol
      }
      if (tparams.contains(symbol)) Ident(tparams(symbol))
      else if (isHearth(symbol, "Expr")) AppliedTypeTree(Ident(TypeName("Expr")), List(inheritedArgument))
      else if (isHearth(symbol, "VarArgs")) AppliedTypeTree(Ident(TypeName("VarArgs")), List(inheritedArgument))
      else if (isHearth(symbol, "Type") && tpe.typeArgs.size == 1)
        AppliedTypeTree(Ident(TypeName("Type")), List(typeTreeOf(tpe.typeArgs.head, tparams)))
      else if (
        symbol.name.decodedName.toString
          .matches("Ctor\\d+|CtorK1") && isHearth(symbol.owner, "Type") && tpe.typeArgs.size == 1
      )
        AppliedTypeTree(
          Select(Ident(TermName("Type")), TypeName(symbol.name.decodedName.toString)),
          List(typeTreeOf(tpe.typeArgs.head, tparams))
        )
      // `Type.Ctor1[F]` is an alias of `Type.Ctor1.Bounded[Nothing, Any, F]`, dealiased in a signature seen from a type.
      else if (
        symbol.name.decodedName.toString == "Bounded" && symbol.owner.name.decodedName.toString.matches("Ctor\\d+") &&
        tpe.typeArgs.size == 3 && tpe.typeArgs.head =:= definitions.NothingTpe && tpe.typeArgs(1) =:= definitions.AnyTpe
      )
        AppliedTypeTree(
          Select(Ident(TermName("Type")), TypeName(symbol.owner.name.decodedName.toString)),
          List(typeTreeOf(tpe.typeArgs(2), tparams))
        )
      else if (symbol == definitions.ByNameParamClass)
        AppliedTypeTree(
          Select(Select(Ident(termNames.ROOTPKG), TermName("scala")), symbol.name),
          tpe.typeArgs.map(typeTreeOf(_, tparams))
        )
      else TypeTree(tpe)
    }
    def typeParamOf(tparam: Symbol, name: TypeName): Either[String, TypeDef] = {
      def holes(owner: Symbol, prefix: String): List[TypeDef] =
        (if (owner.isType) owner.asType.typeParams else Nil).zipWithIndex.map { case (hole, i) =>
          val holeName = s"$prefix$$$i"
          TypeDef(
            Modifiers(Flag.PARAM),
            TypeName(holeName),
            holes(hole, holeName),
            TypeBoundsTree(EmptyTree, EmptyTree)
          )
        }
      tparam.info match {
        case TypeBounds(lo, hi) if !(lo =:= definitions.NothingTpe) || !(hi =:= definitions.AnyTpe) =>
          Left(s"its type parameter ${tparam.name} has bounds, which are not supported in inherited methods")
        case _ =>
          Right(
            TypeDef(Modifiers(Flag.PARAM), name, holes(tparam, name.toString), TypeBoundsTree(EmptyTree, EmptyTree))
          )
      }
    }
    val parents = cd.impl.parents.filterNot {
      case Ident(TypeName("AnyRef")) | Select(_, TypeName("AnyRef")) => true
      case _                                                         => false
    }
    parents.flatMap { parent =>
      scala.util
        .Try(c.typecheck(parent.duplicate, c.TYPEmode, silent = true).tpe)
        .toOption
        .filter(_ != null)
        .toList
        .flatMap { parentType =>
          parentType.members.sorted.collect {
            case member
                if member.isMethod && member.isPublic && !member.isConstructor && !member.isSynthetic &&
                  !member.asMethod.isAccessor && !ignoredOwners(member.owner) && !declared(member.name.toTermName) &&
                  !member.name.decodedName.toString.contains("$") =>
              val method = member.asMethod
              // Seen from the parent's type, a signature mentioning the parent's `this` is an existential over it.
              val signature = method.typeSignatureIn(parentType) match {
                case ExistentialType(_, underlying) => underlying
                case other                          => other
              }
              val tparamNames = signature.typeParams.map(t => t -> t.name.toTypeName).toMap
              val tparams = signature.typeParams.map(t => typeParamOf(t, tparamNames(t)))
              val returnTree = typeTreeOf(signature.finalResultType, tparamNames)
              val vparamss = signature.paramLists.map(_.map { param =>
                val flags = if (param.isImplicit) Flag.PARAM | Flag.IMPLICIT else Flag.PARAM
                ValDef(Modifiers(flags), param.name.toTermName, typeTreeOf(param.info, tparamNames), EmptyTree)
              })
              val unsupported = tparams.collectFirst { case Left(reason) => reason }
              val validTypeParams = if (unsupported.isEmpty) tparams.collect { case Right(t) => t } else Nil
              DefDef(
                Modifiers(),
                method.name.toTermName,
                validTypeParams,
                vparamss,
                returnTree,
                EmptyTree
              ) -> unsupported
          }
        }
    }
  }

  private val hearthCake = Set("MacroCommons", "MacroCommonsScala2", "StdExtensions")

  /** The traits of the self-type other than Hearth's own, which the generated class has to mix in as well. */
  private def selfTypeParents(cd: ClassDef): List[Tree] = {
    def lastName(tree: Tree): Option[String] = tree match {
      case Ident(name)     => Some(name.decodedName.toString)
      case Select(_, name) => Some(name.decodedName.toString)
      case _               => None
    }
    val components = cd.impl.self.tpt match {
      case CompoundTypeTree(Template(parents, _, _)) => parents
      case EmptyTree                                 => Nil
      case single                                    => List(single)
    }
    components.filterNot(tree => lastName(tree).exists(hearthCake)).map(_.duplicate)
  }

  def bundle(annottees: Tree*): Tree = {
    SyntheticSuppression.registerNowarns(c)(annottees.toList)
    generateBundle(annottees.toList)
  }

  /** Scaladoc parses a documented definition as a `DocDef` wrapping it, which normal compilation does not, so without
    * unwrapping it a documented method would get no forwarder only when the documentation is generated.
    */
  private def withoutDocComment(tree: Tree): Tree = {
    val global = c.universe.asInstanceOf[scala.tools.nsc.Global]
    tree.asInstanceOf[global.Tree] match {
      case global.DocDef(_, definition) => definition.asInstanceOf[Tree]
      case _                            => tree
    }
  }

  private def generateBundle(annottees: List[Tree]): Tree = annottees match {
    case (cd: ClassDef) :: rest if cd.mods.hasFlag(Flag.TRAIT) =>
      if (cd.tparams.nonEmpty) c.abort(cd.pos, s"$bundlePrefix: ${cd.name} cannot have type parameters")
      if (Set(bundleClass, whiteboxBundleClass)(cd.name.decodedName.toString))
        c.abort(cd.pos, reservedName(cd.name.decodedName.toString))
      val declared = cd.impl.body.map(withoutDocComment).collect {
        case dd: DefDef if dd.name != termNames.CONSTRUCTOR && dd.name != TermName("$init$") => dd
      }
      val inherited = inheritedMethods(cd, declared.map(_.name).toSet)
      val methods = declared ++ inherited.map(_._1)
      val unsupportedInherited = inherited.collect { case (dd, Some(reason)) => dd -> reason }.toMap
      val overloaded = methods.groupBy(_.name).collect { case (name, defs) if defs.size > 1 => name }.toSet
      val candidates = methods.filterNot(dd => dd.mods.hasFlag(Flag.PRIVATE) || dd.mods.hasFlag(Flag.MACRO))
      val read: List[(DefDef, Either[String, BundleMethod])] = candidates.map { dd =>
        dd -> (
          if (overloaded(dd.name))
            Left("it is overloaded, and Scala 2 binds a macro to a method by its name: give each overload its own name")
          else unsupportedInherited.get(dd).toLeft(()).flatMap(_ => readMethod(dd))
        )
      }
      def takesReceiver(method: BundleMethod) = method.explicit.headOption.flatMap(_.headOption).exists(!_._3)
      val forwarders = read.flatMap {
        case (_, Right(method)) =>
          forwarderOf(method, receiver = false) :: (if (takesReceiver(method))
                                                      List(forwarderOf(method, receiver = true))
                                                    else Nil)
        case (dd, Left(_)) if returnsExpr(dd) && !overloaded(dd.name) =>
          stubOf(dd, receiver = false).toList ++ stubOf(dd, receiver = true).toList
        case _ => Nil
      } ++ read.collect {
        case (dd, Right(method)) if !takesReceiver(method) => stubOf(dd, receiver = true)
      }.flatten
      // Methods that do not return an Expr are not meant to be entry points, so they do not need a reason.
      val notForwarded = read.flatMap {
        case (dd, Left(reason)) if returnsExpr(dd) =>
          val name = dd.name.decodedName.toString
          List(forwarder(name) -> reason, receiverForwarder(name) -> reason)
        case (dd, Right(method)) if !takesReceiver(method) =>
          List(
            receiverForwarder(dd.name.decodedName.toString) ->
              "its first parameter is not an Expr[...], so it cannot take the receiver of an implicit class"
          )
        case _ => Nil
      }
      val annotations = notForwarded.map { case (name, reason) =>
        q"new _root_.hearth.internal.CrossMacroNotForwarded($name, $reason)"
      }
      val access = Modifiers(NoFlags, cd.mods.privateWithin)
      val bundleMods = Modifiers(NoFlags, cd.mods.privateWithin, annotations)
      val parents = tq"_root_.hearth.MacroCommonsScala2" :: Ident(cd.name) :: selfTypeParents(cd)
      val generated = List(
        q"""$bundleMods class ${TypeName(bundleClass)}(val c: _root_.scala.reflect.macros.blackbox.Context)
              extends ..$parents { ..$forwarders }""",
        q"""${Modifiers(Flag.FINAL, cd.mods.privateWithin)} class ${TypeName(
            whiteboxBundleClass
          )}(override val c: _root_.scala.reflect.macros.whitebox.Context)
              extends ${Ident(TypeName(bundleClass))}(c)"""
      )
      val companion = rest match {
        case List(module @ ModuleDef(mods, name, Template(parents, self, body))) =>
          body
            .map(withoutDocComment)
            .collectFirst {
              case member: MemberDef if Set(bundleClass, whiteboxBundleClass)(member.name.decodedName.toString) =>
                member
            }
            .foreach { member =>
              c.abort(
                member.pos,
                s"$bundlePrefix: the companion object of ${cd.name} cannot define ${member.name}, it is generated"
              )
            }
          treeCopy.ModuleDef(module, mods, name, treeCopy.Template(module.impl, parents, self, body ++ generated))
        case Nil => q"$access object ${cd.name.toTermName} { ..$generated }"
        case _   => c.abort(cd.pos, s"$bundlePrefix: unexpected annottees")
      }
      debug(q"$cd; $companion")
    case _ => c.abort(c.enclosingPosition, s"$bundlePrefix can only annotate a trait")
  }

  private def debug(result: Tree): Tree = {
    if (c.settings.contains("hearth.crossMacro.debug")) c.info(c.enclosingPosition, showCode(result), force = true)
    result
  }

  // ------------------------------------------------------------------------------------------------------ @CrossMacro

  /** `CrossMacroBundle[B](select)` or `CrossMacroBundle[B].option1.option2(select)`. */
  private object Marker {
    def unapply(tree: Tree): Option[(Tree, List[(String, Position)], Tree)] = tree match {
      case Apply(builder, List(select)) =>
        steps(builder, Nil).map { case (bundle, options) => (bundle, options, select) }
      case Block(Nil, inner) => unapply(inner)
      case _                 => None
    }
    private def steps(tree: Tree, options: List[(String, Position)]): Option[(Tree, List[(String, Position)])] =
      tree match {
        case TypeApply(fun, List(bundle)) if isBundleName(fun) => Some((bundle, options))
        case Select(qualifier, TermName(step))                 => steps(qualifier, (step, tree.pos) :: options)
        case _                                                 => None
      }
    private def isBundleName(tree: Tree): Boolean = tree match {
      case Ident(TermName(`bundleAnnotation`))     => true
      case Select(_, TermName(`bundleAnnotation`)) => true
      case _                                       => false
    }
  }

  private def bundleModule(tpt: Tree): Option[Tree] = tpt match {
    case Ident(name: TypeName)     => Some(Ident(name.toTermName))
    case Select(q, name: TypeName) => Some(Select(q.duplicate, name.toTermName))
    case _                         => None
  }

  /** Whether the bundle trait is self-typed with the Scala 2 cake (`this: MacroCommonsScala2 =>`), so that its methods
    * take and return `c.Expr`s (Hearth's `Expr` is the same type there), not the `Expr`s that
    * `CrossMacroBundle.Selection` shows as values. Such a bundle is Scala 2-only code.
    */
  private def isPlatformBundle(bundleTpt: Tree): Boolean = scala.util
    .Try {
      val platformCake = c.mirror.staticClass("hearth.MacroCommonsScala2")
      val bundleSymbol = c.typecheck(bundleTpt.duplicate, c.TYPEmode, silent = true).tpe.typeSymbol
      bundleSymbol.isClass && !bundleSymbol.asClass.baseClasses.contains(platformCake) &&
      bundleSymbol.asClass.selfType.baseClasses.contains(platformCake)
    }
    .getOrElse(false)

  final private class Invalid(val pos: Position, val message: String) extends Exception(message)
  private def invalid(pos: Position, message: String): Nothing = throw new Invalid(pos, message)

  def entryPoint(annottees: Tree*): Tree = {
    SyntheticSuppression.registerNowarns(c)(annottees.toList)
    generateEntryPoint(annottees.toList)
  }

  private def generateEntryPoint(annottees: List[Tree]): Tree = annottees match {
    case List(dd: DefDef) =>
      try debug(rewriteEntryPoint(dd))
      catch {
        case error: Invalid =>
          // Reported instead of aborting, so that the def stays, with a body that cannot cause other errors.
          c.error(error.pos, s"$entryPrefix: ${error.message}")
          treeCopy.DefDef(dd, dd.mods, dd.name, dd.tparams, dd.vparamss, dd.tpt, q"_root_.scala.Predef.???")
      }
    case _ => c.abort(c.enclosingPosition, s"$entryPrefix can only annotate a def")
  }

  private def rewriteEntryPoint(dd: DefDef): Tree = {
    val DefDef(mods, name, tparams, vparamss, tpt, rhs) = dd
    val entryName = name.decodedName.toString
    if (mods.hasFlag(Flag.MACRO)) invalid(c.enclosingPosition, s"$entryName is already a macro")
    if (tpt.isEmpty) invalid(c.enclosingPosition, s"$entryName needs an explicit result type")
    vparamss.flatten.find(_.name.decodedName.toString.startsWith("evidence$")).foreach { _ =>
      invalid(
        c.enclosingPosition,
        s"context bounds of $entryName are not supported, write an implicit parameter list instead"
      )
    }
    val (bundleTpt, steps, selectFn) = rhs match {
      case Marker(bundle, options, select) => (bundle, options, select)
      case other => invalid(other.pos, s"the body of $entryName has to be CrossMacroBundle[Bundle](_.method(...))")
    }
    val options = parseOptions(steps.map(_._1)).fold(errors => invalid(steps.head._2, errors.mkString("\n")), identity)
    val (lambdaParam, call) = selectFn match {
      case Function(List(param), body) => (param.name, body)
      case other => invalid(other.pos, "expected a lambda selecting a method of the bundle, like _.method[A](a)")
    }
    def peel(tree: Tree, acc: List[List[Tree]]): (Tree, List[List[Tree]]) = tree match {
      case Apply(fun, args) => peel(fun, args :: acc)
      case other            => (other, acc)
    }
    val (core, argss) = peel(call, Nil)
    val (methodSelect, targs) = core match {
      case TypeApply(select @ Select(Ident(`lambdaParam`), _: TermName), types) => (select, types)
      case select @ Select(Ident(`lambdaParam`), _: TermName)                   => (select, Nil)
      case other => invalid(other.pos, "expected a call of a method of the bundle, like _.method[A](a)")
    }
    val method = methodSelect.name.decodedName.toString
    val owner = c.internal.enclosingOwner
    // In an implicit class the first argument may be the receiver, elsewhere `this` of the holder.
    val receiver =
      if (owner.isClass && owner.isImplicit)
        argss.headOption.flatMap(_.headOption).collect { case Ident(n: TermName) => n.decodedName.toString }
      else Some(thisArgument)
    val arguments = argss.map(_.map {
      case This(_)                                                   => Argument.Name(thisArgument)
      case Ident(n: TermName)                                        => Argument.Name(n.decodedName.toString)
      case Typed(Ident(n: TermName), Ident(typeNames.WILDCARD_STAR)) => Argument.Name(n.decodedName.toString)
      case other                                                     => Argument.Other(showCode(other))
    })
    val usesReceiver = matchArguments(
      entryName,
      method,
      vparamss.map(_.map(_.name.decodedName.toString)),
      receiver.filterNot(r => vparamss.flatten.exists(_.name.decodedName.toString == r)),
      arguments
    ).fold(invalid(call.pos, _), identity)

    val module = bundleModule(bundleTpt).getOrElse(
      invalid(bundleTpt.pos, s"${showCode(bundleTpt)} has to be a reference to a @$bundleAnnotation trait")
    )
    val bundleClassName = TermName(if (options.whitebox) whiteboxBundleClass else bundleClass)
    val forwarderName = TermName(if (usesReceiver) receiverForwarder(method) else forwarder(method)).encodedName
    // At the point of the method's name: the check member reports there why the forwarder is missing, and Scala 2
    // reports only the first error at a point, so the error of the missing forwarder itself is not shown.
    val implRef = atPos(methodSelect.pos.focus) {
      val ref = Select(Select(module, bundleClassName), forwarderName)
      if (targs.isEmpty) ref else TypeApply(ref, targs.map(_.duplicate))
    }
    // Scala 2 requires the implementation's parameters to have the def's names, unless the def's are synthetic; the
    // forwarder has the bundle method's names, and macros cannot be called with named arguments anyway.
    val syntheticParams = vparamss.map(_.map { p =>
      treeCopy.ValDef(
        p,
        Modifiers(p.mods.flags | Flag.SYNTHETIC, p.mods.privateWithin, p.mods.annotations),
        p.name,
        p.tpt,
        p.rhs
      )
    })
    val macroDef = treeCopy.DefDef(
      dd,
      Modifiers(mods.flags | Flag.MACRO, mods.privateWithin, mods.annotations),
      name,
      tparams,
      syntheticParams,
      tpt,
      implRef
    )
    val checkName = TermName(checkMember(entryName)).encodedName.toTermName
    val checkCall = atPos(rhs.pos) {
      val builder = rhs match { case Apply(fun, _) => fun.duplicate; case other => other.duplicate }
      if (isPlatformBundle(bundleTpt)) {
        val checker =
          if (usesReceiver) q"_root_.hearth.internal.CrossMacroCheck.platformReceiver"
          else q"_root_.hearth.internal.CrossMacroCheck.platform"
        val helpers = q"_root_.hearth.internal.CrossMacroCheck"
        val repeated = vparamss.flatten.filter(p => isRepeated(p.tpt)).map(_.name).toSet
        def wrap(arg: Tree): Tree = atPos(arg.pos) {
          arg match {
            case Ident(n: TermName) if repeated(n) => q"$helpers.varArgs(${Ident(lambdaParam)})(${arg.duplicate})"
            case Typed(Ident(n: TermName), _) if repeated(n) =>
              q"$helpers.varArgs(${Ident(lambdaParam)})(${Ident(n)})"
            case _ => q"$helpers.expr(${Ident(lambdaParam)})(${arg.duplicate})"
          }
        }
        val wrappedCall = argss.foldLeft(core.duplicate)((fun, args) => Apply(fun, args.map(wrap)))
        val bundleView = tq"${bundleTpt.duplicate} with _root_.hearth.MacroCommonsScala2"
        val select = Function(
          List(ValDef(Modifiers(Flag.PARAM), lambdaParam, bundleView, EmptyTree)),
          q"""{
            import _root_.hearth.internal.CrossMacroCheck.Evidences._
            $helpers.result(${Ident(lambdaParam)})($wrappedCall)
          }"""
        )
        q"$checker[${bundleTpt.duplicate}, ${tpt.duplicate}]($builder)($select)"
      } else {
        val checker =
          if (usesReceiver) q"_root_.hearth.internal.CrossMacroCheck.receiver"
          else q"_root_.hearth.internal.CrossMacroCheck.apply"
        q"$checker[${bundleTpt.duplicate}, ${tpt.duplicate}]($builder)(${selectFn.duplicate})"
      }
    }
    // Typed before the macro def, so that its errors come first. A parameterless check member gets an empty parameter
    // list: `-Xlint:nullary-unit` would report it for an entry point returning `Unit`.
    val checkParamss = if (vparamss.isEmpty) List(Nil) else vparamss
    val check = DefDef(
      Modifiers(Flag.PRIVATE, typeNames.EMPTY, List(q"new _root_.scala.annotation.unused()")),
      checkName,
      tparams.map(t => TypeDef(Modifiers(Flag.PARAM), t.name, t.tparams.map(_.duplicate), t.rhs.duplicate)),
      checkParamss.map(
        _.map(p =>
          ValDef(
            Modifiers(if (p.mods.hasFlag(Flag.IMPLICIT)) Flag.PARAM | Flag.IMPLICIT else Flag.PARAM),
            p.name,
            p.tpt.duplicate,
            EmptyTree
          )
        )
      ),
      tpt.duplicate,
      checkCall
    )
    q"..${macrosFeature(owner) ++ List(check, macroDef)}"
  }

  /** The generated `macro` defs need the macros feature where they are type-checked, i.e. in the user's file, which has
    * no reason to import it since the user wrote no `macro`. A member annotation cannot add an import, so the holder
    * gets a member named like the feature's implicit value, which also shadows that value if the user imported it.
    */
  private def macrosFeature(owner: Symbol): List[Tree] =
    if (macrosFeatureEnabled(owner) || !CrossMacroMacros.firstEntryPointIn(owner)) Nil
    else
      List(
        q"""@_root_.scala.annotation.unused private implicit def macros: _root_.scala.languageFeature.experimental.macros =
              _root_.scala.language.experimental.macros"""
      )

  private def importsMacrosFeature(imported: Import): Boolean = {
    val path = imported.expr.toString.stripPrefix("_root_.")
    (path == "scala.language.experimental" || path == "language.experimental") && imported.selectors.exists {
      selector =>
        val name = selector.name.decodedName.toString
        (name == "macros" && selector.rename != termNames.WILDCARD) || name == "_"
    }
  }

  // An implicit search for the feature would find the user's import, but searching while the annotation expands makes
  // the compiler complete symbols too early, so the imports in scope of the holder are read from the parsed file.
  private def macrosFeatureEnabled(owner: Symbol): Boolean =
    c.compilerSettings.exists(setting =>
      setting.startsWith("-language:") &&
        setting.stripPrefix("-language:").split(',').exists(f => f == "experimental.macros" || f == "_")
    ) || {
      val holderName = owner.name.decodedName.toString
      def isHolder(tree: Tree): Boolean = tree match {
        case definition: ImplDef => definition.name.decodedName.toString == holderName
        case _                   => false
      }
      def inStatements(statements: List[Tree], imported: Boolean): Option[Boolean] =
        statements
          .foldLeft((imported, Option.empty[Boolean])) {
            case (found @ (_, Some(_)), _)                                         => found
            case ((_, None), statement: Import) if importsMacrosFeature(statement) => (true, None)
            case ((importedSoFar, None), statement) => (importedSoFar, in(statement, importedSoFar))
          }
          ._2
      def in(tree: Tree, imported: Boolean): Option[Boolean] = tree match {
        case definition if isHolder(definition) => Some(imported)
        case PackageDef(_, statements)          => inStatements(statements, imported)
        case definition: ImplDef                => inStatements(definition.impl.body, imported)
        case Block(statements, last)            => inStatements(statements :+ last, imported)
        case other => other.children.iterator.map(in(_, imported)).collectFirst { case Some(found) => found }
      }
      // The unit being compiled may be another file, whose completion made the compiler expand this annotation.
      scala.util
        .Try {
          val global = c.universe.asInstanceOf[scala.tools.nsc.Global]
          val holderFile = c.enclosingPosition.source.file
          global.currentRun.units.find(_.source.file == holderFile).flatMap { unit =>
            in(unit.body.asInstanceOf[Tree], imported = false)
          }
        }
        .toOption
        .flatten
        .getOrElse(false)
    }

  // -------------------------------------------------------------------------------------------- the check of the body

  def check[B, R](builder: Tree)(select: Tree)(implicit B: WeakTypeTag[B]): Tree =
    checkSelection(B.tpe.typeSymbol, select, receiver = false)

  def checkReceiver[B, R](builder: Tree)(select: Tree)(implicit B: WeakTypeTag[B]): Tree =
    checkSelection(B.tpe.typeSymbol, select, receiver = true)

  def checkPlatform[B, R](builder: Tree)(select: Tree)(implicit B: WeakTypeTag[B]): Tree =
    checkSelection(B.tpe.typeSymbol, withoutPlatformWrappers(select), receiver = false)

  def checkPlatformReceiver[B, R](builder: Tree)(select: Tree)(implicit B: WeakTypeTag[B]): Tree =
    checkSelection(B.tpe.typeSymbol, withoutPlatformWrappers(select), receiver = true)

  /** The selection of a platform bundle as written: without the `result`/`expr`/`varArgs` calls around it and around
    * its arguments, and without the import of `anyEvidence`.
    */
  private def withoutPlatformWrappers(select: Tree): Tree = {
    object Helper {
      def unapply(tree: Tree): Option[(String, Tree)] = tree match {
        case Apply(Apply(TypeApply(fun @ Select(_, name), _), List(_)), List(arg))
            if fun.symbol != null && fun.symbol.owner.fullName == "hearth.internal.CrossMacroCheck" =>
          Some((name.decodedName.toString, arg))
        case _ => None
      }
    }
    def unwrapArgs(tree: Tree): Tree = tree match {
      case Apply(fun, args) =>
        treeCopy.Apply(
          tree,
          unwrapArgs(fun),
          args.map {
            case Helper(_, arg) => arg
            case arg            => arg
          }
        )
      case other => other
    }
    def unwrapBody(tree: Tree): Tree = tree match {
      case Block(_, expr)                                   => unwrapBody(expr)
      case Typed(expr, _)                                   => unwrapBody(expr)
      case Helper("result", inner)                          => unwrapArgs(inner)
      case Apply(withoutEvidences @ Helper("result", _), _) => unwrapBody(withoutEvidences)
      case other                                            => other
    }
    select match {
      case fn @ Function(params, body) => treeCopy.Function(fn, params, unwrapBody(body))
      case other                       => other
    }
  }

  private def checkSelection(bundleTrait: Symbol, select: Tree, receiver: Boolean): Tree = {
    def peel(tree: Tree, acc: List[List[Tree]]): (Tree, List[List[Tree]]) = tree match {
      case Apply(fun, args)  => peel(fun, args :: acc)
      case TypeApply(fun, _) => peel(fun, acc)
      case Typed(expr, _)    => peel(expr, acc)
      case Block(Nil, expr)  => peel(expr, acc)
      case other             => (other, acc)
    }
    select match {
      case Function(List(_), body) =>
        val (core, argss) = peel(body, Nil)
        core match {
          case methodSelect @ Select(_, methodName) =>
            val method = methodSelect.symbol
            val name = methodName.decodedName.toString
            def fail(message: String): Tree = {
              c.error(methodSelect.pos.focus, s"$entryPrefix: $message")
              q"_root_.scala.Predef.???"
            }
            val cake = scala.util
              .Try(c.mirror.staticClass("hearth.MacroCommonsScala2").baseClasses.toSet)
              .getOrElse(Set.empty[Symbol])
            val bundleClasses = if (bundleTrait.isClass) bundleTrait.asClass.baseClasses.toSet else Set(bundleTrait)
            if (method == null || method == NoSymbol || !bundleClasses(method.owner) || cake(method.owner))
              fail(
                s"$name is not a method of ${bundleTrait.fullName} (only the methods declared in a @$bundleAnnotation trait or inherited from its parents, not Hearth's own, can be called by entry points)"
              )
            else {
              val companion = bundleTrait.companion
              val generated = if (companion == NoSymbol) NoSymbol else companion.info.member(TypeName(bundleClass))
              val forwarderName = if (receiver) receiverForwarder(name) else forwarder(name)
              if (generated == NoSymbol)
                fail(
                  s"${bundleTrait.fullName} is not annotated with @$bundleAnnotation (or it was compiled without -Ymacro-annotations)"
                )
              else {
                // A method that cannot be called has a stub forwarder, so the reason is looked up first.
                val reason = generated.annotations.collectFirst {
                  case annotation
                      if annotation.tree.tpe.typeSymbol.fullName == "hearth.internal.CrossMacroNotForwarded" &&
                        literalArgs(annotation.tree).headOption.contains(forwarderName) =>
                    literalArgs(annotation.tree).drop(1).headOption.getOrElse("")
                }
                if (reason.isEmpty && generated.info.member(TermName(forwarderName).encodedName) != NoSymbol) {
                  if (receiver) checkReceiverArgument(argss)
                  checkTypeArguments(body)
                  q"_root_.scala.Predef.???"
                } else
                  fail(
                    s"$name of ${bundleTrait.fullName} cannot be called by an entry point: ${reason.getOrElse("@" + bundleAnnotation + " generates forwarders only for the public methods of the trait that return Expr[...] (written exactly like that)")}"
                  )
              }
            }
          case other =>
            c.error(other.pos, s"$entryPrefix: expected a call of a method of the bundle, like _.method[A](a)")
            q"_root_.scala.Predef.???"
        }
      case other =>
        c.error(other.pos, s"$entryPrefix: expected a lambda selecting a method of the bundle, like _.method[A](a)")
        q"_root_.scala.Predef.???"
    }
  }

  /** Scala 2 gives a macro implementation the type tag of a type argument (of the macro implementation reference) that
    * is a type parameter, or the type of its type symbol otherwise, so `List[A]` would become `List[List.A]`.
    */
  private def checkTypeArguments(body: Tree): Unit = {
    def typeArgs(tree: Tree): List[Tree] = tree match {
      case Apply(fun, _)       => typeArgs(fun)
      case TypeApply(_, targs) => targs
      case _                   => Nil
    }
    typeArgs(body).foreach { targ =>
      val tpe = targ.tpe
      val symbol = if (tpe == null) NoSymbol else tpe.typeSymbol
      val supported = symbol != NoSymbol && (
        symbol.isParameter || symbol.isType && symbol.asType.isAbstract && !symbol.isClass ||
          (symbol.isClass && symbol.asClass.typeParams.isEmpty && tpe.dealias =:= symbol.asType.toType)
      )
      if (!supported)
        c.error(
          targ.pos,
          s"$entryPrefix: on Scala 2 a type argument of the bundle method has to be a type parameter of the entry point (or of its class) or a type without type arguments, not $targ; add a type parameter to the bundle method instead"
        )
    }
  }

  private def checkReceiverArgument(argss: List[List[Tree]]): Unit =
    argss.headOption
      .flatMap(_.headOption)
      .filter {
        case This(_) => false
        case _       => true
      }
      .foreach { receiver =>
        val symbol = receiver.symbol
        if (
          symbol == null || !symbol.isTerm || !(symbol.asTerm.isParamAccessor || symbol.owner.isClass && symbol.owner.isImplicit)
        )
          c.error(
            receiver.pos,
            s"$entryPrefix: $receiver is not the parameter of the implicit class enclosing the entry point"
          )
      }

  private def literalArgs(annotation: Tree): List[String] = annotation.children.collect {
    case Literal(Constant(value: String)) => value
  }
}

private[hearth] object CrossMacroMacros {

  private val holdersWithFeature =
    java.util.Collections.synchronizedMap(new java.util.WeakHashMap[AnyRef, java.lang.Boolean])

  /** Whether this is the first entry point expanded in the holder in this run (symbols are fresh in each run). */
  def firstEntryPointIn(owner: AnyRef): Boolean = holdersWithFeature.put(owner, java.lang.Boolean.TRUE) == null
}
