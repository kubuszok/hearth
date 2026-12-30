package hearth
package cq

import scala.reflect.macros.whitebox

/** The Scala 2 implementation of the `@hearth.MacroAdapters` macro annotation: generates the forwarding glue between
  * macro entry points written as `MacroAdapters.forward[Bundle]("method")` and a macro bundle. Its Scala 3 counterpart
  * is `MacroAdaptersPhase` of the cross-quotes plugin.
  */
final private[hearth] class MacroAdaptersMacros(val c: whitebox.Context) {
  import c.universe.*

  private val glueName = TypeName("MacroAdapters$Glue")

  private def fail(pos: Position, message: String): Nothing = c.abort(pos, s"@MacroAdapters: $message")

  private object Forward {
    def unapply(tree: Tree): Option[(Tree, Tree)] = tree match {
      case Apply(TypeApply(Select(qualifier, TermName("forward")), List(bundle)), List(method))
          if isMacroAdapters(qualifier) =>
        Some((bundle, method))
      case Block(Nil, inner) => unapply(inner)
      case Typed(inner, _)   => unapply(inner)
      case _                 => None
    }
    private def isMacroAdapters(qualifier: Tree): Boolean = qualifier match {
      case Ident(TermName("MacroAdapters"))     => true
      case Select(_, TermName("MacroAdapters")) => true
      case _                                    => false
    }
  }

  private def isRepeated(tpt: Tree): Boolean = tpt match {
    case AppliedTypeTree(Select(_, name), _) => name == definitions.RepeatedParamClass.name
    case _                                   => false
  }
  private def withoutByName(tpt: Tree): Tree = tpt match {
    case AppliedTypeTree(Select(_, name), List(arg)) if name == definitions.ByNameParamClass.name => arg
    case other                                                                                    => other
  }

  // A macro implementation cannot take a `WeakTypeTag` of an unapplied type constructor, so a higher-kinded type
  // parameter gets a tag of the constructor applied to `Any` (or to a type lambda returning `Any`), from which the
  // constructor is read.
  private def appliedToAny(tparam: TypeDef): Tree =
    if (tparam.tparams.isEmpty) Ident(tparam.name)
    else AppliedTypeTree(Ident(tparam.name), tparam.tparams.map(anyOfKind))
  private def anyOfKind(hole: TypeDef): Tree =
    if (hole.tparams.isEmpty) tq"_root_.scala.Any"
    else {
      val lambda = TypeName("L")
      val params = hole.tparams.zipWithIndex.map { case (param, i) =>
        TypeDef(
          Modifiers(Flag.PARAM),
          TypeName(s"x$i"),
          param.tparams.map(_.duplicate),
          TypeBoundsTree(EmptyTree, EmptyTree)
        )
      }
      tq"({ type $lambda[..$params] = _root_.scala.Any })#$lambda"
    }

  private def ctorName(tparam: TypeDef, method: TermName): Option[TypeName] = tparam.tparams match {
    case Nil                                      => None
    case holes if holes.forall(_.tparams.isEmpty) => Some(TypeName(s"Ctor${holes.size}"))
    case List(hole) if hole.tparams.forall(_.tparams.isEmpty) && hole.tparams.size == 1 => Some(TypeName("CtorK1"))
    case _                                                                              =>
      fail(
        tparam.pos,
        s"the kind of type parameter ${tparam.name} of $method is not supported (only A, F[_], F[_, _], ... and Alg[_[_]])"
      )
  }

  private def hasBoundedHoles(tparam: TypeDef): Boolean = tparam.tparams.exists { hole =>
    hole.rhs match {
      case TypeBoundsTree(lo, hi) => lo.nonEmpty || hi.nonEmpty
      case _                      => false
    }
  }

  private def optionArgument(tree: Tree): MacroAdaptersOptions.Argument = {
    def segments(tree: Tree): scala.Option[List[String]] = tree match {
      case Ident(name)             => Some(List(name.decodedName.toString))
      case Select(qualifier, name) => segments(qualifier).map(_ :+ name.decodedName.toString)
      case _                       => None
    }
    val source =
      if (tree.pos.isRange) new String(tree.pos.source.content.slice(tree.pos.start, tree.pos.end)) else showCode(tree)
    segments(tree).fold[MacroAdaptersOptions.Argument](MacroAdaptersOptions.Argument.Unreadable(source))(
      MacroAdaptersOptions.Argument.Reference(_, source)
    )
  }

  private case class Generated(
      original: DefDef,
      entryPoint: TermName => DefDef,
      implementation: DefDef
  )

  /** Where an entry point is defined: directly in the annotated holder (whose type parameters, for a class or a trait,
    * come first), or in an implicit class of the holder, whose single constructor parameter is the receiver.
    */
  private case class Enclosing(outerTypeParams: List[TypeDef], receiver: Option[ValDef], implPrefix: String)
  private val inHolder = Enclosing(Nil, None, "")

  private def generate(
      dd: DefDef,
      implName: TermName,
      enclosing: Enclosing
  ): Generated = {
    val DefDef(mods, name, ownTparams, paramss, tpt, Forward(bundle, methodTree)) = dd: @unchecked
    val call = methodTree match {
      case Literal(Constant(text: String)) => MacroAdaptersCall.parse(text).fold(fail(methodTree.pos, _), identity)
      case _                               =>
        fail(methodTree.pos, s"the method name passed to MacroAdapters.forward in $name has to be a string literal")
    }
    if (tpt.isEmpty) fail(dd.pos, s"$name needs an explicit result type")
    if (mods.hasFlag(Flag.MACRO)) fail(dd.pos, s"$name is already a macro")
    paramss.flatten.foreach { param =>
      if (param.name.decodedName.toString.startsWith("evidence$"))
        fail(dd.pos, s"context bounds of $name are not supported, use an explicit implicit parameter list instead")
    }
    val tparams = enclosing.outerTypeParams ++ ownTparams
    tparams.foreach { tparam =>
      if (hasBoundedHoles(tparam))
        fail(tparam.pos, s"type parameter ${tparam.name} of $name has bounded holes, which are not supported")
    }
    val valueParams = enclosing.receiver.toList ++ paramss.flatten
    call.unknownNames(
      name.decodedName.toString,
      tparams.map(_.name.decodedName.toString),
      valueParams.map(_.name.decodedName.toString)
    ) match {
      case Nil    => ()
      case errors => fail(methodTree.pos, errors.mkString("\n"))
    }

    val ctx = TermName("c")
    // The entry point's own parameter may be called `c`.
    def ctxRef: Tree = Select(This(glueName), ctx)
    def tagName(tparam: TypeDef) = TermName(s"${tparam.name.encodedName.toString}$$macroAdapterTag")
    val bundleVal = TermName("bundle$macroAdapter")
    val resultVal = TermName("result$macroAdapter")

    val implParamss = paramss.map(_.map { param =>
      val tree = tq"$ctxRef.Tree"
      val tpe = param.tpt match {
        case repeated @ AppliedTypeTree(fun, _) if isRepeated(repeated) =>
          treeCopy.AppliedTypeTree(repeated, fun.duplicate, List(tree))
        case _ => tree
      }
      ValDef(Modifiers(Flag.PARAM), param.name, tpe, EmptyTree)
    })
    val tags = tparams.map { tparam =>
      ValDef(
        Modifiers(Flag.PARAM | Flag.IMPLICIT),
        tagName(tparam),
        tq"$ctxRef.WeakTypeTag[${appliedToAny(tparam)}]",
        EmptyTree
      )
    }
    // The bundle's `c` is a different path than the glue's `c` (Scala 2 does not see that both are the same value
    // even with a refinement), so the trees and tags are cast between them; the call itself is type-checked against
    // the bundle's own `Expr`/`Type`.
    val typeEvidences = tparams.map { tparam =>
      val evidence = TermName(s"${tparam.name.encodedName.toString}$$macroAdapterType")
      ctorName(tparam, name) match {
        case None =>
          q"@_root_.scala.annotation.unused implicit val $evidence: $bundleVal.Type[${tparam.name}] = ${tagName(tparam)}.asInstanceOf[$bundleVal.Type[${tparam.name}]]"
        case Some(ctor) =>
          q"""@_root_.scala.annotation.unused implicit val $evidence: $bundleVal.Type.$ctor[${tparam.name}] = {
                import $bundleVal.*
                Type.${ctor.toTermName}.fromUntyped[${tparam.name}](
                  ${tagName(tparam)}.tpe.typeConstructor.asInstanceOf[UntypedType]
                )
              }"""
      }
    }
    val receiverArg = enclosing.receiver.map { receiver =>
      receiver.name.decodedName.toString -> q"$bundleVal.Expr.macroReceiver[${receiver.tpt.duplicate}]"
    }
    val paramArgs = paramss.flatten.map { param =>
      val arg = param.tpt match {
        case repeated @ AppliedTypeTree(_, List(elem)) if isRepeated(repeated) =>
          val tree = TermName("tree$macroAdapter")
          q"${param.name}.map(($tree: $ctxRef.Tree) => $bundleVal.c.Expr[${elem.duplicate}]($tree.asInstanceOf[$bundleVal.c.Tree]))"
        case other =>
          q"$bundleVal.c.Expr[${withoutByName(other.duplicate)}](${param.name}.asInstanceOf[$bundleVal.c.Tree])"
      }
      param.name.decodedName.toString -> arg
    }
    val argsByName = (receiverArg.toList ++ paramArgs).toMap
    val (targs, argLists) = call.explicit match {
      case None =>
        (tparams.map(tparam => Ident(tparam.name)), List((receiverArg.toList ++ paramArgs).map(_._2)))
      case Some(MacroAdaptersCall.Explicit(typeArgs, lists, _)) =>
        (
          typeArgs.getOrElse(Nil).map(name => Ident(tparams.find(_.name.decodedName.toString == name).get.name)),
          lists.map(_.map(argsByName(_).duplicate))
        )
    }
    val callTree = {
      val select = q"$bundleVal.${TermName(call.method).encodedName.toTermName}"
      val withTypes = if (targs.isEmpty) select else q"$select[..$targs]"
      argLists.filter(_.nonEmpty || call.explicit.isDefined).foldLeft(withTypes)((fun, args) => q"$fun(..$args)")
    }
    val body = q"""{
      val $bundleVal = new ${bundle.duplicate}($ctxRef)
      ..$typeEvidences
      val $resultVal: $bundleVal.Expr[${tpt.duplicate}] = $callTree
      $resultVal.asInstanceOf[$ctxRef.Expr[${tpt.duplicate}]]
    }"""
    val implementation = atPos(dd.rhs.pos.focus)(
      DefDef(
        NoMods,
        implName,
        tparams.map(withoutVariance),
        implParamss ++ (if (tags.isEmpty) Nil else List(tags)),
        tq"$ctxRef.Expr[${tpt.duplicate}]",
        body
      )
    )
    def entryPoint(holder: TermName): DefDef = {
      val implRef = Select(Select(Ident(holder), glueName.toTermName), implName)
      val macroRef = if (tparams.isEmpty) implRef else TypeApply(implRef, tparams.map(tparam => Ident(tparam.name)))
      treeCopy.DefDef(
        dd,
        Modifiers(mods.flags | Flag.MACRO, mods.privateWithin, mods.annotations),
        name,
        ownTparams,
        paramss,
        tpt,
        atPos(dd.rhs.pos)(macroRef)
      )
    }
    Generated(dd, entryPoint, implementation)
  }

  // A class's type parameter may be variant, a method's may not.
  private def withoutVariance(tparam: TypeDef): TypeDef =
    TypeDef(Modifiers(Flag.PARAM), tparam.name, tparam.tparams.map(_.duplicate), tparam.rhs.duplicate)

  private def isForward(tree: Tree): Boolean = tree match {
    case DefDef(_, _, _, _, _, Forward(_, _)) => true
    case _                                    => false
  }

  private def receiverOf(cls: ClassDef): ValDef = {
    val constructorParams = cls.impl.body.collectFirst { case DefDef(_, termNames.CONSTRUCTOR, _, vparamss, _, _) =>
      vparamss
    }
    constructorParams match {
      case Some(List(List(receiver))) if !receiver.mods.hasFlag(Flag.IMPLICIT) => receiver
      case _                                                                   =>
        fail(
          cls.pos,
          s"implicit class ${cls.name} has to take exactly one parameter (and no implicit parameters) to have MacroAdapters.forward entry points"
        )
    }
  }

  private def isImplicitClass(tree: Tree): Boolean = tree match {
    case cls: ClassDef => cls.mods.hasFlag(Flag.IMPLICIT) && cls.impl.body.exists(isForward)
    case _             => false
  }

  private def importsMacrosFeature(imported: Import): Boolean = {
    val path = imported.expr.toString.stripPrefix("_root_.")
    (path == "scala.language.experimental" || path == "language.experimental") && imported.selectors.exists {
      selector =>
        val name = selector.name.decodedName.toString
        (name == "macros" && selector.rename != termNames.WILDCARD) || name == "_"
    }
  }

  // An implicit search for the feature would find the user's import, but searching while the annotation expands makes
  // the compiler complete symbols too early (a package object extending the holder becomes cyclic), so the imports in
  // scope of the holder are read from the parsed file.
  private def macrosFeatureImportedBefore(holder: ImplDef): Boolean = {
    def isHolder(tree: Tree): Boolean = tree match {
      case definition: ImplDef =>
        definition.name == holder.name
      case _ => false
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

  def transform(annottees: Tree*): Tree = {
    val (holder, companion) = annottees.toList match {
      case (module: ModuleDef) :: Nil                    => (module, None)
      case (cls: ClassDef) :: Nil                        => (cls, None)
      case (cls: ClassDef) :: (module: ModuleDef) :: Nil => (cls, Some(module))
      case _ => fail(c.enclosingPosition, "it can only annotate an object, a class or a trait")
    }
    val (holderName, holderTypeParams, body) = holder match {
      case module: ModuleDef => (module.name, Nil, module.impl.body)
      case cls: ClassDef     => (cls.name.toTermName, cls.tparams, cls.impl.body)
    }

    val options = c.prefix.tree match {
      case Apply(_, arguments) =>
        MacroAdaptersOptions
          .parse(arguments.map(optionArgument))
          .fold(errors => fail(c.prefix.tree.pos, errors.mkString("\n")), identity)
      case _ => MacroAdaptersOptions.default
    }
    val forwards: List[(DefDef, Enclosing)] = body.flatMap {
      case dd: DefDef if isForward(dd)           => List(dd -> inHolder.copy(outerTypeParams = holderTypeParams))
      case cls: ClassDef if isImplicitClass(cls) =>
        val enclosing = Enclosing(cls.tparams, Some(receiverOf(cls)), s"${cls.name.encodedName.toString}$$")
        cls.impl.body.collect { case dd: DefDef if isForward(dd) => dd -> enclosing }
      case _ => Nil
    }
    if (forwards.isEmpty)
      fail(c.enclosingPosition, s"$holderName has no method with MacroAdapters.forward[Bundle](\"method\") as its body")
    def baseName(dd: DefDef, enclosing: Enclosing) = enclosing.implPrefix + dd.name.encodedName.toString
    val overloaded = forwards
      .groupBy { case (dd, enclosing) => baseName(dd, enclosing) }
      .collect {
        case (name, defs) if defs.size > 1 => name
      }
      .toSet
    val overloadIndex = scala.collection.mutable.Map.empty[String, Int]
    val generated = forwards.map { case (dd, enclosing) =>
      val base = baseName(dd, enclosing)
      val implName =
        if (overloaded(base)) {
          val index = overloadIndex.getOrElse(base, 0) + 1
          overloadIndex(base) = index
          TermName(s"$base$$$index")
        } else TermName(base)
      generate(dd, implName, enclosing)
    }

    val glue = List(
      if (options.whitebox)
        q"""private class $glueName(val c: _root_.scala.reflect.macros.whitebox.Context) {
          ..${generated.map(_.implementation)}
        }"""
      else
        q"""private class $glueName(val c: _root_.scala.reflect.macros.blackbox.Context) {
          ..${generated.map(_.implementation)}
        }"""
    )
    val entryPoints = generated.map(g => g.original -> g.entryPoint(holderName)).toMap
    // The generated `macro` defs need the macros feature where they are type-checked, i.e. in the user's file, which
    // has no reason to import it since the user wrote no `macro`. The import is renamed so that it cannot shadow (or be
    // shadowed by) a `macros` the holder may define or import.
    val macrosFeature =
      q"import _root_.scala.language.experimental.{macros => ${TermName(c.freshName("macrosFeature"))}}"
    // When the user enabled the feature (an import, which ours would leave unused, or `-language:`), nothing is added.
    lazy val macrosFeatureEnabled =
      c.compilerSettings.exists(setting =>
        setting.startsWith("-language:") &&
          setting.stripPrefix("-language:").split(',').exists(f => f == "experimental.macros" || f == "_")
      ) || macrosFeatureImportedBefore(holder)
    // The compiler reads early definitions and the constructor off the beginning of the body, so the import goes after.
    def withMacrosFeature(body: List[Tree]): List[Tree] = if (macrosFeatureEnabled) body
    else {
      val isConstructor: Tree => Boolean = {
        case DefDef(_, name, _, _, _, _) => name == termNames.CONSTRUCTOR || name == TermName("$init$")
        case _                           => false
      }
      body.lastIndexWhere(isConstructor) match {
        case -1    => macrosFeature :: body
        case index => (body.take(index + 1) :+ macrosFeature) ++ body.drop(index + 1)
      }
    }
    def withEntryPoints(body: List[Tree]): List[Tree] = body.map {
      case dd: DefDef if entryPoints.contains(dd) => entryPoints(dd)
      case cls: ClassDef if isImplicitClass(cls)  =>
        treeCopy.ClassDef(
          cls,
          cls.mods,
          cls.name,
          cls.tparams,
          treeCopy.Template(cls.impl, cls.impl.parents, cls.impl.self, withEntryPoints(cls.impl.body))
        )
      case other => other
    }

    // Macro implementations have to be static, so a class or a trait keeps the glue in its companion object.
    val result = holder match {
      case module: ModuleDef =>
        List(
          treeCopy.ModuleDef(
            module,
            module.mods,
            module.name,
            treeCopy.Template(
              module.impl,
              module.impl.parents,
              module.impl.self,
              withMacrosFeature(withEntryPoints(module.impl.body)) ++ glue
            )
          )
        )
      case cls: ClassDef =>
        val newClass = treeCopy.ClassDef(
          cls,
          cls.mods,
          cls.name,
          cls.tparams,
          treeCopy.Template(
            cls.impl,
            cls.impl.parents,
            cls.impl.self,
            withMacrosFeature(withEntryPoints(cls.impl.body))
          )
        )
        val newCompanion = companion match {
          case Some(module) =>
            treeCopy.ModuleDef(
              module,
              module.mods,
              module.name,
              treeCopy.Template(module.impl, module.impl.parents, module.impl.self, module.impl.body ++ glue)
            )
          case None => q"object $holderName { ..$glue }"
        }
        List(newClass, newCompanion)
    }
    if (c.settings.contains("hearth.macroAdapters.debug"))
      result.foreach(tree => c.info(c.enclosingPosition, showCode(tree), force = true))
    q"..$result"
  }
}
