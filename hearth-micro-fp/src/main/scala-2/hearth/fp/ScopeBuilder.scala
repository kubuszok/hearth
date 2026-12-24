package hearth
package fp

import scala.language.experimental.macros

/** A parent of [[DirectStyle.RunSafe]], so that its companion is in the implicit scope of every `RunSafe[F]`. */
private[fp] trait RunSafeOutsideOfScope

/** Fills in the [[DirectStyle.RunSafe]] while `scope[F] { ... }`'s body is typechecked, before the macro replaces it
  * with the `RunSafe` of the scope. Anywhere else it stays, and reports that `runSafe` is used outside of a scope.
  *
  * It is a public top-level object because a `scope` around an `Expr.quote` of Cross-Quotes sees the quoted code
  * printed and parsed again before the scope is expanded, with this reference in it.
  */
object RunSafeOutsideOfScope {

  @scala.annotation.compileTimeOnly(
    "runSafe(...), and any method taking an implicit RunSafe[F], can only be used inside DirectStyle.scope[F] { ... } (or MIO.scope { ... }) with the same F"
  )
  implicit def notInScope[F[_]]: DirectStyle.RunSafe[F] = sys.error("runSafe(...) used outside of DirectStyle.scope")
}

/** Builds a [[DirectStyle.scope]]: `scope[F] { ... }`.
  *
  * @since 0.4.8
  */
final class ScopeBuilder[F[_]] {

  /** Runs `body`, in which [[DirectStyle.runSafe]] extracts values of `F[X]`.
    *
    * @since 0.4.8
    */
  def apply[A](body: A)(implicit F: DirectStyle[F]): F[A] = macro ScopeBuilderMacros.applyImpl[F, A]
}

/** Scala 2 has no context functions, so `body` is typechecked with `RunSafeOutsideOfScope.notInScope` filling in every
  * `RunSafe[F]` that [[DirectStyle.runSafe]] (or a helper taking it implicitly) needs. This macro replaces those of its
  * own `F` with the `RunSafe` of a `DirectStyle.scoped` block, and moves `body` into that block. Scopes nested in
  * `body` are expanded first, so they have already replaced theirs: the remaining ones belong to this scope.
  */
final private[fp] class ScopeBuilderMacros(val c: scala.reflect.macros.blackbox.Context) {
  import c.universe.*

  def applyImpl[F[_], A](body: c.Tree)(F: c.Tree)(implicit
      FTag: c.WeakTypeTag[F[Any]],
      ATag: c.WeakTypeTag[A]
  ): c.Tree = {
    val fCtor = FTag.tpe.typeConstructor
    val notInScope = typeOf[RunSafeOutsideOfScope.type].member(TermName("notInScope"))
    // `RunSafe` is contravariant, so the fallback itself is inferred as `notInScope[Any]`: the `F` it stands for is in
    // the parameter it is passed to - `runSafe`'s `RunSafe[Some]` for `runSafe(Some(a))`, which a scope of `Option`
    // serves, or the `RunSafe[F]` of a helper method that takes it implicitly. `baseType` also sees through an alias of
    // the `RunSafe` type (`type OptionRunSafe = RunSafe[Option]`).
    val runSafeClass = typeOf[DirectStyle.RunSafe[Option]].typeSymbol
    def isThisScopes(parameter: Type): Boolean = {
      val byValue = parameter match {
        case TypeRef(_, byName, List(underlying)) if byName == definitions.ByNameParamClass => underlying
        case _                                                                              => parameter
      }
      byValue.baseType(runSafeClass).typeArgs match {
        case List(scopeF) => appliedType(scopeF, typeOf[Any]) <:< appliedType(fCtor, typeOf[Any])
        case _            => false
      }
    }

    def isFallback(tree: Tree): Boolean = tree match {
      case TypeApply(fun, _) => fun.symbol == notInScope
      case _                 => false
    }

    def thisScopesFallbacks(tree: Apply): List[Tree] = {
      val parameters = tree.fun.tpe match {
        case MethodType(params, _) => params.map(_.info)
        case _                     => Nil
      }
      tree.args.zip(parameters).collect {
        case (fallback, parameter) if isFallback(fallback) && isThisScopes(parameter) => fallback
      }
    }
    // A scope whose body only nests other scopes does not use its own `RunSafe`, which `-Wunused` would report.
    val usesRunSafe = body.exists {
      case apply: Apply => thisScopesFallbacks(apply).nonEmpty
      case _            => false
    }

    // Typechecked first with a placeholder body, so that the closure and its `RunSafe` parameter have symbols.
    val runSafeName = TermName(c.freshName("runSafe"))
    val skeleton = c.typecheck(q"""
      $F.scoped[${ATag.tpe}] { (${if (usesRunSafe) runSafeName
      else termNames.WILDCARD}: _root_.hearth.fp.DirectStyle.RunSafe[$fCtor]) =>
        (_root_.scala.Predef.??? : ${ATag.tpe})
      }""")
    var runSafeSymbol: Symbol = NoSymbol
    var closureSymbol: Symbol = NoSymbol
    skeleton.foreach {
      case closure @ Function(List(runSafe), Typed(_, _)) =>
        closureSymbol = closure.symbol
        runSafeSymbol = runSafe.symbol
      case _ =>
    }

    val withScope = new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case Apply(fun, args) if args.exists(isFallback) =>
          val parameters = fun.tpe match {
            case MethodType(params, _) => params.map(_.info)
            case _                     => Nil
          }
          val withThisScope = args.zipAll(parameters, EmptyTree, NoType).collect {
            case (fallback, parameter) if isFallback(fallback) && isThisScopes(parameter) =>
              c.internal.setPos(c.internal.setType(Ident(runSafeSymbol), runSafeSymbol.info), fallback.pos)
            case (arg, _) if arg.nonEmpty => transform(arg)
          }
          treeCopy.Apply(tree, transform(fun), withThisScope)
        case _ => super.transform(tree)
      }
    }.transform(body)
    val ownedByClosure = c.internal.changeOwner(withScope, c.internal.enclosingOwner, closureSymbol)

    new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case closure @ Function(List(runSafe), _) if runSafe.symbol == runSafeSymbol =>
          treeCopy.Function(closure, List(runSafe), ownedByClosure)
        case _ => super.transform(tree)
      }
    }.transform(skeleton)
  }
}
