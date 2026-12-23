package hearth
package fp

import scala.language.experimental.macros

/** The [[DirectStyle.RunSafe]] of the innermost [[DirectStyle.scope]] of `F`, which [[DirectStyle.runSafe]] uses.
  *
  * Created by the code that `scope[F] { ... }` expands to (which is why the constructor is public), not by users.
  *
  * @since 0.4.8
  */
final class DirectStyleScope[F[_]](val runSafe: DirectStyle.RunSafe[F])
object DirectStyleScope {

  /** Fills in the `DirectStyleScope` while `scope[F] { ... }`'s body is typechecked, before the macro replaces it.
    * Anywhere else it stays, and reports that `runSafe` is used outside of a scope.
    */
  @scala.annotation.compileTimeOnly(
    "runSafe(...) can only be used inside DirectStyle.scope[F] { ... } (or MIO.scope { ... }) with the same F"
  )
  implicit def notInScope[F[_]]: DirectStyleScope[F] = sys.error("runSafe(...) used outside of DirectStyle.scope")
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

/** Scala 2 has no context functions, so `body` is typechecked with `DirectStyleScope.notInScope` filling in every
  * `DirectStyleScope[F]` that [[DirectStyle.runSafe]] needs. This macro replaces those of its own `F` with the `DirectStyleScope` of a
  * `DirectStyle.scoped` block, and moves `body` into that block. Scopes nested in `body` are expanded first, so they have
  * already replaced theirs: the remaining ones belong to this scope.
  */
private[fp] final class ScopeBuilderMacros(val c: scala.reflect.macros.blackbox.Context) {
  import c.universe.*

  def applyImpl[F[_], A](body: c.Tree)(F: c.Tree)(implicit
      FTag: c.WeakTypeTag[F[Any]],
      ATag: c.WeakTypeTag[A]
  ): c.Tree = {
    val fCtor = FTag.tpe.typeConstructor
    val notInScope = typeOf[DirectStyleScope.type].member(TermName("notInScope"))
    def isThisScopes(tree: Tree): Boolean = tree match {
      case TypeApply(fun, List(f)) if fun.symbol == notInScope =>
        appliedType(f.tpe, typeOf[Any]) =:= appliedType(fCtor, typeOf[Any])
      case _ => false
    }

    // Typechecked first with a placeholder body, so that the scope value and the closure have symbols to refer to.
    val scopeName = TermName(c.freshName("scope"))
    val skeleton = c.typecheck(q"""
      $F.scoped[${ATag.tpe}] { (runSafe: _root_.hearth.fp.DirectStyle.RunSafe[$fCtor]) =>
        implicit val $scopeName: _root_.hearth.fp.DirectStyleScope[$fCtor] =
          new _root_.hearth.fp.DirectStyleScope[$fCtor](runSafe)
        (_root_.scala.Predef.??? : ${ATag.tpe})
      }""")
    var scopeSymbol: Symbol = NoSymbol
    var closureSymbol: Symbol = NoSymbol
    skeleton.foreach {
      case closure @ Function(List(_), Block(List(scope: ValDef), _)) if scope.name == scopeName =>
        closureSymbol = closure.symbol
        scopeSymbol = scope.symbol
      case _ =>
    }

    var replaced = 0
    val withScope = new Transformer {
      override def transform(tree: Tree): Tree =
        if (isThisScopes(tree)) {
          replaced += 1
          c.internal.setType(Ident(scopeSymbol), scopeSymbol.info)
        } else super.transform(tree)
    }.transform(body)
    val ownedByClosure = c.internal.changeOwner(withScope, c.internal.enclosingOwner, closureSymbol)

    new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        // A scope whose body only nests other scopes does not use its own value, which `-Wunused` would report.
        case Block(List(scope: ValDef), _) if scope.symbol == scopeSymbol =>
          if (replaced == 0) ownedByClosure else treeCopy.Block(tree, List(scope), ownedByClosure)
        case _                                                         => super.transform(tree)
      }
    }.transform(skeleton)
  }
}
