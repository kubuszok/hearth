package hearth
package fp

import scala.language.experimental.macros

/** The [[DirectStyle.RunSafe]] of the innermost [[DirectStyle.scope]] of `F`, which [[DirectStyle.runSafe]] uses.
  *
  * Created by the code that `scope[F] { ... }` expands to (which is why the constructor is public), not by users.
  *
  * @since 0.4.8
  */
final class DirectStyleScope[-F[_]](runSafe: DirectStyle.RunSafe[F]) {

  /** Extracts `value` - `F` is contravariant, so a scope of `Option` also extracts a `Some[A]`, whose `F` is inferred
    * as `Some`.
    */
  def run[A](value: => F[A]): A = runSafe(value)
}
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
  * `DirectStyleScope[F]` that [[DirectStyle.runSafe]] needs. This macro replaces those of its own `F` with the
  * `DirectStyleScope` of a `DirectStyle.scoped` block, and moves `body` into that block. Scopes nested in `body` are
  * expanded first, so they have already replaced theirs: the remaining ones belong to this scope.
  */
final private[fp] class ScopeBuilderMacros(val c: scala.reflect.macros.blackbox.Context) {
  import c.universe.*

  def applyImpl[F[_], A](body: c.Tree)(F: c.Tree)(implicit
      FTag: c.WeakTypeTag[F[Any]],
      ATag: c.WeakTypeTag[A]
  ): c.Tree = {
    val fCtor = FTag.tpe.typeConstructor
    val notInScope = typeOf[DirectStyleScope.type].member(TermName("notInScope"))
    val runSafe = typeOf[DirectStyle.type].member(TermName("runSafe"))
    // `DirectStyleScope` is contravariant, so the fallback is inferred as `notInScope[Any]`: the `F` that the value was
    // extracted from is `runSafe`'s own type argument. `runSafe(Some(a))` infers it as `Some`, which a scope of `Option`
    // serves.
    def isThisScopes(runSafeF: Type): Boolean =
      appliedType(runSafeF, typeOf[Any]) <:< appliedType(fCtor, typeOf[Any])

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
      override def transform(tree: Tree): Tree = tree match {
        case Apply(call @ Apply(TypeApply(fun, List(f, _)), _), List(fallback @ TypeApply(fallbackFun, _)))
            if fun.symbol == runSafe && fallbackFun.symbol == notInScope && isThisScopes(f.tpe) =>
          replaced += 1
          val scope = c.internal.setPos(c.internal.setType(Ident(scopeSymbol), scopeSymbol.info), fallback.pos)
          treeCopy.Apply(tree, transform(call), List(scope))
        case _ => super.transform(tree)
      }
    }.transform(body)
    val ownedByClosure = c.internal.changeOwner(withScope, c.internal.enclosingOwner, closureSymbol)

    new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        // A scope whose body only nests other scopes does not use its own value, which `-Wunused` would report.
        case Block(List(scope: ValDef), _) if scope.symbol == scopeSymbol =>
          if (replaced == 0) ownedByClosure else treeCopy.Block(tree, List(scope), ownedByClosure)
        case _ => super.transform(tree)
      }
    }.transform(skeleton)
  }
}
