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
    "runSafe(...), and any method taking an implicit DirectStyleScope[F], can only be used inside DirectStyle.scope[F] { ... } (or MIO.scope { ... }) with the same F"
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
  * `DirectStyleScope[F]` that [[DirectStyle.runSafe]] (or a helper taking the scope implicitly) needs. This macro
  * replaces those of its own `F` with the `DirectStyleScope` of a `DirectStyle.scoped` block, and moves `body` into
  * that block. Scopes nested in `body` are expanded first, so they have already replaced theirs: the remaining ones
  * belong to this scope.
  */
final private[fp] class ScopeBuilderMacros(val c: scala.reflect.macros.blackbox.Context) {
  import c.universe.*

  def applyImpl[F[_], A](body: c.Tree)(F: c.Tree)(implicit
      FTag: c.WeakTypeTag[F[Any]],
      ATag: c.WeakTypeTag[A]
  ): c.Tree = {
    val fCtor = FTag.tpe.typeConstructor
    val notInScope = typeOf[DirectStyleScope.type].member(TermName("notInScope"))
    // `DirectStyleScope` is contravariant, so the fallback itself is inferred as `notInScope[Any]`: the `F` it stands
    // for is in the parameter it is passed to - `runSafe`'s `DirectStyleScope[Some]` for `runSafe(Some(a))`, which a
    // scope of `Option` serves, or the `DirectStyleScope[F]` of a helper method that takes the scope implicitly.
    // `baseType` also sees through an alias of the scope type (`type OptScope = DirectStyleScope[Option]`).
    val scopeClass = typeOf[DirectStyleScope[Option]].typeSymbol
    def isThisScopes(parameter: Type): Boolean = {
      val byValue = parameter match {
        case TypeRef(_, byName, List(underlying)) if byName == definitions.ByNameParamClass => underlying
        case _                                                                              => parameter
      }
      byValue.baseType(scopeClass).typeArgs match {
        case List(scopeF) => appliedType(scopeF, typeOf[Any]) <:< appliedType(fCtor, typeOf[Any])
        case _            => false
      }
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

    def isFallback(tree: Tree): Boolean = tree match {
      case TypeApply(fun, _) => fun.symbol == notInScope
      case _                 => false
    }

    var replaced = 0
    val withScope = new Transformer {
      override def transform(tree: Tree): Tree = tree match {
        case Apply(fun, args) if args.exists(isFallback) =>
          val parameters = fun.tpe match {
            case MethodType(params, _) => params.map(_.info)
            case _                     => Nil
          }
          val withThisScope = args.zipAll(parameters, EmptyTree, NoType).collect {
            case (fallback, parameter) if isFallback(fallback) && isThisScopes(parameter) =>
              replaced += 1
              c.internal.setPos(c.internal.setType(Ident(scopeSymbol), scopeSymbol.info), fallback.pos)
            case (arg, _) if arg.nonEmpty => transform(arg)
          }
          treeCopy.Apply(tree, transform(fun), withThisScope)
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
