package hearth
package typed

import scala.reflect.macros.blackbox

/** Prepares typed trees to be moved into a new owner: the body of a generated (or quoted) lambda, `def`, `lazy val` or
  * class.
  *
  * Every definition in a typed tree (a `val`, a `def`, an object, a class, a lambda, a pattern binder) is owned by the
  * symbol of the place where the tree was typed, e.g. the method calling the macro, for a lambda passed to the macro or
  * an implicit summoned there. Moved into the body of a lambda, a `def` or a `lazy val`, such a definition would still
  * claim to be in the old place, so the compiler would not capture the values it uses in its new place (and would look
  * its local variables up in another method), which crashes the backend.
  *
  * The new owner does not exist until the expansion is typed, so such a tree is untypechecked, to be typed again in its
  * new place, against the type it had (from which e.g. a user's lambda gets its parameter types again). Changing the
  * owners of its symbols instead would break the other places that the same tree is spliced into.
  *
  * The same holds for a tree spliced at the top level of the expansion, whose definitions are owned by a place that the
  * expansion is not in, e.g. an argument of a call inside a lambda passed to the macro (taken out of it with
  * `DestructuredExpr`), whose definitions are owned by that lambda.
  */
final private[hearth] class DefinitionsResettler[C <: blackbox.Context](val c: C) {
  import c.universe.*

  private def hasSymbol(tree: Tree): Boolean = tree.symbol != null && tree.symbol != NoSymbol

  private def definitionsIn(typed: Tree): List[Symbol] =
    typed.collect { case tree @ (_: DefTree | _: Function) if hasSymbol(tree) => tree.symbol }

  // The members of an object are owned by its class, and the statements of a class body by the symbol of the template
  // (its local dummy), neither of which is the symbol of a definition tree.
  private def symbolsDefinedIn(typed: Tree): Set[Symbol] = {
    val templates = typed.collect { case tree: Template if hasSymbol(tree) => tree.symbol }
    (definitionsIn(typed).flatMap { definition =>
      if (definition.isModule) List(definition, definition.asModule.moduleClass) else List(definition)
    } ++ templates).toSet
  }

  private def definesSymbolOwnedOutside(typed: Tree, isKeptOwner: Symbol => Boolean): Boolean = {
    lazy val definedInside = symbolsDefinedIn(typed)
    definitionsIn(typed).exists { definition =>
      definition.owner != NoSymbol && !definedInside(definition.owner) && !isKeptOwner(definition.owner)
    }
  }

  // Typing a definition again loses the types it inferred (e.g. of a `val` without a type annotation), so it is done only
  // for the definitions which crash the backend in another owner (local variables of their owner's method).
  private def definesLocalVariableOwnedOutside(typed: Tree, isKeptOwner: Symbol => Boolean): Boolean = {
    lazy val definedInside = symbolsDefinedIn(typed)
    typed.exists {
      case tree @ (_: ValDef | _: ModuleDef) if hasSymbol(tree) =>
        val sym = tree.symbol
        (sym.isModule || sym.asTerm.isLazy || sym.asTerm.isVar) && !definedInside(sym.owner) && !isKeptOwner(sym.owner)
      case _ => false
    }
  }

  private def isValue(typed: Tree): Boolean = typed.isTerm && !typed.isDef && (typed match {
    case Typed(_, Ident(typeNames.WILDCARD_STAR)) => false
    case _                                        =>
      typed.tpe match {
        case NoType | _: MethodType | _: PolyType | NullaryMethodType(_) => false
        case _                                                           => true
      }
  })

  private def typedAgain(value: Tree): Tree = {
    val tpe = value.tpe.widen
    val definedInside = symbolsDefinedIn(value)
    val untyped = c.untypecheck(value)
    // The new symbols of the definitions inside will not be the ones its type might mention.
    if (tpe.exists(part => definedInside(part.typeSymbol) || definedInside(part.termSymbol))) untyped
    else atPos(value.pos)(Typed(untyped, TypeTree(tpe)))
  }

  /** `tree` (a `Tree` of [[c]]), which is going to be moved into a new owner, with its typed parts that need it
    * prepared for that.
    */
  def prepareForNewOwner(tree: Any): Any = prepare(tree, _ => false)

  /** `tree` (a `Tree` of [[c]]), which is going to be spliced at the top level of the expansion, with its typed parts
    * whose definitions are owned by a place the expansion is not in prepared for that.
    */
  def prepareForExpansion(tree: Any): Any = {
    val ownersOfExpansion = Iterator.iterate(c.internal.enclosingOwner)(_.owner).takeWhile(_ != NoSymbol).toSet
    prepare(tree, ownersOfExpansion)
  }

  private def prepare(tree: Any, isKeptOwner: Symbol => Boolean): Any = {
    object preparer extends Transformer {
      override def transform(tree: Tree): Tree =
        if (tree.tpe == null) tree match {
          case _: TypTree                => tree
          case CaseDef(pat, guard, body) => treeCopy.CaseDef(tree, pat, transform(guard), transform(body))
          case _                         => super.transform(tree)
        }
        else
          tree match {
            case _: DefTree | _: Import =>
              if (definesLocalVariableOwnedOutside(tree, isKeptOwner)) c.untypecheck(tree) else tree
            case _ if !definesSymbolOwnedOutside(tree, isKeptOwner) => tree
            case _ if isValue(tree)                                 => typedAgain(tree)
            // The typer does not look inside a typed tree, so it would not type what was changed there.
            case _ =>
              val transformed = super.transform(tree)
              if (transformed ne tree) c.internal.setType(transformed, null)
              transformed
          }
    }
    preparer.transform(tree.asInstanceOf[Tree])
  }
}
