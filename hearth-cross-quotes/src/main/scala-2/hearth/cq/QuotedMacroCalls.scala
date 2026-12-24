package hearth
package cq

import scala.reflect.macros.blackbox
import scala.tools.nsc.Global

/** Macro calls written in the body of an `Expr.quote` (outside of `Expr.splice`), which should expand where the quote
  * is spliced - like `inline` calls in Scala 3 quotes.
  *
  * The body of a Scala 2 quote is typed before `Expr.quote` expands, so a macro called in it is expanded with the
  * quote's own types and arguments: an `Expr.splice` placeholder instead of the argument it stands for, or a macro
  * implementation compiled in the same run, which the compiler cannot run at all. `Expr.quote` is a macro returning the
  * builder that takes the body, so it expands before the body is typed: it marks the body's trees, and a macro plugin
  * (installed by it) lets the marked macro calls that fail to expand there stay as they are. The calls that expanded
  * are put back by `Expr.quote`, so both kinds are expanded again at the splice site.
  */
private[cq] object QuotedMacroCalls {

  private case object QuotedTree

  private val pluginInstalledIn = new java.util.WeakHashMap[Global, java.lang.Boolean]

  /** Marks the trees of the arguments of the `Expr.quote` call that `c.macroApplication` (`Expr.quote`) is a part of.
    *
    * The arguments are found by position in the tree of the enclosing method, which still holds the untyped trees that
    * the typer is about to type.
    */
  def markQuoteBody(c: blackbox.Context): Unit = {
    import c.universe.*
    val global = c.universe.asInstanceOf[Global]
    installPlugin(global)

    val quotePos = c.macroApplication.pos
    def isThisQuote(fun: Tree): Boolean = fun match {
      case TypeApply(inner, _)                  => isThisQuote(inner)
      case Select(inner, TermName("apply"))     => isThisQuote(inner)
      case quote @ Select(_, TermName("quote")) =>
        quote.pos != NoPosition && quote.pos.point == quotePos.point && quote.pos.source == quotePos.source
      case _ => false
    }
    def isSplice(fun: Tree): Boolean = fun match {
      case TypeApply(inner, _)                                                               => isSplice(inner)
      case Select(Ident(TermName("Expr")) | Select(_, TermName("Expr")), TermName("splice")) => true
      case _                                                                                 => false
    }
    def mark(tree: Tree): Unit = tree match {
      case Apply(fun, _) if isSplice(fun) => ()
      case _                              =>
        tree.asInstanceOf[global.Tree].updateAttachment(QuotedTree)
        tree.children.foreach(mark)
    }
    object finder extends Traverser {
      var found = false
      override def traverse(tree: Tree): Unit = tree match {
        case Apply(fun, args) if !found && isThisQuote(fun) =>
          found = true
          args.foreach(mark)
        case _ => if (!found) super.traverse(tree)
      }
    }

    @scala.annotation.nowarn // No replacement and it's not going anywhere
    val enclosingMethod = c.enclosingMethod
    if (enclosingMethod != EmptyTree) finder.traverse(enclosingMethod)
    if (!finder.found) {
      @scala.annotation.nowarn // No replacement and it's not going anywhere
      val enclosingFile = c.enclosingUnit.body
      finder.traverse(enclosingFile)
    }
  }

  private def installPlugin(global: Global): Unit = pluginInstalledIn.synchronized {
    if (pluginInstalledIn.get(global) == null) {
      pluginInstalledIn.put(global, java.lang.Boolean.TRUE)
      global.analyzer.addMacroPlugin(keepFailedQuotedMacroCalls(global))
    }
  }

  private def keepFailedQuotedMacroCalls(global: Global): global.analyzer.MacroPlugin = {
    import global.*
    import global.analyzer.*

    // As the compiler's own `isMacroExpansionSuppressed`: the typed call can be wrapped in inferred type or implicit
    // arguments, which do not carry the mark.
    def isQuoted(tree: Tree): Boolean = tree.hasAttachment[QuotedTree.type] || (tree match {
      case Apply(fun, _)     => isQuoted(fun)
      case TypeApply(fun, _) => isQuoted(fun)
      case _                 => false
    })

    def macroDefOf(tree: Tree): Symbol = tree match {
      case Apply(fun, _)     => macroDefOf(fun)
      case TypeApply(fun, _) => macroDefOf(fun)
      case _                 => tree.symbol
    }

    new MacroPlugin {
      override def pluginsMacroExpand(
          typer: Typer,
          expandee: Tree,
          mode: scala.reflect.internal.Mode,
          pt: Type
      ): Option[Tree] =
        if (!isQuoted(expandee)) None
        else {
          val macroDef = macroDefOf(expandee)
          val macroDefWasErroneous = macroDef.isError
          // A failed expansion marks the expandee as erroneous, so it is tried on a copy.
          val attempt = expandee.duplicate
          typer.silent(standardMacroExpand(_, attempt, mode, pt), reportAmbiguousErrors = false) match {
            case SilentResultValue(expanded) if !expanded.isErroneous => Some(expanded)
            case _                                                    =>
              // A macro implementation that cannot be loaded (compiled in the same run) marks the macro itself as
              // erroneous, and then its other calls are not seen as macro calls anymore.
              if (macroDef != NoSymbol && !macroDefWasErroneous)
                macroDef.resetFlag(scala.reflect.internal.Flags.IS_ERROR)
              Some(expandee)
          }
        }
    }
  }
}
