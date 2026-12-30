package hearth
package internal

import scala.annotation.StaticAnnotation
import scala.language.experimental.macros

/** Called by the code that `@CrossMacro` generates on Scala 2, not meant to be called directly.
  *
  * Scala 2 binds a macro to a method of the bundle without comparing the types of the entry point with the types of the
  * bundle method, so the body of the entry point is type-checked again, in a private member, as an IDE sees it. The
  * macros report why a bundle method cannot be called by an entry point. The builder is passed (and ignored) so that
  * its options are type-checked, and the user's import of `CrossMacroBundle` is used, as in the written body.
  */
object CrossMacroCheck {

  def apply[Bundle, Result](builder: CrossMacroBundle.Of[Bundle])(
      select: (Bundle with MacroCommons with CrossMacroBundle.Selection) => Result
  ): Result =
    macro cq.CrossMacroMacros.check[Bundle, Result]

  def receiver[Bundle, Result](builder: CrossMacroBundle.Of[Bundle])(
      select: (Bundle with MacroCommons with CrossMacroBundle.Selection) => Result
  ): Result =
    macro cq.CrossMacroMacros.checkReceiver[Bundle, Result]
}

/** Put on a generated Scala 2 bundle class by `@CrossMacroBundle`: why it has no `forwarder` method, for the entry
  * points that call it to report.
  */
final class CrossMacroNotForwarded(forwarder: String, reason: String) extends StaticAnnotation
