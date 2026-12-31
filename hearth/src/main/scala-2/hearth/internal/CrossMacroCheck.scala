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

  // A bundle trait self-typed with the platform's cake declares its methods with the platform's `Expr` and `Type`
  // (`c.Expr`, `c.WeakTypeTag`), which `CrossMacroBundle.Selection` cannot show as the entry point's values, so its
  // selection is checked on the cake itself, with the entry point's values passed through `expr`/`varArgs`.

  def platform[Bundle, Result](builder: CrossMacroBundle.Of[Bundle])(
      select: (Bundle with MacroCommonsScala2) => Result
  ): Result =
    macro cq.CrossMacroMacros.checkPlatform[Bundle, Result]

  def platformReceiver[Bundle, Result](builder: CrossMacroBundle.Of[Bundle])(
      select: (Bundle with MacroCommonsScala2) => Result
  ): Result =
    macro cq.CrossMacroMacros.checkPlatformReceiver[Bundle, Result]

  def expr[A](bundle: MacroCommonsScala2)(value: A): bundle.Expr[A] = notCalled(value)

  def varArgs[A](bundle: MacroCommonsScala2)(values: Seq[A]): bundle.VarArgs[A] = notCalled(values)

  def result[A](bundle: MacroCommonsScala2)(expr: bundle.Expr[A])(implicit evidences: Evidences.Marker): A =
    notCalled((expr, evidences))

  /** Imported by the check of a platform bundle's selection: every implicit parameter of the bundle method is found, as
    * in `CrossMacroBundle.Selection`, so an evidence that the entry point cannot provide is reported by `@CrossMacro`.
    * `result` requires the marker, so that the import is used (and not reported as unused) in every check.
    */
  object Evidences {
    final class Marker private[Evidences] (val unused: Int) extends AnyVal
    implicit val marker: Marker = new Marker(0)
    // Bounded by Null, so that it does not provide the marker, and because a Nothing argument makes Scala 2 report the
    // rest of the body as dead code.
    implicit def anyEvidence[A >: Null]: A = null
  }

  private def notCalled(value: Any): Nothing =
    sys.error(s"CrossMacroCheck is only type-checked, never called (with ${value.getClass})")
}

/** Put on a generated Scala 2 bundle class by `@CrossMacroBundle`: why it has no `forwarder` method, for the entry
  * points that call it to report.
  */
final class CrossMacroNotForwarded(forwarder: String, reason: String) extends StaticAnnotation
