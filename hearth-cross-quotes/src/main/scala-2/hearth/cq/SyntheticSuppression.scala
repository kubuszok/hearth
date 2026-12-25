package hearth
package cq

import scala.reflect.macros.blackbox
import scala.tools.nsc.{Global, Reporting}

/** Suppresses the warnings of a cross-quotes expansion without an `@nowarn` annotation.
  *
  * The expanded code can trigger warnings in the macro author's code (e.g. `-Wunused:params` on the parameters of the
  * methods it generates, or `-Xlint:implicit-recursion` on a `Type.of` defining an implicit), so it has to be
  * suppressed. But an `@nowarn` on the expansion is reported by `-Wunused:nowarn` (enabled by e.g. sbt-tpolecat)
  * wherever the expansion triggers nothing - that is in almost every quote. The compiler registers the same kind of
  * suppression for `@deprecated` definitions, marked as synthetic, which `-Wunused:nowarn` never reports.
  */
private[cq] object SyntheticSuppression {

  /** Suppresses every warning in the source range of the current macro expansion; `false` if the compiler does not let
    * us, so that the caller can fall back on `@nowarn`.
    */
  def ofCurrentExpansion(c: blackbox.Context): Boolean = {
    val pos = c.enclosingPosition
    pos != c.universe.NoPosition && newSuppression(pos, pos.start, pos.end).exists { suppression =>
      c.universe.asInstanceOf[Global].runReporting.addSuppression(suppression)
      true
    }
  }

  // `Suppression` gained a parameter in 2.13.17 (`verbose`), so the constructor taking it differs between the compilers
  // that Hearth supports: it is called by reflection, filling the parameters after `synthetic` with `false`.
  private def newSuppression(pos: Any, start: Int, end: Int): Option[Reporting.Suppression] =
    scala.util
      .Try {
        classOf[Reporting.Suppression].getConstructors.toList.collectFirst {
          case constructor
              if constructor.getParameterCount >= 5 &&
                constructor.getParameterTypes.drop(4).forall(_ == java.lang.Boolean.TYPE) =>
            val flags = java.lang.Boolean.TRUE :: List.fill(constructor.getParameterCount - 5)(java.lang.Boolean.FALSE)
            val arguments = List[AnyRef](
              pos.asInstanceOf[AnyRef],
              List(Reporting.MessageFilter.Any),
              Int.box(start),
              Int.box(end)
            ) ++ flags
            constructor.newInstance(arguments*).asInstanceOf[Reporting.Suppression]
        }
      }
      .toOption
      .flatten
}
