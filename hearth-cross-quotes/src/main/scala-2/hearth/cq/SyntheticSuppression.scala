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
    pos != c.universe.NoPosition && newSuppression(
      pos,
      List(Reporting.MessageFilter.Any),
      pos.start,
      pos.end,
      synthetic = true
    ).exists { suppression =>
      c.universe.asInstanceOf[Global].runReporting.addSuppression(suppression)
      true
    }
  }

  // `Suppression` gained a parameter in 2.13.17 (`verbose`), so the constructor taking it differs between the compilers
  // that Hearth supports: it is called by reflection, filling the parameters after `synthetic` with `false`.
  private[cq] def newSuppression(
      pos: Any,
      filters: List[Reporting.MessageFilter],
      start: Int,
      end: Int,
      synthetic: Boolean
  ): Option[Reporting.Suppression] =
    scala.util
      .Try {
        classOf[Reporting.Suppression].getConstructors.toList.collectFirst {
          case constructor
              if constructor.getParameterCount >= 5 &&
                constructor.getParameterTypes.drop(4).forall(_ == java.lang.Boolean.TYPE) =>
            val flags = Boolean.box(synthetic) :: List.fill(constructor.getParameterCount - 5)(java.lang.Boolean.FALSE)
            val arguments = List[AnyRef](
              pos.asInstanceOf[AnyRef],
              filters,
              Int.box(start),
              Int.box(end)
            ) ++ flags
            constructor.newInstance(arguments*).asInstanceOf[Reporting.Suppression]
        }
      }
      .toOption
      .flatten

  /** Registers the `@nowarn` annotations written in `trees` (on definitions and on expressions) for the source ranges
    * they annotate, as the typer would.
    *
    * Scala 2 narrows every position of a macro expansion, macro annotations' included, to its point, so the typer would
    * register an `@nowarn` in an annotated class for the range of its definition's name only, and suppress nothing in
    * its body. Registered here, while the ranges are still known, with the annotation's own position, so the typer
    * finds them and registers nothing, and `-Wunused:nowarn` still reports those that suppress nothing.
    */
  def registerNowarns(c: blackbox.Context)(trees: List[c.universe.Tree]): Unit = {
    import c.universe.*
    val global = c.universe.asInstanceOf[Global]
    def isNowarn(annotation: Tree): Boolean = annotation match {
      case Apply(Select(New(tpt), termNames.CONSTRUCTOR), _) =>
        tpt match {
          case Ident(TypeName("nowarn"))     => true
          case Select(_, TypeName("nowarn")) => true
          case _                             => false
        }
      case _ => false
    }
    def filters(annotation: Tree): Option[List[Reporting.MessageFilter]] = annotation match {
      case Apply(_, Nil)                                                => Some(List(Reporting.MessageFilter.Any))
      case Apply(_, List(Literal(Constant(text: String))))              => parse(text)
      case Apply(_, List(NamedArg(_, Literal(Constant(text: String))))) => parse(text)
      case _                                                            => None
    }
    def parse(text: String): Option[List[Reporting.MessageFilter]] =
      if (text.isEmpty) Some(Nil)
      else {
        val parsed = text.split('&').toList.map(Reporting.WConf.parseFilter(_, global.runReporting.rootDirPrefix))
        // An invalid filter is left to the typer, which reports it.
        if (parsed.forall(_.isRight)) Some(parsed.collect { case Right(filter) => filter }) else None
      }
    // The range of everything in the annotated tree, as the typer computes it without range positions: a class's own
    // position may already be narrowed when its annotation expands.
    def rangeOf(annotated: Tree): Option[(Int, Int)] = {
      val positions = annotated.collect { case tree if tree.pos != NoPosition => tree.pos }
      if (positions.isEmpty) None else Some((positions.map(_.start).min, positions.map(_.end).max))
    }
    def register(annotations: List[Tree], annotated: Tree): Unit =
      annotations.filter(isNowarn).foreach { annotation =>
        if (!global.runReporting.suppressionExists(annotation.pos.asInstanceOf[global.Position]))
          for {
            (start, end) <- rangeOf(annotated)
            parsed <- filters(annotation)
            suppression <- newSuppression(annotation.pos, parsed, start, end, synthetic = false)
          } global.runReporting.addSuppression(suppression)
      }
    scala.util.Try {
      trees.foreach(_.foreach {
        case definition: MemberDef           => register(definition.mods.annotations, definition)
        case Annotated(annotation, argument) => register(List(annotation), argument)
        case _                               => ()
      })
    }
    ()
  }
}
