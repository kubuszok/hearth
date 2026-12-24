package hearth

/** Definitions compiled together with the expansions in [[typed.ExprsSemiEvalSameRunScala2Spec]], whose right-hand
  * sides `semiEval` reads from the typed trees of this file.
  *
  * The compiler type-checks the files of a run in the order sbt passes them (sorted by path), and only a file that was
  * type-checked entirely has typed trees, so this file is named to come before the specs.
  */
object AaaSemiEvalTypedEarlier {
  val answer: Int = 40 + 2
  val derived: Int = answer + 1
  implicit val transform: String => String = n => n.toUpperCase
  lazy val ping: Int = pong + 1
  lazy val pong: Int = ping + 1

  final case class WithDefaults(option: Option[Int] = Some(3), size: Int = 4)
}
