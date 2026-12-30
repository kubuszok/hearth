package hearth.cq

/** The options passed to `@MacroAdapters(...)`, read by the Scala 2 macro annotation and the Scala 3 plugin phase from
  * the annotation's untyped arguments, so that both accept the same arguments and report the same errors.
  *
  * Both read the annotation before (or without) type-checking it, so an option can only be recognized by how it is
  * written: a reference `MacroAdapters.Whitebox` (optionally prefixed with `hearth.` or `_root_.hearth.`). Anything
  * else (a `val` holding an option, an option passed as varargs, a named argument, an import-dependent bare `Whitebox`)
  * is reported instead of being silently ignored.
  */
final private[hearth] case class MacroAdaptersOptions(whitebox: Boolean)
private[hearth] object MacroAdaptersOptions {

  val default: MacroAdaptersOptions = MacroAdaptersOptions(whitebox = false)

  /** An argument of the annotation, as far as the platform could read it. */
  sealed trait Argument
  object Argument {

    /** `a.b.c` - an identifier or a selection chain, `segments` are decoded names. */
    final case class Reference(segments: List[String], source: String) extends Argument

    /** Any other tree. */
    final case class Unreadable(source: String) extends Argument
  }

  private val knownOptions: List[String] = List("Whitebox")
  private val knownQualifiers: Set[List[String]] =
    Set(List("MacroAdapters"), List("hearth", "MacroAdapters"), List("_root_", "hearth", "MacroAdapters"))

  private def listedOptions = knownOptions.map("MacroAdapters." + _).mkString(", ")

  def parse(arguments: List[Argument]): Either[List[String], MacroAdaptersOptions] = {
    val read: List[Either[String, String]] = arguments.map {
      case Argument.Reference(segments, source) =>
        val qualifier = segments.dropRight(1)
        val name = segments.lastOption.getOrElse("")
        if (knownQualifiers(qualifier) && knownOptions.contains(name)) Right(name)
        else if (qualifier.isEmpty && knownOptions.contains(name))
          Left(s"write the option $source as MacroAdapters.$name, the annotation cannot rely on imports")
        else if (knownQualifiers(qualifier))
          Left(s"$source is not an option of @MacroAdapters (options: $listedOptions)")
        else Left(unreadable(source))
      case Argument.Unreadable(source) => Left(unreadable(source))
    }
    val names = read.collect { case Right(name) => name }
    val duplicates = names.diff(names.distinct).distinct.map(name => s"MacroAdapters.$name is passed more than once")
    read.collect { case Left(error) => error } ++ duplicates match {
      case Nil    => Right(MacroAdaptersOptions(whitebox = names.contains("Whitebox")))
      case errors => Left(errors)
    }
  }

  private def unreadable(source: String): String =
    s"cannot read the option $source passed to @MacroAdapters: options have to be written out in the annotation as references to them ($listedOptions), not computed, stored in vals or passed as named arguments or varargs"
}
