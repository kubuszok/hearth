package hearth.cq

import java.io.File as JFile

object CrossQuotesSettings {

  /** Name of the compiler plugin, and also prefix of its settings. */
  val crossQuotesName = "hearth.cross-quotes"

  /** Scala 2 settings are not trimmed, so we need to do it manually. */
  def parseLoggingSettingsForScala2(settings: List[String]): (Option[JFile], Int, Int) => Boolean = parse(
    settings.collect {
      case setting if setting.startsWith(crossQuotesName + ".") => setting.stripPrefix(crossQuotesName + ".").trim
    }
  )

  /** Cross-quotes name should have been checked by the compiler, it's already trimmed. */
  def parseLoggingSettingsForScala3(settings: List[String]): (Option[JFile], Int, Int) => Boolean = parse(settings)

  /** Name of the setting that chooses how Scala 3 rewrites Cross-Quotes (Scala 3 only).
    *
    *   - `typed`, `typed=true` (the default): the symbol-aware rewriting after the typer - only calls of Hearth's own
    *     `Expr.quote`/`Expr.splice`/`Type.of`/`Type.CtorN.of` are rewritten, and the `Type[A]` values quotes need are
    *     found by implicit search,
    *   - `typed=false`: the old syntactic rewriting before the typer, kept as a fallback for macros that the typed mode
    *     cannot compile.
    */
  val typedSettingName = "typed"

  /** Whether the symbol-aware rewriting should be used: `true` unless `-P:hearth.cross-quotes:typed=false` was passed
    * (the last occurrence of the setting wins).
    */
  def parseTypedSettingForScala3(settings: List[String]): Boolean =
    settings
      .map(_.trim)
      .collect {
        case setting if setting == typedSettingName || setting == typedSettingName + "=true" => true
        case setting if setting == typedSettingName + "=false"                               => false
      }
      .lastOption
      .getOrElse(true)

  /** Description of the Scala 3 plugin's options, printed by the compiler's `-help`. */
  def optionsHelpForScala3: String =
    s"""|  -P:$crossQuotesName:$typedSettingName=false
        |      Rewrite Cross-Quotes with the old syntactic phase before the typer, instead of the default symbol-aware
        |      phase after the typer (`$typedSettingName` and `$typedSettingName=true` select the default).
        |  -P:$crossQuotesName:$loggingSettingName=true|false|File.scala|File.scala:line|File.scala:line:column
        |      Log how Cross-Quotes are rewritten (alternatives separated by '|').""".stripMargin

  /** Name of the logging setting. */
  val loggingSettingName = "logging"

  // $COVERAGE-OFF$ These are not checked by the tests, we only use them for debugging.

  private def parse(settings: List[String]): (Option[JFile], Int, Int) => Boolean = {
    val checks = settings
      .collect[(List[((Option[JFile], Int, Int) => Boolean)])] {
        case setting if setting.startsWith(loggingSettingName + "=") =>
          // We're splitting by '|' because compiler treats ',' as a separator for settings (which loses the prefix).
          val value = setting.stripPrefix(loggingSettingName + "=").trim
          if (value == "true") List((_, _, _) => true)
          else if (value == "false") List((_, _, _) => false)
          else value.split('|').map(_.trim).map(isExpandedAt).toList
      }
      .flatten
    (currentPositionFile, currentPositionLine, currentPositionColumn) =>
      checks.exists(_(currentPositionFile, currentPositionLine, currentPositionColumn))
  }

  /** Copy of Environments.isExpandedAt, but for Cross-Quotes. */
  private def isExpandedAt(compilationLogPosition: String): (Option[JFile], Int, Int) => Boolean =
    compilationLogPosition match {
      case fileLineColumnRegex(fileName, line, column) =>
        (currentPositionFile, currentPositionLine, currentPositionColumn) => {
          val fileMatches = currentPositionFile.exists(_.toString.endsWith(fileName))
          val lineMatches = scala.util.Try(line.toInt).toOption.contains(currentPositionLine)
          val columnMatches = scala.util.Try(column.toInt).toOption.contains(currentPositionColumn)
          fileMatches && lineMatches && columnMatches
        }
      case fileLineRegex(fileName, line) =>
        (currentPositionFile, currentPositionLine, _) => {
          val fileMatches = currentPositionFile.exists(_.toString.endsWith(fileName))
          val lineMatches = scala.util.Try(line.toInt).toOption.contains(currentPositionLine)
          fileMatches && lineMatches
        }
      case fileName =>
        (currentPositionFile, _, _) => {
          val fileMatches = currentPositionFile.exists(_.toString.endsWith(fileName))
          fileMatches
        }
    }
  private val fileLineRegex = """^(.+):(\d+)$""".r
  private val fileLineColumnRegex = """^(.+):(\d+):(\d+)$""".r

  // $COVERAGE-ON$
}
