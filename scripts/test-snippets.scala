//> using scala 3.9.0
//> using jvm 26
//> using dep com.kubuszok::scala-cli-md-spec:0.3.0
//> using dep org.tomlj:tomlj:2.2.0

import com.kubuszok.scalaclimdspec.*
import java.io.File
import java.nio.file.{Files, Paths}
import scala.collection.immutable.ListMap
import scala.jdk.CollectionConverters.*
import scala.util.chaining.*

// Hearth-specific configuration

case class ZensicalConfig(extra: Map[String, String])
object ZensicalConfig {

  /** Reads `[project.extra]` from zensical.toml and flattens it into dotted keys (nested tables) and `[i]` indices
    * (arrays), e.g. `scala.2_13`, `libraries.munit`, so that `{{ scala.2_13 }}`-style macros used in the markdown
    * can be interpolated into snippets.
    */
  def parse(cfgFile: File): Either[String, ZensicalConfig] = {
    import org.tomlj.Toml
    def decode(any: Any): Map[String, String] = any match {
      case table: org.tomlj.TomlTable =>
        table.keySet().asScala.toList.flatMap { k =>
          decode(table.get(k)).map { case (k2, v) => if k2.isEmpty then k -> v else s"$k.$k2" -> v }
        }.toMap
      case array: org.tomlj.TomlArray =>
        array.toList().asScala.toList.zipWithIndex.flatMap {
          case (i, idx) => decode(i).map { case (k2, v) => if k2.isEmpty then s"[$idx]" -> v else s"[$idx].$k2" -> v }
        }.toMap
      case other => Map("" -> other.toString)
    }
    for {
      parsed <- scala.util.Try(Toml.parse(Paths.get(cfgFile.getAbsolutePath()))).toEither.left.map(_.toString)
      extra <- scala.util.Try(decode(parsed.getTable("project").getTable("extra"))).toEither.left.map(_.toString)
    } yield ZensicalConfig(extra)
  }
}

class HearthExtendedRunner(runner: Runner)(
    hearthVersion: String,
    zensicalCfg: ZensicalConfig
) extends Runner {

  private val defaultScalaVersion = "2.13.17"

  private val replacePatterns = (zensicalCfg.extra + (raw"hearth_version\(\)" -> hearthVersion)).map { case (k, v) =>
    (raw"\{\{\s*" + k + raw"\s*\}\}") -> v
  }

  val addDefaultScala: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(
        if content.contains("//> using scala") then content
        else s"//> using scala $defaultScalaVersion\n$content"
      )
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        if files.values.exists(_.content.contains("//> using scala")) then files
        else {
          val (fileName, Snippet.Content.Single(content0)) = files.head
          val content1: Snippet.Content.Single =
            Snippet.Content.Single(s"//> using scala $defaultScalaVersion\n$content0")
          ListMap(fileName -> content1) ++ files.tail
        }
      )
  }

  val interpolateTemplates: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(replacePatterns.foldLeft(content) { case (s, (k, v)) => s.replaceAll(k, v) })
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        ListMap.from(files.mapValues(interpolateTemplates(_).asInstanceOf[Snippet.Content.Single]))
      )
  }

  /** Hearth's Scala 2.13 artifacts mark `scala-compiler` as `provided`, so it is no longer a transitive dependency:
    * snippets that compile Scala 2 macros (they use `scala.reflect.macros`) have to declare it explicitly, just like
    * users on Maven, Gradle or Scala CLI have to (sbt puts the compiler on the compile classpath by itself). On Scala 3
    * runs the jar is simply unused.
    */
  val addScala2CompilerDep: Snippet => Snippet = { snippet =>
    val scala2Versions = snippet.content.usingDirectives
      .collect { case UsingDirective("scala", values) => values.filter(_.startsWith("2.")) }
      .flatten
      .toList
      .distinct
    if (scala2Versions.isEmpty) snippet
    else {
      val depLines = scala2Versions.map(v => s"//> using dep org.scala-lang:scala-compiler:$v").mkString("\n")
      def prepend(content: Snippet.Content.Single): Snippet.Content.Single =
        Snippet.Content.Single(s"$depLines\n${content.content}")
      snippet.content match {
        case single @ Snippet.Content.Single(_) =>
          snippet.copy(content = prepend(single))
        case Snippet.Content.Multiple(files) =>
          val (fileName, first) = files.head
          snippet.copy(content = Snippet.Content.Multiple(ListMap(fileName -> prepend(first)) ++ files.tail))
      }
    }
  }

  export runner.{docsDir, filter, tmpDir}

  private val ignored = Map(
    "better-printers.md#Installation[2]" -> "We don't want to run empty snippet, and this one only demonstrates adding deps",
    "cross-quotes.md#Installation[2]" -> "We don't want to run empty snippet, and this one only demonstrates adding deps",
    "cross-quotes.md#Debugging[2]" -> "It's just a part of the snippet containing configs for the build, not a real snippet",
    "cross-quotes.md#Debugging[3]" -> "It's just a part of the snippet containing configs for the build, not a real snippet",
    "cross-quotes.md#Switching back to the old rewriting[3]" -> "It only shows the build option, not a real snippet",
  )

  extension (snippet: Snippet)
    def adjusted: Snippet =
      // interpolate templates before Default adjustments
      runner.adjusted(snippet.copy(content = interpolateTemplates(snippet.content)))

    def howToRun: Runner.Strategy =
      ignored.get(snippet.stableName).fold(runner.howToRun(snippet))(Runner.Strategy.Ignore(_))

  extension (snippets: List[Snippet])
    def adjusted: List[Snippet] = runner.adjusted(snippets).map { snippet =>
      // add default Scala but only to those snippets that are already run (adding it before would make all of them run)
      howToRun(snippet) match
        case Runner.Strategy.Ignore(_) => snippet
        case _                         => addScala2CompilerDep(snippet.copy(content = addDefaultScala(snippet.content)))
    }
}

/** Usage:
  *
  * From the project root (if called from other directory, adapt path after PWD accordingly):
  *
  * on CI:
  * {{{
  * # run all tests, use artifacts published locally from current tag
  * scala-cli run scripts/test-snippets.scala -- --extra "hearth-version=$(sbt -batch -error 'print hearth/version')" "$PWD/docs/user-guide"
  * }}}
  *
  * during development:
  * {{{
  * # sbt publish-local-for-tests
  * # fix the version to what sbt generated, fix tmp directory to something to be able to preview generated files
  * scala-cli run scripts/test-snippets.scala -- --extra "hearth-version=1.x.y-n-g1234567-SNAPSHOT" --test-only "supported-transformations.md*" "$PWD/docs/user-guide" "/var/folders/m_/sm90t09d5591cgz5h242bkm80000gn/T/docs-snippets13141962741435068727"
  * }}}
  */
@main def testHearthSnippets(args: String*): Unit = testSnippets(args.toArray) { cfg =>
  HearthExtendedRunner(Runner.Default(cfg))(
    hearthVersion = cfg
      .extra("hearth-version")
      .trim
      .pipe("\u001b\\[([0-9]+)m".r.replaceAllIn(_, "")) // remove possible console coloring from sbt
      .pipe(raw"(?U)\s".r.replaceAllIn(_, "")) // remove possible ESC characters
      .replaceAll("\u001B\\[0J", ""), // replace this one offending thing
    zensicalCfg = ZensicalConfig
      .parse(File(s"${cfg.docsDir}/../zensical.toml").getAbsoluteFile())
      .fold(s => throw Exception(s), identity)
  )
}
