package hearth

import hearth.NegCompiler.{compile, compileWithoutCrossQuotesPlugin, isScala3, macroAnnotations, scaladoc}

/** Mistakes in `@CrossMacroBundle` traits and `@CrossMacro` entry points (the compiler is run in a separate JVM,
  * because `compileErrors` does not run macro annotations nor the compiler plugin's phases).
  */
final class CrossMacroCompileErrorsSpec extends MacroSuite {

  implicit private class CheckEach(private val output: String) {
    def checkEach(messages: String*): Unit = messages.foreach(message => output.check(message))
    def errorCount: Int =
      output.linesIterator.count(line => line.toLowerCase.contains("error") && line.contains("Entries.scala"))
  }

  private val bundle = "Macros.scala" ->
    """package negtest
      |
      |import hearth._
      |
      |@CrossMacroBundle
      |trait Macros { this: MacroCommons =>
      |  def pair[A: Type](a: Expr[A], label: Expr[String]): Expr[String] = Expr("pair")
      |  def overloaded(value: Expr[Int]): Expr[String] = Expr("Int")
      |  def overloaded(value: Expr[Int], other: Expr[Int]): Expr[String] = Expr("Int, Int")
      |  type AnExpr[A] = Expr[A]
      |  def aliased(value: AnExpr[Int]): Expr[String] = Expr("aliased")
      |  def ordered[A: Type](value: Expr[A])(implicit ordering: Ordering[A]): Expr[String] = Expr("ordered")
      |  def phantom[A]: Expr[String] = Expr("phantom")
      |  def helper: Int = 1
      |}
      |""".stripMargin

  private def entries(body: String): (String, String) = "Entries.scala" ->
    s"""package negtest
       |
       |import hearth._
       |
       |object Entries {
       |$body
       |}
       |""".stripMargin

  group("@CrossMacro: an entry point of the wrong shape is reported with the same message on Scala 2 and Scala 3") {

    test("arguments that are not the entry point's parameters, in order, in the same lists") {
      compile(
        bundle,
        entries(
          """
          @CrossMacro def reordered[A](a: A, label: String): String = CrossMacroBundle[Macros](_.pair[A](label, a))
          @CrossMacro def computed[A](a: A, label: String): String = CrossMacroBundle[Macros](_.pair[A](a, label + "!"))
          @CrossMacro def missing[A](a: A, label: String): String = CrossMacroBundle[Macros](_.phantom[A])
          """
        )
      )(macroAnnotations*).checkEach(
        "@CrossMacro: reordered has to pass all of its parameters to pair, in order and in the same parameter lists: expected (a, label), found (label, a)",
        "@CrossMacro: computed has to pass all of its parameters to pair, in order and in the same parameter lists: expected (a, label), found (a, label",
        "@CrossMacro: missing has to pass all of its parameters to phantom, in order and in the same parameter lists: expected (a, label), found no arguments"
      )
    }

    test("an unknown option, a missing result type, a body that is not a selection, context bounds") {
      compile(
        bundle,
        entries(
          """
          @CrossMacro def option[A](a: A, label: String): String = CrossMacroBundle[Macros].blackbox(_.pair[A](a, label))
          @CrossMacro def noResultType[A](a: A, label: String) = CrossMacroBundle[Macros](_.pair[A](a, label))
          @CrossMacro def notSelection: String = "constant"
          @CrossMacro def notLambda: String = CrossMacroBundle[Macros](select)
          @CrossMacro def bounded[A: Ordering](a: A, label: String): String = CrossMacroBundle[Macros](_.pair[A](a, label))
          def select: Macros with MacroCommons with CrossMacroBundle.Selection => String = _ => ""
          """
        )
      )(macroAnnotations*).checkEach(
        "@CrossMacro: blackbox is not an option of CrossMacroBundle[Bundle] (options: whitebox)",
        "@CrossMacro: noResultType needs an explicit result type",
        "@CrossMacro: the body of notSelection has to be CrossMacroBundle[Bundle](_.method(...))",
        "@CrossMacro: expected a lambda selecting a method of the bundle, like _.method[A](a)",
        "@CrossMacro: context bounds of bounded are not supported, write an implicit parameter list instead"
      )
    }
  }

  // A bundle self-typed with the platform's cake: single-version code, written with the platform's types.
  private val platformBundle = "PlatformMacros.scala" -> (
    if (isScala3)
      """package negtest
        |
        |import hearth._
        |
        |@CrossMacroBundle
        |trait PlatformMacros { this: MacroCommonsScala3 =>
        |  def pair[A: scala.quoted.Type](a: scala.quoted.Expr[A], label: scala.quoted.Expr[String]): scala.quoted.Expr[String] =
        |    Expr("pair")
        |}
        |""".stripMargin
    else
      """package negtest
        |
        |import hearth._
        |
        |@CrossMacroBundle
        |trait PlatformMacros { this: MacroCommonsScala2 =>
        |  def pair[A: c.WeakTypeTag](a: c.Expr[A], label: c.Expr[String]): c.Expr[String] = Expr("pair")
        |}
        |""".stripMargin
  )

  group("@CrossMacro: a bundle self-typed with the platform's cake (single-version code)") {

    test("compiles entry points calling its methods") {
      val output = compile(
        platformBundle,
        entries(
          """
          @CrossMacro def pair[A](a: A, label: String): String = CrossMacroBundle[PlatformMacros](_.pair[A](a, label))
          """
        )
      )(macroAnnotations*)
      assert(!output.toLowerCase.contains("error"), output)
    }

    test("reports a misspelled method, a wrong argument type, an incompatible result") {
      val output = compile(
        platformBundle,
        entries(
          """
          @CrossMacro def misspelled[A](a: A, label: String): String = CrossMacroBundle[PlatformMacros](_.pairs[A](a, label))
          @CrossMacro def wrongArgument(a: Int, label: Int): String = CrossMacroBundle[PlatformMacros](_.pair[Int](a, label))
          @CrossMacro def wrongResult(a: Int, label: String): Int = CrossMacroBundle[PlatformMacros](_.pair[Int](a, label))
          """
        )
      )(macroAnnotations*)
      output.check("value pairs is not a member of")
      if (isScala3)
        output.checkEach(
          "Required: scala.quoted.Expr[String]",
          "Found:    scala.quoted.Expr[String]\n"
        )
      else output.checkEach("required: String", "required: Int")
      assert(output.errorCount >= 3, output)
    }
  }

  group("@CrossMacro: a wrong selection is reported where it is written, as an IDE reports it") {

    test("a misspelled method, a wrong argument type, an incompatible result") {
      val output = compile(
        bundle,
        entries(
          """
          @CrossMacro def misspelled[A](a: A, label: String): String = CrossMacroBundle[Macros](_.pairs[A](a, label))
          @CrossMacro def wrongArgument(a: Int, label: Int): String = CrossMacroBundle[Macros](_.pair[Int](a, label))
          @CrossMacro def wrongResult(a: Int, label: String): Int = CrossMacroBundle[Macros](_.pair[Int](a, label))
          """
        )
      )(macroAnnotations*)
      output.check("value pairs is not a member of")
      if (isScala3)
        output.checkEach(
          "Required: scala.quoted.Expr[String]",
          "Found:    scala.quoted.Expr[String]\n"
        )
      else output.checkEach("found   : Int\n required: String", "found   : String\n required: Int")
    }

    test("once: Scala 2 does not also report the macro implementation that could not be found") {
      val output = compile(
        bundle,
        entries(
          """
          @CrossMacro def misspelled[A](a: A, label: String): String = CrossMacroBundle[Macros](_.pairs[A](a, label))
          """
        )
      )(macroAnnotations*)
      output.check("value pairs is not a member of")
      assert(output.errorCount == 1, output)
    }
  }

  group("@CrossMacro: bundle methods that a Scala 2 macro cannot be bound to are reported with the reason") {

    test("overloaded methods, unrecognized parameters and evidences, methods not returning an Expr") {
      val output = compile(
        bundle,
        entries(
          """
          @CrossMacro def overloaded(value: Int): String = CrossMacroBundle[Macros](_.overloaded(value))
          @CrossMacro def aliased(value: Int): String = CrossMacroBundle[Macros](_.aliased(value))
          """
        )
      )(macroAnnotations*)
      // Scala 3 calls the bundle method from a generated method like hand-written code: overloads and aliases work.
      if (isScala3) output.checkNot("error")
      else
        output.checkEach(
          "@CrossMacro: overloaded of negtest.Macros cannot be called by an entry point: it is overloaded, and Scala 2 binds a macro to a method by its name: give each overload its own name",
          "@CrossMacro: aliased of negtest.Macros cannot be called by an entry point: its parameter value is AnExpr[Int], not Expr[...] or VarArgs[...]"
        )
    }

    test("an implicit parameter other than Type and Type.CtorN, a method not returning an Expr, each once") {
      val output = compile(
        bundle,
        entries(
          """
          @CrossMacro def ordered[A](value: A): String = CrossMacroBundle[Macros](_.ordered[A](value))
          @CrossMacro def helper: Int = CrossMacroBundle[Macros](_.helper)
          """
        )
      )(macroAnnotations*)
      if (isScala3)
        output.checkEach("No given instance of type Ordering[A]", "Required: scala.quoted.Expr[Int]")
      else
        output.checkEach(
          // The body is type-checked as an IDE sees it, where only the cake's evidences are found.
          "could not find implicit value for parameter ordering: Ordering[A]",
          "@CrossMacro: helper of negtest.Macros cannot be called by an entry point: @CrossMacroBundle generates forwarders only for the public methods of the trait that return Expr[...]"
        )
      if (!isScala3) assert(output.errorCount == 2, output)
    }

    test("a type argument that is neither a type parameter nor a type without type arguments") {
      val output = compile(
        bundle,
        entries(
          """
          @CrossMacro def listed[A](a: List[A], label: String): String = CrossMacroBundle[Macros](_.pair[List[A]](a, label))
          """
        )
      )(macroAnnotations*)
      if (isScala3) output.checkNot("error")
      else
        output.check(
          "@CrossMacro: on Scala 2 a type argument of the bundle method has to be a type parameter of the entry point (or of its class) or a type without type arguments, not List[A]"
        )
    }
  }

  group("@CrossMacroBundle: misuse is reported") {

    test("on a class, on a trait with type parameters, with a generated name taken in the companion") {
      compile(
        "Bundles.scala" ->
          """package negtest
            |
            |import hearth._
            |
            |@CrossMacroBundle class OnAClass
            |@CrossMacroBundle trait WithTypeParameters[A] { this: MacroCommons => }
            |@CrossMacroBundle trait Taken { this: MacroCommons => }
            |object Taken { class Bundle }
            |@CrossMacroBundle trait Bundle { this: MacroCommons => }
            |""".stripMargin
      )(macroAnnotations*).checkEach(
        "@CrossMacroBundle: the trait cannot be named Bundle, because @CrossMacroBundle generates classes named Bundle and WhiteboxBundle in its companion object - rename it, e.g. to BundleMacros",
        "@CrossMacroBundle can only annotate a trait",
        "@CrossMacroBundle: WithTypeParameters cannot have type parameters",
        "@CrossMacroBundle: the companion object of Taken cannot define Bundle, it is generated"
      )
    }

    test("a trait without the annotation") {
      val output = compile(
        "Plain.scala" ->
          """package negtest
            |
            |import hearth._
            |
            |trait Plain { this: MacroCommons =>
            |  def noParameters: Expr[Int] = Expr(1)
            |}
            |""".stripMargin,
        entries("@CrossMacro def noParameters: Int = CrossMacroBundle[Plain](_.noParameters)")
      )(macroAnnotations*)
      if (isScala3) output.check("Plain")
      else output.check("@CrossMacro: negtest.Plain is not annotated with @CrossMacroBundle")
    }
  }

  group("@CrossMacroBundle and @CrossMacro keep the warnings of the user's code as they are") {

    // Scala 2 narrows the positions of a macro annotation's expansion, which made `@nowarn` suppress nothing there.
    val unusedLocals =
      if (isScala3) Seq("-Wunused:all", "-Werror")
      else Seq("-Wunused:locals,privates,params", "-Wunused:nowarn", "-Wmacros:after", "-Werror")

    test("@nowarn on a method, a local definition, an expression and the trait itself still suppresses warnings") {
      compile(
        "Suppressed.scala" ->
          """package negtest
            |
            |import hearth._
            |import scala.annotation.nowarn
            |
            |@CrossMacroBundle
            |@nowarn("msg=never used|unused local")
            |trait OnTrait { this: MacroCommons =>
            |  def answer: Expr[Int] = { val notUsed = 1; Expr(42) }
            |}
            |
            |@CrossMacroBundle
            |trait OnMembers { this: MacroCommons =>
            |  @nowarn("msg=never used|unused local")
            |  def onMethod: Expr[Int] = { val notUsed = 1; Expr(42) }
            |  def onLocal: Expr[Int] = { @nowarn("msg=never used|unused local") val notUsed = 1; Expr(42) }
            |  object Nested {
            |    @nowarn("msg=never used|unused local")
            |    def nested: Int = { val notUsed = 1; 42 }
            |  }
            |}
            |""".stripMargin
      )((macroAnnotations ++ unusedLocals)*).checkNot("warning", "error")
    }

    test("an @nowarn that suppresses nothing is still reported, a warning without @nowarn too") {
      if (!isScala3)
        compile(
          "Unsuppressed.scala" ->
            """package negtest
              |
              |import hearth._
              |import scala.annotation.nowarn
              |
              |@CrossMacroBundle
              |trait Macros { this: MacroCommons =>
              |  @nowarn("msg=never used")
              |  def nothingToSuppress: Expr[Int] = Expr(42)
              |  def notSuppressed: Expr[Int] = { val notUsed = 1; Expr(42) }
              |}
              |""".stripMargin
        )((macroAnnotations ++ unusedLocals)*).checkEach(
          "@nowarn annotation does not suppress any warnings",
          "local val notUsed in method notSuppressed is never used"
        )
    }

    test("a receiver of an implicit class used only as syntax is not reported as unused") {
      compile(
        "Syntax.scala" ->
          """package negtest
            |
            |import hearth._
            |
            |@CrossMacroBundle
            |trait Phantoms { this: MacroCommons =>
            |  def phantom[A]: Expr[String] = Expr("phantom")
            |}
            |
            |object Syntax {
            |  implicit class Derived(private val companion: Phantoms.type) {
            |    @CrossMacro def phantom[A]: String = CrossMacroBundle[Phantoms](_.phantom[A])
            |  }
            |}
            |""".stripMargin
      )((macroAnnotations ++ unusedLocals)*).checkNot("warning", "error")
    }
  }

  group("@CrossMacroBundle and @CrossMacro keep the imports of the annotations used") {

    val unusedImports =
      if (isScala3) Seq("-Wunused:all", "-Werror") else Seq("-Wunused:imports", "-Wmacros:after", "-Werror")

    test("imported by name, in a bundle and in entry points of an object and of a trait") {
      compile(
        "NameMacros.scala" ->
          """package negtest
            |
            |import hearth.{CrossMacroBundle, MacroCommons}
            |
            |@CrossMacroBundle
            |trait NameMacros { this: MacroCommons =>
            |  def nameOf[A: Type]: Expr[String] = Expr(Type[A].plainPrint)
            |}
            |""".stripMargin,
        "Names.scala" ->
          """package negtest
            |
            |import hearth.{CrossMacro, CrossMacroBundle}
            |
            |object Names {
            |  @CrossMacro def nameOf[A]: String = CrossMacroBundle[NameMacros](_.nameOf[A])
            |}
            |
            |trait NamesSupport {
            |  @CrossMacro def nameOf[A]: String = CrossMacroBundle[NameMacros](_.nameOf[A])
            |}
            |""".stripMargin,
        "QualifiedNames.scala" ->
          """package negtest
            |
            |import hearth.CrossMacro
            |
            |object QualifiedNames {
            |  @CrossMacro def nameOf[A]: String = hearth.CrossMacroBundle[NameMacros](_.nameOf[A])
            |}
            |""".stripMargin
      )((macroAnnotations ++ unusedImports)*).checkNot("warning", "error")
    }

    test("imported in the body of a trait, out of reach of the implementations in its companion: still compiles") {
      compile(
        "NameMacros.scala" ->
          """package negtest
            |
            |import hearth._
            |
            |@CrossMacroBundle
            |trait NameMacros { this: MacroCommons =>
            |  def nameOf[A: Type]: Expr[String] = Expr(Type[A].plainPrint)
            |}
            |""".stripMargin,
        "Names.scala" ->
          """package negtest
            |
            |trait NamesSupport {
            |  import hearth.{CrossMacro, CrossMacroBundle}
            |
            |  @CrossMacro def nameOf[A]: String = CrossMacroBundle[NameMacros](_.nameOf[A])
            |}
            |""".stripMargin
      )(macroAnnotations*).checkNot("error")
    }
  }

  group("the Scala 3 plugin lets a macro be used in the compilation that defines it") {

    test("a file using a macro of another file of the same compilation compiles when compiled again") {
      // Scala 2 cannot expand a macro in the compilation that defines it at all.
      if (isScala3)
        compile(
          "Macro.scala" ->
            """package negtest
              |
              |import scala.quoted.*
              |
              |object M {
              |  inline def one: Int = ${ oneImpl }
              |  def oneImpl(using Quotes): Expr[Int] = Expr(1)
              |}
              |""".stripMargin,
          "Use.scala" ->
            """package negtest
              |
              |object Use {
              |  def one: Int = M.one
              |}
              |""".stripMargin
        )().checkNot("error", "already defined")
    }
  }

  group("Scaladoc of a module with @CrossMacroBundle and @CrossMacro") {

    test("documented bundle methods and entry points are generated as in normal compilation") {
      if (!isScala3)
        scaladoc(
          "Macros.scala" ->
            """package negtest
              |
              |import hearth._
              |
              |/** Documented bundle. */
              |@CrossMacroBundle
              |trait Macros { this: MacroCommons =>
              |
              |  /** Documented bundle method. */
              |  @scala.annotation.nowarn("msg=is never used")
              |  def documented[A: Type](a: Expr[A]): Expr[String] = Expr("documented")
              |
              |  def undocumented[A: Type](a: Expr[A]): Expr[String] = Expr("undocumented")
              |}
              |
              |/** Documented companion. */
              |object Macros {
              |  /** Documented member of the companion. */
              |  val constant: Int = 1
              |}
              |""".stripMargin,
          entries(
            """
            /** Documented entry point. */
            @CrossMacro def documented[A](a: A): String = CrossMacroBundle[Macros](_.documented[A](a))
            @CrossMacro def undocumented[A](a: A): String = CrossMacroBundle[Macros](_.undocumented[A](a))
            """
          )
        )(macroAnnotations*).checkNot("error", "cannot be called by an entry point")
    }
  }

  group("without -Ymacro-annotations on Scala 2, or without the Cross-Quotes plugin on Scala 3") {

    test("the annotations and the body report what is missing") {
      if (isScala3)
        compileWithoutCrossQuotesPlugin(
          bundle,
          entries("@CrossMacro def phantom[A]: String = CrossMacroBundle[Macros](_.phantom[A])")
        )().check(
          "CrossMacroBundle[Bundle](...) can only be the body of a def annotated with @CrossMacro, compiled with the hearth-cross-quotes plugin"
        )
      else
        compile(bundle)().check(
          "@CrossMacroBundle needs the -Ymacro-annotations compiler option on Scala 2 (in the module that defines it)"
        )
    }
  }
}
