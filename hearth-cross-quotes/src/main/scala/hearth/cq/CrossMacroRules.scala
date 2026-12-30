package hearth.cq

/** What `@CrossMacro` entry points have to look like, shared by the Scala 2 macro annotations and the Scala 3 plugin
  * phase so that both accept the same entry points and report the same errors.
  *
  * {{{
  * @CrossMacro def derived[A](implicit config: ShowConfig): Show[A] = CrossMacroBundle[ShowMacros](_.deriveShow[A](config))
  * }}}
  */
private[hearth] object CrossMacroRules {

  val entryPointAnnotation = "CrossMacro"
  val bundleAnnotation = "CrossMacroBundle"

  /** The class generated in the companion of a `@CrossMacroBundle` trait, whose constructor takes the context. */
  val bundleClass = "Bundle"

  /** On Scala 2, the subclass of [[bundleClass]] taking a `whitebox.Context`, which makes the macros using it whitebox.
    */
  val whiteboxBundleClass = "WhiteboxBundle"

  /** The error for a bundle trait named like a class generated in its companion. */
  def reservedName(name: String): String =
    s"@$bundleAnnotation: the trait cannot be named $name, because @$bundleAnnotation generates classes named $bundleClass and $whiteboxBundleClass in its companion object - rename it, e.g. to ${name}Macros"

  /** The method of the bundle class that a Scala 2 entry point calling `method` is bound to. */
  def forwarder(method: String): String = method + "$crossMacro"

  /** The method of the bundle class that a Scala 2 entry point in an implicit class, passing its receiver as the first
    * argument of `method`, is bound to.
    */
  def receiverForwarder(method: String): String = method + "$crossMacroReceiver"

  /** The private member that type-checks the body of a Scala 2 entry point the way an IDE does. */
  def checkMember(entryPoint: String): String = entryPoint + "$crossMacroCheck"

  /** The method of the holder's companion object that implements a Scala 3 entry point. */
  def implementation(entryPoint: String): String = entryPoint + "$crossMacro"

  /** The options of an entry point, the steps of `CrossMacroBundle[B].option1.option2(...)`. */
  final case class Options(whitebox: Boolean)

  val knownOptions: List[String] = List("whitebox")

  def parseOptions(steps: List[String]): Either[List[String], Options] = {
    val unknown = steps.filterNot(knownOptions.contains).map { step =>
      s"$step is not an option of CrossMacroBundle[Bundle] (options: ${knownOptions.mkString(", ")})"
    }
    val repeated = steps.filter(knownOptions.contains).diff(knownOptions).distinct.map { step =>
      s"option $step is given more than once"
    }
    unknown ++ repeated match {
      case Nil    => Right(Options(whitebox = steps.contains("whitebox")))
      case errors => Left(errors)
    }
  }

  /** An argument of the selected bundle method, as far as the platform could read it. */
  sealed trait Argument
  object Argument {

    /** A reference to a name, possibly passed as varargs (`xs: _*`, `xs*`). */
    final case class Name(name: String) extends Argument

    /** Any other expression. */
    final case class Other(source: String) extends Argument
  }

  /** Whether an entry point passes its parameters to the bundle method as the rules want: all of them, in order, in the
    * same parameter lists, preceded by the receiver for an entry point in an implicit class.
    *
    * The bundle method is called with the same arguments on every platform (the receiver is a parameter of a Scala 3
    * extension method, and Scala 2 binds the entry point to a method with the bundle method's parameter lists), so the
    * arguments cannot be reordered, dropped or computed. Only the receiver may be left out, and only the receiver (or
    * `this` of the holder, outside of implicit classes and extensions) may come first.
    *
    * @param receiver
    *   the parameter of the implicit class or extension enclosing the entry point, or `"this"` for the holder itself
    * @return
    *   whether the receiver is passed, or the error
    */
  def matchArguments(
      entryPoint: String,
      method: String,
      params: List[List[String]],
      receiver: Option[String],
      args: List[List[Argument]]
  ): Either[String, Boolean] = {
    val passed = args.map(_.map {
      case Argument.Name(name)    => name
      case Argument.Other(source) => source
    })
    val withReceiver = receiver.map { name =>
      params match {
        case first :: rest => (name :: first) :: rest
        case Nil           => List(List(name))
      }
    }
    if (passed == params) Right(false)
    else if (withReceiver.contains(passed)) Right(true)
    else {
      def show(lists: List[List[String]]) =
        if (lists.isEmpty) "no arguments" else lists.map(_.mkString("(", ", ", ")")).mkString
      val receiverNote = receiver.fold("") {
        case "this" => " (the first argument may also be this)"
        case name   => s" (the first argument may also be the receiver $name)"
      }
      Left(
        s"$entryPoint has to pass all of its parameters to $method, in order and in the same parameter lists: expected ${show(params)}, found ${show(passed)}$receiverNote"
      )
    }
  }
}
