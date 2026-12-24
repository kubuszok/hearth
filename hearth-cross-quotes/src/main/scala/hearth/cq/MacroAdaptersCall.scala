package hearth.cq

/** What the string passed to `MacroAdapters.forward[Bundle]("...")` asks for, shared by the Scala 2 macro annotation
  * and the Scala 3 plugin phase so that both accept the same strings and report the same errors.
  *
  *   - `"method"` - call `method` with every type parameter and every value parameter of the entry point,
  *   - `"method[A, B](x, y)(z)"` - call `method` with exactly these type parameters and parameters of the entry point,
  *     in this order.
  */
final private[hearth] case class MacroAdaptersCall(method: String, explicit: Option[MacroAdaptersCall.Explicit]) {

  /** Errors for type arguments and arguments that are not parameters of the entry point. */
  def unknownNames(entryPoint: String, typeParams: List[String], params: List[String]): List[String] =
    explicit.toList.flatMap { case MacroAdaptersCall.Explicit(typeArgs, argLists, text) =>
      def listed(names: List[String]) = if (names.isEmpty) "none" else names.mkString(", ")
      typeArgs.getOrElse(Nil).filterNot(typeParams.contains).map { name =>
        s"""$name in "$text" is not a type parameter of $entryPoint (type parameters: ${listed(typeParams)})"""
      } ++ argLists.flatten.filterNot(params.contains).map { name =>
        s"""$name in "$text" is not a parameter of $entryPoint (parameters: ${listed(params)})"""
      }
    }
}
private[hearth] object MacroAdaptersCall {

  /** An explicit call: `typeArgs` is `None` without `[...]`, `argLists` holds one list per `(...)`. */
  final case class Explicit(typeArgs: Option[List[String]], argLists: List[List[String]], text: String)

  def parse(text: String): Either[String, MacroAdaptersCall] = {
    val error =
      s"""cannot read "$text" passed to MacroAdapters.forward: expected "method" or "method[TypeParameter, ...](parameter, ...)""""
    def typeArgs(tokens: List[Token]): Option[(Option[List[String]], List[Token])] = tokens match {
      case Symbol('[') :: afterBracket =>
        names(afterBracket, ']').collect { case (list, remaining) if list.nonEmpty => (Some(list), remaining) }
      case other => Some((None, other))
    }
    def argLists(tokens: List[Token]): Option[List[List[String]]] = tokens match {
      case Nil                         => Some(Nil)
      case Symbol('(') :: afterBracket =>
        names(afterBracket, ')').flatMap { case (list, remaining) => argLists(remaining).map(list :: _) }
      case _ => None
    }
    tokenize(text)
      .collect {
        case Name(method) :: Nil  => Some(MacroAdaptersCall(method, None))
        case Name(method) :: rest =>
          for {
            (types, afterTypes) <- typeArgs(rest)
            args <- argLists(afterTypes)
          } yield MacroAdaptersCall(method, Some(Explicit(types, args, text)))
      }
      .flatten
      .toRight(error)
  }

  sealed private trait Token
  final private case class Name(value: String) extends Token
  final private case class Symbol(value: Char) extends Token

  /** `a, b, c` followed by `close`; an empty list is allowed (`m()`), a trailing comma is not. */
  private def names(tokens: List[Token], close: Char): Option[(List[String], List[Token])] = tokens match {
    case Symbol(`close`) :: rest => Some((Nil, rest))
    case _                       =>
      def loop(tokens: List[Token], acc: List[String]): Option[(List[String], List[Token])] = tokens match {
        case Name(name) :: Symbol(`close`) :: rest => Some(((name :: acc).reverse, rest))
        case Name(name) :: Symbol(',') :: rest     => loop(rest, name :: acc)
        case _                                     => None
      }
      loop(tokens, Nil)
  }

  private def tokenize(text: String): Option[List[Token]] = {
    def isStart(c: Char) = c.isLetter || c == '_' || c == '$'
    def isPart(c: Char) = c.isLetterOrDigit || c == '_' || c == '$'
    @scala.annotation.tailrec
    def loop(i: Int, acc: List[Token]): Option[List[Token]] =
      if (i >= text.length) Some(acc.reverse)
      else {
        val c = text.charAt(i)
        if (c.isWhitespace) loop(i + 1, acc)
        else if ("[](),".indexOf(c.toInt) >= 0) loop(i + 1, Symbol(c) :: acc)
        else if (c == '`') {
          val end = text.indexOf('`', i + 1)
          if (end <= i + 1) None else loop(end + 1, Name(text.substring(i + 1, end)) :: acc)
        } else if (isStart(c)) {
          var end = i + 1
          while (end < text.length && isPart(text.charAt(end))) end += 1
          loop(end, Name(text.substring(i, end)) :: acc)
        } else None
      }
    loop(0, Nil)
  }
}
