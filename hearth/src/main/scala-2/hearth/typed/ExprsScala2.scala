package hearth
package typed

import hearth.fp.data.NonEmptyVector
import hearth.fp.instances.*
import hearth.fp.syntax.*
import hearth.treeprinter.SyntaxHighlight

import scala.collection.immutable.ListMap

trait ExprsScala2 extends Exprs { this: MacroCommonsScala2 =>

  import c.universe.*

  final override type Expr[A] = c.Expr[A]

  object Expr extends ExprModule {

    object platformSpecific {

      // Inside code that has its own variable named `c`, `c.Expr[A]` resolves to the wrong `c`.
      def asExpr[A](tree: Tree): Expr[A] = c.Expr[A](tree)

      final class ExprCodecImpl[A](typeCodec: Option[TypeCodec[A]])(implicit
          val to: Liftable[A],
          val from: Unliftable[A],
          tag: WeakTypeTag[A]
      ) extends ExprCodec[A] {

        override def toExpr(value: A): Expr[A] = typeCodec match {
          case Some(codec) =>
            val aType = codec.toType(value).as_??
            import aType.Underlying as B
            c.Expr[B](to.apply(value)).asInstanceOf[Expr[A]]
          // Quasiquote-built trees are untyped, so Expr.typeOf falls back to the WeakTypeTag - it has to capture
          // the concrete instantiated type (passed by make/withTypeCodec), not ExprCodecImpl's own type parameter A.
          case _ => c.Expr[A](to.apply(value))(tag)
        }

        override def fromExpr(expr: Expr[A]): Option[A] = from.unapply(expr.tree)
      }

      implicit final class ExprCodecCompanionOps(private val self: ExprCodec.type) {

        def make[A: Liftable: Unliftable: Type]: ExprCodec[A] =
          new ExprCodecImpl[A](None)

        def withTypeCodec[A: Liftable: Unliftable: TypeCodec: Type]: ExprCodec[A] =
          new ExprCodecImpl[A](Some(TypeCodec[A]))
      }

      object freshTerm {

        def apply(prefix: String): TermName =
          // Scala 3 generate prefix$macro$[n] while Scala 2 prefix[n] and we want to align the behavior
          c.internal.reificationSupport.freshTermName(prefix + "$macro$")

        def apply[A: Type](freshName: FreshName, expr: Expr[A]): TermName = freshName match {
          case FreshName.FromPrefix(prefix)                                          => apply(prefix)
          case FreshName.FromExpr if (expr != null) && identifierFrom(expr).nonEmpty => apply(identifierFrom(expr))
          case _ => apply(UntypedType.fromTyped[A].typeSymbol.name.decodedName.toString.toLowerCase)
        }

        // The printed expression is arbitrary code (`sth.toString()`), not something usable as a name.
        private def identifierFrom[A](expr: Expr[A]): String =
          expr.tree.toString.filter(_.isLetterOrDigit).dropWhile(_.isDigit).toLowerCase
      }

      object implicits {

        implicit def ExprCodecLiftable[A: ExprCodec]: Liftable[A] = ExprCodec[A] match {
          case impl: ExprCodecImpl[A] => impl.to
          case unknown                => value => unknown.toExpr(value).tree
        }

        implicit def ExprCodecUnliftable[A: ExprCodec]: Unliftable[A] = ExprCodec[A] match {
          case impl: ExprCodecImpl[A] => impl.from
          case unknown                => tree => unknown.fromExpr(c.Expr[A](tree))
        }
      }
    }
    import platformSpecific.*

    /** The value this macro method was called on, as the user wrote it (Scala 2 only).
      *
      * For `value.method(...)` where `method` is a macro defined in an implicit class (`implicit class Ops(value: A)`)
      * or reached through an implicit conversion, `c.prefix` is the wrapper (`Ops(value)`), and this method returns the
      * wrapped `value`. For a method called directly on an object or an instance, it returns that object, i.e.
      * `c.prefix` itself. The expression is not evaluated, so it can be spliced into the generated code once.
      *
      * On Scala 3 there is no such prefix: an extension method (`extension (value: A) inline def method = ...`) passes
      * its receiver to the macro as an ordinary argument (`'value`), so write the shared macro logic to take the
      * receiver as an `Expr[A]` parameter and call it with `Expr.macroReceiver[A]` on Scala 2. `@MacroAdapters`
      * generates exactly this.
      *
      * Reports an error (and aborts the macro) when the receiver is not an `A`.
      *
      * @since 0.4.8
      */
    def macroReceiver[A: Type]: Expr[A] = {
      def unwrap(tree: Tree): Tree = tree match {
        case Typed(inner, _)                                              => unwrap(inner)
        case Apply(wrapper, List(receiver)) if isReceiverWrapper(wrapper) => receiver
        case other                                                        => other
      }
      val receiver = unwrap(c.prefix.tree)
      if (receiver.tpe != null && receiver.tpe <:< Type[A].tpe) c.Expr[A](receiver)
      else
        c.abort(
          c.enclosingPosition,
          s"Expected the macro to be called on a value of type ${Type.plainPrint[A]}, but it was called on ${plainPrint(c.prefix)}"
        )
    }
    private def isReceiverWrapper(wrapper: Tree): Boolean = {
      val symbol = wrapper.symbol
      symbol != null && symbol != NoSymbol && (symbol.isImplicit || symbol.isConstructor)
    }

    override def plainPrint[A](expr: Expr[A]): String = removeMacroSuffix(
      showCodePretty(expr.tree, SyntaxHighlight.plain)
    )
    override def prettyPrint[A](expr: Expr[A]): String = removeMacroSuffix(
      showCodePretty(expr.tree, SyntaxHighlight.ANSI)
    )

    override def plainAST[A](expr: Expr[A]): String = showRawPretty(expr.tree, SyntaxHighlight.plain)
    override def prettyAST[A](expr: Expr[A]): String = showRawPretty(expr.tree, SyntaxHighlight.ANSI)

    override def summonImplicit[A: Type]: SummoningResult[A] =
      parseImplicitSearchResult(implicitlyFailureMessage(q"_root_.scala.Predef.implicitly[${Type[A].tpe}]")) {
        c.inferImplicitValue(Type[A].tpe, silent = true, withMacrosDisabled = false)
      }

    // A silent implicit search gives no reason, while a non-silent type-check of `implicitly[A]` throws the message the
    // compiler would report (with the `@implicitNotFound` text) instead of reporting it.
    private def implicitlyFailureMessage(tree: => Tree): Option[String] =
      try {
        val _ = c.typecheck(tree, silent = false)
        None
      } catch {
        case exception: scala.reflect.macros.TypecheckException => Some(exception.getMessage)
      }

    private def failureFromMessage[A: Type](message: String): SummoningResult[A] =
      if (message.startsWith("ambiguous implicit values:")) SummoningResult.ambiguous(Type[A], Some(message))
      else if (message.startsWith("diverging implicit expansion for type"))
        SummoningResult.diverging(Type[A], Some(message))
      else SummoningResult.notFound(Type[A], Some(message))

    override def summonImplicitWith[A: Type](
        givens: Seq[??],
        excluded: UntypedMethod*
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] =
      summonWithGivens[A](givens.toList, excluded, ExcludedImplicitsHiding.namesToHide(excluded))

    override private[hearth] def summonWithGivensFor[A: Type](
        givens: List[??],
        config: SummoningConfig
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] =
      summonWithGivens[A](givens, config.ignored, namesToHide(config))

    private def namesToHide(config: SummoningConfig): List[TermName] =
      if (config.hidingIgnoredInNestedSearches) ExcludedImplicitsHiding.namesToHide(config.ignored) else Nil

    private def summonWithGivens[A: Type](
        givenList: List[??],
        excluded: Seq[UntypedMethod],
        hiddenNames: List[TermName]
    ): Either[SummoningResult[A], ImplicitWithGivens[A]] = {
      val givenTypes = givenList.toVector.map(offered => UntypedType.fromTyped(using offered.Underlying))
      val excludedSymbols: Set[Symbol] = excluded.map(_.symbol: Symbol).toSet

      // The values of the givens stay outside of the block hiding the excluded names, so that they cannot refer to
      // the hiding vals.
      def block(indices: List[Int], values: List[Tree]): Tree = {
        val definitions = indices.zip(values).map { case (index, value) =>
          q"implicit val ${freshTerm("given")}: ${givenTypes(index)} = $value"
        }
        val hiding = hiddenNames.flatMap(name => List(q"val $name: _root_.scala.Unit = ()", q"val _ = $name"))
        val implicitlyA = q"_root_.scala.Predef.implicitly[${Type[A].tpe}]"
        val summoned = if (hiding.isEmpty) implicitlyA else q"{ ..$hiding; $implicitlyA }"
        if (definitions.isEmpty) summoned else q"{ ..$definitions; $summoned }"
      }
      def innermost(tree: Tree): Tree = tree match {
        case Block(_, expr) => innermost(expr)
        case other          => other
      }

      // The indices of the givens that the instance found with `indices` defined uses.
      def probe(indices: List[Int]): Either[SummoningResult[A], List[Int]] = {
        val placeholders = indices.map(index => q"null.asInstanceOf[${givenTypes(index)}]")
        val tree = block(indices, placeholders)
        val typed =
          try Right(c.typecheck(tree, silent = false))
          catch {
            case exception: scala.reflect.macros.TypecheckException => Left(failureFromMessage[A](exception.getMessage))
          }
        typed.flatMap { typedTree =>
          val (definitions, summoned) = typedTree match {
            case Block(stats, expr) if indices.nonEmpty => stats -> expr
            case expr                                   => Nil -> expr
          }
          val instance = innermost(summoned) match {
            case Apply(_, List(found)) => found
            case other                 => other
          }
          if (instance.exists(t => t.symbol != null && excludedSymbols.contains(t.symbol)))
            Left(
              SummoningResult.notFound(
                Type[A],
                Some(s"The instance found for ${Type.plainPrint[A]} uses an excluded implicit: ${showCode(instance)}")
              )
            )
          else {
            val referenced = instance.collect { case ident: Ident => ident.symbol }.toSet
            Right(indices.zip(definitions.map(_.symbol)).collect {
              case (index, symbol) if referenced.contains(symbol) => index
            })
          }
        }
      }

      val all = givenList.indices.toList
      val confirmedUsed = probe(all).flatMap { used =>
        // The built block defines only the used givens, so the search has to give the same instance without the rest.
        if (used.size == all.size) Right(used)
        else
          probe(used).flatMap { usedAgain =>
            if (usedAgain == used) Right(used)
            else
              Left(
                SummoningResult.notFound(
                  Type[A],
                  Some(
                    s"The instance found for ${Type.plainPrint[A]} changes when the givens it does not use are removed"
                  )
                )
              )
          }
      }
      confirmedUsed.map { used =>
        new ImplicitWithGivens[A](
          givenList,
          used,
          values => c.Expr[A](block(used, values.map(_.value.tree)))
        )
      }
    }
    override def summonImplicitByType(tpe: UntypedType): Option[UntypedExpr] = {
      val result = c.inferImplicitValue(tpe, silent = true, withMacrosDisabled = false)
      if (result != EmptyTree) Some(result) else None
    }

    override def summonImplicitIgnoring[A: Type](excluded: UntypedMethod*): SummoningResult[A] =
      summonIgnoring[A]("summonImplicitIgnoring", excluded, ExcludedImplicitsHiding.namesToHide(excluded))

    override private[hearth] def summonFor[A: Type](config: SummoningConfig): SummoningResult[A] =
      summonIgnoring[A]("summoning[A].ignoring", config.ignored, namesToHide(config))

    private def summonIgnoring[A: Type](
        apiName: String,
        excluded: Seq[UntypedMethod],
        hiddenNames: List[TermName]
    ): SummoningResult[A] =
      inferImplicitValueIgnoringOption.fold[SummoningResult[A]] {
        // $COVERAGE-OFF$
        hearthRequirementFailed(
          s"""Expr.$apiName on Scala 2 relies on c.inferImplicitValueIgnoring method, which is available since Scala 2.13.17.
             |Use Environment.currentScalaVersion to check if this method is available, or raise the minimum required Scala version for the library.""".stripMargin
        )
        // $COVERAGE-ON$
      } { inferImplicitValueIgnoring =>
        def search(silent: Boolean): c.Tree =
          if (hiddenNames.isEmpty)
            inferImplicitValueIgnoring
              .invoke(
                c,
                /* tp = */ Type[A].tpe,
                /* silent = */ Boolean.box(silent),
                /* withMacrosDisabled = */ Boolean.box(false),
                /* position = */ c.enclosingPosition,
                /* excluded = */ excluded.map(_.symbol)
              )
              .asInstanceOf[c.Tree]
          else ExcludedImplicitsHiding.searchIgnoring(Type[A].tpe, silent, excluded, hiddenNames)
        // Type-checking `implicitly[A]` for the reason, as `summonImplicit` does, would not ignore `excluded` - e.g. it
        // would expand the very macro that excluded itself.
        def failureMessage: Option[String] =
          try {
            val _ = search(silent = false)
            None
          } catch {
            case exception: java.lang.reflect.InvocationTargetException =>
              exception.getCause match {
                case typecheck: scala.reflect.macros.TypecheckException => Some(typecheck.getMessage)
                case other                                              => throw other
              }
          }
        parseImplicitSearchResult(failureMessage)(search(silent = true))
      }
    private def parseImplicitSearchResult[A: Type](
        explanation: => Option[String]
    )(thunk: => c.Tree): SummoningResult[A] = try {
      val result = thunk
      if (result != EmptyTree) SummoningResult.Found(c.Expr[A](result))
      else SummoningResult.notFound(Type[A], explanation)
    } catch {
      // TODO: consider parsing the message to get the list of ambiguous implicit values
      case exception: scala.reflect.macros.TypecheckException => failureFromMessage[A](exception.getMessage)
      case exception: java.lang.reflect.InvocationTargetException
          if exception.getCause.isInstanceOf[scala.reflect.macros.TypecheckException] =>
        failureFromMessage[A](exception.getCause.getMessage)
    }
    // $COVERAGE-OFF$
    private lazy val inferImplicitValueIgnoringOption =
      c.getClass.getMethods.find(_.getName == "inferImplicitValueIgnoring")
    // $COVERAGE-ON$

    /** The compiler ignores the excluded implicits only as the candidate of the searched type: the search for the
      * implicit parameters of a candidate starts afresh, so an excluded implicit that is imported (or defined locally)
      * would be found there - a macro excluding itself would expand itself again, without end for a recursive type.
      * Such an implicit is used only while its name refers to it, so a same-named binding in a scope around the search
      * hides it at every depth. Only the names whose nearest binding at the expansion site is an excluded implicit are
      * hidden, so nothing else is.
      */
    private object ExcludedImplicitsHiding {

      private val macroContext = c.asInstanceOf[scala.reflect.macros.contexts.Context]
      private val global: macroContext.universe.type = macroContext.universe

      def namesToHide(excluded: Seq[UntypedMethod]): List[TermName] =
        if (excluded.isEmpty) Nil
        else {
          val excludedSymbols = excluded.map(_.symbol.asInstanceOf[global.Symbol]).toSet
          val callsite = macroContext.callsiteTyper.context
          excludedSymbols.toList
            .map(_.name.toTermName)
            .distinct
            .filter { name =>
              val nearest = callsite.lookupSymbol(name, _ => true).symbol
              nearest != null && nearest.alternatives.exists(excludedSymbols)
            }
            .map(name => TermName(name.toString))
        }

      /** Like `c.inferImplicitValueIgnoring`, in a scope that binds `hiddenNames` to values that are not implicit. */
      def searchIgnoring(
          tpe: c.Type,
          silent: Boolean,
          excluded: Seq[UntypedMethod],
          hiddenNames: List[TermName]
      ): Tree = {
        val callsite = macroContext.callsiteTyper.context
        val hiding = callsite.makeNewScope(callsite.tree, callsite.owner)
        hiddenNames.foreach { name =>
          hiding.scope.enter(
            callsite.owner
              .newValue(global.TermName(name.toString), callsite.tree.pos)
              .setInfo(global.definitions.UnitTpe)
          )
        }
        val onError: (global.Position, String) => Unit = (position, message) =>
          throw scala.reflect.macros.TypecheckException(position, message)
        inferImplicitIgnoringOption
          .getOrElse(
            // $COVERAGE-OFF$
            hearthRequirementFailed(
              "Expr.summonImplicitIgnoring on Scala 2 relies on analyzer.inferImplicitIgnoring, available since Scala 2.13.17"
            )
            // $COVERAGE-ON$
          )
          .invoke(
            global.analyzer,
            /* tree = */ global.EmptyTree,
            /* pt = */ tpe.asInstanceOf[global.Type],
            /* isView = */ Boolean.box(false),
            /* context = */ hiding,
            /* silent = */ Boolean.box(silent),
            /* withMacrosDisabled = */ Boolean.box(false),
            /* pos = */ c.enclosingPosition.asInstanceOf[global.Position],
            /* onError = */ onError,
            /* ignoredSymbols = */ excluded.map(_.symbol.asInstanceOf[global.Symbol]).toSet
          )
          .asInstanceOf[Tree]
      }

      // $COVERAGE-OFF$
      private lazy val inferImplicitIgnoringOption =
        global.analyzer.getClass.getMethods.find(_.getName == "inferImplicitIgnoring")
      // $COVERAGE-ON$
    }

    override def upcast[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
      assert(
        Type[A] <:< Type[B],
        s"Upcasting can only be done to type proved to be super type! Failed ${Type.prettyPrint[A]} <:< ${Type.prettyPrint[B]} check"
      )
      if (Type[A] =:= Type[B]) expr.asInstanceOf[Expr[B]] // types are identical in practice, we can just cast
      else c.Expr[B](q"($expr : ${Type[B]})") // check A <:< B AND add a syntax to force upcasting
    }

    override def suppressUnused[A: Type](expr: Expr[A]): Expr[Unit] = c.Expr[Unit](q"val _ = $expr; ()")

    override private[hearth] def destructuredReferences(
        tree: UntypedExpr,
        bindingsBySymbol: Map[Any, DestructuredExpr.Binding]
    ): List[DestructuredExpr.Reference] = dstrFindReferences(tree, bindingsBySymbol)

    override private[hearth] def destructuredCalls(
        tree: UntypedExpr,
        methods: List[UntypedMethod]
    ): List[UntypedExpr] = {
      val symbols: Set[Symbol] = methods.iterator.map(method => method.symbol: Symbol).toSet
      val found = List.newBuilder[UntypedExpr]
      // `f[T](a)(b)` is `Apply(Apply(TypeApply(f, T), a), b)`: only the outermost node is the call, the inner ones are
      // its partial applications.
      @scala.annotation.tailrec
      def peel(tree: Tree, argss: List[List[Tree]]): (Tree, List[List[Tree]]) = tree match {
        case Apply(function, args)  => peel(function, args :: argss)
        case TypeApply(function, _) => peel(function, argss)
        case other                  => (other, argss)
      }
      def isCall(tree: Tree): Boolean = tree match {
        case _: Apply | _: TypeApply | _: Ident | _: Select =>
          tree.symbol != null && tree.symbol != NoSymbol && tree.tpe != null && symbols.contains(tree.symbol)
        case _ => false
      }
      object traverser extends Traverser {
        override def traverse(tree: Tree): Unit =
          if (isCall(tree)) {
            found += tree
            val (core, argss) = peel(tree, Nil)
            core match {
              case Select(qualifier, _) => traverse(qualifier)
              case _                    => ()
            }
            argss.foreach(_.foreach(traverse))
          } else super.traverse(tree)
      }
      traverser.traverse(tree)
      found.result()
    }

    override private[hearth] def annotationConstructorCall(
        annotation: UntypedExpr,
        annotationType: UntypedType
    ): Option[(UntypedType, UntypedMethod, List[Annotations.RawArgument])] = {
      def hasSymbol(tree: Tree): Boolean = tree.symbol != null && tree.symbol != NoSymbol
      @scala.annotation.tailrec
      def constructorCall(
          tree: Tree,
          argumentLists: List[List[Tree]]
      ): Option[(UntypedType, UntypedMethod, List[List[Tree]])] =
        tree match {
          case Apply(function, arguments) => constructorCall(function, arguments :: argumentLists)
          case TypeApply(function, _)     => constructorCall(function, argumentLists)
          // An annotation matched by its supertype is upcast to it.
          case Typed(inner, _) if argumentLists.isEmpty => constructorCall(inner, Nil)
          // An annotation's tree is untypechecked, only the type of what it constructs is kept.
          case Select(New(tpt), termNames.CONSTRUCTOR) =>
            val exactType = if (tpt.tpe != null && tpt.tpe != NoType) tpt.tpe else annotationType
            val constructors = UntypedMethod.constructors(exactType)
            val constructor =
              if (hasSymbol(tree)) constructors.find(_.symbol == tree.symbol)
              else
                constructors.filter(acceptsArguments(_, argumentLists)) match {
                  case List(only) => Some(only)
                  case Nil        => None
                  case _          => constructorOfTypechecked(constructors)
                }
            constructor.map((exactType, _, argumentLists))
          case _ => None
        }
      // The compiler fills in every default, so (unless it is a vararg) each parameter has its argument.
      def acceptsArguments(constructor: UntypedMethod, argumentLists: List[List[Tree]]): Boolean =
        argumentLists.sizeCompare(constructor.parameters) <= 0 &&
          argumentLists.zip(constructor.parameters).forall { case (arguments, parameters) =>
            arguments.sizeCompare(parameters) == 0 ||
            (parameters.values.lastOption.exists(_.isVararg) && arguments.sizeIs >= parameters.size - 1)
          }
      // Same-arity overloads can only be told apart by the argument types.
      def constructorOfTypechecked(constructors: List[UntypedMethod]): Option[UntypedMethod] =
        scala.util
          .Try(c.typecheck(annotation.duplicate))
          .toOption
          .flatMap { typechecked =>
            @scala.annotation.tailrec
            def calledSymbol(tree: Tree): Symbol = tree match {
              case Apply(function, _)     => calledSymbol(function)
              case TypeApply(function, _) => calledSymbol(function)
              case _                      => tree.symbol
            }
            val symbol = calledSymbol(typechecked)
            constructors.find(_.symbol == symbol)
          }
      // The compiler fills every argument left out of an annotation with a call to its default getter...
      @scala.annotation.tailrec
      def isDefaultGetterCall(tree: Tree): Boolean = tree match {
        case Apply(function, _)     => isDefaultGetterCall(function)
        case TypeApply(function, _) => isDefaultGetterCall(function)
        case _ => hasSymbol(tree) && tree.symbol.name.decodedName.toString.startsWith("<init>$default$")
      }
      // ...unless there are named arguments: then it refers to the defaults by the local values it stored them in,
      // which the annotation does not keep.
      def isLiftedArgument(tree: Tree): Boolean = tree match {
        case Ident(_) if hasSymbol(tree) =>
          tree.symbol.asInstanceOf[scala.reflect.internal.Symbols#Symbol].isArtifact
        case _ => false
      }
      def rawArgument(argument: Tree): Annotations.RawArgument = argument match {
        case NamedArg(_, inner)                              => rawArgument(inner)
        case Typed(sequence, Ident(typeNames.WILDCARD_STAR)) => Annotations.RawArgument.Spread(sequence)
        case _ if isDefaultGetterCall(argument) || isLiftedArgument(argument) => Annotations.RawArgument.Default
        case _ => Annotations.RawArgument.Written(argument)
      }
      constructorCall(annotation, Nil).map { case (exactType, constructor, argumentLists) =>
        (exactType, constructor, argumentLists.flatten.map(rawArgument))
      }
    }

    // The annotation is built in annotation position (`@Ann(...) val fresh = expr; fresh`) because, unlike an
    // expression-position `new`, it is accepted for Java annotations like `@SuppressWarnings`. Quasiquotes are not
    // typed, so the argument trees are `untypecheck`ed before splicing (mixing typed and untyped trees crashes the
    // compiler).
    // The annotation is positioned here, because the expansion is positioned only after the macro returns, while a
    // macro may type the tree before (e.g. with `c.typecheck`). scalac compares the registered `@nowarn` annotations
    // by `Position.point`, so the second position-less one would crash it (`Position.point on NoPosition`).
    override def annotated[A: Type, Ann: Type](expr: Expr[A], arguments: List[UntypedExpr]): Expr[A] = {
      val name = c.internal.reificationSupport.freshTermName("annotated$macro$")
      val argTrees = arguments.map(argument => c.untypecheck(argument.duplicate))
      val annotation = atPos(c.enclosingPosition.focus)(q"new ${Type[Ann]}(..$argTrees)")
      c.Expr[A](q"""@$annotation val $name = $expr
      $name""")
    }

    override def singletonOf[A: Type]: Option[Expr[A]] = {
      val tpe = Type[A].tpe
      val sym = tpe.typeSymbol
      // A reference built from the symbol alone goes through its owner's `this` (`Shape.this.Empty`), which compiles
      // only inside the owner; the prefix of the type (`Suite.this.Shape.Empty`) is valid where the type was written.
      def refThroughPrefix(term: Symbol): Tree =
        if (term.isStatic) c.universe.internal.gen.mkAttributedRef(term)
        else
          tpe.dealias match {
            case SingleType(prefix, _) if prefix != NoPrefix   => c.universe.internal.gen.mkAttributedRef(prefix, term)
            case TypeRef(prefix, _, Nil) if prefix != NoPrefix => c.universe.internal.gen.mkAttributedRef(prefix, term)
            case _                                             => c.universe.internal.gen.mkAttributedRef(term)
          }
      if (sym.isModuleClass) {
        val moduleSym = sym.asClass.module
        Some(c.Expr[A](refThroughPrefix(moduleSym)))
      }
      // $COVERAGE-OFF$ defensive branch: in practice typeSymbol returns module class, not module
      else if (sym.isModule) {
        Some(c.Expr[A](c.universe.internal.gen.mkAttributedRef(sym)))
      }
      // $COVERAGE-ON$
      else {
        // For singleton types of stable terms (e.g. Enumeration values like WeekDay.Mon.type)
        val termSym = tpe.termSymbol
        if (termSym != NoSymbol) Some(c.Expr[A](refThroughPrefix(termSym)))
        // For Java enum value types like ExampleJavaEnum(VALUE1) from directChildren
        else if (UntypedType.isJavaEnumValue(tpe)) {
          import Type.platformSpecific.javaEnumRegexpFormat
          tpe.dealias match {
            // A Java enum value's type is a constant type holding the value's own symbol, and the compiler refers to
            // the value with a literal of that constant (which, unlike a reference to the static field, `semiEval` reads).
            case ConstantType(constant @ Constant(_: Symbol)) =>
              Some(c.Expr[A](c.universe.internal.setType(Literal(constant), tpe)))
            case _ =>
              tpe.toString match {
                case javaEnumRegexpFormat(_, valueName) =>
                  val enumClassType = sym.asType.toType
                  enumClassType.companion.decls
                    .find(s => s.isJavaEnum && s.name.toString == valueName)
                    .map(vs => c.Expr[A](c.universe.internal.gen.mkAttributedRef(vs.asTerm)))
                case _ => None
              }
          }
        } else None
      }
    }

    override def typeOf[A](expr: Expr[A]): Type[A] =
      UntypedType.toTyped(
        expr.attemptPipe(_.actualType.finalResultType)(_.staticType.finalResultType)
      )

    override def semiEval[A](
        expr: Expr[A],
        overrides: UntypedType => Existential[EvalOverride]
    ): Either[NonEmptyVector[String], A] =
      SemiEval.eval(expr.tree, overrides).map(_.asInstanceOf[A])

    private object SemiEval {

      type Result = Either[NonEmptyVector[String], Any]
      type Overrides = UntypedType => Existential[EvalOverride]

      // Thrown out of an evaluated lambda's `apply`, which may be called by the macro long after `semiEval` returned.
      // It is unchecked, because a `java.lang.reflect.Proxy` wraps a checked exception in an
      // `UndeclaredThrowableException`, and it carries the reasons as its message for the macro that catches it.
      final private case class SemiEvalErrors(errors: NonEmptyVector[String])
          extends RuntimeException(errors.toVector.mkString("; "), null, false, false)

      private def throwErrors(errors: NonEmptyVector[String]): Nothing = throw SemiEvalErrors(errors)

      private def semiEvalErrorsIn(throwable: Throwable): Option[NonEmptyVector[String]] =
        Iterator.iterate(throwable)(_.getCause).takeWhile(_ != null).take(8).collectFirst {
          case SemiEvalErrors(errors) =>
            errors
        }

      private def messageOf(throwable: Throwable): String = {
        val cause = throwable match {
          case e: java.lang.reflect.InvocationTargetException if e.getCause != null    => e.getCause
          case e: java.lang.reflect.UndeclaredThrowableException if e.getCause != null => e.getCause
          case other                                                                   => other
        }
        Option(cause.getMessage).getOrElse(cause.getClass.getName)
      }

      private def showSafely(tree: Tree): String =
        try showCode(tree)
        catch { case scala.util.control.NonFatal(_) => tree.getClass.getSimpleName }

      // A tree built with quasiquotes (e.g. by an `ExprCodec.toExpr`) is untyped, so it has no symbols to evaluate.
      def eval(tree: Tree, overrides: Overrides): Result = {
        val typedTree = if (tree.tpe != null) tree else scala.util.Try(c.typecheck(tree)).getOrElse(tree)
        // Listing the methods of a class fails with a `LinkageError` when one of their signatures mentions a class that
        // cannot be loaded. Inspecting a tree may also make the compiler complete a type that is still being inferred,
        // which throws; aborting the macro for that would hide that the value is simply not available at compile time.
        try evalWithLocals(typedTree, Map.empty, overrides)
        catch {
          case e: LinkageError =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate ${showSafely(typedTree)}: reflection failed with $e"))
          case SemiEvalErrors(errors) => Left(errors)
          case e: Exception           =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate ${showSafely(typedTree)}: the compiler failed with $e"))
        }
      }

      private def evalWithLocals(tree: Tree, locals: Map[Symbol, Any], overrides: Overrides): Result = {
        if (overrides != null) {
          val tpe: UntypedType = tree.tpe.widen
          val existentialOverride = overrides(tpe)
          import existentialOverride.Underlying
          existentialOverride.value match {
            case Some(f) =>
              val expr = c.Expr[Any](tree).asInstanceOf[Expr[Underlying]]
              return f(expr).left.map(NonEmptyVector.one(_))
            case None => ()
          }
        }
        tree match {
          case _: RefTree =>
            refusalOf(tree.symbol) match {
              case Some(error) =>
                return definitionRhsOf(tree.symbol) match {
                  case Some((Nil, rhs)) => followingDefinitionOf(tree.symbol)(evalWithLocals(rhs, locals, overrides))
                  case _                => Left(NonEmptyVector.one(error))
                }
              case None => ()
            }
          case _ => ()
        }
        tree match {
          // A Java enum value is constant-folded into a literal whose value is the compiler's symbol of the enum value
          // (only flagged `isJavaEnum` when the enum comes from a classfile, not from a Java source of the same module).
          case Literal(Constant(enumValue: Symbol)) =>
            UntypedType
              .toClass(tree.tpe.widen)
              .flatMap(enumClass =>
                scala.util.Try(enumClass.getField(enumValue.name.decodedName.toString).get(null)).toOption
              )
              .toRight(NonEmptyVector.one(s"Cannot load the Java enum value ${enumValue.fullName}"))

          case Literal(Constant(value)) =>
            Right(value)

          case If(condition, thenBranch, elseBranch) =>
            evalWithLocals(condition, locals, overrides).flatMap {
              case flag: java.lang.Boolean =>
                evalWithLocals(if (flag.booleanValue) thenBranch else elseBranch, locals, overrides)
              case other => Left(NonEmptyVector.one(s"The condition of an if evaluated to a non-Boolean: $other"))
            }

          case Match(scrutinee, cases) =>
            evalWithLocals(scrutinee, locals, overrides).flatMap(evalMatch(_, cases, locals, overrides))

          // The synthesized `ValueOf` given is not always reducible by the reflective evaluator below, but it is
          // fully determined by its type argument, so we reconstruct it from the type.
          case ValueOfExpr(value) =>
            Right(new scala.ValueOf(value))

          case Function(params, body) =>
            evalLambda(params, body, locals, overrides)

          case Block(stats, expr) =>
            evalBlock(stats, expr, locals, overrides)

          // A Java class has no companion module at runtime: its static members are fields of the class itself, so a
          // qualified `JavaClass.member` cannot be evaluated by first evaluating `JavaClass`.
          case Select(qualifier, name)
              if tree.symbol != null && tree.symbol != NoSymbol && tree.symbol.isJava && tree.symbol.isStatic &&
                tree.symbol.isTerm && !tree.symbol.isMethod && !tree.symbol.isModule &&
                qualifier.symbol != null && qualifier.symbol.isModule =>
            val fieldName = name.decodedName.toString
            UntypedType
              .toClass(qualifier.symbol.companion.asType.toType)
              .flatMap(javaClass => scala.util.Try(javaClass.getField(fieldName).get(null)).toOption)
              .toRight(NonEmptyVector.one(s"Cannot resolve static field: ${tree.symbol.fullName}"))

          case _
              if tree.symbol != null && tree.symbol != NoSymbol &&
                (tree.symbol.isModule || tree.symbol.isModuleClass) =>
            resolveModule(tree.symbol)

          case Typed(inner, _) =>
            evalWithLocals(inner, locals, overrides)

          case TypeApply(Select(qualifier, name), typeArgs)
              if name.decodedName.toString == "isInstanceOf" && typeArgs.sizeIs == 1 =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              runtimeClassOf(typeArgs.head.tpe) match {
                case Some(clazz) => Right(clazz.isInstance(receiver))
                case None        => Right(true)
              }
            }

          case TypeApply(Select(qualifier, _), _) if tree.symbol.name.decodedName.toString == "asInstanceOf" =>
            evalWithLocals(qualifier, locals, overrides)

          case TypeApply(inner, _) =>
            evalWithLocals(inner, locals, overrides)

          case Apply(_, _) =>
            evalApplyWithLocals(tree, locals, overrides)

          case Select(qualifier, name) if tree.symbol != null && tree.symbol != NoSymbol && tree.symbol.isMethod =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              invokeMethod(receiver, tree.symbol, name.decodedName.toString, Nil)
            }

          case Select(qualifier, name) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              invokeGetter(receiver, name.decodedName.toString)
            }

          case Ident(_) if locals.contains(tree.symbol) =>
            Right(locals(tree.symbol))

          case Ident(_)
              if tree.symbol != null && tree.symbol != NoSymbol &&
                tree.symbol.owner != null && tree.symbol.owner != NoSymbol &&
                (tree.symbol.owner.isModule || tree.symbol.owner.isModuleClass) =>
            resolveModule(tree.symbol.owner).flatMap { receiver =>
              invokeGetter(receiver, tree.symbol.name.decodedName.toString)
            }

          case Ident(_) if isLocalTerm(tree.symbol) =>
            localDefinitionRhs(tree.symbol) match {
              case Some(rhs) => followingDefinitionOf(tree.symbol)(evalWithLocals(rhs, locals, overrides))
              case None      => Left(NonEmptyVector.one(localRefusalOf(tree.symbol)))
            }

          case other =>
            Left(NonEmptyVector.one(s"Cannot semi-evaluate expression: ${showSafely(other)}"))
        }
      }

      private def isLocalTerm(sym: Symbol): Boolean =
        sym != null && sym != NoSymbol && sym.isTerm && sym.owner != NoSymbol && !sym.owner.isClass

      private def localRefusalOf(sym: Symbol): String = {
        val name = sym.name.decodedName.toString
        if (sym.asTerm.isVar)
          s"Cannot semi-evaluate $name: it is a var, and its value at compile time is not its value at runtime"
        else if (sym.isParameter)
          s"Cannot semi-evaluate $name: it is a parameter of ${sym.owner.name.decodedName}, so its value is only known " +
            "at runtime"
        else if (sym.isMethod && !sym.asMethod.isLazy)
          s"Cannot semi-evaluate $name: it is a local method, which semiEval does not call"
        else s"Cannot semi-evaluate $name: the right-hand side of this local definition is not available to the macro"
      }

      // A local `val`, `lazy val` or `implicit val` defined before the expansion is in the tree of an enclosing block,
      // which the typer contexts of the expansion still hold - but the block is being type-checked, so its statements
      // may not be typed yet. The right-hand side is then typed at the expansion, where the same names are in scope.
      private def localDefinitionRhs(sym: Symbol): Option[Tree] = {
        val term = sym.asTerm
        if (term.isVar || sym.isParameter || (term.isMethod && !term.asMethod.isLazy)) None
        else
          Environment.enclosingDefinitions.iterator
            .flatMap { case (enclosing, _) => enclosing.find { case vd: ValDef => vd.symbol == sym; case _ => false } }
            .collectFirst { case vd: ValDef if vd.rhs.nonEmpty => vd.rhs }
            .flatMap { rhs =>
              if (!rhs.exists(t => t.isTerm && t.tpe == null)) Some(rhs)
              else scala.util.Try(c.typecheck(c.untypecheck(rhs.duplicate))).toOption
            }
      }

      // Definitions whose right-hand side is being evaluated, so that one referring to itself (directly or through
      // others) fails instead of overflowing the stack.
      private val followedDefinitions = scala.collection.mutable.Set.empty[Symbol]

      private def followingDefinitionOf(sym: Symbol)(evaluate: => Result): Result =
        if (followedDefinitions.contains(sym))
          Left(NonEmptyVector.one(s"Cannot semi-evaluate ${sym.name.decodedName}: its definition refers to itself"))
        else {
          followedDefinitions += sym
          try evaluate
          finally followedDefinitions -= sym
        }

      private def isDefaultGetter(sym: Symbol): Boolean = sym.name.decodedName.toString.contains("$default$")

      // A `val`, `lazy val` or `implicit val` of an object compiled together with the expansion cannot be loaded by
      // reflection, and a default getter's right-hand side is the default value as written. Members of a class instance
      // are not followed, since their right-hand side may depend on the instance.
      private def isFollowableMember(sym: Symbol): Boolean =
        sym != null && sym != NoSymbol && sym.isTerm && sym.owner.isModuleClass && {
          val term = sym.asTerm
          if (term.isMethod) {
            val method = term.asMethod
            (method.isGetter && method.setter == NoSymbol) || method.isLazy || isDefaultGetter(method)
          } else term.isVal
        }

      // Scala 2 keeps no trees of compiled classes, but a definition in a file already type-checked in this
      // compilation run has a typed tree in its compilation unit. A unit still being type-checked (including the one
      // expanding the macro) has not been replaced with its typed tree yet, so its definitions are not used.
      private def definitionRhsOf(sym: Symbol): Option[(List[Symbol], Tree)] =
        if (!isFollowableMember(sym)) None
        else
          scala.util
            .Try {
              val global = c.universe.asInstanceOf[scala.tools.nsc.Global]
              // The initializer of a `val` is in its field's definition, the one of a `lazy val` in its accessor's.
              val candidates =
                (sym :: (if (sym.isMethod && sym.asMethod.isGetter) List(sym.asMethod.accessed) else Nil))
                  .filter(_ != NoSymbol)
                  .map(_.asInstanceOf[global.Symbol])
              val source = candidates.head.pos.source
              global.currentRun.units
                .find(unit => unit.source.file == source.file)
                .toList
                .flatMap { unit =>
                  val definitions = unit.body.collect { case definition: global.ValOrDefDef => definition }
                  candidates.flatMap(candidate => definitions.filter(_.symbol == candidate))
                }
                .map(_.asInstanceOf[ValOrDefDef])
                .find(definition => definition.rhs.nonEmpty && !definition.rhs.exists(t => t.isTerm && t.tpe == null))
                .map {
                  case definition: DefDef => (definition.vparamss.flatten.map(_.symbol), definition.rhs)
                  case definition         => (Nil, definition.rhs)
                }
            }
            .toOption
            .flatten

      private def evalMatch(
          scrutinee: Any,
          cases: List[CaseDef],
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result =
        cases match {
          case Nil =>
            Left(NonEmptyVector.one(s"No case of the match matched ${if (scrutinee == null) "null" else scrutinee}"))
          case caseDef :: rest =>
            val CaseDef(pattern, guard, body) = caseDef
            matchPattern(scrutinee, pattern, locals, overrides).flatMap {
              case None              => evalMatch(scrutinee, rest, locals, overrides)
              case Some(boundByCase) =>
                val caseLocals = locals ++ boundByCase
                val accepted: Either[NonEmptyVector[String], Boolean] =
                  if (guard.isEmpty) Right(true)
                  else
                    evalWithLocals(guard, caseLocals, overrides).flatMap {
                      case flag: java.lang.Boolean => Right(flag.booleanValue)
                      case other => Left(NonEmptyVector.one(s"The guard of a case evaluated to a non-Boolean: $other"))
                    }
                accepted.flatMap { isAccepted =>
                  if (isAccepted) evalWithLocals(body, caseLocals, overrides)
                  else evalMatch(scrutinee, rest, locals, overrides)
                }
            }
        }

      // `Right(None)` when the pattern does not match, `Right(Some(bindings))` when it does.
      private def matchPattern(
          scrutinee: Any,
          pattern: Tree,
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Either[NonEmptyVector[String], Option[Map[Symbol, Any]]] = pattern match {
        case Ident(termNames.WILDCARD) => Right(Some(Map.empty))
        case Bind(_, inner)            =>
          matchPattern(scrutinee, inner, locals, overrides).map(_.map(_ + (pattern.symbol -> scrutinee)))
        case Literal(Constant(value)) => Right(if (sameValue(scrutinee, value)) Some(Map.empty) else None)
        case Typed(inner, tpt)        =>
          isInstanceOfPatternType(scrutinee, tpt.tpe).flatMap { matches =>
            if (matches) matchPattern(scrutinee, inner, locals, overrides) else Right(None)
          }
        case Alternative(alternatives) =>
          alternatives.foldLeft[Either[NonEmptyVector[String], Option[Map[Symbol, Any]]]](Right(None)) {
            case (Right(None), alternative) => matchPattern(scrutinee, alternative, locals, overrides)
            case (matched, _)               => matched
          }
        case stable if unsupportedPattern(stable).isEmpty =>
          evalWithLocals(stable, locals, overrides).map(value =>
            if (sameValue(scrutinee, value)) Some(Map.empty) else None
          )
        case other =>
          Left(NonEmptyVector.one(s"Cannot semi-evaluate a match with the pattern ${showSafely(other)}"))
      }

      private def sameValue(scrutinee: Any, value: Any): Boolean =
        scala.runtime.BoxesRunTime.equals(scrutinee.asInstanceOf[AnyRef], value.asInstanceOf[AnyRef])

      private def isInstanceOfPatternType(value: Any, tpe: c.Type): Either[NonEmptyVector[String], Boolean] =
        if (value == null) Right(false)
        else if (tpe =:= definitions.AnyTpe || tpe =:= definitions.AnyRefTpe) Right(true)
        else
          runtimeClassOf(tpe)
            .map(_.isInstance(value))
            .toRight(NonEmptyVector.one(s"Cannot semi-evaluate a type pattern for $tpe"))

      // Patterns that `matchPattern` can check, so a lambda using any other fails upfront instead of when applied.
      private def unsupportedPattern(pattern: Tree): Option[String] = pattern match {
        case Ident(termNames.WILDCARD) | Literal(_) => None
        case Bind(_, inner)                         => unsupportedPattern(inner)
        case Typed(inner, _)                        => unsupportedPattern(inner)
        case Alternative(alternatives) => alternatives.iterator.flatMap(unsupportedPattern).toSeq.headOption
        case Ident(_) | Select(_, _)
            if pattern.symbol != null && pattern.symbol.isTerm && !(pattern.symbol.isMethod &&
              !pattern.symbol.asMethod.isGetter && !pattern.symbol.asMethod.isStable) =>
          None
        case _: UnApply | _: Apply => Some("an extractor pattern")
        case _                     => Some(s"the pattern ${showSafely(pattern)}")
      }

      private def evalLambda(
          params: List[ValDef],
          body: Tree,
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result = {
        unsupportedInLambdaBody(body) match {
          case Some(construct) =>
            return Left(NonEmptyVector.one(s"Cannot semi-evaluate a lambda whose body uses $construct"))
          case None => ()
        }
        val arity = params.size
        val functionClass =
          try java.lang.Class.forName(s"scala.Function$arity")
          catch {
            case _: ClassNotFoundException =>
              return Left(NonEmptyVector.one(s"Lambda with $arity parameters not supported"))
          }
        val proxy = java.lang.reflect.Proxy.newProxyInstance(
          functionClass.getClassLoader,
          Array[java.lang.Class[?]](functionClass),
          (_: Any, method: java.lang.reflect.Method, rawArgs: Array[AnyRef]) =>
            if (method.getName == "apply") {
              val args = if (rawArgs == null) Array.empty[AnyRef] else rawArgs
              var newLocals = locals
              var i = 0
              while (i < params.size) {
                newLocals = newLocals + (params(i).symbol -> args(i))
                i += 1
              }
              evalWithLocals(body, newLocals, overrides) match {
                case Right(v)     => v.asInstanceOf[AnyRef]
                case Left(errors) => throwErrors(errors)
              }
            } else method.invoke(this, rawArgs*)
        )
        Right(proxy)
      }

      // The lambda's body is only evaluated when the function is applied, long after `semiEval` returned it, so a body
      // that cannot be evaluated would make a `Right` that throws when used.
      private def unsupportedInLambdaBody(body: Tree): Option[String] =
        body.collect {
          case Match(_, cases) if cases.exists(c => unsupportedPattern(c.pat).isDefined) =>
            "a match with " + cases.iterator.flatMap(c => unsupportedPattern(c.pat)).toSeq.head
          case _: LabelDef => "a loop"
          case _: Try      => "a try"
          case _: Return   => "a return"
          case _: Assign   => "an assignment"
          case _: ImplDef  => "a class definition"
          case _: DefDef   => "a local definition"
        }.headOption

      private def refusalOf(sym: Symbol): Option[String] =
        if (sym == null || sym == NoSymbol) None
        else if (
          sym.isTerm && sym.owner.isClass && {
            val term = sym.asTerm
            term.isVar || (term.isMethod && term.asMethod.isGetter && term.setter != NoSymbol)
          }
        )
          Some(
            s"Cannot semi-evaluate ${sym.name.decodedName}: it is a var, and its value at compile time is not its " +
              "value at runtime"
          )
        else {
          val cls =
            if (sym.isClass) sym
            else if (sym.isModule) sym.asModule.moduleClass
            else sym.owner
          if (cls != NoSymbol && cls.isClass && !cls.isPackageClass && isCompiledWithTheExpansion(cls))
            Some(
              s"Cannot semi-evaluate ${sym.name.decodedName}: ${cls.fullName} is compiled together with the code " +
                "expanding the macro, so it cannot be loaded at compile time" +
                (if (isFollowableMember(sym))
                   " (its right-hand side is used instead when its file was type-checked earlier in the same run)"
                 else "")
            )
          else None
        }

      private val compiledWithTheExpansion = scala.collection.mutable.HashMap.empty[Symbol, Boolean]

      // A symbol compiled from sources in this run has a position, one loaded from a class file does not.
      private def isCompiledWithTheExpansion(cls: Symbol): Boolean =
        compiledWithTheExpansion.getOrElseUpdate(
          cls,
          cls.pos != NoPosition || (outputDirectories.nonEmpty && moduleCandidates(cls.fullName).iterator.exists {
            className =>
              scala.util
                .Try(java.lang.Class.forName(className, false, getClass.getClassLoader))
                .toOption
                .exists(CompilationOutput.isLoadedFrom(outputDirectories, _))
          })
        )

      // The macro API does not expose the output directories, so they are read from the compiler's settings
      // reflectively.
      private lazy val outputDirectories: List[String] = scala.util
        .Try {
          val global: AnyRef = c.universe
          val settings = global.getClass.getMethod("settings").invoke(global)
          val outputDirs = settings.getClass.getMethod("outputDirs").invoke(settings)
          val single = outputDirs.getClass.getMethod("getSingleOutput").invoke(outputDirs) match {
            case Some(dir: scala.reflect.io.AbstractFile) => List(dir)
            case _                                        => Nil
          }
          val multiple = outputDirs.getClass.getMethod("outputs").invoke(outputDirs) match {
            case outputs: List[?] => outputs.collect { case (_, dir: scala.reflect.io.AbstractFile) => dir }
            case _                => Nil
          }
          (single ++ multiple).map(dir => CompilationOutput.canonicalPath(dir.path)).distinct
        }
        .getOrElse(Nil)

      private def evalBlock(stats: List[Tree], expr: Tree, locals: Map[Symbol, Any], overrides: Overrides): Result =
        stats
          .foldLeft[Either[NonEmptyVector[String], Map[Symbol, Any]]](Right(locals)) {
            case (Left(errors), _)                  => Left(errors)
            case (Right(currentLocals), vd: ValDef) =>
              evalWithLocals(vd.rhs, currentLocals, overrides).map(value => currentLocals + (vd.symbol -> value))
            case (_, stat) =>
              Left(NonEmptyVector.one(s"Cannot semi-evaluate statement: ${showCode(stat)}"))
          }
          .flatMap(finalLocals => evalWithLocals(expr, finalLocals, overrides))

      private def evalApplyWithLocals(tree: Tree, locals: Map[Symbol, Any], overrides: Overrides): Result = {
        val (core, argLists) = flattenApply(tree)
        val allArgTrees = argLists.flatten
        val coreSymbol = core match {
          case TypeApply(fun, _) => fun.symbol
          case _                 => core.symbol
        }
        refusalOf(coreSymbol) match {
          case Some(error) =>
            return definitionRhsOf(coreSymbol) match {
              case Some((params, rhs)) if params.sizeCompare(allArgTrees) == 0 =>
                allArgTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                  followingDefinitionOf(coreSymbol)(evalWithLocals(rhs, locals ++ params.zip(argValues), overrides))
                }
              case _ => Left(NonEmptyVector.one(error))
            }
          case None => ()
        }
        // `&&` and `||` evaluate their right operand only when it decides the result, which guards it (e.g.
        // `s.nonEmpty && s.head == 'a'`).
        (core, allArgTrees) match {
          case (Select(left, op), List(right))
              if (op.decodedName.toString == "&&" || op.decodedName.toString == "||") &&
                left.tpe != null && left.tpe.widen =:= definitions.BooleanTpe =>
            val isOr = op.decodedName.toString == "||"
            return evalWithLocals(left, locals, overrides).flatMap {
              case flag: java.lang.Boolean if flag.booleanValue == isOr => Right(flag)
              case _: java.lang.Boolean                                 => evalWithLocals(right, locals, overrides)
              case other                                                =>
                Left(NonEmptyVector.one(s"The operand of ${op.decodedName} evaluated to a non-Boolean: $other"))
            }
          case _ => ()
        }
        core match {
          case Select(New(tpt), termNames.CONSTRUCTOR) =>
            evalConstructor(tpt.tpe, allArgTrees, locals, overrides)
          case select @ Select(qualifier, name) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              allArgTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(receiver, select.symbol, name.decodedName.toString, argValues)
              }
            }
          case TypeApply(select @ Select(qualifier, name), _) =>
            evalWithLocals(qualifier, locals, overrides).flatMap { receiver =>
              allArgTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(receiver, select.symbol, name.decodedName.toString, argValues)
              }
            }
          case TypeApply(inner, _) =>
            evalWithLocals(inner, locals, overrides).flatMap { func =>
              allArgTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(func, "apply", argValues)
              }
            }
          case _ =>
            evalWithLocals(core, locals, overrides).flatMap { func =>
              allArgTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
                invokeMethod(func, "apply", argValues)
              }
            }
        }
      }

      private def flattenApply(tree: Tree): (Tree, List[List[Tree]]) = tree match {
        case Apply(inner, args) =>
          val (core, argLists) = flattenApply(inner)
          (core, argLists :+ args)
        case TypeApply(inner, _) =>
          flattenApply(inner)
        case other =>
          (other, Nil)
      }

      private def resolveModule(sym: Symbol): Result = {
        val name = sym.fullName
        val candidates = moduleCandidates(name)
        candidates
          .collectFirst { case ModuleSingleton(value) => value }
          .toRight(NonEmptyVector.one(s"Cannot resolve module: $name"))
      }

      private lazy val valueOfSymbol = c.typeOf[scala.ValueOf[Any]].typeSymbol

      /** The value witnessed by a `scala.ValueOf[A]` type, derived from `A`: the constant of a literal singleton type,
        * or the instance of an object singleton type. `None` when `tpe` is not a `ValueOf`, or its argument is neither
        * (so evaluation falls through to the generic handling).
        */
      private def valueOfValue(tpe: c.Type): Option[Any] =
        if (tpe == null || tpe =:= NoType) {
          // $COVERAGE-OFF$ null / NoType do not arise for the typed trees seen in tests
          None
          // $COVERAGE-ON$
        } else {
          val base = tpe.baseType(valueOfSymbol)
          if (base == NoType || base.typeArgs.isEmpty) None
          else
            base.typeArgs.head.dealias match {
              case ConstantType(Constant(value)) => Some(value)
              case arg                           =>
                val termSym = arg.termSymbol
                val moduleSym =
                  if (termSym != NoSymbol && termSym.isModule) termSym
                  else arg.typeSymbol
                if (moduleSym != NoSymbol && (moduleSym.isModule || moduleSym.isModuleClass))
                  resolveModule(moduleSym).toOption
                else {
                  // $COVERAGE-OFF$ a ValueOf argument that is neither a literal constant nor a module is not reachable from tests
                  None
                  // $COVERAGE-ON$
                }
            }
        }

      private object ValueOfExpr {
        def unapply(tree: Tree): Option[Any] = valueOfValue(tree.tpe)
      }

      private def moduleCandidates(fullName: String): Array[String] = {
        val withDollar = if (fullName.endsWith("$")) fullName else fullName + "$"
        val withoutDollar = withDollar.stripSuffix("$")
        Array(withDollar, withoutDollar).flatMap { base =>
          Iterator
            .iterate(base)(_.reverse.replaceFirst("\\.", "\\$").reverse)
            .take(base.count(_ == '.') + 1)
            .toArray
            .reverse
        }.distinct
      }

      private object ModuleSingleton {
        def unapply(className: String): Option[Any] = try
          Option(java.lang.Class.forName(className).getField("MODULE$").get(null))
        catch { case _: Throwable => None }
      }

      private def runtimeClassOf(tpe: c.Type): Option[java.lang.Class[?]] = {
        val dealiased = tpe.dealias.widen
        val name = dealiased.typeSymbol.fullName
        val primitives = Map(
          "scala.Boolean" -> classOf[java.lang.Boolean],
          "scala.Byte" -> classOf[java.lang.Byte],
          "scala.Short" -> classOf[java.lang.Short],
          "scala.Int" -> classOf[java.lang.Integer],
          "scala.Long" -> classOf[java.lang.Long],
          "scala.Float" -> classOf[java.lang.Float],
          "scala.Double" -> classOf[java.lang.Double],
          "scala.Char" -> classOf[java.lang.Character]
        )
        primitives.get(name).orElse {
          moduleCandidates(name)
            .filterNot(_.endsWith("$"))
            .iterator
            .flatMap(n =>
              try Some(java.lang.Class.forName(n))
              catch { case _: Throwable => None }
            )
            .nextOption()
        }
      }

      private def evalConstructor(
          tpe: c.Type,
          argTrees: List[Tree],
          locals: Map[Symbol, Any],
          overrides: Overrides
      ): Result = {
        val className = tpe.typeSymbol.fullName
        val classOpt = moduleCandidates(className)
          .filterNot(_.endsWith("$"))
          .iterator
          .flatMap { name =>
            try Some(java.lang.Class.forName(name))
            catch { case _: Throwable => None }
          }
          .nextOption()
        classOpt match {
          case None        => Left(NonEmptyVector.one(s"Cannot resolve class for constructor: $className"))
          case Some(clazz) =>
            argTrees.map(a => evalWithLocals(a, locals, overrides)).parSequence.flatMap { argValues =>
              findAndInvokeConstructor(clazz, argValues)
            }
        }
      }

      private def invokeGetter(receiver: Any, name: String): Result =
        invokeMethod(receiver, name, Nil)

      private def invokeMethod(receiver: Any, sym: Symbol, name: String, args: List[Any]): Result =
        invokeReflectively(receiver, name, args).getOrElse {
          evalPrimitiveOp(receiver, name, args).left.flatMap { errors =>
            invokeValueClassExtension(receiver, sym, name, args).toRight(errors)
          }
        }

      // `s` and `raw` are compiler intrinsics with no method to call at runtime; Scala 2 rewrites them before a macro
      // sees them, except when the receiver is not a literal `StringContext`.
      private def interpolate(receiver: Any, name: String, args: List[Any]): Option[Result] = (receiver, args) match {
        case (context: StringContext, List(values: scala.collection.Seq[?])) if name == "s" || name == "raw" =>
          val process: String => String = if (name == "s") StringContext.processEscapes else identity
          Some(
            try Right(StringContext.standardInterpolator(process, values, context.parts))
            catch {
              case scala.util.control.NonFatal(e) =>
                Left(NonEmptyVector.one(s"String interpolation '$name' failed: ${messageOf(e)}"))
            }
          )
        case _ => None
      }

      // A value class (e.g. `StringOps` from `augmentString`, `RichInt` from `intWrapper`) is erased to its underlying
      // value, so its methods are not on the receiver's class but are `name$extension(underlying, args...)` methods of
      // its companion module.
      private def invokeValueClassExtension(receiver: Any, sym: Symbol, name: String, args: List[Any]): Option[Any] = {
        val owner = if (sym == null || sym == NoSymbol) NoSymbol else sym.owner
        if (owner == NoSymbol || !owner.isClass || !(owner.asClass.toType <:< c.universe.definitions.AnyValTpe)) None
        else
          moduleCandidates(owner.fullName).iterator
            .collectFirst { case ModuleSingleton(module) => module }
            .flatMap { module =>
              val extensionName = scala.reflect.NameTransformer.encode(name) + "$extension"
              val candidates = ReflectMethodsCache.methodsOf(module.getClass, extensionName)
              findMatchingMethod(candidates, receiver :: args).toOption.flatMap { case (method, preparedArgs) =>
                scala.util.Try(method.invoke(module, preparedArgs.map(_.asInstanceOf[AnyRef])*)).toOption
              }
            }
      }

      private def invokeMethod(receiver: Any, name: String, args: List[Any]): Result =
        invokeReflectively(receiver, name, args).getOrElse(evalPrimitiveOp(receiver, name, args))

      // `None` when the receiver has no matching method.
      private def invokeReflectively(receiver: Any, name: String, args: List[Any]): Option[Result] = {
        if (name == "asInstanceOf" && args.isEmpty) return Some(Right(receiver))
        interpolate(receiver, name, args).orElse {
          val clazz = receiver.getClass
          val encodedName = scala.reflect.NameTransformer.encode(name)
          val candidates = (ReflectMethodsCache.methodsOf(clazz, name) ++
            (if (encodedName != name) ReflectMethodsCache.methodsOf(clazz, encodedName)
             else Nil)).distinct
          findMatchingMethod(candidates, args).toOption.map { case (method, preparedArgs) =>
            try {
              method.setAccessible(true)
              Right(method.invoke(receiver, preparedArgs.map(_.asInstanceOf[AnyRef])*))
            } catch {
              case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
              case e: java.lang.reflect.InvocationTargetException =>
                Left(NonEmptyVector.one(s"Method '$name' threw: ${messageOf(e)}"))
              case e: Throwable =>
                Left(NonEmptyVector.one(s"Method '$name' invocation failed: ${e.getMessage}"))
            }
          }
        }
      }

      private def evalPrimitiveOp(receiver: Any, name: String, args: List[Any]): Result = {
        val decodedName = scala.reflect.NameTransformer.decode(name)
        // In arithmetic a Char is its Int code (`'a' + 1 == 98`, `'a'.toInt == 97`), but Character is not a Number.
        def charAsInt(value: Any): Any = value match {
          case c: java.lang.Character => java.lang.Integer.valueOf(c.charValue.toInt)
          case other                  => other
        }
        val isArithmetic = receiver.isInstanceOf[Number] || receiver.isInstanceOf[java.lang.Character]
        val (operand, operands) = if (isArithmetic) (charAsInt(receiver), args.map(charAsInt)) else (receiver, args)
        (operand, decodedName, operands) match {
          case (a: Number, _, List(b: Number))                       => evalNumericBinaryOp(a, b, decodedName)
          case (a: Number, _, List(b: Number))                       => evalNumericBinaryOp(a, b, decodedName)
          case (a: Number, "unary_-", Nil)                           => evalUnaryMinus(a)
          case (a: Number, "unary_+", Nil)                           => Right(a)
          case (a: Number, "unary_~", Nil)                           => evalUnaryBitwiseNot(a)
          case (a: Number, _, Nil) if decodedName.startsWith("to")   => evalNumericConversion(a, decodedName)
          case (a: java.lang.Boolean, _, List(b: java.lang.Boolean)) =>
            evalBooleanOp(a, b, decodedName)
          case (a: java.lang.Boolean, "unary_!", Nil) => Right(!a)
          case (a: String, "+", List(b))              => Right(a + b)
          case (a: Comparable[?], _, List(b))         => evalComparisonOp(a, b, decodedName)
          case _                                      =>
            Left(
              NonEmptyVector.one(
                s"No method '$decodedName' with ${args.size} parameters found on ${receiver.getClass.getName}"
              )
            )
        }
      }

      private def evalNumericBinaryOp(a: Number, b: Number, op: String): Result =
        (a, b) match {
          case (a: java.lang.Double, b: Number) => evalDoubleBinOp(a.doubleValue, b.doubleValue, op)
          case (a: Number, b: java.lang.Double) => evalDoubleBinOp(a.doubleValue, b.doubleValue, op)
          case (a: java.lang.Float, b: Number)  => evalFloatBinOp(a.floatValue, b.floatValue, op)
          case (a: Number, b: java.lang.Float)  => evalFloatBinOp(a.floatValue, b.floatValue, op)
          case (a: java.lang.Long, b: Number)   => evalLongBinOp(a.longValue, b.longValue, op)
          case (a: Number, b: java.lang.Long)   => evalLongBinOp(a.longValue, b.longValue, op)
          case (a: Number, b: Number)           => evalIntBinOp(a.intValue, b.intValue, op)
        }

      private def evalIntBinOp(a: Int, b: Int, op: String): Result = op match {
        case "+"   => Right(a + b: java.lang.Integer)
        case "-"   => Right(a - b: java.lang.Integer)
        case "*"   => Right(a * b: java.lang.Integer)
        case "/"   => Right(a / b: java.lang.Integer)
        case "%"   => Right(a % b: java.lang.Integer)
        case "&"   => Right(a & b: java.lang.Integer)
        case "|"   => Right(a | b: java.lang.Integer)
        case "^"   => Right(a ^ b: java.lang.Integer)
        case "<<"  => Right(a << b: java.lang.Integer)
        case ">>"  => Right(a >> b: java.lang.Integer)
        case ">>>" => Right(a >>> b: java.lang.Integer)
        case ">"   => Right(a > b: java.lang.Boolean)
        case "<"   => Right(a < b: java.lang.Boolean)
        case ">="  => Right(a >= b: java.lang.Boolean)
        case "<="  => Right(a <= b: java.lang.Boolean)
        case "=="  => Right((a == b): java.lang.Boolean)
        case "!="  => Right((a != b): java.lang.Boolean)
        case _     => Left(NonEmptyVector.one(s"Unsupported Int operation: $op"))
      }

      private def evalLongBinOp(a: Long, b: Long, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Long)
        case "-"  => Right(a - b: java.lang.Long)
        case "*"  => Right(a * b: java.lang.Long)
        case "/"  => Right(a / b: java.lang.Long)
        case "%"  => Right(a % b: java.lang.Long)
        case "&"  => Right(a & b: java.lang.Long)
        case "|"  => Right(a | b: java.lang.Long)
        case "^"  => Right(a ^ b: java.lang.Long)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Long operation: $op"))
      }

      private def evalDoubleBinOp(a: Double, b: Double, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Double)
        case "-"  => Right(a - b: java.lang.Double)
        case "*"  => Right(a * b: java.lang.Double)
        case "/"  => Right(a / b: java.lang.Double)
        case "%"  => Right(a % b: java.lang.Double)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Double operation: $op"))
      }

      private def evalFloatBinOp(a: Float, b: Float, op: String): Result = op match {
        case "+"  => Right(a + b: java.lang.Float)
        case "-"  => Right(a - b: java.lang.Float)
        case "*"  => Right(a * b: java.lang.Float)
        case "/"  => Right(a / b: java.lang.Float)
        case "%"  => Right(a % b: java.lang.Float)
        case ">"  => Right(a > b: java.lang.Boolean)
        case "<"  => Right(a < b: java.lang.Boolean)
        case ">=" => Right(a >= b: java.lang.Boolean)
        case "<=" => Right(a <= b: java.lang.Boolean)
        case "==" => Right((a == b): java.lang.Boolean)
        case "!=" => Right((a != b): java.lang.Boolean)
        case _    => Left(NonEmptyVector.one(s"Unsupported Float operation: $op"))
      }

      private def evalUnaryMinus(a: Number): Result = a match {
        case a: java.lang.Integer => Right(-a.intValue: java.lang.Integer)
        case a: java.lang.Long    => Right(-a.longValue: java.lang.Long)
        case a: java.lang.Double  => Right(-a.doubleValue: java.lang.Double)
        case a: java.lang.Float   => Right(-a.floatValue: java.lang.Float)
        case _                    => Left(NonEmptyVector.one(s"Cannot negate: ${a.getClass.getName}"))
      }

      private def evalUnaryBitwiseNot(a: Number): Result = a match {
        case a: java.lang.Integer => Right(~a.intValue: java.lang.Integer)
        case a: java.lang.Long    => Right(~a.longValue: java.lang.Long)
        case _                    => Left(NonEmptyVector.one(s"Cannot bitwise-not: ${a.getClass.getName}"))
      }

      private def evalNumericConversion(a: Number, name: String): Result = name match {
        case "toInt"    => Right(a.intValue: java.lang.Integer)
        case "toLong"   => Right(a.longValue: java.lang.Long)
        case "toDouble" => Right(a.doubleValue: java.lang.Double)
        case "toFloat"  => Right(a.floatValue: java.lang.Float)
        case "toShort"  => Right(a.shortValue: java.lang.Short)
        case "toByte"   => Right(a.byteValue: java.lang.Byte)
        case "toChar"   => Right(a.intValue.toChar: java.lang.Character)
        case _          => Left(NonEmptyVector.one(s"Unsupported conversion: $name"))
      }

      private def evalBooleanOp(a: Boolean, b: Boolean, op: String): Result = op match {
        case "&&" | "&" => Right(a & b: java.lang.Boolean)
        case "||" | "|" => Right(a | b: java.lang.Boolean)
        case "^"        => Right(a ^ b: java.lang.Boolean)
        case "=="       => Right((a == b): java.lang.Boolean)
        case "!="       => Right((a != b): java.lang.Boolean)
        case _          => Left(NonEmptyVector.one(s"Unsupported Boolean operation: $op"))
      }

      @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
      private def evalComparisonOp(a: Comparable[?], b: Any, op: String): Result =
        try {
          val cmp = a.asInstanceOf[Comparable[Any]].compareTo(b)
          op match {
            case ">"  => Right((cmp > 0): java.lang.Boolean)
            case "<"  => Right((cmp < 0): java.lang.Boolean)
            case ">=" => Right((cmp >= 0): java.lang.Boolean)
            case "<=" => Right((cmp <= 0): java.lang.Boolean)
            case "==" => Right((cmp == 0): java.lang.Boolean)
            case "!=" => Right((cmp != 0): java.lang.Boolean)
            case _    => Left(NonEmptyVector.one(s"Unsupported comparison: $op"))
          }
        } catch {
          case _: ClassCastException =>
            Left(NonEmptyVector.one(s"Cannot compare ${a.getClass.getName} with ${b.getClass.getName}"))
        }

      private def findAndInvokeConstructor(clazz: java.lang.Class[?], args: List[Any]): Result = {
        val ctors = clazz.getConstructors.toList
        findMatchingExecutable(ctors, args, "constructor") match {
          case Right((ctor, preparedArgs)) =>
            try Right(ctor.newInstance(preparedArgs.map(_.asInstanceOf[AnyRef])*))
            catch {
              case e: Throwable if semiEvalErrorsIn(e).isDefined  => Left(semiEvalErrorsIn(e).get)
              case e: java.lang.reflect.InvocationTargetException =>
                Left(NonEmptyVector.one(s"Constructor threw: ${messageOf(e)}"))
              case e: Throwable =>
                Left(NonEmptyVector.one(s"Constructor invocation failed: ${e.getMessage}"))
            }
          case Left(err) => Left(err)
        }
      }

      private def findMatchingMethod(
          candidates: List[java.lang.reflect.Method],
          args: List[Any]
      ): Either[NonEmptyVector[String], (java.lang.reflect.Method, List[Any])] =
        findMatchingExecutable(candidates, args, "method")

      private def findMatchingExecutable[E <: java.lang.reflect.Executable](
          candidates: List[E],
          args: List[Any],
          kind: String
      ): Either[NonEmptyVector[String], (E, List[Any])] = {
        val byArity = withoutBridges(candidates.filter(_.getParameterCount == args.size))
        val exactMatch =
          if (byArity.isEmpty) None
          else if (byArity.sizeIs == 1 && !isUnpackedVararg(byArity.head, args)) Some((byArity.head, args))
          else {
            val matching = byArity.filter { exec =>
              val paramTypes = exec.getParameterTypes
              args.zip(paramTypes).forall { case (arg, paramType) =>
                arg == null || boxedType(paramType).isAssignableFrom(arg.getClass)
              }
            }
            matching match {
              case single :: Nil => Some((single, args))
              case Nil           => None
              case multiple      => Some((multiple.minBy(_.getParameterTypes.count(_ == classOf[Object])), args))
            }
          }
        exactMatch match {
          case Some(result) => Right(result)
          case None         =>
            tryVarargs(candidates, args, kind)
        }
      }

      // A bridge only forwards to the method it bridges (e.g. a case class companion's `apply(Object)` for
      // `apply(Seq)`), but its erased `Object` parameters accept arguments the real method would reject.
      private def withoutBridges[E <: java.lang.reflect.Executable](candidates: List[E]): List[E] = {
        val nonBridges = candidates.filterNot {
          case method: java.lang.reflect.Method => method.isBridge
          case _                                => false
        }
        if (nonBridges.isEmpty) candidates else nonBridges
      }

      // A Scala vararg parameter erases to a single `Seq` parameter, so `List(x)` has as many arguments as `List.apply`
      // has parameters - but `x` itself still has to be packed into the `Seq`.
      private def isUnpackedVararg(exec: java.lang.reflect.Executable, args: List[Any]): Boolean =
        args.lastOption.exists { last =>
          val lastParam = exec.getParameterTypes.last
          isVarargParameter(lastParam) && last != null && !lastParam.isAssignableFrom(last.getClass)
        }

      private def isVarargParameter(param: java.lang.Class[?]): Boolean =
        param.isAssignableFrom(classOf[scala.collection.immutable.Seq[?]]) ||
          classOf[scala.collection.Seq[?]].isAssignableFrom(param) ||
          param.isArray

      private def tryVarargs[E <: java.lang.reflect.Executable](
          candidates: List[E],
          args: List[Any],
          kind: String
      ): Either[NonEmptyVector[String], (E, List[Any])] = {
        val varargsCandidates = candidates.filter { exec =>
          val params = exec.getParameterTypes
          params.nonEmpty && args.size >= params.length - 1 && isVarargParameter(params.last)
        }
        varargsCandidates match {
          case exec :: _ =>
            val params = exec.getParameterTypes
            val normalCount = params.length - 1
            val (normalArgs, varargArgs) = args.splitAt(normalCount)
            val wrappedArgs =
              if (params.last.isArray)
                normalArgs :+ varargArgs.toArray
              else
                normalArgs :+ varargArgs
            Right((exec, wrappedArgs))
          case Nil =>
            Left(
              NonEmptyVector.one(
                s"No $kind with ${args.size} parameters found among ${candidates.size} candidates"
              )
            )
        }
      }

      private def boxedType(clazz: java.lang.Class[?]): java.lang.Class[?] = clazz match {
        case c if c == java.lang.Boolean.TYPE   => classOf[java.lang.Boolean]
        case c if c == java.lang.Byte.TYPE      => classOf[java.lang.Byte]
        case c if c == java.lang.Short.TYPE     => classOf[java.lang.Short]
        case c if c == java.lang.Integer.TYPE   => classOf[java.lang.Integer]
        case c if c == java.lang.Long.TYPE      => classOf[java.lang.Long]
        case c if c == java.lang.Float.TYPE     => classOf[java.lang.Float]
        case c if c == java.lang.Double.TYPE    => classOf[java.lang.Double]
        case c if c == java.lang.Character.TYPE => classOf[java.lang.Character]
        case other                              => other
      }
    }

    override def semiQuote[A: Type](
        value: A,
        overrides: UntypedType => Existential[QuoteOverride]
    ): Either[String, Expr[A]] =
      semiQuoteInternal(value, overrides)

    override lazy val NullExprCodec: ExprCodec[Null] = {
      implicit val liftable: Liftable[Null] = Liftable[Null](_ => q"null")
      implicit val unliftable: Unliftable[Null] = Unliftable[Null] { case _ => null }
      ExprCodec.withTypeCodec[Null]
    }
    override lazy val UnitExprCodec: ExprCodec[Unit] = ExprCodec.withTypeCodec[Unit]
    override lazy val BooleanExprCodec: ExprCodec[Boolean] = ExprCodec.withTypeCodec[Boolean]
    override lazy val ByteExprCodec: ExprCodec[Byte] = ExprCodec.withTypeCodec[Byte]
    override lazy val ShortExprCodec: ExprCodec[Short] = ExprCodec.withTypeCodec[Short]
    override lazy val IntExprCodec: ExprCodec[Int] = ExprCodec.withTypeCodec[Int]
    override lazy val LongExprCodec: ExprCodec[Long] = ExprCodec.withTypeCodec[Long]
    override lazy val FloatExprCodec: ExprCodec[Float] = ExprCodec.withTypeCodec[Float]
    override lazy val DoubleExprCodec: ExprCodec[Double] = ExprCodec.withTypeCodec[Double]
    override lazy val CharExprCodec: ExprCodec[Char] = ExprCodec.withTypeCodec[Char]
    override lazy val StringExprCodec: ExprCodec[String] = ExprCodec.withTypeCodec[String]

    // TODO: the ExprCodecs below are of PoC quality. Each should have unit tests keeping Scala 2 and Scala 3 in sync
    // (which would require adding missing implementations to both sides, and expanding the built-in Liftable and
    // Unliftable with more cases).

    override def ClassExprCodec[A: Type]: ExprCodec[java.lang.Class[A]] = {
      implicit val liftable: Liftable[java.lang.Class[A]] = Liftable[java.lang.Class[A]] { _ =>
        // Emit a real class LITERAL (`Literal(Constant(tpe))`, which scalac renders as `classOf[fqcn]`) rather than a
        // `classOf[${Type[A]}]` quasiquote: the type splice produced a path-dependent reference into the provider's
        // `parse` method that did not survive a downstream `c.untypecheck` + re-typecheck.
        Literal(Constant(UntypedType.fromTyped[A]))
      }
      implicit val unliftable: Unliftable[java.lang.Class[A]] = new Unliftable[java.lang.Class[A]] {
        def unapply(tree: Tree): Option[java.lang.Class[A]] = Type[A].getRuntimeClass
      }
      ExprCodec.make[java.lang.Class[A]]
    }
    override def ClassTagExprCodec[A: Type]: ExprCodec[scala.reflect.ClassTag[A]] = {
      implicit val liftable: Liftable[scala.reflect.ClassTag[A]] = Liftable[scala.reflect.ClassTag[A]] { _ =>
        q"scala.reflect.classTag[${Type[A]}]"
      }
      implicit val unliftable: Unliftable[scala.reflect.ClassTag[A]] = new Unliftable[scala.reflect.ClassTag[A]] {
        def unapply(tree: Tree): Option[scala.reflect.ClassTag[A]] =
          Type[A].getRuntimeClass.map(scala.reflect.ClassTag(_))
      }
      ExprCodec.make[scala.reflect.ClassTag[A]]
    }

    override lazy val BigIntExprCodec: ExprCodec[BigInt] = {
      implicit val liftable: Liftable[BigInt] = Liftable[BigInt] { value =>
        q"scala.math.BigInt(${value.toString})"
      }
      implicit val unliftable: Unliftable[BigInt] = new Unliftable[BigInt] {
        private def fromArg(arg: Tree): Option[BigInt] = arg match {
          case Literal(Constant(s: String)) => Some(BigInt(s))
          case Literal(Constant(i: Int))    => Some(BigInt(i))
          case Literal(Constant(l: Long))   => Some(BigInt(l))
          case _                            => None
        }
        def unapply(tree: Tree): Option[BigInt] = tree match {
          case q"scala.math.BigInt.apply($arg)"      => fromArg(arg)
          case q"scala.math.BigInt($arg)"            => fromArg(arg)
          case q"scala.`package`.BigInt.apply($arg)" => fromArg(arg)
          case q"scala.`package`.BigInt($arg)"       => fromArg(arg)
          case q"scala.BigInt.apply($arg)"           => fromArg(arg)
          case q"scala.BigInt($arg)"                 => fromArg(arg)
          case q"BigInt.apply($arg)"                 => fromArg(arg)
          case q"BigInt($arg)"                       => fromArg(arg)
          case _                                     => None
        }
      }
      ExprCodec.make[BigInt]
    }

    override lazy val BigDecimalExprCodec: ExprCodec[BigDecimal] = {
      implicit val liftable: Liftable[BigDecimal] = Liftable[BigDecimal] { value =>
        q"scala.math.BigDecimal(${value.toString})"
      }
      implicit val unliftable: Unliftable[BigDecimal] = new Unliftable[BigDecimal] {
        private def fromArg(arg: Tree): Option[BigDecimal] = arg match {
          case Literal(Constant(s: String)) => Some(BigDecimal(s))
          case Literal(Constant(i: Int))    => Some(BigDecimal(i))
          case Literal(Constant(l: Long))   => Some(BigDecimal(l))
          case Literal(Constant(d: Double)) => Some(BigDecimal(d))
          case _                            => None
        }
        def unapply(tree: Tree): Option[BigDecimal] = tree match {
          case q"scala.math.BigDecimal.apply($arg)"      => fromArg(arg)
          case q"scala.math.BigDecimal($arg)"            => fromArg(arg)
          case q"scala.`package`.BigDecimal.apply($arg)" => fromArg(arg)
          case q"scala.`package`.BigDecimal($arg)"       => fromArg(arg)
          case q"scala.BigDecimal.apply($arg)"           => fromArg(arg)
          case q"scala.BigDecimal($arg)"                 => fromArg(arg)
          case q"BigDecimal.apply($arg)"                 => fromArg(arg)
          case q"BigDecimal($arg)"                       => fromArg(arg)
          case _                                         => None
        }
      }
      ExprCodec.make[BigDecimal]
    }

    override lazy val StringContextExprCodec: ExprCodec[StringContext] = {
      implicit val liftable: Liftable[StringContext] = Liftable[StringContext] { value =>
        q"scala.StringContext(..${value.parts.toList.map(s => q"$s")})"
      }
      implicit val unliftable: Unliftable[StringContext] = new Unliftable[StringContext] {
        def unapply(tree: Tree): Option[StringContext] = tree match {
          case q"scala.StringContext.apply(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case q"scala.StringContext(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case q"new scala.StringContext(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case q"StringContext.apply(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case q"StringContext(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case q"new StringContext(..$parts)" =>
            val strings = parts.collect { case Literal(Constant(s: String)) => s }
            if (strings.size == parts.size) Some(StringContext(strings*)) else None
          case _ => None
        }
      }
      ExprCodec.make[StringContext]
    }

    // In the code below we cannot just `import platformSpecific.implicits.given`, because Expr.make[Coll[A]] would use
    // implicit ExprCodec[Coll[A]] from the companion object, which would create a circular dependency. Instead, we
    // want to extract the implicit ToExpr[A] and FromExpr[A] from the ExprCodec[A], and then use it in the code below.

    override def ArrayExprCodec[A: ExprCodec: Type]: ExprCodec[Array[A]] = {
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[Array[A]] = new Unliftable[Array[A]] {
        private def extractElems(elems: List[Tree]): Option[Array[A]] = {
          val decoded = elems.collect { case unliftableA(a) => a }
          if (decoded.size == elems.size) {
            val ct = Type[A].getRuntimeClass
              .map(c => scala.reflect.ClassTag[A](c.asInstanceOf[java.lang.Class[A]]))
              .getOrElse(scala.reflect.ClassTag[A](classOf[AnyRef].asInstanceOf[java.lang.Class[A]]))
            Some(decoded.toArray(ct))
          } else None
        }
        def unapply(tree: Tree): Option[Array[A]] = tree match {
          case q"scala.Array.apply(..$elems)" => extractElems(elems)
          case q"scala.Array(..$elems)"       => extractElems(elems)
          case q"Array.apply(..$elems)"       => extractElems(elems)
          case q"Array(..$elems)"             => extractElems(elems)
          case _                              => None
        }
      }
      ExprCodec.make[Array[A]]
    }
    override def SeqExprCodec[A: ExprCodec: Type]: ExprCodec[Seq[A]] = {
      val listCodec = ListExprCodec[A]
      val vectorCodec = VectorExprCodec[A]
      implicit val liftable: Liftable[Seq[A]] = Liftable[Seq[A]] { seq =>
        q"scala.collection.immutable.Seq(..${seq.map(ExprCodec[A].toExpr)})"
      }
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[Seq[A]] = new Unliftable[Seq[A]] {
        private def extractElems(elems: List[Tree]): Option[Seq[A]] = {
          val decoded = elems.collect { case unliftableA(a) => a }
          if (decoded.size == elems.size) Some(decoded) else None
        }
        def unapply(tree: Tree): Option[Seq[A]] = tree match {
          case q"scala.collection.immutable.Seq.apply(..$elems)" => extractElems(elems)
          case q"scala.collection.immutable.Seq(..$elems)"       => extractElems(elems)
          case q"Seq.apply(..$elems)"                            => extractElems(elems)
          case q"Seq(..$elems)"                                  => extractElems(elems)
          // a `Seq` value may have been built as `List(...)` or `Vector(...)`
          case _ =>
            listCodec
              .fromExpr(c.Expr[List[A]](tree))
              .map(_.toSeq)
              .orElse(vectorCodec.fromExpr(c.Expr[Vector[A]](tree)).map(_.toSeq))
        }
      }
      ExprCodec.make[Seq[A]]
    }
    override def ListExprCodec[A: ExprCodec: Type]: ExprCodec[List[A]] = {
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[List[A]] = new Unliftable[List[A]] {
        private def extractElems(elems: List[Tree]): Option[List[A]] = {
          val decoded = elems.collect { case unliftableA(a) => a }
          if (decoded.size == elems.size) Some(decoded) else None
        }
        def unapply(tree: Tree): Option[List[A]] = tree match {
          case q"scala.collection.immutable.List.apply(..$elems)" => extractElems(elems)
          case q"scala.collection.immutable.List(..$elems)"       => extractElems(elems)
          case q"List.apply(..$elems)"                            => extractElems(elems)
          case q"List(..$elems)"                                  => extractElems(elems)
          case q"scala.collection.immutable.Nil"                  => Some(Nil)
          case q"Nil"                                             => Some(Nil)
          case _                                                  => None
        }
      }
      ExprCodec.make[List[A]]
    }
    override lazy val NilExprCodec: ExprCodec[Nil.type] = {
      implicit val unliftable: Unliftable[Nil.type] = new Unliftable[Nil.type] {
        def unapply(tree: Tree): Option[Nil.type] = tree match {
          case q"scala.collection.immutable.Nil"          => Some(Nil)
          case q"Nil"                                     => Some(Nil)
          case q"scala.collection.immutable.List()"       => Some(Nil)
          case q"scala.collection.immutable.List.apply()" => Some(Nil)
          case q"List()"                                  => Some(Nil)
          case q"List.apply()"                            => Some(Nil)
          case _                                          => None
        }
      }
      ExprCodec.make[Nil.type]
    }
    override def VectorExprCodec[A: ExprCodec: Type]: ExprCodec[Vector[A]] = {
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[Vector[A]] = new Unliftable[Vector[A]] {
        private def extractElems(elems: List[Tree]): Option[Vector[A]] = {
          val decoded = elems.collect { case unliftableA(a) => a }
          if (decoded.size == elems.size) Some(decoded.toVector) else None
        }
        def unapply(tree: Tree): Option[Vector[A]] = tree match {
          case q"scala.collection.immutable.Vector.apply(..$elems)" => extractElems(elems)
          case q"scala.collection.immutable.Vector(..$elems)"       => extractElems(elems)
          case q"Vector.apply(..$elems)"                            => extractElems(elems)
          case q"Vector(..$elems)"                                  => extractElems(elems)
          case _                                                    => None
        }
      }
      ExprCodec.make[Vector[A]]
    }
    override def MapExprCodec[K: ExprCodec: Type, V: ExprCodec: Type]: ExprCodec[Map[K, V]] = {
      implicit val liftableK: Liftable[K] = platformSpecific.implicits.ExprCodecLiftable[K]
      implicit val liftableV: Liftable[V] = platformSpecific.implicits.ExprCodecLiftable[V]
      implicit val unliftableK: Unliftable[K] = platformSpecific.implicits.ExprCodecUnliftable[K]
      implicit val unliftableV: Unliftable[V] = platformSpecific.implicits.ExprCodecUnliftable[V]
      implicit val unliftable: Unliftable[Map[K, V]] = new Unliftable[Map[K, V]] {
        private def extractPair(tree: Tree): Option[(K, V)] = tree match {
          case q"scala.Tuple2.apply($k, $v)" =>
            for (kv <- unliftableK.unapply(k); vv <- unliftableV.unapply(v)) yield (kv, vv)
          case q"scala.Tuple2($k, $v)" =>
            for (kv <- unliftableK.unapply(k); vv <- unliftableV.unapply(v)) yield (kv, vv)
          case q"scala.Predef.ArrowAssoc($k).->($v)" =>
            for (kv <- unliftableK.unapply(k); vv <- unliftableV.unapply(v)) yield (kv, vv)
          case q"($k, $v)" => for (kv <- unliftableK.unapply(k); vv <- unliftableV.unapply(v)) yield (kv, vv)
          case _           => None
        }
        private def extractPairs(elems: List[Tree]): Option[Map[K, V]] = {
          val decoded = elems.flatMap(extractPair)
          if (decoded.size == elems.size) Some(Map.from(decoded)) else None
        }
        def unapply(tree: Tree): Option[Map[K, V]] = tree match {
          case q"scala.collection.immutable.Map.apply(..$elems)" => extractPairs(elems)
          case q"scala.collection.immutable.Map(..$elems)"       => extractPairs(elems)
          case q"scala.Predef.Map.apply(..$elems)"               => extractPairs(elems)
          case q"scala.Predef.Map(..$elems)"                     => extractPairs(elems)
          case q"Map.apply(..$elems)"                            => extractPairs(elems)
          case q"Map(..$elems)"                                  => extractPairs(elems)
          case _                                                 => None
        }
      }
      ExprCodec.make[Map[K, V]]
    }
    override def SetExprCodec[A: ExprCodec: Type]: ExprCodec[Set[A]] = {
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[Set[A]] = new Unliftable[Set[A]] {
        private def extractElems(elems: List[Tree]): Option[Set[A]] = {
          val decoded = elems.collect { case unliftableA(a) => a }
          if (decoded.size == elems.size) Some(decoded.toSet) else None
        }
        def unapply(tree: Tree): Option[Set[A]] = tree match {
          case q"scala.collection.immutable.Set.apply(..$elems)" => extractElems(elems)
          case q"scala.collection.immutable.Set(..$elems)"       => extractElems(elems)
          case q"scala.Predef.Set.apply(..$elems)"               => extractElems(elems)
          case q"scala.Predef.Set(..$elems)"                     => extractElems(elems)
          case q"Set.apply(..$elems)"                            => extractElems(elems)
          case q"Set(..$elems)"                                  => extractElems(elems)
          case _                                                 => None
        }
      }
      ExprCodec.make[Set[A]]
    }
    override def OptionExprCodec[A: ExprCodec: Type]: ExprCodec[Option[A]] = {
      val someCodec = SomeExprCodec[A]
      val noneCodec = NoneExprCodec
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftable: Unliftable[Option[A]] = new Unliftable[Option[A]] {
        def unapply(tree: Tree): Option[Option[A]] =
          someCodec
            .fromExpr(c.Expr[Some[A]](tree))
            .map(x => x: Option[A])
            .orElse(noneCodec.fromExpr(c.Expr[None.type](tree)).map(_ => None))
      }
      ExprCodec.make[Option[A]]
    }
    override def SomeExprCodec[A: ExprCodec: Type]: ExprCodec[Some[A]] = {
      implicit val liftable: Liftable[A] = platformSpecific.implicits.ExprCodecLiftable[A]
      implicit val unliftableA: Unliftable[A] = platformSpecific.implicits.ExprCodecUnliftable[A]
      implicit val unliftable: Unliftable[Some[A]] = new Unliftable[Some[A]] {
        def unapply(tree: Tree): Option[Some[A]] = tree match {
          case q"scala.Some.apply($elem)" => unliftableA.unapply(elem).map(Some(_))
          case q"scala.Some($elem)"       => unliftableA.unapply(elem).map(Some(_))
          case q"Some.apply($elem)"       => unliftableA.unapply(elem).map(Some(_))
          case q"Some($elem)"             => unliftableA.unapply(elem).map(Some(_))
          case q"new scala.Some($elem)"   => unliftableA.unapply(elem).map(Some(_))
          case _                          => None
        }
      }
      ExprCodec.make[Some[A]]
    }
    override lazy val NoneExprCodec: ExprCodec[None.type] = {
      implicit val unliftable: Unliftable[None.type] = new Unliftable[None.type] {
        def unapply(tree: Tree): Option[None.type] = tree match {
          case q"scala.None" => Some(None)
          case q"None"       => Some(None)
          case _             => None
        }
      }
      ExprCodec.make[None.type]
    }
    override def EitherExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Either[L, R]] = {
      val leftCodec = LeftExprCodec[L, R]
      val rightCodec = RightExprCodec[L, R]
      implicit val liftableL: Liftable[L] = platformSpecific.implicits.ExprCodecLiftable[L]
      implicit val liftableR: Liftable[R] = platformSpecific.implicits.ExprCodecLiftable[R]
      implicit val unliftable: Unliftable[Either[L, R]] = new Unliftable[Either[L, R]] {
        def unapply(tree: Tree): Option[Either[L, R]] =
          leftCodec
            .fromExpr(c.Expr[Left[L, R]](tree))
            .map(x => x: Either[L, R])
            .orElse(rightCodec.fromExpr(c.Expr[Right[L, R]](tree)).map(x => x: Either[L, R]))
      }
      ExprCodec.make[Either[L, R]]
    }
    override def LeftExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Left[L, R]] = {
      implicit val liftableL: Liftable[L] = platformSpecific.implicits.ExprCodecLiftable[L]
      implicit val unliftableL: Unliftable[L] = platformSpecific.implicits.ExprCodecUnliftable[L]
      implicit val unliftable: Unliftable[Left[L, R]] = new Unliftable[Left[L, R]] {
        def unapply(tree: Tree): Option[Left[L, R]] = tree match {
          case q"scala.util.Left.apply($elem)" => unliftableL.unapply(elem).map(Left(_))
          case q"scala.util.Left($elem)"       => unliftableL.unapply(elem).map(Left(_))
          case q"Left.apply($elem)"            => unliftableL.unapply(elem).map(Left(_))
          case q"Left($elem)"                  => unliftableL.unapply(elem).map(Left(_))
          case q"new scala.util.Left($elem)"   => unliftableL.unapply(elem).map(Left(_))
          case _                               => None
        }
      }
      ExprCodec.make[Left[L, R]]
    }
    override def RightExprCodec[L: ExprCodec: Type, R: ExprCodec: Type]: ExprCodec[Right[L, R]] = {
      implicit val liftableR: Liftable[R] = platformSpecific.implicits.ExprCodecLiftable[R]
      implicit val unliftableR: Unliftable[R] = platformSpecific.implicits.ExprCodecUnliftable[R]
      implicit val unliftable: Unliftable[Right[L, R]] = new Unliftable[Right[L, R]] {
        def unapply(tree: Tree): Option[Right[L, R]] = tree match {
          case q"scala.util.Right.apply($elem)" => unliftableR.unapply(elem).map(Right(_))
          case q"scala.util.Right($elem)"       => unliftableR.unapply(elem).map(Right(_))
          case q"Right.apply($elem)"            => unliftableR.unapply(elem).map(Right(_))
          case q"Right($elem)"                  => unliftableR.unapply(elem).map(Right(_))
          case q"new scala.util.Right($elem)"   => unliftableR.unapply(elem).map(Right(_))
          case _                                => None
        }
      }
      ExprCodec.make[Right[L, R]]
    }

    override lazy val LanguageVersionExprCodec: ExprCodec[LanguageVersion] = {
      implicit val liftable: Liftable[LanguageVersion] = Liftable[LanguageVersion] {
        case LanguageVersion.Scala2_13 =>
          q"_root_.hearth.LanguageVersion.Scala2_13: _root_.hearth.LanguageVersion"
        case LanguageVersion.Scala3 =>
          q"_root_.hearth.LanguageVersion.Scala3: _root_.hearth.LanguageVersion"
      }
      implicit val unliftable: Unliftable[LanguageVersion] = new Unliftable[LanguageVersion] {
        def unapply(tree: Tree): Option[LanguageVersion] = {
          val inner = tree match { case Typed(e, _) => e; case e => e }
          inner match {
            case q"_root_.hearth.LanguageVersion.Scala2_13" => Some(LanguageVersion.Scala2_13)
            case q"hearth.LanguageVersion.Scala2_13"        => Some(LanguageVersion.Scala2_13)
            case q"LanguageVersion.Scala2_13"               => Some(LanguageVersion.Scala2_13)
            case q"_root_.hearth.LanguageVersion.Scala3"    => Some(LanguageVersion.Scala3)
            case q"hearth.LanguageVersion.Scala3"           => Some(LanguageVersion.Scala3)
            case q"LanguageVersion.Scala3"                  => Some(LanguageVersion.Scala3)
            case _                                          => None
          }
        }
      }
      ExprCodec.make[LanguageVersion]
    }

    override lazy val PlatformExprCodec: ExprCodec[Platform] = {
      implicit val liftable: Liftable[Platform] = Liftable[Platform] {
        case Platform.Jvm    => q"_root_.hearth.Platform.Jvm: _root_.hearth.Platform"
        case Platform.Js     => q"_root_.hearth.Platform.Js: _root_.hearth.Platform"
        case Platform.Native => q"_root_.hearth.Platform.Native: _root_.hearth.Platform"
      }
      implicit val unliftable: Unliftable[Platform] = new Unliftable[Platform] {
        def unapply(tree: Tree): Option[Platform] = {
          val inner = tree match { case Typed(e, _) => e; case e => e }
          inner match {
            case q"_root_.hearth.Platform.Jvm"    => Some(Platform.Jvm)
            case q"hearth.Platform.Jvm"           => Some(Platform.Jvm)
            case q"Platform.Jvm"                  => Some(Platform.Jvm)
            case q"_root_.hearth.Platform.Js"     => Some(Platform.Js)
            case q"hearth.Platform.Js"            => Some(Platform.Js)
            case q"Platform.Js"                   => Some(Platform.Js)
            case q"_root_.hearth.Platform.Native" => Some(Platform.Native)
            case q"hearth.Platform.Native"        => Some(Platform.Native)
            case q"Platform.Native"               => Some(Platform.Native)
            case _                                => None
          }
        }
      }
      ExprCodec.make[Platform]
    }

    override lazy val JDKVersionExprCodec: ExprCodec[JDKVersion] = {
      implicit val liftable: Liftable[JDKVersion] = Liftable[JDKVersion] { v =>
        q"new _root_.hearth.JDKVersion(${v.major}, ${v.minor})"
      }
      implicit val unliftable: Unliftable[JDKVersion] = new Unliftable[JDKVersion] {
        private def extract(major: Tree, minor: Tree): Option[JDKVersion] =
          (major, minor) match {
            case (Literal(Constant(ma: Int)), Literal(Constant(mi: Int))) => Some(JDKVersion(ma, mi))
            case _                                                        => None
          }
        def unapply(tree: Tree): Option[JDKVersion] = tree match {
          case q"new _root_.hearth.JDKVersion($ma, $mi)"   => extract(ma, mi)
          case q"_root_.hearth.JDKVersion.apply($ma, $mi)" => extract(ma, mi)
          case q"_root_.hearth.JDKVersion($ma, $mi)"       => extract(ma, mi)
          case q"new hearth.JDKVersion($ma, $mi)"          => extract(ma, mi)
          case q"hearth.JDKVersion.apply($ma, $mi)"        => extract(ma, mi)
          case q"hearth.JDKVersion($ma, $mi)"              => extract(ma, mi)
          case q"new JDKVersion($ma, $mi)"                 => extract(ma, mi)
          case q"JDKVersion.apply($ma, $mi)"               => extract(ma, mi)
          case q"JDKVersion($ma, $mi)"                     => extract(ma, mi)
          case _                                           => None
        }
      }
      ExprCodec.make[JDKVersion]
    }

    override lazy val ScalaVersionExprCodec: ExprCodec[ScalaVersion] = {
      implicit val liftable: Liftable[ScalaVersion] = Liftable[ScalaVersion] { v =>
        q"new _root_.hearth.ScalaVersion(${v.major}, ${v.minor}, ${v.patch})"
      }
      implicit val unliftable: Unliftable[ScalaVersion] = new Unliftable[ScalaVersion] {
        private def extract(major: Tree, minor: Tree, patch: Tree): Option[ScalaVersion] =
          (major, minor, patch) match {
            case (Literal(Constant(ma: Int)), Literal(Constant(mi: Int)), Literal(Constant(pa: Int))) =>
              Some(ScalaVersion(ma, mi, pa))
            case _ => None
          }
        def unapply(tree: Tree): Option[ScalaVersion] = tree match {
          case q"new _root_.hearth.ScalaVersion($ma, $mi, $pa)"   => extract(ma, mi, pa)
          case q"_root_.hearth.ScalaVersion.apply($ma, $mi, $pa)" => extract(ma, mi, pa)
          case q"_root_.hearth.ScalaVersion($ma, $mi, $pa)"       => extract(ma, mi, pa)
          case q"new hearth.ScalaVersion($ma, $mi, $pa)"          => extract(ma, mi, pa)
          case q"hearth.ScalaVersion.apply($ma, $mi, $pa)"        => extract(ma, mi, pa)
          case q"hearth.ScalaVersion($ma, $mi, $pa)"              => extract(ma, mi, pa)
          case q"new ScalaVersion($ma, $mi, $pa)"                 => extract(ma, mi, pa)
          case q"ScalaVersion.apply($ma, $mi, $pa)"               => extract(ma, mi, pa)
          case q"ScalaVersion($ma, $mi, $pa)"                     => extract(ma, mi, pa)
          case _                                                  => None
        }
      }
      ExprCodec.make[ScalaVersion]
    }

    override lazy val HearthVersionExprCodec: ExprCodec[HearthVersion] = {
      implicit val liftableLV: Liftable[LanguageVersion] = platformSpecific.implicits.ExprCodecLiftable[LanguageVersion]
      implicit val liftableP: Liftable[Platform] = platformSpecific.implicits.ExprCodecLiftable[Platform]
      implicit val liftable: Liftable[HearthVersion] = Liftable[HearthVersion] { v =>
        q"new _root_.hearth.HearthVersion(${v.version}, ${liftableLV(v.languageVersion)}, ${liftableP(v.platform)})"
      }
      implicit val unliftableLV: Unliftable[LanguageVersion] =
        platformSpecific.implicits.ExprCodecUnliftable[LanguageVersion]
      implicit val unliftableP: Unliftable[Platform] = platformSpecific.implicits.ExprCodecUnliftable[Platform]
      implicit val unliftable: Unliftable[HearthVersion] = new Unliftable[HearthVersion] {
        private def extract(version: Tree, lang: Tree, plat: Tree): Option[HearthVersion] =
          for {
            v <- implicitly[Unliftable[String]].unapply(version)
            l <- unliftableLV.unapply(lang)
            p <- unliftableP.unapply(plat)
          } yield HearthVersion(v, l, p)
        def unapply(tree: Tree): Option[HearthVersion] = tree match {
          case q"new _root_.hearth.HearthVersion($v, $l, $p)"   => extract(v, l, p)
          case q"_root_.hearth.HearthVersion.apply($v, $l, $p)" => extract(v, l, p)
          case q"_root_.hearth.HearthVersion($v, $l, $p)"       => extract(v, l, p)
          case q"new hearth.HearthVersion($v, $l, $p)"          => extract(v, l, p)
          case q"hearth.HearthVersion.apply($v, $l, $p)"        => extract(v, l, p)
          case q"hearth.HearthVersion($v, $l, $p)"              => extract(v, l, p)
          case q"new HearthVersion($v, $l, $p)"                 => extract(v, l, p)
          case q"HearthVersion.apply($v, $l, $p)"               => extract(v, l, p)
          case q"HearthVersion($v, $l, $p)"                     => extract(v, l, p)
          case _                                                => None
        }
      }
      ExprCodec.make[HearthVersion]
    }

  }

  final override type VarArgs[A] = Seq[Expr[A]]

  object VarArgs extends VarArgsModule {
    override def toIterable[A](args: VarArgs[A]): Iterable[Expr[A]] = args
    override def toIterableOption[A](args: VarArgs[A]): Option[Iterable[Expr[A]]] = args match {
      // a splat arrives as a single `xs: _*` argument
      case Seq(single) if isSplat(single.tree) => None
      case _                                   => Some(args)
    }
    private def isSplat(tree: c.Tree): Boolean = {
      import c.universe.*
      tree match {
        case Typed(_, Ident(typeNames.WILDCARD_STAR)) => true
        case _                                        => false
      }
    }
    override def from[A: Type](iterable: Iterable[Expr[A]]): Expr[Seq[A]] =
      c.Expr[Seq[A]](q"_root_.scala.collection.immutable.Seq(..${iterable.map(_.tree).toSeq})")
    override def toSeqExpr[A: Type](args: VarArgs[A]): Expr[Seq[A]] = {
      import c.universe.*
      args match {
        case Seq(single) if isSplat(single.tree) =>
          val Typed(sequence, _) = single.tree: @unchecked
          c.Expr[Seq[A]](sequence)
        case _ => from(args)
      }
    }
  }

  import Expr.platformSpecific.*

  sealed trait MatchCase[A] extends Product with Serializable

  object MatchCase extends MatchCaseModule {

    final private case class TypeMatch[A](name: TermName, expr: Expr_??, result: A) extends MatchCase[A]
    final private case class EqValue[A](name: TermName, matchedExpr: Expr_??, valueExpr: Expr_??, result: A)
        extends MatchCase[A]
    final private case class AnyOf[A](name: TermName, patterns: List[Tree], expr: Expr_??, result: A)
        extends MatchCase[A]

    private def resultOf[A](matchCase: MatchCase[A]): A = matchCase match {
      case TypeMatch(_, _, result)  => result
      case EqValue(_, _, _, result) => result
      case AnyOf(_, _, _, result)   => result
    }

    private def withResult[A](matchCase: MatchCase[?], result: A): MatchCase[A] = matchCase match {
      case TypeMatch(name, expr, _)                 => TypeMatch(name, expr, result)
      case EqValue(name, matchedExpr, valueExpr, _) => EqValue(name, matchedExpr, valueExpr, result)
      case AnyOf(name, patterns, expr, _)           => AnyOf(name, patterns, expr, result)
    }

    /** The pattern matching only the value, or `None` if the value is not stable and has to be compared in a guard. */
    private def valuePattern(valueTree: Tree): Option[Tree] = valueTree match {
      case Literal(_)                                                 => Some(valueTree)
      case _ if valueTree.symbol != null && valueTree.symbol.isModule => Some(valueTree)
      // $COVERAGE-OFF$ optimization for stable val references (rare in practice, singletonOf produces modules)
      case _
          if valueTree.symbol != null && valueTree.symbol.isStatic &&
            valueTree.symbol.isTerm && valueTree.symbol.asTerm.isStable =>
        Some(valueTree)
      // $COVERAGE-ON$
      case _ => None
    }

    override def typeMatch[A: Type](freshName: FreshName): MatchCase[Expr[A]] = {
      val name = freshTerm[A](freshName, null)
      val expr: Expr[A] = c.Expr[A](q"$name")
      TypeMatch(name, expr.as_??, expr)
    }

    override def eqValue[A: Type](expr: Expr[A], freshName: FreshName): MatchCase[Expr[A]] = {
      val name = freshTerm[A](freshName, expr)
      val binder: Expr[A] = c.Expr[A](q"$name")
      val matched: Expr[A] = expr.tree match {
        // The binder of a Java enum constant's pattern (`case x @ READ`) is typed as the enum, not as the constant's
        // own type that the handler was promised (and a cast to the constant's type is widened as well). In this case
        // the literal is the matched value, so the handler gets the literal.
        case Literal(Constant(_: Symbol)) => expr
        case _                            => binder
      }
      EqValue(name, binder.as_??, expr.as_??, matched)
    }

    override def typeTestMatch[A: Type, B: Type](freshName: FreshName): MatchCase[Expr[B]] =
      // $COVERAGE-OFF$ Scala 3-only API, should never be reached on Scala 2
      assertionFailed(
        "MatchCase.typeTestMatch is only supported on Scala 3 (scala.reflect.TypeTest does not exist on Scala 2.13). " +
          "Guard calls with Type.isUnionType / Type.unionMemberRequiresTypeTest, which are always false on Scala 2."
      )
    // $COVERAGE-ON$

    override def anyOf[A: Type, B](
        alternatives: NonEmptyVector[MatchCase[B]],
        freshName: FreshName
    ): MatchCase[Expr[A]] = {
      val patterns = alternatives.toVector.toList.flatMap {
        case TypeMatch(_, expr, _) =>
          import expr.Underlying as Matched
          List(pq"_ : ${typeInPattern[Matched]}")
        case EqValue(_, _, valueExpr, _) =>
          List(valuePattern(valueExpr.value.tree).getOrElse(notAnAlternative(valueExpr)))
        case AnyOf(_, patterns, _, _) => patterns
      }
      val name = freshTerm[A](freshName, null)
      val expr: Expr[A] = c.Expr[A](q"$name")
      AnyOf(name, patterns, expr.as_??, expr)
    }

    /** A subtype can have type parameters which the matched type does not determine (`X` in
      * `case class Sub[X](x: X) extends Parent[Int]`). They are left as they are, and the compiler would warn that it
      * cannot check them.
      */
    private def typeInPattern[A: Type]: Tree = {
      val tpe = Type[A].tpe
      val enclosingSymbols = Iterator.iterate(c.internal.enclosingOwner)(_.owner).takeWhile(_ != NoSymbol).toSet
      // A type parameter of a class around the expansion is a known type there. Any other one comes from the definition of
      // the subtype, or of a sealed type between it and the matched type.
      def isUndetermined(sym: Symbol): Boolean =
        sym.isParameter && sym.owner.isClass && !enclosingSymbols(sym.owner)
      if (tpe.typeArgs.exists(_.exists(part => isUndetermined(part.typeSymbol)))) tq"$tpe @_root_.scala.unchecked"
      else tq"$tpe"
    }

    private def oneOrAlternative(patterns: List[Tree]): Tree = patterns match {
      case pattern :: Nil => pattern
      case _              => Alternative(patterns)
    }

    private def notAnAlternative(valueExpr: Expr_??): Nothing = {
      import valueExpr.value
      assertionFailed(
        s"MatchCase.anyOf: ${value.plainPrint} is not a stable value, so it cannot be matched on in an alternative"
      )
    }

    override def matchOn[A: Type, B: Type](toMatch: Expr[A])(cases: NonEmptyVector[MatchCase[Expr[B]]]): Expr[B] = {
      val caseTrees = cases.toVector.map {
        case TypeMatch(name, expr, result) =>
          import expr.{Underlying as Matched, value as toSuppress}
          cq"""$name : ${typeInPattern[Matched]} => { val _ = $toSuppress; $result }"""
        case EqValue(name, matchedExpr, valueExpr, result) =>
          import matchedExpr.value as toSuppress
          val valueTree = valueExpr.value.tree
          val body = q"{ val _ = $toSuppress; $result }"
          valuePattern(valueTree) match {
            case Some(pattern) => cq"${pq"$name @ $pattern"} => $body"
            case None          => cq"$name if $name == $valueTree => $body"
          }
        case AnyOf(name, patterns, expr, result) =>
          import expr.value as toSuppress
          cq"${Bind(name, oneOrAlternative(patterns))} => { val _ = $toSuppress; $result }"
      }.toList
      c.Expr[B](q"$toMatch match { case ..$caseTrees }")
    }

    override def partition[A, B, C](matchCase: MatchCase[A])(f: A => Either[B, C]): Either[MatchCase[B], MatchCase[C]] =
      f(resultOf(matchCase)) match {
        case Left(value)  => Left(withResult(matchCase, value))
        case Right(value) => Right(withResult(matchCase, value))
      }

    override val traverse: fp.Traverse[MatchCase] = new fp.Traverse[MatchCase] {

      override def traverse[G[_]: fp.Applicative, A, B](fa: MatchCase[A])(f: A => G[B]): G[MatchCase[B]] =
        f(resultOf(fa)).map(withResult(fa, _))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: MatchCase[A])(f: A => G[B]): G[MatchCase[B]] =
        f(resultOf(fa)).map(withResult(fa, _))
    }

    override val directStyle: fp.DirectStyle[MatchCase] = new fp.DirectStyle[MatchCase] {
      private val saved = scala.collection.mutable.Map.empty[Any, MatchCase[?]]

      override protected def scopedUnsafe[A](owner: fp.DirectStyle.ScopeOwner[MatchCase])(thunk: => A): MatchCase[A] = {
        val result = fp.effect.DirectStyleExecutor(thunk)
        val matchCase = saved
          .remove(owner)
          // $COVERAGE-OFF$
          .getOrElse(
            hearthRequirementFailed("MatchCase.directStyle: runSafe was not called inside scoped")
          )
        // $COVERAGE-ON$
        withResult(matchCase, result)
      }

      override protected def runUnsafe[A](owner: fp.DirectStyle.ScopeOwner[MatchCase])(value: => MatchCase[A]): A = {
        val matchCase = fp.effect.DirectStyleExecutor(value)
        saved(owner) = matchCase
        resultOf(matchCase)
      }
    }
  }

  final class ValDefs[A] private[typed] (private val definitions: Vector[ValOrDefDef], private val value: A)

  object ValDefs extends ValDefsModule {

    override def createVal[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm[A](freshName, value)
      new ValDefs[Expr[A]](Vector(q"val $name: ${Type[A]} = $value"), c.Expr[A](q"$name"))
    }
    override def createVar[A: Type](
        initialValue: Expr[A],
        freshName: FreshName
    ): ValDefs[(Expr[A], Expr[A] => Expr[Unit])] = {
      val name = freshTerm[A](freshName, initialValue)
      new ValDefs[(Expr[A], Expr[A] => Expr[Unit])](
        Vector(q"var $name: ${Type[A]} = $initialValue"),
        (c.Expr[A](q"$name"), (expr: Expr[A]) => c.Expr[Unit](q"$name = $expr"))
      )
    }
    override def createLazy[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm[A](freshName, value)
      new ValDefs[Expr[A]](Vector(asGeneratedDefinition(q"lazy val $name: ${Type[A]} = $value")), c.Expr[A](q"$name"))
    }
    override def createDef[A: Type](value: Expr[A], freshName: FreshName): ValDefs[Expr[A]] = {
      val name = freshTerm[A](freshName, value)
      new ValDefs[Expr[A]](Vector(asGeneratedDefinition(q"def $name: ${Type[A]} = $value")), c.Expr[A](q"$name"))
    }

    // The type parameters do not exist until the definition is typed, so the signature and the body get stand-ins for
    // them (free types, as cross-quotes uses for the type parameters of methods written in a quote), which are then
    // replaced by references to the type parameters by name.
    private[typed] def implicitDef(
        freshName: FreshName,
        typeParameters: List[TypeParameterDefinition],
        signature: List[UntypedType] => (List[??], ??),
        body: (List[UntypedType], List[Expr_??]) => Expr_??
    ): ValOrDefDef = {
      import c.universe.internal.{polyType, reificationSupport, setInfo, typeBounds}, reificationSupport.*
      val name = freshName match {
        case FreshName.FromPrefix(prefix) => Expr.platformSpecific.freshTerm(prefix)
        case _                            => Expr.platformSpecific.freshTerm("implicitDef")
      }
      val anyBounds = typeBounds(definitions.NothingTpe, definitions.AnyTpe)
      final case class StandIn(param: TypeParameterDefinition, sym: Symbol, name: TypeName, nested: List[StandIn])
      // A type constructor's stand-in has to have the right kind, so that it can be applied (and passed as an argument).
      def kindOf(nested: List[StandIn]): c.universe.Type =
        if (nested.isEmpty) anyBounds else polyType(nested.map(_.sym), anyBounds)
      def standInParameters(owner: Symbol, kind: List[TypeParameterDefinition]): List[StandIn] = kind.map { param =>
        val paramName = TypeName(c.freshName(param.name))
        val sym = newNestedSymbol(owner, paramName, NoPosition, Flag.PARAM | Flag.DEFERRED, isClass = false)
        val nested = standInParameters(sym, param.typeParameters)
        setInfo(sym, kindOf(nested))
        StandIn(param, sym, paramName, nested)
      }
      val standIns = typeParameters.map { param =>
        val paramName = TypeName(c.freshName(param.name))
        // Without `DEFERRED` even `Nothing` is not its subtype.
        val sym = newFreeType(paramName.decodedName.toString, Flag.PARAM | Flag.DEFERRED)
        val nested = standInParameters(sym, param.typeParameters)
        setInfo(sym, kindOf(nested))
        StandIn(param, sym, paramName, nested)
      }
      val standInTypes: List[UntypedType] =
        standIns.map(standIn => c.universe.internal.typeRef(NoPrefix, standIn.sym, Nil))
      def typeDefOf(standIn: StandIn): TypeDef = {
        val lower = standIn.param.lowerBound(standInTypes)
        val upper = standIn.param.upperBound(standInTypes)
        // The bounds of a proper type are also the stand-in's, so that the signature and the body can rely on them.
        if (standIn.nested.isEmpty && (lower.isDefined || upper.isDefined))
          setInfo(standIn.sym, typeBounds(lower.getOrElse(definitions.NothingTpe), upper.getOrElse(definitions.AnyTpe)))
        // A type constructor bounding `F[X]` is applied to `X` (`F[X] <: Iterable[X]`), referred to by name, as the
        // stand-ins are.
        def boundTree(bound: UntypedType): Tree =
          if (standIn.nested.isEmpty) TypeTree(bound)
          else {
            val nestedRefs = standIn.nested.map { nested =>
              c.universe.internal.typeRef(NoPrefix, newFreeType(nested.name.decodedName.toString, Flag.PARAM), Nil)
            }
            TypeTree(appliedType(bound, nestedRefs))
          }
        TypeDef(
          Modifiers(Flag.PARAM),
          standIn.name,
          standIn.nested.map(typeDefOf),
          TypeBoundsTree(lower.fold[Tree](EmptyTree)(boundTree), upper.fold[Tree](EmptyTree)(boundTree))
        )
      }
      val typeParameterDefs = standIns.map(typeDefOf)
      val (parameterTypes, resultType) = signature(standInTypes)
      val parameters = parameterTypes.map { parameterType =>
        val parameterName = Expr.platformSpecific.freshTerm("evidence")
        val tpe = parameterType.Underlying.asUntyped
        (ValDef(Modifiers(Flag.PARAM | Flag.IMPLICIT), parameterName, TypeTree(tpe), EmptyTree), parameterName, tpe)
      }
      val parameterExprs = parameters.map { case (_, parameterName, tpe) =>
        UntypedExpr.as_??(q"$parameterName", tpe)
      }
      val bodyTree = body(standInTypes, parameterExprs).value.tree
      val parameterDefs = parameters.map(_._1)
      val definition = DefDef(
        Modifiers(Flag.IMPLICIT),
        name,
        typeParameterDefs,
        if (parameterDefs.isEmpty) Nil else List(parameterDefs),
        TypeTree(resultType.Underlying.asUntyped),
        bodyTree
      )
      val withoutStandIns = CrossQuotes
        .stripFreeTypes(c.Expr[Any](q"{ $definition; () }"))
        .asInstanceOf[c.Expr[Any]]
        .tree match {
        case Block(List(stripped: DefDef), _) => stripped
        // $COVERAGE-OFF$
        case other => hearthAssertionFailed(s"Expected a block with a def, got: $other")
        // $COVERAGE-ON$
      }
      asGeneratedDefinition(withoutStandIns)
    }

    /** A generated `lazy val` or `def` with its body prepared by [[asGeneratedBody]]. */
    private[typed] def asGeneratedDefinition(definition: ValOrDefDef): ValOrDefDef = definition match {
      case DefDef(mods, name, tparams, vparamss, tpt, rhs) =>
        treeCopy.DefDef(definition, mods, name, tparams, vparamss, tpt, asGeneratedBody(vparamss.flatten, rhs))
      case ValDef(mods, name, tpt, rhs) if mods.hasFlag(Flag.LAZY) =>
        treeCopy.ValDef(definition, mods, name, tpt, asGeneratedBody(Nil, rhs))
      case _ => definition
    }

    /** A generated lambda with its body prepared by [[asGeneratedBody]]. */
    private[typed] def asGeneratedLambda(lambda: Tree): Tree = lambda match {
      case Function(params, body) => treeCopy.Function(lambda, params, asGeneratedBody(params, body))
      case _                      => lambda
    }

    /** Prepares the body of a generated lambda, `def` or `lazy val`, which scalac would not accept as it is.
      *
      * Scala 2 reports the parameters of generated code that the body does not use, without a position, so the users of
      * a macro could not even silence the warning. The body marks such parameters as used, with `val _ = param`.
      *
      * The typed parts of the body (arguments of the macro, summoned implicits) have their definitions owned by the
      * place where they were typed, so they are prepared to be owned by the new body (see `DefinitionsResettler`).
      */
    private[typed] def asGeneratedBody(params: List[ValDef], body: Tree): Tree = {
      val resettled = new DefinitionsResettler[c.type](c).prepareForNewOwner(body).asInstanceOf[Tree]
      val unusedParams = params.map(_.name).filterNot { param =>
        resettled.exists {
          case Ident(name) => name == param
          case _           => false
        }
      }
      if (unusedParams.isEmpty) resettled
      else q"{ ..${unusedParams.map(param => q"val _ = $param")}; $resettled }"
    }

    override def partition[A, B, C](scoped: ValDefs[A])(f: A => Either[B, C]): Either[ValDefs[B], ValDefs[C]] =
      f(scoped.value) match {
        case Left(value)  => Left(new ValDefs[B](scoped.definitions, value))
        case Right(value) => Right(new ValDefs[C](scoped.definitions, value))
      }

    override def closeScope[A](scoped: ValDefs[Expr[A]]): Expr[A] =
      if (scoped.definitions.isEmpty) scoped.value
      else
      // The block tree is quasiquote-built and therefore untyped, so a bare `c.Expr[A](block)` would materialize an
      // UNRESOLVED `WeakTypeTag[A]` (literally the abstract type parameter `A`), corrupting every `Expr.typeOf` on the
      // result. `closeScope` has no `Type[A]` bound (adding one would break binary compatibility), but `scoped.value`
      // already carries the caller's real type - so we re-tag with it.
      {
        val (definitions, value) = LazyValHolders.rewrite(scoped.definitions.toList, scoped.value.tree)
        c.Expr[A](q"..$definitions; $value")(Expr.typeOf(scoped.value))
      }

    /** Moves the `lazy val`s of a block to holder objects, when there are more than `lazyValHolderThreshold` of them.
      *
      * The definitions of a scope are local to the expansion, and a local definition reading another local `lazy val`
      * gets it as a parameter once the compiler lifts it to a method: a hundred of them make every call pass a hundred
      * arguments, and over 254 the JVM refuses the method. An object is a single local, whatever it contains, so every
      * moved `lazy val` becomes a member of such an object, and its references become selects (`holder.name`).
      */
    private object LazyValHolders {

      // Implicit searches look for local implicits, not for the members of the holders.
      private def isLazyVal(tree: Tree): Boolean = tree match {
        case ValDef(mods, _, _, rhs) => mods.hasFlag(Flag.LAZY) && !mods.hasFlag(Flag.IMPLICIT) && rhs.nonEmpty
        case _                       => false
      }

      /** Definitions that can be moved around, without breaking the rule of a block: a reference forward over a `val`
        * (or any other statement evaluated in place) is an error. Everything else (a `val`, a `var`, an expression)
        * separates the block into segments.
        */
      private def isMovable(tree: Tree): Boolean = tree match {
        case _: DefDef | _: ClassDef | _: ModuleDef => true
        case ValDef(mods, _, _, _)                  => mods.hasFlag(Flag.LAZY)
        case _                                      => false
      }

      /** The references are replaced by name, on trees which might not be typed yet, so the rewrite is skipped (the
        * block keeps its old shape) when it could change what a name or a `this` means:
        *   - an untyped `this` (`This(tpnme.EMPTY)`) means "the innermost enclosing class", which inside of a holder
        *     would be the holder itself,
        *   - another binder with the name of a moved `lazy val` (names created by `freshTerm` are unique, so this only
        *     happens for hand-picked names) could shadow it, or be shadowed.
        */
      private def safeToRewrite(lazyVals: List[Tree], definitions: List[Tree], value: Tree): Boolean = {
        val moved: Set[Name] = lazyVals.collect { case ValDef(_, name, _, _) => name: Name }.toSet
        val trees = value :: definitions
        val untypedThis = trees.exists(_.exists {
          case This(qual) => qual == typeNames.EMPTY
          case _          => false
        })
        val binders = trees.flatMap(_.collect {
          case ValDef(_, name, _, _)       => name
          case DefDef(_, name, _, _, _, _) => name
          case ModuleDef(_, name, _)       => name
          case Bind(name, _)               => name
        })
        val shadowed =
          binders.groupBy(identity).exists { case (name, occurrences) => moved(name) && occurrences.size > 1 }
        !untypedThis && !shadowed
      }

      def rewrite(definitions: List[Tree], value: Tree): (List[Tree], Tree) = {
        val allLazyVals = definitions.filter(isLazyVal)
        if (
          lazyValHolderThreshold < 0 || allLazyVals.size <= lazyValHolderThreshold || !safeToRewrite(
            allLazyVals,
            definitions,
            value
          )
        )
          (definitions, value)
        else {
          // Each segment (the statements between two statements evaluated in place) gets holders of its own: this way
          // no reference gets moved over a `val`, whatever was in the block.
          val segments: List[List[Tree]] = {
            val builder = List.newBuilder[List[Tree]]
            var current = List.empty[Tree]
            definitions.foreach { statement =>
              if (isMovable(statement)) current = statement :: current
              else {
                if (current.nonEmpty) builder += current.reverse
                current = Nil
                builder += List(statement)
              }
            }
            if (current.nonEmpty) builder += current.reverse
            builder.result()
          }
          val holders: List[List[(TermName, List[ValDef])]] = segments.map { segment =>
            segment.filter(isLazyVal).asInstanceOf[List[ValDef]].grouped(lazyValHolderSize).toList.map { group =>
              (Expr.platformSpecific.freshTerm("lazyValHolder"), group)
            }
          }
          val selects: Map[TermName, Tree] = holders.flatten.flatMap { case (holder, group) =>
            group.map(valDef => valDef.name -> (q"$holder.${valDef.name}": Tree))
          }.toMap
          val replaceReferences = new Transformer {
            override def transform(tree: Tree): Tree = tree match {
              case Ident(name: TermName) if selects.contains(name) => selects(name)
              case _                                               => super.transform(tree)
            }
          }
          val rewritten = segments.zip(holders).flatMap { case (segment, segmentHolders) =>
            // A final class and a lazy val with its instance, not an object: a local object's accessor is a method of
            // the enclosing class, so a lambda reading it would capture that class's instance (which might not be
            // serializable), while a lazy val is captured as a scala.runtime.LazyRef, as the moved lazy vals were.
            // Serializable like those LazyRefs: a serializable lambda capturing the holder stays serializable.
            val holderDefs: List[Tree] = segmentHolders.flatMap { case (holder, group) =>
              val holderClass = TypeName(c.freshName(holder.decodedName.toString + "Class"))
              val body = group.map(valDef => replaceReferences.transform(valDef))
              List(
                q"final class $holderClass extends _root_.java.io.Serializable { ..$body }",
                q"lazy val $holder: $holderClass = new $holderClass"
              )
            }
            // The holders go where the first moved `lazy val` of the segment was.
            val firstMoved = segment.indexWhere(isLazyVal)
            segment.zipWithIndex.flatMap {
              case (statement, index) if isLazyVal(statement) => if (index == firstMoved) holderDefs else Nil
              case (statement, _)                             => List(replaceReferences.transform(statement))
            }
          }
          (rewritten, replaceReferences.transform(value))
        }
      }
    }

    override val traverse: fp.ApplicativeTraverse[ValDefs] = new fp.ApplicativeTraverse[ValDefs] {

      override def pure[A](a: A): ValDefs[A] = new ValDefs[A](Vector.empty, a)

      override def map2[A, B, C](fa: ValDefs[A], fb: => ValDefs[B])(f: (A, B) => C): ValDefs[C] = {
        // fb is by-name, so we MUST evaluate it exactly once: forcing it twice (once for .definitions and
        // once for .value) would materialize its definitions twice, e.g. create a fresh val/var/def twice
        // and leave the .value referring to a definition that was discarded.
        val fbValue = fb
        new ValDefs[C](fa.definitions ++ fbValue.definitions, f(fa.value, fbValue.value))
      }

      override def traverse[G[_]: fp.Applicative, A, B](fa: ValDefs[A])(f: A => G[B]): G[ValDefs[B]] =
        f(fa.value).map(b => new ValDefs[B](fa.definitions, b))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: ValDefs[A])(f: A => G[B]): G[ValDefs[B]] =
        f(fa.value).map(b => new ValDefs[B](fa.definitions, b))
    }

    override val directStyle: fp.DirectStyle[ValDefs] = new fp.DirectStyle[ValDefs] {
      private val saved = scala.collection.mutable.Map.empty[Any, Vector[ValOrDefDef]]

      override protected def scopedUnsafe[A](owner: fp.DirectStyle.ScopeOwner[ValDefs])(thunk: => A): ValDefs[A] = {
        val result = fp.effect.DirectStyleExecutor(thunk)
        val defs = saved.remove(owner).getOrElse(Vector.empty)
        new ValDefs[A](defs, result)
      }

      override protected def runUnsafe[A](owner: fp.DirectStyle.ScopeOwner[ValDefs])(value: => ValDefs[A]): A = {
        val vd = fp.effect.DirectStyleExecutor(value)
        saved(owner) = saved.getOrElse(owner, Vector.empty) ++ vd.definitions
        vd.value
      }
    }
  }

  final class ValDefBuilder[Signature, Returned, Value] private (
      private val mk: ValDefBuilder.Mk[Signature, Returned],
      private val value: Value
  ) {

    // Set only on a builder fresh from `ofVal`/`ofLazy`/`ofDef0`, so that a builder whose value was already mapped (and
    // might have exposed the non-implicit definition to its body) cannot be turned into an implicit one.
    private var implicitVariant: () => ValDefBuilder[Signature, Returned, Value] = null
  }

  object ValDefBuilder extends ValDefBuilderModule {

    sealed private[typed] trait Mk[Signature, Returned] {

      def build(body: Expr[Returned]): ValDefs[Signature]

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache

      def isBuilt(cache: ValDefsCache, key: String): Boolean
    }

    final private[typed] class MkValDef[Signature, Returned] private[typed] (
        signature: Signature,
        mkKey: String => ValDefsCache.Key,
        buildValDef: Expr[Returned] => ValOrDefDef
    ) extends Mk[Signature, Returned] {

      def build(body: Expr[Returned]): ValDefs[Signature] =
        new ValDefs[Signature](Vector(ValDefs.asGeneratedDefinition(buildValDef(body))), signature)

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache =
        cache.set(mkKey(key), signature, ValDefs.asGeneratedDefinition(buildValDef(body)))

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache =
        cache.forwardDeclare(mkKey(key), signature)

      def isBuilt(cache: ValDefsCache, key: String): Boolean =
        cache.isBuilt(mkKey(key))
    }

    final private[typed] class MkVar[Signature, Returned] private[typed] (
        getter: Signature,
        setter: Expr[Returned] => Expr[Unit],
        mkGetterKey: String => ValDefsCache.Key,
        mkSetterKey: String => ValDefsCache.Key,
        buildVar: Expr[Returned] => ValOrDefDef
    ) extends Mk[Signature, Returned] {

      def build(body: Expr[Returned]): ValDefs[Signature] =
        new ValDefs[Signature](Vector(buildVar(body)), getter)

      def buildCached(cache: ValDefsCache, key: String, body: Expr[Returned]): ValDefsCache =
        cache
          .set(mkGetterKey(key), getter, buildVar(body))
          .set(mkSetterKey(key), setter, null.asInstanceOf[ValOrDefDef])

      def forwardDeclare(cache: ValDefsCache, key: String): ValDefsCache =
        cache.forwardDeclare(mkGetterKey(key), getter).forwardDeclare(mkSetterKey(key), setter)

      def isBuilt(cache: ValDefsCache, key: String): Boolean =
        cache.isBuilt(mkGetterKey(key))
    }

    private def modifiers(isImplicit: Boolean, flags: FlagSet): Modifiers =
      Modifiers(if (isImplicit) flags | Flag.IMPLICIT else flags)

    private def withImplicitVariant[Signature, Returned, Value](
        mkBuilder: Boolean => ValDefBuilder[Signature, Returned, Value]
    ): ValDefBuilder[Signature, Returned, Value] = {
      val builder = mkBuilder(false)
      builder.implicitVariant = () => mkBuilder(true)
      builder
    }

    override def asImplicit[Signature, Returned, Value](
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefBuilder[Signature, Returned, Value] =
      if (builder.implicitVariant != null) builder.implicitVariant()
      else
        hearthRequirementFailed(
          "ValDefBuilder.asImplicit can only be called on a builder created by ofVal, ofLazy or ofDef0, before it is mapped or traversed"
        )

    override def ofVal[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Unit] = withImplicitVariant(ofValBuilder[Returned](freshName, _))
    private def ofValBuilder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Unit] = {
      val name = freshTerm[Returned](freshName, null)
      val self = c.Expr[Returned](q"$name")
      val mods = modifiers(isImplicit, NoFlags)
      new ValDefBuilder[Expr[Returned], Returned, Unit](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"$mods val $name: ${Type[Returned]} = $body"
        ),
        ()
      )
    }
    override def ofVar[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned] => Expr[Unit]] = {
      val name = freshTerm[Returned](freshName, null)
      val self = c.Expr[Returned](q"$name")
      val setter = (expr: Expr[Returned]) => c.Expr[Unit](q"$name = $expr")
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned] => Expr[Unit]](
        new MkVar[Expr[Returned], Returned](
          getter = self,
          setter = setter,
          mkGetterKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          mkSetterKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[Returned].asUntyped), Type[Unit].asUntyped),
          buildVar = (body: Expr[Returned]) => q"var $name: ${Type[Returned]} = $body"
        ),
        setter
      )
    }
    override def ofLazy[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = withImplicitVariant(
      ofLazyBuilder[Returned](freshName, _)
    )
    private def ofLazyBuilder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = {
      val name = freshTerm[Returned](freshName, null)
      val self = c.Expr[Returned](q"$name")
      val mods = modifiers(isImplicit, Flag.LAZY)
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned]](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"$mods val $name: ${Type[Returned]} = $body"
        ),
        self
      )
    }

    // format: off
    override def ofDef0[Returned: Type](
        freshName: FreshName
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = withImplicitVariant(ofDef0Builder[Returned](freshName, _))
    private def ofDef0Builder[Returned: Type](
        freshName: FreshName,
        isImplicit: Boolean
    ): ValDefBuilder[Expr[Returned], Returned, Expr[Returned]] = {
      val name = freshTerm[Returned](freshName, null)
      val self = asExpr[Returned](q"$name")
      val mods = modifiers(isImplicit, NoFlags)
      new ValDefBuilder[Expr[Returned], Returned, Expr[Returned]](
        new MkValDef[Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq.empty, Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"$mods def $name: ${Type[Returned]} = $body"
        ),
        self
      )
    }
    override def ofDef1[A: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName
    ): ValDefBuilder[Expr[A] => Expr[Returned], Returned, (Expr[A] => Expr[Returned], Expr[A])] = {
      val a1 = freshTerm[A](freshA, null)
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A]) => asExpr[Returned](q"$name($a)")
      new ValDefBuilder[Expr[A] => Expr[Returned], Returned, (Expr[A] => Expr[Returned], Expr[A])](
        new MkValDef[Expr[A] => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}): ${Type[Returned]} = $body"
        ),
        (self, c.Expr[A](q"$a1"))
      )
    }
    override def ofDef2[A: Type, B: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B]) => Expr[Returned], Returned, ((Expr[A], Expr[B]) => Expr[Returned], (Expr[A], Expr[B]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B]) => asExpr[Returned](q"$name($a, $b)")
      new ValDefBuilder[(Expr[A], Expr[B]) => Expr[Returned], Returned, ((Expr[A], Expr[B]) => Expr[Returned], (Expr[A], Expr[B]))](
        new MkValDef[(Expr[A], Expr[B]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr))
      )
    }
    override def ofDef3[A: Type, B: Type, C: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C]) => Expr[Returned], (Expr[A], Expr[B], Expr[C]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C]) => asExpr[Returned](q"$name($a, $b, $c)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C]) => Expr[Returned], (Expr[A], Expr[B], Expr[C]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr))
      )
    }
    override def ofDef4[A: Type, B: Type, C: Type, D: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D]) => asExpr[Returned](q"$name($a, $b, $c, $d)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr))
      )
    }
    override def ofDef5[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr))
      )
    }
    override def ofDef6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr))
      )
    }
    override def ofDef7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr))
      )
    }
    override def ofDef8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr))
      )
    }
    override def ofDef9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr))
      )
    }
    override def ofDef10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr))
      )
    }
    override def ofDef11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr))
      )
    }
    override def ofDef12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr))
      )
    }
    override def ofDef13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr))
      )
    }
    override def ofDef14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr))
      )
    }
    override def ofDef15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr))
      )
    }
    override def ofDef16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr))
      )
    }
    override def ofDef17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr))
      )
    }
    override def ofDef18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val r1 = freshTerm[R](freshR, null)
      val rExpr = c.Expr[R](q"$r1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q, $r)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr))
      )
    }
    override def ofDef19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val r1 = freshTerm[R](freshR, null)
      val rExpr = c.Expr[R](q"$r1")
      val s1 = freshTerm[S](freshS, null)
      val sExpr = c.Expr[S](q"$s1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q, $r, $s)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr))
      )
    }
    override def ofDef20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val r1 = freshTerm[R](freshR, null)
      val rExpr = c.Expr[R](q"$r1")
      val s1 = freshTerm[S](freshS, null)
      val sExpr = c.Expr[S](q"$s1")
      val t1 = freshTerm[T](freshT, null)
      val tExpr = c.Expr[T](q"$t1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q, $r, $s, $t)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr))
      )
    }
    override def ofDef21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val r1 = freshTerm[R](freshR, null)
      val rExpr = c.Expr[R](q"$r1")
      val s1 = freshTerm[S](freshS, null)
      val sExpr = c.Expr[S](q"$s1")
      val t1 = freshTerm[T](freshT, null)
      val tExpr = c.Expr[T](q"$t1")
      val u1 = freshTerm[U](freshU, null)
      val uExpr = c.Expr[U](q"$u1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q, $r, $s, $t, $u)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}, $u1: ${Type[U]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr, uExpr))
      )
    }
    override def ofDef22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](
        freshName: FreshName,
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName,
        freshV: FreshName
    ): ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]))] = {
      val a1 = freshTerm[A](freshA, null)
      val aExpr = c.Expr[A](q"$a1")
      val b1 = freshTerm[B](freshB, null)
      val bExpr = c.Expr[B](q"$b1")
      val c1 = freshTerm[C](freshC, null)
      val cExpr = c.Expr[C](q"$c1")
      val d1 = freshTerm[D](freshD, null)
      val dExpr = c.Expr[D](q"$d1")
      val e1 = freshTerm[E](freshE, null)
      val eExpr = c.Expr[E](q"$e1")
      val f1 = freshTerm[F](freshF, null)
      val fExpr = c.Expr[F](q"$f1")
      val g1 = freshTerm[G](freshG, null)
      val gExpr = c.Expr[G](q"$g1")
      val h1 = freshTerm[H](freshH, null)
      val hExpr = c.Expr[H](q"$h1")
      val i1 = freshTerm[I](freshI, null)
      val iExpr = c.Expr[I](q"$i1")
      val j1 = freshTerm[J](freshJ, null)
      val jExpr = c.Expr[J](q"$j1")
      val k1 = freshTerm[K](freshK, null)
      val kExpr = c.Expr[K](q"$k1")
      val l1 = freshTerm[L](freshL, null)
      val lExpr = c.Expr[L](q"$l1")
      val m1 = freshTerm[M](freshM, null)
      val mExpr = c.Expr[M](q"$m1")
      val n1 = freshTerm[N](freshN, null)
      val nExpr = c.Expr[N](q"$n1")
      val o1 = freshTerm[O](freshO, null)
      val oExpr = c.Expr[O](q"$o1")
      val p1 = freshTerm[P](freshP, null)
      val pExpr = c.Expr[P](q"$p1")
      val q1 = freshTerm[Q](freshQ, null)
      val qExpr = c.Expr[Q](q"$q1")
      val r1 = freshTerm[R](freshR, null)
      val rExpr = c.Expr[R](q"$r1")
      val s1 = freshTerm[S](freshS, null)
      val sExpr = c.Expr[S](q"$s1")
      val t1 = freshTerm[T](freshT, null)
      val tExpr = c.Expr[T](q"$t1")
      val u1 = freshTerm[U](freshU, null)
      val uExpr = c.Expr[U](q"$u1")
      val v1 = freshTerm[V](freshV, null)
      val vExpr = c.Expr[V](q"$v1")
      val name = freshTerm[Returned](freshName, null)
      val self = (a: Expr[A], b: Expr[B], c: Expr[C], d: Expr[D], e: Expr[E], f: Expr[F], g: Expr[G], h: Expr[H], i: Expr[I], j: Expr[J], k: Expr[K], l: Expr[L], m: Expr[M], n: Expr[N], o: Expr[O], p: Expr[P], q: Expr[Q], r: Expr[R], s: Expr[S], t: Expr[T], u: Expr[U], v: Expr[V]) => asExpr[Returned](q"$name($a, $b, $c, $d, $e, $f, $g, $h, $i, $j, $k, $l, $m, $n, $o, $p, $q, $r, $s, $t, $u, $v)")
      new ValDefBuilder[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned, ((Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]))](
        new MkValDef[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned], Returned](
          signature = self,
          mkKey = (key: String) => new ValDefsCache.Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped, Type[V].asUntyped), Type[Returned].asUntyped),
          buildValDef = (body: Expr[Returned]) => q"def $name($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}, $u1: ${Type[U]}, $v1: ${Type[V]}): ${Type[Returned]} = $body"
        ),
        (self, (aExpr, bExpr, cExpr, dExpr, eExpr, fExpr, gExpr, hExpr, iExpr, jExpr, kExpr, lExpr, mExpr, nExpr, oExpr, pExpr, qExpr, rExpr, sExpr, tExpr, uExpr, vExpr))
      )
    }
    // format: on

    override def build[Signature, Returned](
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): ValDefs[Signature] =
      builder.mk.build(builder.value)

    override def buildCached[Signature, Returned](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Expr[Returned]]
    ): ValDefsCache =
      builder.mk.buildCached(cache, key, builder.value)

    override def forwardDeclare[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): ValDefsCache =
      builder.mk.forwardDeclare(cache, key)

    override def isBuilt[Signature, Returned, Value](
        cache: ValDefsCache,
        key: String,
        builder: ValDefBuilder[Signature, Returned, Value]
    ): Boolean =
      builder.mk.isBuilt(cache, key)

    override private[typed] def buildImplicitDef(
        builder: ImplicitDefBuilder,
        body: (List[UntypedType], List[Expr_??]) => Expr_??
    ): ValDefs[Unit] =
      new ValDefs[Unit](Vector(implicitDefStatement(builder, body)), ())

    override private[typed] def buildCachedImplicitDef(
        cache: ValDefsCache,
        key: String,
        builder: ImplicitDefBuilder,
        body: (List[UntypedType], List[Expr_??]) => Expr_??
    ): ValDefsCache =
      if (cache.isBuilt(ValDefsCache.implicitDefKey(key)))
        hearthRequirementFailed(s"buildCachedWith('$key'): an implicit def with this key was already built")
      else cache.set(ValDefsCache.implicitDefKey(key), (), implicitDefStatement(builder, body))

    override private[typed] def forwardDeclareImplicitDef(cache: ValDefsCache, key: String): ValDefsCache =
      cache.forwardDeclare(ValDefsCache.implicitDefKey(key), ())

    override private[typed] def isImplicitDefDeclared(cache: ValDefsCache, key: String): Boolean =
      cache.get[Unit](ValDefsCache.implicitDefKey(key)).isDefined

    override private[typed] def isImplicitDefBuilt(cache: ValDefsCache, key: String): Boolean =
      cache.isBuilt(ValDefsCache.implicitDefKey(key))

    private def implicitDefStatement(
        builder: ImplicitDefBuilder,
        body: (List[UntypedType], List[Expr_??]) => Expr_??
    ): ValOrDefDef = ValDefs.implicitDef(builder.freshName, builder.typeParameters, builder.signature, body)

    override def partition[Signature, Returned, A, B, C](
        builder: ValDefBuilder[Signature, Returned, A]
    )(f: A => Either[B, C]): Either[ValDefBuilder[Signature, Returned, B], ValDefBuilder[Signature, Returned, C]] =
      f(builder.value) match {
        case Left(value)  => Left(new ValDefBuilder[Signature, Returned, B](builder.mk, value))
        case Right(value) => Right(new ValDefBuilder[Signature, Returned, C](builder.mk, value))
      }

    override def traverse[Signature, Returned]: fp.Traverse[ValDefBuilder[Signature, Returned, *]] =
      new fp.Traverse[ValDefBuilder[Signature, Returned, *]] {

        override def traverse[G[_]: fp.Applicative, A, B](fa: ValDefBuilder[Signature, Returned, A])(
            f: A => G[B]
        ): G[ValDefBuilder[Signature, Returned, B]] =
          f(fa.value).map(b => new ValDefBuilder[Signature, Returned, B](fa.mk, b))

        override def parTraverse[G[_]: fp.Parallel, A, B](fa: ValDefBuilder[Signature, Returned, A])(
            f: A => G[B]
        ): G[ValDefBuilder[Signature, Returned, B]] =
          f(fa.value).map(b => new ValDefBuilder[Signature, Returned, B](fa.mk, b))
      }

    override def directStyle[Signature, Returned]: fp.DirectStyle[ValDefBuilder[Signature, Returned, *]] =
      new fp.DirectStyle[ValDefBuilder[Signature, Returned, *]] {
        private val saved = scala.collection.mutable.Map.empty[Any, Mk[Signature, Returned]]

        override protected def scopedUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[ValDefBuilder[Signature, Returned, *]]
        )(thunk: => A): ValDefBuilder[Signature, Returned, A] = {
          val result = fp.effect.DirectStyleExecutor(thunk)
          val mk = saved
            .remove(owner)
            // $COVERAGE-OFF$
            .getOrElse(
              hearthRequirementFailed("ValDefBuilder.directStyle: runSafe was not called inside scoped")
            )
          // $COVERAGE-ON$
          new ValDefBuilder[Signature, Returned, A](mk, result)
        }

        override protected def runUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[ValDefBuilder[Signature, Returned, *]]
        )(value: => ValDefBuilder[Signature, Returned, A]): A = {
          val vdb = fp.effect.DirectStyleExecutor(value)
          saved(owner) = vdb.mk
          vdb.value
        }
      }
  }

  final class ValDefsCache private[typed] (val definitions: ListMap[ValDefsCache.Key, ValDefsCache.Value]) {

    private[typed] def forwardDeclare(key: ValDefsCache.Key, signature: Any): ValDefsCache =
      definitions.get(key) match {
        case Some(existing) if existing.definition.isDefined =>
          // Key already fully built (e.g. by a previous parallel branch with shared semantics). Skip.
          this
        case _ =>
          new ValDefsCache(definitions.updated(key, new ValDefsCache.Value(signature, None)))
      }

    private[typed] def set(key: ValDefsCache.Key, signature: Any, definition: ValOrDefDef): ValDefsCache =
      definitions.get(key) match {
        case Some(existing) if existing.definition.isDefined =>
          // Key already fully built (e.g. by a previous parallel branch with shared semantics). Skip.
          this
        case Some(existing) if existing.signature != signature =>
          // $COVERAGE-OFF$
          hearthRequirementFailed(
            s"Def with key $key already exists with different signature, you probably created it twice in 2 branches, without noticing"
          )
        // $COVERAGE-ON$
        case _ =>
          new ValDefsCache(definitions.updated(key, new ValDefsCache.Value(signature, Some(definition))))
      }

    private[typed] def isBuilt(key: ValDefsCache.Key): Boolean =
      definitions.get(key).exists(_.definition.isDefined)

    private[typed] def get[Signature](key: ValDefsCache.Key): Option[Signature] =
      definitions.get(key).map(_.signature.asInstanceOf[Signature])
  }

  object ValDefsCache extends ValDefsCacheModule {

    // Implicit `def`s are not called by name, so they are told apart from the other definitions by their key alone.
    private[typed] def implicitDefKey(key: String): Key = new Key(key, Seq.empty, c.universe.definitions.NothingTpe)

    final private[typed] case class Key(name: String, args: Seq[UntypedType], returned: UntypedType) {

      override def hashCode(): Int = name.hashCode()

      override def equals(other: Any): Boolean = other match {
        case that: Key =>
          name == that.name && args.length == that.args.length && {
            val length = args.length
            var i = 0
            while (i < length && args(i) =:= that.args(i))
              i += 1
            i == length
          } && returned =:= that.returned
        case _ => false
      }

      override def toString: String =
        s"def $name(${args.view.map(_.prettyPrint).mkString(", ")}): ${returned.prettyPrint}"
    }

    final private[typed] case class Value(signature: Any, definition: Option[ValOrDefDef])

    override def empty: ValDefsCache = new ValDefsCache(ListMap.empty)

    // format: off
    override def get0Ary[Returned: Type](cache: ValDefsCache, key: String): Option[Expr[Returned]] =
      cache.get[Expr[Returned]](new Key(key, Seq.empty, Type[Returned].asUntyped))
    override def get1Ary[A: Type, Returned: Type](cache: ValDefsCache, key: String): Option[Expr[A] => Expr[Returned]] =
      cache.get[Expr[A] => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped), Type[Returned].asUntyped))
    override def get2Ary[A: Type, B: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped), Type[Returned].asUntyped))
    override def get3Ary[A: Type, B: Type, C: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped), Type[Returned].asUntyped))
    override def get4Ary[A: Type, B: Type, C: Type, D: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped), Type[Returned].asUntyped))
    override def get5Ary[A: Type, B: Type, C: Type, D: Type, E: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped), Type[Returned].asUntyped))
    override def get6Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped), Type[Returned].asUntyped))
    override def get7Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped), Type[Returned].asUntyped))
    override def get8Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped), Type[Returned].asUntyped))
    override def get9Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped), Type[Returned].asUntyped))
    override def get10Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped), Type[Returned].asUntyped))
    override def get11Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped), Type[Returned].asUntyped))
    override def get12Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped), Type[Returned].asUntyped))
    override def get13Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped), Type[Returned].asUntyped))
    override def get14Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped), Type[Returned].asUntyped))
    override def get15Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped), Type[Returned].asUntyped))
    override def get16Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped), Type[Returned].asUntyped))
    override def get17Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped), Type[Returned].asUntyped))
    override def get18Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped), Type[Returned].asUntyped))
    override def get19Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped), Type[Returned].asUntyped))
    override def get20Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped), Type[Returned].asUntyped))
    override def get21Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped), Type[Returned].asUntyped))
    override def get22Ary[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type, Returned: Type](cache: ValDefsCache, key: String): Option[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]] =
      cache.get[(Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V]) => Expr[Returned]](new Key(key, Seq(Type[A].asUntyped, Type[B].asUntyped, Type[C].asUntyped, Type[D].asUntyped, Type[E].asUntyped, Type[F].asUntyped, Type[G].asUntyped, Type[H].asUntyped, Type[I].asUntyped, Type[J].asUntyped, Type[K].asUntyped, Type[L].asUntyped, Type[M].asUntyped, Type[N].asUntyped, Type[O].asUntyped, Type[P].asUntyped, Type[Q].asUntyped, Type[R].asUntyped, Type[S].asUntyped, Type[T].asUntyped, Type[U].asUntyped, Type[V].asUntyped), Type[Returned].asUntyped))
    // format: on

    override def toValDefs(cache: ValDefsCache): ValDefs[Unit] = {
      // filter out setters (we are forward declaring them, but they are built together with their setters)
      val (pending, definitions) = cache.definitions.filter(_._2.definition != Some(null)).partitionMap {
        case (_, ValDefsCache.Value(_, Some(definition))) => Right(definition)
        case (key, ValDefsCache.Value(_, None))           => Left(key)
      }
      if (pending.nonEmpty) {
        // $COVERAGE-OFF$
        hearthRequirementFailed(
          s"""Definitions were forward declared, but not built:
             |${pending.map(p => "  " + p.toString).mkString("\n")}
             |Make sure, that you built all the forwarded definitions.
             |Also, make sure, that you build forwrded definitions as a part of the ValDefsCache, not outside of it.definitions
             |Otherwise you would leak some definition outside if the scope it is available in which this check prevents.
             |""".stripMargin
        )
        // $COVERAGE-ON$
      } else {
        new ValDefs[Unit](definitions.toVector, ())
      }
    }
  }

  final class LambdaBuilder[From[_], To] private (private val mk: LambdaBuilder.Mk[From], private val value: To)

  object LambdaBuilder extends LambdaBuilderModule {

    private trait Mk[From[_]] {

      def apply[To: Type](body: Expr[To]): Expr[From[To]]
    }

    // format: off
    override def of1[A: Type](
        freshA: FreshName
    ): LambdaBuilder[A => *, Expr[A]] = {
      val a1 = freshTerm[A](freshA, null)
      new LambdaBuilder[A => *, Expr[A]](
        new Mk[A => *] {
          override def apply[To: Type](body: Expr[To]): Expr[A => To] =
            c.Expr[A => To](q"($a1: ${Type[A]}) => $body")
        },
        c.Expr[A](q"$a1")
      )
    }
    override def of2[A: Type, B: Type](
        freshA: FreshName,
        freshB: FreshName
    ): LambdaBuilder[(A, B) => *, (Expr[A], Expr[B])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      new LambdaBuilder[(A, B) => *, (Expr[A], Expr[B])](
        new Mk[(A, B) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B) => To] =
            c.Expr[(A, B) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"))
      )
    }
    override def of3[A: Type, B: Type, C: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName
    ): LambdaBuilder[(A, B, C) => *, (Expr[A], Expr[B], Expr[C])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      new LambdaBuilder[(A, B, C) => *, (Expr[A], Expr[B], Expr[C])](
        new Mk[(A, B, C) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C) => To] =
            c.Expr[(A, B, C) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"))
      )
    }
    override def of4[A: Type, B: Type, C: Type, D: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName
    ): LambdaBuilder[(A, B, C, D) => *, (Expr[A], Expr[B], Expr[C], Expr[D])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      new LambdaBuilder[(A, B, C, D) => *, (Expr[A], Expr[B], Expr[C], Expr[D])](
        new Mk[(A, B, C, D) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D) => To] =
            c.Expr[(A, B, C, D) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"))
      )
    }
    override def of5[A: Type, B: Type, C: Type, D: Type, E: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName
    ): LambdaBuilder[(A, B, C, D, E) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      new LambdaBuilder[(A, B, C, D, E) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E])](
        new Mk[(A, B, C, D, E) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E) => To] =
            c.Expr[(A, B, C, D, E) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"))
      )
    }
    override def of6[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      new LambdaBuilder[(A, B, C, D, E, F) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F])](
        new Mk[(A, B, C, D, E, F) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F) => To] =
            c.Expr[(A, B, C, D, E, F) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"))
      )
    }
    override def of7[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      new LambdaBuilder[(A, B, C, D, E, F, G) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G])](
        new Mk[(A, B, C, D, E, F, G) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G) => To] =
            c.Expr[(A, B, C, D, E, F, G) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"))
      )
    }
    override def of8[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H])](
        new Mk[(A, B, C, D, E, F, G, H) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H) => To] =
            c.Expr[(A, B, C, D, E, F, G, H) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"))
      )
    }
    override def of9[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I])](
        new Mk[(A, B, C, D, E, F, G, H, I) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"))
      )
    }
    override def of10[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J])](
        new Mk[(A, B, C, D, E, F, G, H, I, J) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"))
      )
    }
    override def of11[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"))
      )
    }
    override def of12[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"))
      )
    }
    override def of13[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"))
      )
    }
    override def of14[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"))
      )
    }
    override def of15[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"))
      )
    }
    override def of16[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"))
      )
    }
    override def of17[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"))
      )
    }
    override def of18[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      val r1 = freshTerm[R](freshR, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"), c.Expr[R](q"$r1"))
      )
    }
    override def of19[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      val r1 = freshTerm[R](freshR, null)
      val s1 = freshTerm[S](freshS, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"), c.Expr[R](q"$r1"), c.Expr[S](q"$s1"))
      )
    }
    override def of20[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      val r1 = freshTerm[R](freshR, null)
      val s1 = freshTerm[S](freshS, null)
      val t1 = freshTerm[T](freshT, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"), c.Expr[R](q"$r1"), c.Expr[S](q"$s1"), c.Expr[T](q"$t1"))
      )
    }
    override def of21[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      val r1 = freshTerm[R](freshR, null)
      val s1 = freshTerm[S](freshS, null)
      val t1 = freshTerm[T](freshT, null)
      val u1 = freshTerm[U](freshU, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}, $u1: ${Type[U]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"), c.Expr[R](q"$r1"), c.Expr[S](q"$s1"), c.Expr[T](q"$t1"), c.Expr[U](q"$u1"))
      )
    }
    override def of22[A: Type, B: Type, C: Type, D: Type, E: Type, F: Type, G: Type, H: Type, I: Type, J: Type, K: Type, L: Type, M: Type, N: Type, O: Type, P: Type, Q: Type, R: Type, S: Type, T: Type, U: Type, V: Type](
        freshA: FreshName,
        freshB: FreshName,
        freshC: FreshName,
        freshD: FreshName,
        freshE: FreshName,
        freshF: FreshName,
        freshG: FreshName,
        freshH: FreshName,
        freshI: FreshName,
        freshJ: FreshName,
        freshK: FreshName,
        freshL: FreshName,
        freshM: FreshName,
        freshN: FreshName,
        freshO: FreshName,
        freshP: FreshName,
        freshQ: FreshName,
        freshR: FreshName,
        freshS: FreshName,
        freshT: FreshName,
        freshU: FreshName,
        freshV: FreshName
    ): LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V])] = {
      val a1 = freshTerm[A](freshA, null)
      val b1 = freshTerm[B](freshB, null)
      val c1 = freshTerm[C](freshC, null)
      val d1 = freshTerm[D](freshD, null)
      val e1 = freshTerm[E](freshE, null)
      val f1 = freshTerm[F](freshF, null)
      val g1 = freshTerm[G](freshG, null)
      val h1 = freshTerm[H](freshH, null)
      val i1 = freshTerm[I](freshI, null)
      val j1 = freshTerm[J](freshJ, null)
      val k1 = freshTerm[K](freshK, null)
      val l1 = freshTerm[L](freshL, null)
      val m1 = freshTerm[M](freshM, null)
      val n1 = freshTerm[N](freshN, null)
      val o1 = freshTerm[O](freshO, null)
      val p1 = freshTerm[P](freshP, null)
      val q1 = freshTerm[Q](freshQ, null)
      val r1 = freshTerm[R](freshR, null)
      val s1 = freshTerm[S](freshS, null)
      val t1 = freshTerm[T](freshT, null)
      val u1 = freshTerm[U](freshU, null)
      val v1 = freshTerm[V](freshV, null)
      new LambdaBuilder[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *, (Expr[A], Expr[B], Expr[C], Expr[D], Expr[E], Expr[F], Expr[G], Expr[H], Expr[I], Expr[J], Expr[K], Expr[L], Expr[M], Expr[N], Expr[O], Expr[P], Expr[Q], Expr[R], Expr[S], Expr[T], Expr[U], Expr[V])](
        new Mk[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => *] {
          override def apply[To: Type](body: Expr[To]): Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => To] =
            c.Expr[(A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P, Q, R, S, T, U, V) => To](q"($a1: ${Type[A]}, $b1: ${Type[B]}, $c1: ${Type[C]}, $d1: ${Type[D]}, $e1: ${Type[E]}, $f1: ${Type[F]}, $g1: ${Type[G]}, $h1: ${Type[H]}, $i1: ${Type[I]}, $j1: ${Type[J]}, $k1: ${Type[K]}, $l1: ${Type[L]}, $m1: ${Type[M]}, $n1: ${Type[N]}, $o1: ${Type[O]}, $p1: ${Type[P]}, $q1: ${Type[Q]}, $r1: ${Type[R]}, $s1: ${Type[S]}, $t1: ${Type[T]}, $u1: ${Type[U]}, $v1: ${Type[V]}) => $body")
        },
        (c.Expr[A](q"$a1"), c.Expr[B](q"$b1"), c.Expr[C](q"$c1"), c.Expr[D](q"$d1"), c.Expr[E](q"$e1"), c.Expr[F](q"$f1"), c.Expr[G](q"$g1"), c.Expr[H](q"$h1"), c.Expr[I](q"$i1"), c.Expr[J](q"$j1"), c.Expr[K](q"$k1"), c.Expr[L](q"$l1"), c.Expr[M](q"$m1"), c.Expr[N](q"$n1"), c.Expr[O](q"$o1"), c.Expr[P](q"$p1"), c.Expr[Q](q"$q1"), c.Expr[R](q"$r1"), c.Expr[S](q"$s1"), c.Expr[T](q"$t1"), c.Expr[U](q"$u1"), c.Expr[V](q"$v1"))
      )
    }
    // format: on

    override def build[From[_], To: Type](builder: LambdaBuilder[From, Expr[To]]): Expr[From[To]] = {
      val built = builder.mk(builder.value)
      val lambda = c.Expr[From[To]](ValDefs.asGeneratedLambda(built.tree))(c.WeakTypeTag(built.staticType))
      // Scala 2 infers a function literal's result type from its body with literal types widened (`"a"` becomes
      // `String`), so without an ascription a lambda returning a literal type would not conform to its own type.
      Type[To].tpe.dealias match {
        case _: ConstantType =>
          c.Expr[From[To]](q"(${lambda.tree}: ${lambda.staticType})")(c.WeakTypeTag(lambda.staticType))
        case _ => lambda
      }
    }

    override def partition[From[_], A, B, C](builder: LambdaBuilder[From, A])(
        f: A => Either[B, C]
    ): Either[LambdaBuilder[From, B], LambdaBuilder[From, C]] =
      f(builder.value) match {
        case Left(value)  => Left(new LambdaBuilder[From, B](builder.mk, value))
        case Right(value) => Right(new LambdaBuilder[From, C](builder.mk, value))
      }

    override def traverse[From[_]]: fp.Traverse[LambdaBuilder[From, *]] = new fp.Traverse[LambdaBuilder[From, *]] {

      override def traverse[G[_]: fp.Applicative, A, B](fa: LambdaBuilder[From, A])(
          f: A => G[B]
      ): G[LambdaBuilder[From, B]] =
        f(fa.value).map(b => new LambdaBuilder[From, B](fa.mk, b))

      override def parTraverse[G[_]: fp.Parallel, A, B](fa: LambdaBuilder[From, A])(
          f: A => G[B]
      ): G[LambdaBuilder[From, B]] =
        f(fa.value).map(b => new LambdaBuilder[From, B](fa.mk, b))
    }

    override def directStyle[From[_]]: fp.DirectStyle[LambdaBuilder[From, *]] =
      new fp.DirectStyle[LambdaBuilder[From, *]] {
        private val saved = scala.collection.mutable.Map.empty[Any, Mk[From]]

        override protected def scopedUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[LambdaBuilder[From, *]]
        )(thunk: => A): LambdaBuilder[From, A] = {
          val result = fp.effect.DirectStyleExecutor(thunk)
          val mk = saved
            .remove(owner)
            // $COVERAGE-OFF$
            .getOrElse(
              hearthRequirementFailed("LambdaBuilder.directStyle: runSafe was not called inside scoped")
            )
          // $COVERAGE-ON$
          new LambdaBuilder[From, A](mk, result)
        }

        override protected def runUnsafe[A](
            owner: fp.DirectStyle.ScopeOwner[LambdaBuilder[From, *]]
        )(value: => LambdaBuilder[From, A]): A = {
          val lb = fp.effect.DirectStyleExecutor(value)
          saved(owner) = lb.mk
          lb.value
        }
      }
  }

  override protected def destructureExpr(expr: UntypedExpr): DestructuredExpr =
    dstrImpl(expr, dstrExternalBindings(expr))

  /** Local values referenced by `tree` but defined outside of it (locals/parameters of the enclosing method).
    *
    * They are registered upfront - one `LocalBinding` per symbol - so that every `LocalReference` to the same external
    * value shares the binding instance, exactly like references to bindings defined inside the tree.
    */
  private def dstrExternalBindings(tree: Tree): Map[Symbol, DestructuredExpr.Binding] = {
    val defined = scala.collection.mutable.Set.empty[Symbol]
    val referenced = scala.collection.mutable.LinkedHashMap.empty[Symbol, Ident]
    tree.foreach {
      case vd: ValDef if dstrHasSymbol(vd)                => defined += vd.symbol
      case ident: Ident if dstrIsLocalValue(ident.symbol) => referenced.getOrElseUpdate(ident.symbol, ident)
      case _                                              => ()
    }
    val external = referenced.iterator.collect {
      case (sym, ident) if !defined(sym) =>
        val tpe = if (ident.tpe != null && ident.tpe != NoType) ident.tpe.widen else sym.typeSignature
        val position = sym.pos match {
          case NoPosition => None
          case pos        => Some(pos)
        }
        sym -> dstrLocalBinding(sym, tpe, position, isExternal = true)
    }.toMap
    val bindings = external.map { case (sym, binding) => sym -> (binding: DestructuredExpr.Binding) }
    external.foreach { case (sym, binding) =>
      binding.parseRhs = () =>
        dstrEnclosingValRhs(sym).map { rhs =>
          dstrImpl(rhs, dstrExternalBindings(rhs) ++ bindings)
        }
    }
    bindings
  }

  // `c.enclosingMethod` is deprecated but is the only way on Scala 2 to reach the definitions of the enclosing method.
  // It holds the trees as they were before typing: the typed statements of a block are not put back into it, so the
  // right-hand side has to be typed again, where the macro is expanded (the vals defined before it are in scope).
  @scala.annotation.nowarn("cat=deprecation")
  private def dstrEnclosingValRhs(sym: Symbol): Option[Tree] = scala.util
    .Try {
      c.enclosingMethod.collect {
        case vd: ValDef if vd.symbol == sym && !vd.rhs.isEmpty => vd.rhs
      }.headOption
    }
    .toOption
    .flatten
    .flatMap { rhs =>
      if (rhs.tpe != null) Some(rhs)
      else scala.util.Try(c.typecheck(rhs.duplicate, silent = true)).toOption.filter(_.nonEmpty)
    }

  private def dstrUnitTpe: ?? = UntypedType.as_??(definitions.UnitTpe)

  private def dstrPosOf(tree: Tree): Option[Position] = Option(tree.pos).filter(_ != NoPosition)

  /** A statement (definition/import) is not a standalone expression - wrap it as `{ statement; () }`. */
  private def dstrStatementAsTerm(stat: Tree): Tree =
    c.internal.setType(
      Block(List(stat), c.internal.setType(Literal(Constant(())), definitions.UnitTpe)),
      definitions.UnitTpe
    )

  private def dstrHasSymbol(tree: Tree): Boolean = tree.symbol != null && tree.symbol != NoSymbol

  private def dstrLocalBinding(
      sym: Symbol,
      tpe: c.Type,
      position: Option[Position],
      isExternal: Boolean
  ): DestructuredExpr.LocalBinding = {
    val term = sym.asTerm
    new DestructuredExpr.LocalBinding(
      name = sym.name.decodedName.toString.trim,
      tpe = UntypedType.as_??(tpe),
      isMutable = term.isVar,
      isLazy = term.isLazy,
      isImplicit = sym.isImplicit,
      isSynthetic = sym.isSynthetic,
      isExternal = isExternal,
      position = position,
      bindingSymbol = sym
    )
  }

  /** Whether `sym` is a value local to a method/block (a local val/var/lazy val or a method parameter) - as opposed to
    * a member of a class/object (those are resolved as `MethodCall`s/`Singleton`s).
    */
  private def dstrIsLocalValue(sym: Symbol): Boolean =
    sym != null && sym != NoSymbol && sym.isTerm && !sym.isMethod && !sym.isModule && {
      val owner = sym.owner
      owner != null && owner != NoSymbol && owner.isTerm
    }

  private def dstrIsModuleDef(tree: Tree): Boolean = tree match {
    case _: ModuleDef => true
    case vd: ValDef   => dstrHasSymbol(vd) && vd.symbol.isModule
    case _            => false
  }

  private def dstrStatements(
      stats: List[Tree],
      bindings: Map[Symbol, DestructuredExpr.Binding]
  ): List[DestructuredExpr] =
    stats.map {
      case md: ModuleDef =>
        new DestructuredExpr.LocalDefinition(
          dstrUnitTpe,
          "object",
          md.name.decodedName.toString,
          () => dstrStatementAsTerm(md),
          dstrPosOf(md)
        )
      case vd: ValDef if dstrHasSymbol(vd) && bindings.contains(vd.symbol) =>
        val binding = bindings(vd.symbol).asInstanceOf[DestructuredExpr.LocalBinding]
        new DestructuredExpr.ValDefinition(
          dstrUnitTpe,
          binding,
          dstrImpl(vd.rhs, bindings),
          () => dstrStatementAsTerm(vd)
        )
      case imp: Import =>
        val selectors = imp.selectors.map { sel =>
          val name = sel.name.decodedName.toString
          if (sel.name == termNames.WILDCARD) "*"
          else if (sel.rename == termNames.WILDCARD) s"$name => _"
          else if (sel.rename != null && sel.rename != sel.name) s"$name => ${sel.rename.decodedName.toString}"
          else name
        }
        new DestructuredExpr.Import(
          dstrUnitTpe,
          dstrImpl(imp.expr, bindings),
          selectors,
          () => dstrStatementAsTerm(imp),
          dstrPosOf(imp)
        )
      case dd: DefDef =>
        new DestructuredExpr.LocalDefinition(
          dstrUnitTpe,
          "def",
          dd.name.decodedName.toString,
          () => dstrStatementAsTerm(dd),
          dstrPosOf(dd)
        )
      case cd: ClassDef =>
        new DestructuredExpr.LocalDefinition(
          dstrUnitTpe,
          if (cd.mods.hasFlag(Flag.TRAIT)) "trait" else "class",
          cd.name.decodedName.toString,
          () => dstrStatementAsTerm(cd),
          dstrPosOf(cd)
        )
      case td: TypeDef =>
        new DestructuredExpr.LocalDefinition(
          dstrUnitTpe,
          "type",
          td.name.decodedName.toString,
          () => dstrStatementAsTerm(td),
          dstrPosOf(td)
        )
      case other => dstrImpl(other, bindings)
    }

  /** Registers the `val`s defined by `stats` (their scope is the rest of the block, and they have unique symbols). */
  private def dstrWithBlockBindings(
      stats: List[Tree],
      bindings: Map[Symbol, DestructuredExpr.Binding]
  ): Map[Symbol, DestructuredExpr.Binding] =
    bindings ++ stats.collect {
      case vd: ValDef if dstrHasSymbol(vd) && !dstrIsModuleDef(vd) =>
        val tpe = if (vd.tpt.tpe != null && vd.tpt.tpe != NoType) vd.tpt.tpe else vd.symbol.typeSignature
        vd.symbol -> (dstrLocalBinding(vd.symbol, tpe, dstrPosOf(vd), isExternal = false): DestructuredExpr.Binding)
    }

  private[hearth] def dstrFindReferences(
      tree: Tree,
      bindingsBySymbol: Map[Any, DestructuredExpr.Binding]
  ): List[DestructuredExpr.Reference] = {
    val found = List.newBuilder[DestructuredExpr.Reference]
    tree.foreach {
      case ident: Ident if dstrHasSymbol(ident) && bindingsBySymbol.contains(ident.symbol) =>
        found += new DestructuredExpr.Reference(bindingsBySymbol(ident.symbol), dstrPosOf(ident))
      case _ => ()
    }
    found.result()
  }

  sealed private trait DstrCallStep
  final private case class DstrTypeStep(targs: List[Tree]) extends DstrCallStep
  // `funTpe` is the type of the applied function, whose parameter types are instantiated even for a generic method.
  final private case class DstrValueStep(args: List[Tree], funTpe: c.Type) extends DstrCallStep

  private def dstrTpeOf(tree: Tree): ?? =
    if (tree.tpe != null && tree.tpe != NoType) UntypedType.as_??(tree.tpe.widen)
    else Type.of[Any].as_??

  private def dstrImpl(tree: Tree, lambdaParams: Map[Symbol, DestructuredExpr.Binding]): DestructuredExpr =
    tree match {
      case Typed(inner, _) => dstrImpl(inner, lambdaParams)

      case Literal(Constant(value)) =>
        new DestructuredExpr.Literal(dstrTpeOf(tree), value, () => tree)

      case Function(params, body) =>
        dstrLambda(params, body, tree, lambdaParams)

      case Block(stats, result) =>
        val blockBindings = dstrWithBlockBindings(stats, lambdaParams)
        new DestructuredExpr.Block(
          dstrTpeOf(tree),
          dstrStatements(stats, blockBindings),
          dstrImpl(result, blockBindings),
          () => tree
        )

      case Ident(_) if tree.symbol != null && tree.symbol != NoSymbol && lambdaParams.contains(tree.symbol) =>
        lambdaParams(tree.symbol) match {
          case param: DestructuredExpr.Lambda.Param =>
            new DestructuredExpr.Lambda.ParamRef(dstrTpeOf(tree), param, () => tree)
          case local: DestructuredExpr.LocalBinding =>
            new DestructuredExpr.LocalReference(dstrTpeOf(tree), local, () => tree)
        }

      case Ident(name)
          if tree.symbol != null && tree.symbol != NoSymbol &&
            (tree.symbol.isModule || tree.symbol.isModuleClass) =>
        new DestructuredExpr.Singleton(dstrTpeOf(tree), name.decodedName.toString, () => tree)

      case _ if dstrSingletonPath(tree).isDefined =>
        new DestructuredExpr.Singleton(dstrTpeOf(tree), dstrSingletonPath(tree).get, () => tree)

      case _ =>
        dstrTryMethodCall(tree, lambdaParams).getOrElse {
          new DestructuredExpr.NonDestructurable(dstrTpeOf(tree), tree, showCode(tree))
        }
    }

  // A qualified reference to an object (`Shape.Circle`, `scala.None`) is a `Select`, not an `Ident`, and `Nil` is a
  // `val` of the `scala` package object whose type is an object. They are named by their path of enclosing objects,
  // without the packages.
  private def dstrSingletonPath(tree: Tree): Option[String] = {
    def isPackageLike(sym: Symbol): Boolean =
      sym.isPackage || sym.isPackageClass || sym.name.decodedName.toString == "package"
    def isObject(sym: Symbol): Boolean = (sym.isModule || sym.isModuleClass) && !isPackageLike(sym)
    def isStableValue(sym: Symbol): Boolean =
      sym.isTerm && sym.asTerm.isStable && (!sym.isMethod || sym.asMethod.paramLists.isEmpty)
    val sym = tree.symbol
    val isSingleton = sym != null && sym != NoSymbol && !isPackageLike(sym) &&
      (isObject(sym) || (isStableValue(sym) && tree.tpe != null && isObject(tree.tpe.widen.typeSymbol)))
    def path(sym: Symbol): String = {
      val owner = sym.owner
      val name = sym.name.decodedName.toString
      if (owner != NoSymbol && isObject(owner)) s"${path(owner)}.$name" else name
    }
    tree match {
      case _: Select if isSingleton => Some(path(sym))
      case _                        => None
    }
  }

  private def dstrTryConstructor(
      core: Tree,
      steps: List[DstrCallStep],
      tree: Tree,
      lambdaParams: Map[Symbol, DestructuredExpr.Binding]
  ): Option[DestructuredExpr.MethodCall] = core match {
    case Select(New(tpt), termNames.CONSTRUCTOR) =>
      val ctorTpe = tpt.tpe
      if (ctorTpe == null || ctorTpe == NoType) None
      else {
        val ctors = UntypedMethod.constructors(ctorTpe)
        val coreSym = core.symbol
        val ctor =
          if (coreSym != null && coreSym != NoSymbol) ctors.find(_.symbol == coreSym).orElse(ctors.headOption)
          else ctors.headOption
        ctor.map { untypedCtor =>
          val method = untypedCtor.asTyped[Any](using UntypedType.toTyped[Any](ctorTpe))
          val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
          dstrBuildAppliedSteps(steps, lambdaParams, applied, dstrParameterClauses(method))
          new DestructuredExpr.MethodCall(
            dstrTpeOf(tree),
            method,
            applied.result(),
            () => tree
          )
        }
      }
    case _ => None
  }

  private def dstrTryMethodCall(
      tree: Tree,
      lambdaParams: Map[Symbol, DestructuredExpr.Binding]
  ): Option[DestructuredExpr.MethodCall] = {
    val (core, steps) = dstrFlattenCall(tree)

    dstrTryConstructor(core, steps, tree, lambdaParams).orElse {
      val coreSym = if (core.symbol != null && core.symbol != NoSymbol) core.symbol else return None

      core match {
        case Select(qualifier, _) =>
          val qualTpe = qualifier.tpe
          if (qualTpe == null || qualTpe == NoType) return None
          dstrResolveMethod(qualTpe, coreSym).map { method =>
            val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
            if (!dstrIsQualifierInsertedForImport(core, qualifier))
              applied += new DestructuredExpr.MethodCall.AppliedInstance(dstrImpl(qualifier, lambdaParams))
            dstrBuildAppliedSteps(steps, lambdaParams, applied, dstrParameterClauses(method))
            new DestructuredExpr.MethodCall(dstrTpeOf(tree), method, applied.result(), () => tree)
          }

        case Ident(_) =>
          val ownerSym = coreSym.owner
          if (ownerSym != null && ownerSym != NoSymbol && (ownerSym.isModule || ownerSym.isModuleClass)) {
            val moduleTpe = ownerSym.asModule.moduleClass.asType.toType
            dstrResolveMethod(moduleTpe, coreSym).map { method =>
              val applied = List.newBuilder[DestructuredExpr.MethodCall.Applied]
              dstrBuildAppliedSteps(steps, lambdaParams, applied, dstrParameterClauses(method))
              new DestructuredExpr.MethodCall(dstrTpeOf(tree), method, applied.result(), () => tree)
            }
          } else None

        case _ => None
      }
    }
  }

  /** The typer rewrites a method imported from an object, `twice(1)`, into `functions.twice(1)`. The inserted qualifier
    * has no flag to tell it apart from a written one, but it only gets the start offset of the name it replaces, while
    * code written in the source gets a range position.
    */
  private def dstrIsQualifierInsertedForImport(select: Tree, qualifier: Tree): Boolean =
    select.pos.isRange && qualifier.pos != NoPosition && !qualifier.pos.isRange &&
      qualifier.symbol != null && qualifier.symbol.isModule

  private def dstrFlattenCall(tree: Tree): (Tree, List[DstrCallStep]) = tree match {
    case Apply(inner, args) =>
      val (core, steps) = dstrFlattenCall(inner)
      (core, steps :+ DstrValueStep(args, inner.tpe))
    case TypeApply(inner, targs) =>
      val (core, steps) = dstrFlattenCall(inner)
      (core, steps :+ DstrTypeStep(targs))
    case other =>
      (other, Nil)
  }

  private def dstrBuildAppliedSteps(
      steps: List[DstrCallStep],
      lambdaParams: Map[Symbol, DestructuredExpr.Binding],
      applied: scala.collection.mutable.Builder[DestructuredExpr.MethodCall.Applied, List[
        DestructuredExpr.MethodCall.Applied
      ]],
      parameterClauses: List[List[Parameter]]
  ): Unit = {
    var valueClauseIdx = 0
    steps.foreach {
      case DstrTypeStep(targs) =>
        applied += new DestructuredExpr.MethodCall.AppliedTypes(targs.map(dstrTpeOf))
      case DstrValueStep(args, funTpe) =>
        val clause = parameterClauses.lift(valueClauseIdx)
        valueClauseIdx += 1
        val values = clause match {
          case Some(_) => dstrValueArgs(args, clause, lambdaParams)
          // A generic method has no typed parameters until its type arguments are applied.
          case None => dstrValueArgsByFunctionType(args, funTpe, lambdaParams)
        }
        applied += new DestructuredExpr.MethodCall.AppliedValues(values)
    }
  }

  /** Destructures one value-argument clause, handling vararg (repeated) parameters.
    *
    * On Scala 2 there is no tree-level marker on individual vararg elements (`m(1, 2, 3)` is just an `Apply` with 3
    * args), so the resolved [[Method]]'s parameter clause is consulted: when the last parameter `isVararg` the trailing
    * arguments are grouped into one [[DestructuredExpr.Varargs]] slot - mirroring how [[Method.ApplyValues]] expects a
    * single `Expr[Seq[A]]` argument for the vararg parameter. A spread sequence (`m(seq: _*)`, i.e.
    * `Typed(seq, Ident(WILDCARD_STAR))`) is left to [[dstrImpl]], whose `Typed` case unwraps it to the sequence
    * expression itself - matching what Scala 3 produces for `m(seq*)`.
    */
  private def dstrValueArgs(
      args: List[Tree],
      clause: Option[List[Parameter]],
      lambdaParams: Map[Symbol, DestructuredExpr.Binding]
  ): List[DestructuredExpr] = clause match {
    case Some(params) if params.lastOption.exists(_.isVararg) && !dstrIsSpreadCall(args, params.size) =>
      val (regular, repeated) = args.splitAt(params.size - 1)
      regular.map(dstrImpl(_, lambdaParams)) :+ new DestructuredExpr.Varargs(
        params.last.tpe,
        repeated.map(dstrImpl(_, lambdaParams)),
        () => q"_root_.scala.collection.immutable.Seq(..$repeated)"
      )
    case _ =>
      args.map(dstrImpl(_, lambdaParams))
  }

  private def dstrValueArgsByFunctionType(
      args: List[Tree],
      funTpe: c.Type,
      lambdaParams: Map[Symbol, DestructuredExpr.Binding]
  ): List[DestructuredExpr] = {
    val params = if (funTpe == null) Nil else funTpe.paramLists.headOption.getOrElse(Nil)
    params.lastOption.map(_.typeSignature) match {
      case Some(TypeRef(_, repeated, List(element)))
          if repeated == definitions.RepeatedParamClass && !dstrIsSpreadCall(args, params.size) =>
        val (regular, rest) = args.splitAt(params.size - 1)
        regular.map(dstrImpl(_, lambdaParams)) :+ new DestructuredExpr.Varargs(
          UntypedType.as_??(appliedType(typeOf[scala.collection.immutable.Seq[Any]].typeConstructor, element)),
          rest.map(dstrImpl(_, lambdaParams)),
          () => q"_root_.scala.collection.immutable.Seq(..$rest)"
        )
      case _ => args.map(dstrImpl(_, lambdaParams))
    }
  }

  private def dstrIsSpreadCall(args: List[Tree], clauseSize: Int): Boolean =
    args.lengthCompare(clauseSize) == 0 && (args.lastOption match {
      case Some(Typed(_, Ident(typeNames.WILDCARD_STAR))) => true
      case _                                              => false
    })

  // A generic method's parameters still mention its own type parameters (`elems: A*`), so its value arguments are read
  // with the types of the applied call instead (`dstrValueArgsByFunctionType`).
  private def dstrParameterClauses(method: Method): List[List[Parameter]] =
    if (method.asUntyped.hasTypeParameters && !method.isConstructor) Nil
    else method.totalParameters.map(_.values.toList)

  private def dstrResolveMethod(qualTpe: c.Type, methodSym: Symbol): Option[Method] = {
    val instanceTpe: UntypedType = qualTpe.widen
    val methods = UntypedMethod.unsortedMethods(instanceTpe) // order-independent: `.find` by symbol identity
    val termSym = if (methodSym.isMethod) methodSym.asMethod else methodSym.asTerm
    methods
      .find(_.symbol == termSym)
      .map(_.asTyped(using UntypedType.toTyped[Any](instanceTpe)))
  }

  private def dstrLambda(
      params: List[ValDef],
      body: Tree,
      originalTree: Tree,
      outerLambdaParams: Map[Symbol, DestructuredExpr.Binding]
  ): DestructuredExpr = {
    val dstrParams = params.map { vd =>
      val widenedTpe: c.Type =
        if (vd.tpt != null && vd.tpt.tpe != null && vd.tpt.tpe != NoType) vd.tpt.tpe
        else if (vd.symbol != null && vd.symbol != NoSymbol) vd.symbol.typeSignature
        else definitions.AnyTpe
      // Scala 2's typer widens a Java-enum-value singleton ascription (`Color.Black.type` -> `Color`) in `tpt.tpe`, so
      // the selected value is lost. The syntactic `tpt.original` keeps it as `SingletonTypeTree(Literal(const))`.
      val declaredTpe: c.Type = vd.tpt match {
        case tpt: TypeTree =>
          tpt.original match {
            case SingletonTypeTree(Literal(const)) => c.internal.constantType(const)
            case _                                 => widenedTpe
          }
        case _ => widenedTpe
      }
      val param = new DestructuredExpr.Lambda.Param(
        vd.name.decodedName.toString,
        UntypedType.as_??(widenedTpe),
        UntypedType.as_??(declaredTpe)
      )
      if (vd.symbol != null && vd.symbol != NoSymbol) param.bindingSymbol = vd.symbol
      param
    }
    val newLambdaParams = outerLambdaParams ++ params.zip(dstrParams).collect {
      case (vd, p) if vd.symbol != null && vd.symbol != NoSymbol => vd.symbol -> p
    }
    new DestructuredExpr.Lambda(
      dstrTpeOf(originalTree),
      dstrParams,
      dstrImpl(body, newLambdaParams),
      () => originalTree
    )
  }

  private lazy val exprCodecTypeConstructor: c.Type = {
    val exprCodecSym = c.mirror.staticClass(classOf[ExprCodec[?]].getName.replace('$', '.').stripSuffix("."))
    exprCodecSym.toType.typeConstructor
  }

  override protected def trySummonExprCodec[F: Type](): Option[ExprCodec[F]] = {
    val exprCodecF = appliedType(exprCodecTypeConstructor, Type[F].tpe)
    val result = c.inferImplicitValue(exprCodecF, silent = true, withMacrosDisabled = false)
    if (result != EmptyTree) {
      val codecExpr = c.Expr[ExprCodec[F]](result)(c.WeakTypeTag[ExprCodec[F]](exprCodecF))
      Expr.semiEval(codecExpr).toOption.map(_.asInstanceOf[ExprCodec[F]])
    } else None
  }
}

/** Cache of `Class.getMethods` lookups used by `SemiEval` to invoke methods reflectively.
  *
  * `Class.getMethods` scans the class's whole method table on every call, and the lookup used to happen for every
  * method call evaluated during a macro expansion. The resulting `java.lang.reflect.Method` objects are stateless, so
  * they are cached per receiver class in a [[ClassValue]] - one cache for the whole compiler run.
  */
private[hearth] object ReflectMethodsCache {
  private val cache =
    new ClassValue[java.util.concurrent.ConcurrentHashMap[String, Array[java.lang.reflect.Method]]] {
      override def computeValue(
          cls: Class[?]
      ): java.util.concurrent.ConcurrentHashMap[String, Array[java.lang.reflect.Method]] =
        new java.util.concurrent.ConcurrentHashMap()
    }

  def methodsOf(cls: Class[?], name: String): List[java.lang.reflect.Method] =
    cache.get(cls).computeIfAbsent(name, n => cls.getMethods.filter(_.getName == n)).toList
}
