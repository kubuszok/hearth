package hearth
package typed

import hearth.fp.{Applicative, DirectStyle, Parallel}
import hearth.fp.data.*
import hearth.fp.instances.*
import hearth.fp.syntax.*

import scala.collection.immutable.ListMap

trait Classes { this: MacroCommons =>

  private def applyAndBuild(method: Method, arguments: Arguments): Either[String, Expr_??] =
    method match {
      case av: Method.ApplyValues =>
        av.apply(arguments) match {
          case r: Method.Result[?] =>
            import r.Returned
            r.build().map(_.as_??)
          case next: Method.ApplyValues => applyAndBuild(next, arguments)
          case other                    => Left(s"Unexpected step after ApplyValues: ${other.getClass.getSimpleName}")
        }
      case r: Method.Result[?] =>
        import r.Returned
        r.build().map(_.as_??)
      case other => Left(s"Expected ApplyValues or Result, got ${other.getClass.getSimpleName}")
    }

  /** Represents a class.
    *
    * It's a convenient utility around the [[Type]] to compute: methods, constructors, parameters, their types, etc.
    * only once.
    *
    * This is the most general view: [[constructors]]/[[methods]]/[[method]] enumerate the members, while
    * [[asSingleton]]/[[asNamedTuple]]/[[asCaseClass]]/[[asEnum]]/[[asJavaBean]] narrow to a more specific view (each
    * `Some` only when `A` fits that shape). [[Class.apply]] picks the most specific view automatically.
    *
    * @since 0.1.0
    *
    * @param tpe
    *   the type this class view describes
    */
  class Class[A]()(implicit val tpe: Type[A]) {

    @deprecated("use Method.select[A].constructors.toList", "0.5.0")
    final lazy val constructors: List[Method] = tpe.constructors
    @deprecated("use Method.select[A].sorted.toList", "0.5.0")
    final lazy val methods: List[Method] = tpe.methods

    /** Like [[methods]] but WITHOUT the position-resolving sort - cheaper; use when order does not matter. See
      * [[Type.unsortedMethods]].
      */
    @deprecated("use Method.select[A].toList", "0.5.0")
    final lazy val unsortedMethods: List[Method] = tpe.unsortedMethods

    /** All overloads named `name`, in the same deterministic order as [[methods]] but computed by sorting only the
      * matching subset rather than the whole member list.
      */
    @deprecated("use Method.select[A].named(name).sorted.toList", "0.5.0")
    final def method(name: String): List[Method] = sortedMethodsMatching(_.name == name)

    /** Filters [[unsortedMethods]] and sorts only the (small) matching subset - an identical result to
      * `methods.filter(p)` but without sorting every member. The `.view` avoids materializing the filtered list before
      * it is sorted.
      */
    final protected def sortedMethodsMatching(p: Method => Boolean): List[Method] =
      UntypedMethod.sortMethodsBy(unsortedMethods.view.filter(p))(_.asUntyped)

    final def asSingleton: Option[SingletonValue[A]] = SingletonValue.unapply(tpe)
    final def asNamedTuple: Option[NamedTuple[A]] = NamedTuple.unapply(tpe)
    final def asCaseClass: Option[CaseClass[A]] = CaseClass.unapply(tpe)
    final def asEnum: Option[Enum[A]] = Enum.unapply(tpe)
    final def asJavaBean: Option[JavaBean[A]] = JavaBean.unapply(tpe)

    override def equals(other: Any): Boolean = other match {
      case that: Class[?] => tpe =:= that.tpe
      case _              => false
    }

    override def hashCode: Int = tpe.hashCode
  }
  object Class {

    /** Returns the most specific [[Class]] view for `A` - a [[SingletonValue]], [[NamedTuple]], [[CaseClass]], [[Enum]]
      * or [[JavaBean]] when `A` fits, otherwise a plain [[Class]].
      *
      * @since 0.1.0
      */
    def apply[A: Type]: Class[A] = Type[A] match {
      case SingletonValue(s) => s
      case NamedTuple(nt)    => nt
      case CaseClass(cc)     => cc
      case Enum(e)           => e
      case JavaBean(jb)      => jb
      case _                 => new Class()(Type[A])
    }

    /** Parses a type as a [[Class]].
      *
      * Always returns [[ClassViewResult.Compatible]] since [[Class]] is the most general view.
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[Class[A]] = ClassViewResult.Compatible(apply[A])
  }

  /** Result of parsing a type into a class view.
    *
    * @since 0.3.0
    */
  sealed trait ClassViewResult[+V] extends Product with Serializable {
    def toOption: Option[V]
    def toEither: Either[String, V]
  }
  object ClassViewResult {

    /** The type is compatible with the requested class view.
      *
      * @since 0.3.0
      */
    class Compatible[V] private[hearth] (val value: V) extends ClassViewResult[V] {
      def toOption: Option[V] = Some(value)
      def toEither: Either[String, V] = Right(value)
      override def productPrefix: String = "Compatible"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => value; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[Compatible[?]]
      override def equals(other: Any): Boolean = other match {
        case that: Compatible[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                   => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object Compatible {
      def apply[V](value: V): Compatible[V] = new Compatible[V](value)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply[V](value: Compatible[V]): Some[V] = Some(value.value)
    }

    /** The type is incompatible with the requested class view.
      *
      * `reason` is evaluated lazily: it is usually built by pretty-printing a type (expensive), yet most callers only
      * look at `toOption` / `toEither.isRight` and discard it. Formerly a `case class` with an eager `reason`; now a
      * plain class computing it on first access. The former surface (value equality, `toString`, `Product` access,
      * `Incompatible(reason)` construction and extraction) is preserved — only the TASTy `case` flag is gone.
      *
      * @since 0.3.0
      */
    class Incompatible private (reasonThunk: () => String) extends ClassViewResult[Nothing] {

      // Binary-compatibility shim for the former `case class`'s public primary constructor `this(String)`. Like the
      // companion `apply(String)` shim below, `private[ClassViewResult]` is emitted as a PUBLIC `<init>(String)`, so
      // `new Incompatible(reason)` in code compiled against 0.4.0 still links, while new source cannot see it. Remove
      // on the next major release.
      @deprecated(
        "binary-compatibility shim for the former case class; use ClassViewResult.Incompatible(=> String)",
        "0.4.1"
      )
      private[ClassViewResult] def this(reason: String) = this(() => reason)

      lazy val reason: String = reasonThunk()
      def toOption: Option[Nothing] = None
      def toEither: Either[String, Nothing] = Left(reason)

      override def toString: String = s"Incompatible($reason)"
      override def equals(other: Any): Boolean = other match {
        case that: Incompatible => that.canEqual(this) && reason == that.reason
        case _                  => false
      }
      override def hashCode: Int = reason.hashCode
      override def canEqual(that: Any): Boolean = that.isInstanceOf[Incompatible]
      override def productArity: Int = 1
      override def productElement(n: Int): Any =
        if (n == 0) reason else throw new IndexOutOfBoundsException(n.toString)
      override def productPrefix: String = "Incompatible"

      // Binary-compatibility shims for the former `case class`'s synthesized `copy` / `copy$default$1` (instance
      // methods). `private[ClassViewResult]` => public bytecode for 0.4.0-compiled callers, hidden from new source.
      @deprecated(
        "binary-compatibility shim for the former case class; use ClassViewResult.Incompatible(=> String)",
        "0.4.1"
      )
      private[ClassViewResult] def copy(reason: String): Incompatible = new Incompatible(() => reason)
      @deprecated("binary-compatibility shim for the former case class", "0.4.1")
      private[ClassViewResult] def copy$default$1(): String = reason
    }
    object Incompatible {

      /** Builds an [[Incompatible]] whose `reason` is computed lazily on first access. */
      def apply(reason: => String): Incompatible = new Incompatible(() => reason)

      /** Binary-compatibility shim for the former `case class`'s synthesized `apply(String)`.
        *
        * Kept so code compiled against 0.4.0 (which linked against `apply(java.lang.String)`) still links. It is
        * `private[ClassViewResult]`, which Scala emits as a '''public''' bytecode method (satisfying old callers) while
        * hiding it from all new source: new call sites therefore resolve `Incompatible(...)` to the lazy
        * `apply(=> String)` above with no overload ambiguity, and the `reason` stays lazily evaluated. Remove on the
        * next major release.
        */
      @deprecated("binary-compatibility shim for the former case class; use apply(=> String)", "0.4.1")
      private[ClassViewResult] def apply(reason: String): Incompatible = new Incompatible(() => reason)

      // Returns `Some` (not `Option`) so the pattern `case Incompatible(reason)` stays irrefutable and sealed
      // `ClassViewResult` matches remain exhaustive, exactly as with the former `case class`.
      def unapply(incompatible: Incompatible): Some[String] = Some(incompatible.reason)
    }
  }

  /** Represents a singleton value: case objects, parameterless Scala 3 enum cases, normal objects, Java enum values, or
    * Scala Enumeration values.
    *
    * [[singletonExpr]] is the compile-time reference to the type's unique inhabitant.
    *
    * @since 0.3.0
    *
    * @param singletonExpr
    *   the expression referencing the unique value of `A`
    */
  class SingletonValue[A] private (
      tpe0: Type[A],
      val singletonExpr: Expr[A]
  ) extends Class[A]()(using tpe0) {

    override def toString: String = s"SingletonValue(${tpe.plainPrint})"

    override def equals(other: Any): Boolean = other match {
      case that: SingletonValue[?] => tpe =:= that.tpe
      case _                       => false
    }
  }
  object SingletonValue {

    private type Result[A] = Option[SingletonValue[A]]
    private lazy val unapplyCache = new Type.Cache[Result]
    def unapply[A](tpe: Type[A]): Option[SingletonValue[A]] =
      unapplyCache.getOrPut(tpe) {
        Expr.singletonOf[A](using tpe).map(new SingletonValue(tpe, _))
      }

    /** Parses a type as a [[SingletonValue]].
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[SingletonValue[A]] =
      unapply(Type[A]) match {
        case Some(s) => ClassViewResult.Compatible(s)
        case None    => ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is not a singleton type")
      }
  }

  /** Represents a named tuple (Scala 3.7+ only).
    *
    * It's a specialization of a [[Class]] that's aware that the type is a named tuple, providing access to its fields
    * ([[fields]] maps each field name to its type) and a way to construct instances (`construct`).
    *
    * @since 0.3.0
    */
  class NamedTuple[A] private (
      tpe0: Type[A],
      private val primaryConstructor0: Method
  ) extends Class[A]()(using tpe0) {

    val primaryConstructor: Method = primaryConstructor0

    lazy val fields: List[(String, ??)] = primaryConstructor.totalParameters.flatten.toList.map { case (name, param) =>
      name -> param.tpe
    }

    /** Builds an instance of this named tuple, resolving each field through `makeArgument`, in `F`.
      *
      * Returns `None` (without invoking `makeArgument`) when the primary constructor is not accessible under
      * `visibility`. Unlike `CaseClass.construct` a successful field resolution cannot fail to construct: a named
      * tuple's constructor always applies, so an internal constructor failure is an invariant violation and throws an
      * `AssertionError`.
      *
      * @since 0.3.0
      *
      * @tparam F
      *   the effect the field resolution runs in
      * @param makeArgument
      *   produces the `Expr` for one field (see [[CaseClass.ConstructField]])
      * @param visibility
      *   the accessibility required of the constructor (default [[Everywhere]])
      * @return
      *   `F` of `Some(instance)`, or `F` of `None` if the constructor is inaccessible under `visibility`
      */
    @deprecated("use construction.visibleAt(visibility).construct[F](makeArgument)", "0.5.0")
    def construct[F[_]: DirectStyle: Applicative](
        makeArgument: CaseClass.ConstructField[F],
        visibility: Accessible = Everywhere
    ): F[Option[Expr[A]]] =
      if (!primaryConstructor.isAvailable(visibility)) Option.empty[Expr[A]].pure[F]
      else
        DirectStyle[F].scoped { runSafe =>
          val fieldResults = runSafe(
            primaryConstructor.totalParameters.flatten.toList.traverse { case (name, parameter) =>
              DirectStyle[F].scoped { runSafe2 =>
                import parameter.tpe.Underlying
                name -> runSafe2(makeArgument(parameter)).as_??
              }
            }
          )
          applyAndBuild(primaryConstructor, fieldResults.toMap) match {
            case Right(value) =>
              import value.Underlying
              Some(value.value.upcast[A])
            case Left(error) =>
              throw new AssertionError(s"Failed to call the primary constructor of ${tpe.prettyPrint}: $error")
          }
        }

    /** Starts building an instance of this named tuple: choose the accessibility the constructor needs with
      * [[NamedTuple.Construction.visibleAt]], then build it with [[NamedTuple.Construction.construct]]. As
      * [[CaseClass.construction]], the result says why nothing was built.
      *
      * @since 0.5.0
      */
    final def construction: NamedTuple.Construction[A] = new NamedTuple.Construction[A](this, Accessible.AtCallSite)

    override def toString: String = s"NamedTuple(${tpe.plainPrint})"

    override def equals(other: Any): Boolean = other match {
      case that: NamedTuple[?] => tpe =:= that.tpe
      case _                   => false
    }
  }
  object NamedTuple {

    /** Building an instance of a named tuple, started by [[NamedTuple.construction]]. Immutable: every step returns a
      * new value, and nothing is built until a terminal is called.
      *
      * @since 0.5.0
      */
    final class Construction[A] private[hearth] (namedTuple: NamedTuple[A], val visibility: Accessible) {

      /** The accessibility the constructor needs ([[Accessible.AtCallSite]] by default). */
      def visibleAt(visibility: Accessible): Construction[A] = new Construction[A](namedTuple, visibility)

      /** Builds the named tuple, resolving its fields with `makeArgument` one after another. */
      def construct[F[_]: DirectStyle: Applicative](
          makeArgument: CaseClass.ConstructField[F]
      ): F[Either[String, Expr[A]]] =
        namedTuple
          .construct[F](makeArgument, visibility)
          .map(_.toRight(s"The constructor of ${namedTuple.tpe.plainPrint} is not accessible for $visibility"))

      override def toString: String = s"$namedTuple.construction.visibleAt($visibility)"
    }

    private type Result[A] = Option[NamedTuple[A]]
    private lazy val unapplyCache = new Type.Cache[Result]
    def unapply[A](tpe: Type[A]): Option[NamedTuple[A]] =
      unapplyCache.getOrPut(tpe) {
        if (tpe.isNamedTuple) tpe.primaryConstructor.map(new NamedTuple(tpe, _))
        else None
      }

    /** Parses a type as a [[NamedTuple]].
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[NamedTuple[A]] =
      if (!Type.isNamedTuple[A])
        ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is not a named tuple")
      else
        Type[A].primaryConstructor match {
          case Some(ctor) => ClassViewResult.Compatible(new NamedTuple(Type[A], ctor))
          case None       =>
            ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is a named tuple but has no primary constructor")
        }
  }

  /** Represents a case class.
    *
    * It's a specialization of a [[Class]] that's aware, that some of its methods are case fields.
    *
    * Singletons (case objects, parameterless enum cases) are no longer handled by this class — use [[SingletonValue]]
    * instead.
    *
    * Tuples are case classes: `TupleN` (`(A, B)`) on both Scala versions and, since 0.4.6, Scala 3 generic tuples -
    * `*:` chains ending in `EmptyTuple` or a `TupleN` (`Int *: String *: EmptyTuple`, `Int *: (String, Boolean)`),
    * which is also how tuples of more than 22 elements are typed. A generic tuple gets a synthetic primary constructor
    * with parameters `_1`..`_N` (building a `TupleN`, or a `TupleXXL` through `Tuple.fromArray` above 22 elements) and
    * synthetic case fields `_1`..`_N` (read with `productElement` and cast to the element type). `EmptyTuple` is a
    * [[SingletonValue]], not a case class.
    *
    * A recursive type alias of a tuple (`type Tree = (Int, Option[Tree])`, Scala 3) is parsed as the tuple it stands
    * for, with the recursive mention kept as the alias in the field types (`_2: Option[Tree]`).
    *
    * @since 0.1.0
    */
  class CaseClass[A] private (
      tpe0: Type[A],
      private val primaryConstructor0: Method
  ) extends Class[A]()(using tpe0) {

    /** The primary constructor.
      *
      * @since 0.1.0
      */
    val primaryConstructor: Method = primaryConstructor0

    /** All constructors other than the [[primaryConstructor]] (auxiliary constructors).
      *
      * @since 0.1.0
      */
    lazy val nonPrimaryConstructors: List[Method] =
      constructors.filter(_ != primaryConstructor)

    /** The case fields of this class: the methods for which [[Method.isCaseField]] holds.
      *
      * @since 0.1.0
      */
    lazy val caseFields: List[Method] = UntypedMethod.sortMethodsBy(Method.unsortedCaseFieldsOf[A])(_.asUntyped)

    /** The canonical, compiler-synthesized `copy` method, if one exists.
      *
      * The "canonical" `copy` is the instance method named `copy` whose value-parameter clauses mirror the primary
      * constructor's value-parameter clauses (same number of clauses, and the same parameter names, in order). This is
      * exactly the shape scalac generates, so it also handles multiple parameter lists (`case class Boo(i: Int)(s:
      * Int)` → `def copy(i: Int = i)(s: Int = s): Boo`) and generic case classes (`case class Foo[A](a: A)` →
      * `def copy[A1](a: A1 = a): Foo[A1]`). The comparison is done on the untyped parameter names so it works even for
      * generic `copy`, whose value parameters are only known once its type arguments are applied.
      *
      * Returns [[scala.None]] when the compiler synthesizes no `copy` at all - e.g. a `sealed abstract case class`, or
      * a case class with a repeated/vararg parameter (`case class Foo(xs: Int*)`), for which neither Scala 2 nor Scala
      * 3 generates `copy` (a repeated parameter cannot carry the default argument `copy` would need) - or when the
      * `copy` exists but is not accessible under `visibility`.
      *
      * By default ([[AtCallSite]]) the method is returned only if it is accessible at the macro-expansion point - the
      * safe default for derivation, since the generated `instance.copy(...)` has to compile there. Pass [[Everywhere]]
      * to require it to be public, or [[Anywhere]] to ignore accessibility entirely.
      *
      * The returned [[Method.OnInstance]] is a fresh builder chain: apply the instance, then (for generic case classes)
      * the type arguments, then the argument map, then `build()`.
      *
      * @since 0.4.1
      */
    def copyMethod(visibility: Accessible = AtCallSite): Option[Method.OnInstance.Of[A]] =
      canonicalCopyMethod.filter(_.isAvailable(visibility))

    private lazy val canonicalCopyMethod: Option[Method.OnInstance.Of[A]] = {
      val constructorShape = primaryConstructor.asUntyped.parameters.map(_.keys.toList)
      // order-independent: unique `copy` matching the primary-constructor shape; the by-name lookup converts only
      // the `copy` overloads instead of every method of A
      Method.unsortedMethodsNamed[A]("copy").collectFirst {
        case oi: Method.OnInstance if oi.asUntyped.parameters.map(_.keys.toList) == constructorShape =>
          oi.asInstanceOf[Method.OnInstance.Of[A]]
      }
    }

    /** Builds `new A(...)` by resolving each primary-constructor parameter through `makeArgument`, in `F`.
      *
      * Every value parameter of the primary constructor (across all clauses) is resolved via `makeArgument`; the
      * results are threaded through `F` and, on success, spliced into the constructor call.
      *
      * Returns `None` (without invoking `makeArgument`) when the primary constructor is not accessible under
      * `visibility`.
      *
      * Example - copy every field straight from an existing instance:
      *
      * {{{
      * caseClass.construct[Id] { param =>
      *   instance.selectDynamic(param.name).as_??   // provide the Expr for this field
      * }
      * }}}
      *
      * @see
      *   `parConstruct` for parallel field resolution
      *
      * @since 0.1.0
      *
      * @tparam F
      *   the effect the field resolution runs in
      * @param makeArgument
      *   produces the `Expr` for one constructor parameter (see [[CaseClass.ConstructField]])
      * @param visibility
      *   the accessibility required of the constructor (default [[Everywhere]]); `None` if not reachable
      * @return
      *   `F` of `Some(new A(...))`, or `F` of `None` if the constructor is inaccessible under `visibility`
      */
    @deprecated("use construction.visibleAt(visibility).construct[F](makeArgument)", "0.5.0")
    def construct[F[_]: DirectStyle: Applicative](
        makeArgument: CaseClass.ConstructField[F],
        visibility: Accessible = Everywhere
    ): F[Option[Expr[A]]] =
      if (!primaryConstructor.isAvailable(visibility)) Option.empty[Expr[A]].pure[F]
      else
        callConstructor(primaryConstructor)(
          primaryConstructor.totalParameters.flatten.toList.traverse(buildFieldResults(makeArgument))
        )

    /** As the primary `construct` overload, but takes a plain `Parameter => F[Expr_??]` callback and uses the default
      * [[Everywhere]] visibility.
      *
      * @since 0.1.0
      *
      * @tparam F
      *   the effect the field resolution runs in
      * @param makeArgument
      *   produces the `Expr` for one constructor parameter
      * @return
      *   `F` of `Some(new A(...))`, or `F` of `None` if the public constructor is inaccessible
      */
    @deprecated(
      "use construction.visibleAt(Accessible.Everywhere).construct[F](CaseClass.ConstructField(makeArgument))",
      "0.5.0"
    )
    def construct[F[_]: DirectStyle: Applicative](makeArgument: Parameter => F[Expr_??]): F[Option[Expr[A]]] =
      construct(CaseClass.ConstructField.apply[F](makeArgument))

    /** As `construct`, but resolves the constructor fields in parallel (`Parallel`) rather than sequentially, so their
      * effects/errors are combined instead of short-circuiting on the first failure.
      *
      * @see
      *   `construct`
      *
      * @since 0.1.0
      *
      * @tparam F
      *   the effect the field resolution runs in
      * @param makeArgument
      *   produces the `Expr` for one constructor parameter (see [[CaseClass.ConstructField]])
      * @param visibility
      *   the accessibility required of the constructor (default [[Everywhere]])
      * @return
      *   `F` of `Some(new A(...))`, or `F` of `None` if the constructor is inaccessible under `visibility`
      */
    @deprecated("use construction.visibleAt(visibility).parConstruct[F](makeArgument)", "0.5.0")
    def parConstruct[F[_]: DirectStyle: Parallel](
        makeArgument: CaseClass.ConstructField[F],
        visibility: Accessible = Everywhere
    ): F[Option[Expr[A]]] =
      if (!primaryConstructor.isAvailable(visibility)) Option.empty[Expr[A]].pure[F]
      else
        callConstructor(primaryConstructor)(
          primaryConstructor.totalParameters.flatten.toList.parTraverse(buildFieldResults(makeArgument))
        )

    /** As the primary `parConstruct` overload, but takes a plain `Parameter => F[Expr_??]` callback and uses the
      * default [[Everywhere]] visibility.
      *
      * @since 0.1.0
      */
    @deprecated(
      "use construction.visibleAt(Accessible.Everywhere).parConstruct[F](CaseClass.ConstructField(makeArgument))",
      "0.5.0"
    )
    def parConstruct[F[_]: DirectStyle: Parallel](makeArgument: Parameter => F[Expr_??]): F[Option[Expr[A]]] =
      parConstruct(CaseClass.ConstructField.apply[F](makeArgument))

    /** Starts building `new A(...)`: choose the accessibility the constructor needs with
      * [[CaseClass.Construction.visibleAt]], then build it with [[CaseClass.Construction.construct]] (arguments
      * resolved one after another) or [[CaseClass.Construction.parConstruct]] (in parallel, combining their errors).
      *
      * {{{
      * caseClass.construction.construct[MIO](CaseClass.ConstructField[MIO](param => deriveField(param)))
      * caseClass.construction.visibleAt(Accessible.Everywhere).parConstruct[MIO](makeArgument)
      * }}}
      *
      * The result says why nothing was built (e.g. an inaccessible constructor) instead of an empty `Option`. Later
      * options (e.g. a non-primary constructor, default values for the parameters without an argument) become new
      * steps.
      *
      * @since 0.5.0
      */
    final def construction: CaseClass.Construction[A] = new CaseClass.Construction[A](this, Accessible.AtCallSite)

    private def buildFieldResults[F[_]: DirectStyle](
        makeArgument: CaseClass.ConstructField[F]
    ): ((String, Parameter)) => F[(String, Expr_??)] = { case (name, parameter) =>
      DirectStyle[F].scoped { runSafe =>
        import parameter.tpe.Underlying
        name -> runSafe(makeArgument(parameter)).as_??
      }
    }

    private def callConstructor[F[_]: DirectStyle](
        ctor: Method
    )(fieldResults: F[List[(String, Expr_??)]]): F[Option[Expr[A]]] =
      DirectStyle[F].scoped { runSafe =>
        applyAndBuild(ctor, runSafe(fieldResults).toMap) match {
          case Right(value) =>
            import value.Underlying
            Some(value.value.upcast[A])
          case Left(error) =>
            throw new AssertionError(s"Failed to call the primary constructor of ${tpe.prettyPrint}: $error")
        }
      }

    /** Returns the values of all case fields of the given instance.
      *
      * By default ([[AtCallSite]]) only the fields accessible at the macro expansion point are returned - this is the
      * safe default for derivation, since the generated code (`instance.field`) has to compile at that point. Pass
      * [[Everywhere]] to keep only the fields accessible from any scope (public), or [[Anywhere]] to return ALL case
      * fields regardless of visibility (useful only for enumeration, not for generating field accesses).
      *
      * On Scala 2 a non-public case field `b` is read through the public synthetic accessor `b$access$1` that scalac
      * generates for it; the returned map is keyed by the declared field name (`b`) on both platforms, and visibility
      * filtering follows the declared field's visibility on both platforms as well.
      *
      * @since 0.1.0
      *
      * @param instance
      *   the instance whose case-field values to read
      * @param visibility
      *   which fields to include, by accessibility (default [[AtCallSite]])
      * @return
      *   an ordered map from declared field name to the `Expr` reading that field off `instance`
      */
    def caseFieldValuesAt(
        instance: Expr[A],
        visibility: Accessible = AtCallSite
    ): ListMap[String, Expr_??] = ListMap.from(caseFields.filter(_.isAvailable(visibility)).map { field =>
      (field match {
        case oi: Method.OnInstance if field.isNullary =>
          val afterInstance = oi.apply(instance.asInstanceOf[Expr[oi.Instance]])
          afterInstance match {
            case r: Method.Result[?] =>
              import r.Returned
              r.build() match {
                case Right(value) => CaseClass.declaredCaseFieldName(field.name) -> value.as_??
                case Left(error)  =>
                  throw new AssertionError(
                    s"Failed to get the value of the field ${field.name} of ${tpe.prettyPrint}: $error"
                  )
              }
            case other =>
              throw new AssertionError(
                s"Unexpected step after OnInstance for field ${field.name} of ${tpe.prettyPrint}: ${other.getClass.getSimpleName}"
              )
          }
        case method =>
          throw new AssertionError(
            s"Field ${method.name} of ${tpe.prettyPrint} is not nullary instance method: arity=${method.arity}, invocation=${method.asUntyped.invocation}"
          )
      }): @scala.annotation.nowarn
    })

    override def toString: String = s"CaseClass(${tpe.plainPrint})"

    override def equals(other: Any): Boolean = other match {
      case that: CaseClass[?] => tpe =:= that.tpe
      case _                  => false
    }
  }
  object CaseClass {

    /** On Scala 2 the case accessor of a non-public case field `b` is the public synthetic `b$access$N` method.
      * Normalizes such names back to the declared field name, so that e.g. [[CaseClass.caseFieldValuesAt]] is keyed
      * identically on Scala 2 and Scala 3.
      */
    private[Classes] val syntheticCaseAccessorName = "(.+)\\$access\\$\\d+".r
    private[Classes] def declaredCaseFieldName(name: String): String = name match {
      case syntheticCaseAccessorName(fieldName) => fieldName
      case _                                    => name
    }

    private type Result[A] = Option[CaseClass[A]]
    private lazy val unapplyCache = new Type.Cache[Result]
    def unapply[A](tpe: Type[A]): Option[CaseClass[A]] =
      unapplyCache.getOrPut(tpe) {
        if (tpe.isCaseClass || isGenericTuple(tpe)) tpe.primaryConstructor.map(new CaseClass(tpe, _))
        else None
      }

    private def isGenericTuple[A](tpe: Type[A]): Boolean =
      UntypedType.genericTupleElements(UntypedType.fromTyped(using tpe)).isDefined

    /** Parses a type as a [[CaseClass]].
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[CaseClass[A]] =
      unapply(Type[A]) match {
        case Some(cc) => ClassViewResult.Compatible(cc)
        case None     =>
          // `isCaseObject` misses a type alias of a case object, e.g. `EmptyTuple` (`= EmptyTuple.type`).
          if (
            Type.isCaseObject[A] || Type.isCaseVal[A] || (Type.isCase[A] && SingletonValue.unapply(Type[A]).isDefined)
          )
            ClassViewResult.Incompatible(
              s"${Type.prettyPrint[A]} is a singleton, use SingletonValue instead of CaseClass"
            )
          else if (!Type.isCase[A])
            ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is not a case class")
          else
            ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is a case type but has no primary constructor")
      }

    /** Building `new A(...)` from a case class view, started by [[CaseClass.construction]]. Immutable: every step
      * returns a new value, and nothing is built until a terminal is called.
      *
      * @since 0.5.0
      */
    final class Construction[A] private[hearth] (caseClass: CaseClass[A], val visibility: Accessible) {

      /** The accessibility the primary constructor needs ([[Accessible.AtCallSite]] by default: the generated
        * `new A(...)` has to compile where the macro expands).
        */
      def visibleAt(visibility: Accessible): Construction[A] = new Construction[A](caseClass, visibility)

      /** Builds `new A(...)`, resolving the arguments of the primary constructor with `makeArgument` one after another
        * (the first failure of `F` stops the resolution).
        *
        * @return
        *   `F` of the expression, or of the reason it could not be built (e.g. the constructor is not accessible)
        */
      def construct[F[_]: DirectStyle: Applicative](makeArgument: ConstructField[F]): F[Either[String, Expr[A]]] =
        caseClass.construct[F](makeArgument, visibility).map(_.toRight(inaccessible))

      /** Builds `new A(...)`, resolving the arguments of the primary constructor with `makeArgument` in parallel, so
        * that the failures of all arguments are combined.
        *
        * @return
        *   `F` of the expression, or of the reason it could not be built (e.g. the constructor is not accessible)
        */
      def parConstruct[F[_]: DirectStyle: Parallel](makeArgument: ConstructField[F]): F[Either[String, Expr[A]]] =
        caseClass.parConstruct[F](makeArgument, visibility).map(_.toRight(inaccessible))

      private def inaccessible: String =
        s"The primary constructor of ${caseClass.tpe.plainPrint} is not accessible for $visibility"

      override def toString: String = s"$caseClass.construction.visibleAt($visibility)"
    }

    /** Callback producing the `Expr` for one constructor field, in `F`; the dependently-typed SAM consumed by
      * `CaseClass.construct`/`CaseClass.parConstruct`.
      *
      * @since 0.1.0
      */
    @FunctionalInterface
    trait ConstructField[F[_]] {
      def apply(field: Parameter): F[Expr[field.tpe.Underlying]]
    }
    object ConstructField {

      /** Constructs a [[ConstructField]] from a function that produces an [[Expr_??]] for a given field.
        *
        * Works around the limitation of Scala 2, that Single Abstract Methods cannot be constructed from what should be
        * dependant duntion types (introduced only in Scala 3).
        *
        * @since 0.1.0
        */
      def apply[F[_]: Applicative](makeArgument: Parameter => F[Expr_??]): ConstructField[F] =
        new CaseClass.ConstructField[F] {

          def apply(field: Parameter): F[Expr[field.tpe.Underlying]] = makeArgument(field).map { eexpr =>
            import eexpr.{Underlying as ExprType, value as expr}
            import field.tpe.Underlying as FieldType
            expr.upcast[FieldType]
          }
        }
    }
  }

  /** Represents a sealed trait, Scala 3's enum, Java's enum, or a disjoint union type (Scala 3 only).
    *
    * It's a specialization of a [[Class]] that's aware, that there is a known set of children subtypes.
    * [[directChildren]] are the immediate subtypes and [[exhaustiveChildren]] the recursively-flattened leaf subtypes;
    * `matchOn`/`parMatchOn` build a `match` over them.
    *
    * There are two versions of `matchOn`. `matchOn(value)` is the simplified one, with a case for each direct child -
    * start with it. `matchOn(value, cases)` lets the macro decide what the cases are: how to treat nested sealed types
    * (e.g. use an instance for a whole nested type if there is one), what to group, which types have code provided by
    * users. See [[cases]].
    *
    * @since 0.1.0
    *
    * @param directChildren
    *   the immediate known subtypes, keyed by name
    */
  class Enum[A] private (
      tpe0: Type[A],
      val directChildren: ListMap[String, ??<:[A]]
  ) extends Class[A]()(using tpe0) {

    /** The recursively-flattened set of leaf subtypes (nested sealed hierarchies expanded), or `None` if `A` has no
      * known children.
      *
      * @since 0.1.0
      */
    lazy val exhaustiveChildren: Option[NonEmptyMap[String, ??<:[A]]] = tpe.exhaustiveChildren

    /** Children in the order their match cases have to be emitted.
      *
      * For sealed hierarchies/enumerations the declaration order is kept (cases are disjoint, order is irrelevant). For
      * union types the order matters: value/identity matches (precise) are emitted first, then TypeTest extractor cases
      * (total, user-provided discriminators for members a class test cannot tell apart), and runtime class tests last -
      * a class-tested value can only reach its case after every TypeTest-discriminated member had the chance to consume
      * it, so overlapping erasures cannot dispatch to the wrong branch.
      */
    private lazy val childrenInMatchOrder: List[(String, ??<:[A])] =
      if (!Type.isUnionType[A]) directChildren.toList
      else
        // $COVERAGE-OFF$ union types exist only on Scala 3
        directChildren.toList.sortBy { case (_, child) =>
          import child.Underlying as A0
          if (Type.isVal[A0] || Type.isObject[A0]) 0 // matched by value/identity
          else if (Type.unionMemberRequiresTypeTest[A, A0]) 1 // matched by user-provided TypeTest
          else 2 // matched by runtime class test
        } // sortBy is stable: members of the same group keep their declaration order
    // $COVERAGE-ON$

    private def matchCaseFor[A0: Type](name: String): MatchCase[Expr[A0]] =
      if (Type.isUnionType[A] && Type.unionMemberRequiresTypeTest[A, A0])
        // $COVERAGE-OFF$ TypeTest-discriminated union members exist only on Scala 3
        MatchCase.typeTestMatch[A, A0](name)
      // $COVERAGE-ON$
      // Use eqValue for enum vals with erased types (Scala 3 parameterless enum cases, Java enum vals)
      // but NOT for case objects where typeMatch preserves exhaustivity checking
      else if (Type.isVal[A0] && !Type.isObject[A0])
        Expr.singletonOf[A0] match {
          // $COVERAGE-OFF$ singletonOf returns Some only for Scala 3 enum vals, not testable on Scala 2
          case Some(singleton) => MatchCase.eqValue[A0](singleton, name)
          // $COVERAGE-ON$
          case None => MatchCase.typeMatch[A0](name)
        }
      else MatchCase.typeMatch[A0](name)

    /** Builds a `match` on `value`, one case per direct child subtype, delegating each case to `handle`, in `F`.
      *
      * This is the simplified version, for generating different code for each direct child, and a good one to start
      * with. A nested sealed type is a single child: `handle` may use an instance for it, or match on it again. Use the
      * version taking [[cases]] to:
      *   - treat the subtypes of nested sealed types like direct children, all of them or only when there is no
      *     instance for the nested type ([[Enum.Cases.expandWhere]]),
      *   - use code provided by users for chosen, also intermediate, types ([[Enum.Cases.withCasesFor]]),
      *   - handle several subtypes with the same code ([[Enum.Cases.groupWhere]]),
      *   - make the same decisions where there is no value to match on, e.g. in a decoder ([[Enum.Cases.toList]]).
      *
      * That version is also needed when several children share a simple name (here only one of them has a case), or
      * when `A` is a non-abstract sealed class (here its own instances have no case): otherwise they are a `MatchError`
      * at runtime.
      *
      * `handle` receives the value narrowed to the child subtype (`Expr_??<:[A]`) and returns the branch expression of
      * type `B`. Returns `None` if `A` has no children to match on. Cases are emitted in an order that keeps
      * overlapping union-type members from dispatching to the wrong branch (value/identity matches first, then TypeTest
      * extractors, then runtime class tests).
      *
      * @see
      *   `parMatchOn`
      *
      * @since 0.1.0
      *
      * @tparam F
      *   the effect the branch generation runs in
      * @tparam B
      *   the result type of the match
      * @param value
      *   the scrutinee to match on
      * @param handle
      *   produces the branch expression for one child subtype
      * @return
      *   `F` of `Some(match expression)`, or `F` of `None` if there are no children
      */
    def matchOn[F[_]: DirectStyle: Applicative, B: Type](
        value: Expr[A]
    )(handle: Expr_??<:[A] => F[Expr[B]]): F[Option[Expr[B]]] =
      childrenInMatchOrder
        .traverse { case (name, child) =>
          DirectStyle[F].scoped { runSafe =>
            import child.Underlying as A0
            matchCaseFor[A0](name).map { matched =>
              runSafe(handle(matched.as_??<:[A]))
            }
          }
        }
        .map { list =>
          NonEmptyList.fromList(list).map { cases =>
            MatchCase.matchOn(value)(cases.toNonEmptyVector)
          }
        }

    /** As `matchOn`, but generates the branches in parallel (`Parallel`) so their effects/errors are combined instead
      * of short-circuiting on the first failure.
      *
      * @see
      *   `matchOn`
      *
      * @since 0.1.0
      */
    def parMatchOn[F[_]: DirectStyle: Parallel, B: Type](
        value: Expr[A]
    )(handle: Expr_??<:[A] => F[Expr[B]]): F[Option[Expr[B]]] =
      childrenInMatchOrder
        .parTraverse { case (name, child) =>
          DirectStyle[F].scoped { runSafe =>
            import child.Underlying as A0
            matchCaseFor[A0](name).map { matched =>
              runSafe(handle(matched.as_??<:[A]))
            }
          }
        }
        .map { list =>
          NonEmptyList.fromList(list).map { cases =>
            MatchCase.matchOn(value)(cases.toNonEmptyVector)
          }
        }

    /** The starting point for `matchOn(value, cases)`: how a value of `A` is split into cases.
      *
      * Initially there is one case per direct child, like in `matchOn(value)`. It can be adjusted with
      * [[Enum.Cases.expandWhere]], [[Enum.Cases.withCasesFor]] and [[Enum.Cases.groupWhere]].
      *
      * Unlike [[directChildren]], subtypes that share a simple name are all present.
      *
      * @since 0.4.7
      */
    lazy val cases: Enum.Cases[A] = casesInOrder(ChildrenOrder.DeclarationWhenAvailable)

    /** Like [[cases]], but the children, also those of nested sealed types, are listed in the given [[ChildrenOrder]].
      *
      * Use [[ChildrenOrder.ByName]] when the order affects the result (e.g. in a schema, or in a list of names), since
      * on Scala 2 the order of [[cases]] depends on whether the sealed type was compiled in the same run.
      *
      * @since 0.4.7
      */
    def casesInOrder(order: ChildrenOrder): Enum.Cases[A] = Enum.Cases.ofDirectChildren[A](order)

    /** Creates a match case for each of `cases`, in `F`, without building the whole `match`.
      *
      * Useful when the type of the whole `match` depends on the results of all the cases. Otherwise use `matchOn`.
      *
      * Returns `Left` with the reason in the same cases as `matchOn` does.
      *
      * @see
      *   [[parMatchCases]]
      *
      * @since 0.4.7
      *
      * @tparam R
      *   what is computed for each case, turn it into `Expr[B]` (with `map`) before calling `matchOn` on the value
      */
    def matchCases[F[_]: DirectStyle: Applicative, R](
        cases: Enum.Cases[A]
    )(handle: Enum.Matched[A] => F[R]): F[Either[String, NonEmptyVector[MatchCase[R]]]] =
      matchCasesWith(cases)(_.traverse(matchCaseOf[F, R](_)(handle)))

    /** As [[matchCases]], but handles the cases in parallel (`Parallel`) so their effects/errors are combined instead
      * of short-circuiting on the first failure.
      *
      * @since 0.4.7
      */
    def parMatchCases[F[_]: DirectStyle: Parallel, R](
        cases: Enum.Cases[A]
    )(handle: Enum.Matched[A] => F[R]): F[Either[String, NonEmptyVector[MatchCase[R]]]] =
      matchCasesWith(cases)(_.parTraverse(matchCaseOf[F, R](_)(handle)))

    /** Builds a `match` on `value`, with the cases that the macro decided on, in `F`.
      *
      * This is the complete version of `matchOn(value)`. With unchanged [[cases]] it also has one case per direct
      * child, so it is worth using when the cases have to be configured: see [[Enum.Cases]] for what can be done. If
      * you only need to generate code for each direct child, `matchOn(value)` is simpler.
      *
      * Returns `Left` with the reason when there is no `match`: a non-abstract sealed class has instances that are not
      * supported (see [[Enum.Cases.withRemainders]]), or there are no cases. Nothing is reported, e.g. in `MIO` it can
      * be passed to `MIO.fail`.
      *
      * {{{
      * enumm.matchOn(value, enumm.cases.expandWhere(subtype => !hasInstance(subtype))) {
      *   case Enum.Matched.Subtype(_, matched) => ... // Expr_??<:[A]
      *   case Enum.Matched.Group(_, matched)   => ... // Expr[A]
      * }
      * }}}
      *
      * @see
      *   `parMatchOn`
      *
      * @since 0.4.7
      */
    def matchOn[F[_]: DirectStyle: Applicative, B: Type](
        value: Expr[A],
        cases: Enum.Cases[A]
    )(handle: Enum.Matched[A] => F[Expr[B]]): F[Either[String, Expr[B]]] =
      matchCases[F, Expr[B]](cases)(handle).map(_.map(MatchCase.matchOn(value)(_)))

    /** As `matchOn`, but handles the cases in parallel (`Parallel`) so their effects/errors are combined instead of
      * short-circuiting on the first failure.
      *
      * @since 0.4.7
      */
    def parMatchOn[F[_]: DirectStyle: Parallel, B: Type](
        value: Expr[A],
        cases: Enum.Cases[A]
    )(handle: Enum.Matched[A] => F[Expr[B]]): F[Either[String, Expr[B]]] =
      parMatchCases[F, Expr[B]](cases)(handle).map(_.map(MatchCase.matchOn(value)(_)))

    private def matchCasesWith[F[_]: Applicative, R](
        cases: Enum.Cases[A]
    )(matchCases: List[Enum.Case[A]] => F[List[MatchCase[R]]]): F[Either[String, NonEmptyVector[MatchCase[R]]]] =
      cases.unsupportedReason match {
        case Some(reason) => (Left(reason): Either[String, NonEmptyVector[MatchCase[R]]]).pure[F]
        case None         =>
          matchCases(cases.matchOrder).map { matchCases =>
            NonEmptyVector.fromVector(matchCases.toVector).toRight(s"${Type.prettyPrint[A]} has no cases to match on")
          }
      }

    /** The name of the matched value is visible in the generated code and in the errors mentioning it: `Parrot` is
      * named `parrot`, `JsonValue` - `jsonValue`, `JSONValue` - `jsonValue` and `JSON` - `json`.
      */
    private def valueName(enumCase: Enum.Case[A]): String = {
      val (capitals, rest) = enumCase.name.span(_.isUpper)
      if (!enumCase.name.exists(_.isLower)) enumCase.name.toLowerCase
      else if (capitals.length > 1 && rest.head.isLower) capitals.init.toLowerCase + capitals.last + rest
      else capitals.toLowerCase + rest
    }

    private def matchCaseOf[F[_]: DirectStyle, R](
        enumCase: Enum.Case[A]
    )(handle: Enum.Matched[A] => F[R]): F[MatchCase[R]] =
      DirectStyle[F].scoped { runSafe =>
        enumCase match {
          case subtype: Enum.Case.Subtype[A @unchecked] =>
            import subtype.tpe.Underlying as A0
            matchCaseFor[A0](valueName(subtype)).map { matched =>
              runSafe(handle(Enum.Matched.Subtype(subtype, matched.as_??<:[A])))
            }
          case group: Enum.Case.Group[A @unchecked] =>
            val alternatives = group.subtypes.map { subtype =>
              import subtype.tpe.Underlying as A0
              matchCaseFor[A0](valueName(subtype)).map(_ => ())
            }
            MatchCase.anyOf[A, Unit](alternatives.toNonEmptyVector, valueName(group)).map { matched =>
              runSafe(handle(Enum.Matched.Group(group, matched)))
            }
        }
      }

    override def toString: String = s"Enum(${Type.prettyPrint[A]})"

    override def equals(other: Any): Boolean = other match {
      case that: Enum[?] => tpe =:= that.tpe
      case _             => false
    }
  }
  object Enum {

    private type Result[A] = Option[Enum[A]]
    private lazy val unapplyCache = new Type.Cache[Result]
    def unapply[A](tpe: Type[A]): Option[Enum[A]] =
      unapplyCache.getOrPut(tpe) {
        // A Java enum read from a class file is flagged sealed on Scala 3 only once its constants are completed, which
        // listing its children does - so it cannot be told by `isSealed` before that.
        if (tpe.isSealed || tpe.isJavaEnum || tpe.isEnumeration || tpe.isUnionType)
          tpe.directChildren.filter(_.nonEmpty).map(children => new Enum(tpe, children))
        else None
      }

    /** Parses a type as an [[Enum]].
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[Enum[A]] =
      unapply(Type[A]) match {
        case Some(e) => ClassViewResult.Compatible(e)
        case None    =>
          if (Type.isSealed[A] || Type.isJavaEnum[A] || Type.isEnumeration[A] || Type.isUnionType[A]) {
            // For refused unions we might know an actionable reason (e.g. members that need a TypeTest) -
            // unionRefusalReason is Scala 3-only and always None on Scala 2.
            val reason = Type.unionRefusalReason[A].fold("")(r => s": $r")
            ClassViewResult.Incompatible(
              s"${Type.prettyPrint[A]} is sealed/enumeration/union but has no direct children$reason"
            )
          } else
            ClassViewResult.Incompatible(
              s"${Type.prettyPrint[A]} is not sealed, not an enumeration, and not a union type"
            )
      }

    /** What a single `case` of a generated `match` handles: one [[Case.Subtype]] or a whole [[Case.Group]] of them.
      *
      * It does not need a value to match on, so decoders, schemas, etc. can be generated from the same cases as
      * encoders.
      *
      * @since 0.4.7
      */
    sealed trait Case[A] {

      /** The simple name of the subtype, or the name which [[Cases.groupWhere]] gave to the group. */
      def name: String

      /** The subtypes handled by this case, exactly one for [[Case.Subtype]]. */
      def subtypes: NonEmptyList[Case.Subtype[A]]
    }
    object Case {

      /** A case for a single subtype: a leaf, or a nested sealed type handled as a whole.
        *
        * @since 0.4.7
        *
        * @param isRemainder
        *   whether `tpe` is a non-abstract sealed class, the children of which have their own cases, so this case is
        *   left only with the instances of `tpe` which are none of its children. It is passed to handlers only when
        *   [[Cases.withRemainders]] decided so
        */
      class Subtype[A] private[typed] (
          val name: String,
          val tpe: ??<:[A],
          val isRemainder: Boolean,
          private[typed] val isRequested: Boolean
      ) extends Case[A] {

        def subtypes: NonEmptyList[Subtype[A]] = NonEmptyList.one(this)

        private[typed] def isSameAs(that: Subtype[A]): Boolean = {
          import tpe.Underlying as This, that.tpe.Underlying as That
          Type[This] =:= Type[That]
        }
        private[typed] def isNarrowerThan(that: Subtype[A]): Boolean = {
          import tpe.Underlying as This, that.tpe.Underlying as That
          Type[This] <:< Type[That] && !(Type[This] =:= Type[That])
        }

        /** Whether [[Cases.expandWhere]] could replace it with its children: it is a sealed type or a Java enum, with
          * known children.
          */
        def canBeExpanded: Boolean = !isRemainder && Cases.hasChildren(this)

        override def toString: String = tpe.plainPrint + (if (isRemainder) " (remainder)" else "")

        override def equals(other: Any): Boolean = other match {
          case that: Subtype[?] =>
            val same = that.asInstanceOf[Subtype[A]]
            name == same.name && isRemainder == same.isRemainder && isSameAs(same)
          case _ => false
        }
        override def hashCode: Int = name.hashCode
      }

      /** A case for several subtypes, handled by the same code: `case value @ (_: A1 | _: A2) => ...`.
        *
        * @since 0.4.7
        */
      class Group[A] private[typed] (val name: String, val subtypes: NonEmptyList[Subtype[A]]) extends Case[A] {

        override def toString: String = s"$name(${subtypes.mkString(" | ")})"

        override def equals(other: Any): Boolean = other match {
          case that: Group[?] => name == that.name && subtypes.toList == that.subtypes.toList
          case _              => false
        }
        override def hashCode: Int = name.hashCode
      }
    }

    /** An immutable split of all the values of `A` into [[Case]]s, obtained from [[Enum.cases]].
      *
      * Whichever way it is adjusted:
      *   - every value of `A` has a case (unless [[withRemainders]] decided otherwise), and no case is unreachable: a
      *     subtype covered by a case of its supertype (e.g. of a nested sealed trait) has no case of its own, unless it
      *     was asked for with [[withCasesFor]],
      *   - [[toList]] is in the order of the children, the `match` has them in the order in which they have to be
      *     matched: a subtype before its supertype,
      *   - subtypes that no value of `A` can have (`case class Lit(value: Int) extends Expr[Int]` in `Expr[String]`)
      *     have no case.
      *
      * When a class extends two nested sealed traits, and both of them have a case, the first one handles it.
      *
      * In macros for type classes of `F[_]` use it on `F[A]` for the type parameter `A` of the generated method, not on
      * a placeholder like `F[Any]`: a subtype of `F[Int]` is possible for an unknown `A`, but not for `Any`.
      *
      * Two splits are equal when they have equal cases in the same order.
      *
      * @since 0.4.7
      */
    final class Cases[A] private (
        all: List[Case[A]],
        allInMatchOrder: List[Case[A]],
        order: ChildrenOrder,
        private[typed] val remainderPolicy: ??<:[A] => RemainderPolicy
    )(implicit A: Type[A]) {

      /** The cases, in the order of the children, after the ones requested with [[withCasesFor]]. */
      lazy val toList: List[Case[A]] = all.filterNot(isSkipped)
      private[typed] lazy val matchOrder: List[Case[A]] = allInMatchOrder.filterNot(isSkipped)

      private def isSkipped(enumCase: Case[A]): Boolean = enumCase match {
        case subtype: Case.Subtype[A @unchecked] =>
          subtype.isRemainder && remainderPolicy(subtype.tpe) == RemainderPolicy.Skip
        case _ => false
      }

      /** All the subtypes handled by the cases, also by the groups, in the same order. */
      def subtypes: List[Case.Subtype[A]] = toList.flatMap(_.subtypes.toList)

      /** Why `matchOn` and `matchCases` would return `Left`, although there are some cases: the non-abstract sealed
        * classes that are [[RemainderPolicy.Fail]]. Useful when there is no value to match on.
        *
        * @since 0.4.7
        */
      def unsupportedReason: Option[String] = {
        val classes = toList.collect {
          case subtype: Case.Subtype[A @unchecked]
              if subtype.isRemainder && remainderPolicy(subtype.tpe) == RemainderPolicy.Fail =>
            subtype.tpe.prettyPrint
        }
        if (classes.isEmpty) None
        else
          Some(
            s"${classes.mkString(", ")}: a sealed class that is not abstract can have instances which are none of its " +
              "subtypes, and they are not supported here. Make it abstract, or (if instances of nested types are used) " +
              "provide an instance for it"
          )
      }

      /** Decides what to do with the instances of each non-abstract sealed class that are none of its children - with
        * the cases that are [[Case.Subtype.isRemainder remainders]]. Without it all of them are
        * [[RemainderPolicy.Fail]].
        *
        * {{{
        * cases.withRemainders { tpe =>
        *   import tpe.Underlying as SealedClass
        *   if (CaseClass.parse[SealedClass].toOption.isDefined) Enum.RemainderPolicy.Handle
        *   else Enum.RemainderPolicy.Fail
        * }
        * }}}
        *
        * The remainders put into a group by [[groupWhere]] are handled with that group, so they are not affected.
        *
        * @since 0.4.7
        */
      def withRemainders(policy: ??<:[A] => RemainderPolicy): Cases[A] =
        new Cases[A](all, allInMatchOrder, order, policy)

      /** Replaces every nested sealed type accepted by `predicate` with its children, recursively.
        *
        * `predicate` is asked only about subtypes that [[Case.Subtype.canBeExpanded can be expanded]]. Groups and the
        * types passed to [[withCasesFor]] are left as they are.
        *
        * {{{
        * // a nested sealed trait with its own instance is a single case, without one it is replaced by its children
        * enumm.cases.expandWhere(subtype => !hasInstance(subtype))
        * }}}
        *
        * @since 0.4.7
        */
      def expandWhere(predicate: ??<:[A] => Boolean): Cases[A] = {
        def expand(subtype: Case.Subtype[A]): List[Case[A]] =
          if (subtype.isRemainder || subtype.isRequested) List(subtype)
          else
            Cases.nestedChildren(subtype, order) match {
              case children if children.nonEmpty && predicate(subtype.tpe) =>
                import subtype.tpe.Underlying as Subtype
                val remainder =
                  if (Type.isAbstract[Subtype]) Nil
                  else List(new Case.Subtype[A](subtype.name, subtype.tpe, isRemainder = true, isRequested = false))
                children.flatMap(expand) ++ remainder
              case _ => List(subtype)
            }
        Cases.normalized(
          all.flatMap {
            case subtype: Case.Subtype[A @unchecked] => expand(subtype)
            case group                               => List(group)
          },
          order,
          remainderPolicy
        )
      }

      /** Replaces every nested sealed type with its children, recursively, so that only leaves are left.
        *
        * @since 0.4.7
        */
      def expandAll: Cases[A] = expandWhere(_ => true)

      /** Gives each of `types` its own case, which handles all its values: the cases that it covers are removed.
        *
        * `types` do not have to be listed as children: an intermediate trait that is not sealed, or `A` itself can be
        * used as well. If one of them is a subtype of another, the narrower one is matched first, whatever the order in
        * `types`. The types that are not subtypes of `A` are ignored, since no value of `A` could match them.
        *
        * @since 0.4.7
        */
      def withCasesFor(types: List[??]): Cases[A] = {
        val requested = types.collect {
          case tpe if { import tpe.Underlying as Requested; Type[Requested] <:< A } =>
            import tpe.Underlying as Requested
            new Case.Subtype[A](
              name = all
                .flatMap(_.subtypes.toList)
                .find { subtype =>
                  import subtype.tpe.Underlying as Subtype
                  Type[Subtype] =:= Type[Requested]
                }
                .fold(Type[Requested].shortName)(_.name),
              tpe = Type[Requested].asInstanceOf[Type[A]].as_??<:[A],
              isRemainder = false,
              isRequested = true
            )
        }
        Cases.normalized(requested ++ all, order, remainderPolicy)
      }

      /** Merges the subtypes for which `groupOf` returned the same name into one case.
        *
        * The subtypes for which it returned `None` keep their own cases, and existing groups are only added to.
        *
        * Fails (with an `AssertionError`) if the groups cannot be put in any order: some subtype from the first one
        * would have to be matched before the second one, and the other way round.
        *
        * @since 0.4.7
        */
      def groupWhere(groupOf: ??<:[A] => Option[String]): Cases[A] = {
        val merged = all.foldLeft(Vector.empty[Case[A]]) { (cases, added) =>
          val groupName = added match {
            case subtype: Case.Subtype[A @unchecked] => groupOf(subtype.tpe)
            case group                               => Some(group.name)
          }
          groupName.fold(cases :+ added) { name =>
            cases.indexWhere {
              case group: Case.Group[A @unchecked] => group.name == name
              case _                               => false
            } match {
              case -1    => cases :+ new Case.Group[A](name, added.subtypes)
              case index => cases.updated(index, new Case.Group[A](name, cases(index).subtypes ++ added.subtypes))
            }
          }
        }
        Cases.normalized(merged.toList, order, remainderPolicy)
      }

      /** The case which handles all the values of `B`, if there is a single one.
        *
        * @since 0.4.7
        */
      def caseOf[B: Type]: Option[Case[A]] = matchOrder.find(_.subtypes.toList.exists { subtype =>
        import subtype.tpe.Underlying as Subtype
        if (subtype.isRemainder) Type[B] =:= Type[Subtype] else Type[B] <:< Type[Subtype]
      })

      override def toString: String = s"Cases(${toList.mkString(", ")})"

      override def equals(other: Any): Boolean = other match {
        case that: Cases[?] => toList == that.toList
        case _              => false
      }
      override def hashCode: Int = toList.hashCode
    }
    object Cases {

      private[typed] def ofDirectChildren[A: Type](order: ChildrenOrder): Cases[A] = {
        val isOneOfItsValues = Type.isSealed[A] && !Type.isAbstract[A] && !Type.isJavaEnum[A] && !isSingleton[A]
        val remainder =
          if (isOneOfItsValues)
            List(
              new Case.Subtype[A](Type[A].shortName, Type[A].as_??<:[A], isRemainder = true, isRequested = false)
            )
          else Nil
        normalized(childrenOf[A, A](order) ++ remainder, order, _ => RemainderPolicy.Fail)
      }

      /** Children of `Parent` (a subtype of `A`) which some value of `A` could have. */
      private def childrenOf[A: Type, Parent: Type](order: ChildrenOrder): List[Case.Subtype[A]] =
        Type.directChildrenInOrder[Parent](order).getOrElse(Nil).collect {
          case (name, child) if { import child.Underlying as Child; isPossible[A, Child] } =>
            import child.Underlying as Child
            new Case.Subtype[A](
              name,
              Type[Child].asInstanceOf[Type[A]].as_??<:[A],
              isRemainder = false,
              isRequested = false
            )
        }

      private def isSingleton[A: Type]: Boolean =
        // The type symbol of an enum's case without parameters is the sealed enum itself.
        Type.isObject[A] || Type.isVal[A] || Type.isJavaEnumValue[A]

      private def nestedChildren[A: Type](subtype: Case.Subtype[A], order: ChildrenOrder): List[Case.Subtype[A]] = {
        import subtype.tpe.Underlying as Subtype
        if (isExpandable[Subtype]) childrenOf[A, Subtype](order) else Nil
      }

      private[typed] def hasChildren[A](subtype: Case.Subtype[A]): Boolean = {
        import subtype.tpe.Underlying as Subtype
        isExpandable[Subtype] && Type.directChildrenList[Subtype].exists(_.nonEmpty)
      }

      private def isExpandable[A: Type]: Boolean =
        (Type.isSealed[A] || Type.isJavaEnum[A]) && !isSingleton[A] && !Type.isEnumeration[A]

      /** Only type arguments can make a child impossible, and only when all of them are known: a child not conforming
        * to `Parent[X]` for an abstract `X` might still be one of its values at runtime.
        */
      private def isPossible[A: Type, Child: Type]: Boolean = {
        def areKnown(args: List[UntypedType]): Boolean = args.forall(arg => arg.isClass && areKnown(arg.typeArguments))
        val arguments = Type[A].asUntyped.typeArguments
        Type.isUnionType[A] || arguments.isEmpty || !areKnown(arguments) ||
        !areKnown(Type[Child].asUntyped.typeArguments) || Type[Child] <:< Type[A]
      }

      private[typed] def normalized[A: Type](
          cases: List[Case[A]],
          order: ChildrenOrder,
          remainderPolicy: ??<:[A] => RemainderPolicy
      ): Cases[A] = {
        val uncovered = withoutCovered(cases)
        new Cases[A](uncovered, inMatchOrder(uncovered), order, remainderPolicy)
      }

      private def withoutCovered[A](cases: List[Case[A]]): List[Case[A]] = {
        val all = cases.flatMap(_.subtypes.toList).zipWithIndex
        val kept = all.collect {
          case (subtype, index) if !all.exists { case (other, otherIndex) =>
                otherIndex != index && !other.isRemainder && {
                  if (subtype.isSameAs(other))
                    // Of several cases for the same type the requested one is left, or the first one if there is none.
                    // Values of a Java enum might all have the same type, then they differ only by a name.
                    subtype.isRemainder || (subtype.isRequested == other.isRequested && otherIndex < index &&
                      (subtype.isRequested || subtype.name == other.name)) ||
                    (other.isRequested && !subtype.isRequested)
                  else !subtype.isRequested && subtype.isNarrowerThan(other)
                }
              } =>
            subtype
        }
        def isKept(subtype: Case.Subtype[A]): Boolean = kept.exists(_ eq subtype)
        cases.flatMap {
          case subtype: Case.Subtype[A @unchecked] => if (isKept(subtype)) List(subtype) else Nil
          case group                               =>
            NonEmptyList.fromList(group.subtypes.toList.filter(isKept)).map(new Case.Group[A](group.name, _)).toList
        }
      }

      /** Members of a union type matched by value go first, then the ones matched by TypeTests, and by class the last,
        * so that a class test does not accept a value which another member's TypeTest would.
        */
      private def unionMatchOrder[A: Type](subtype: Case.Subtype[A]): Int = {
        import subtype.tpe.Underlying as Subtype
        if (!Type.isUnionType[A] || isSingleton[Subtype]) 0
        else if (Type.unionMemberRequiresTypeTest[A, Subtype]) 1
        else 2
      }

      private def inMatchOrder[A: Type](cases: List[Case[A]]): List[Case[A]] = {
        // After removing the covered ones, only a requested subtype might be narrower than some other, and only a
        // remainder might have narrower ones which were not requested.
        def hasToPrecede(first: Case[A], second: Case[A]): Boolean = first.subtypes.toList.exists { a =>
          second.subtypes.toList.exists { b =>
            (a.isRequested || b.isRemainder) && a.isNarrowerThan(b)
          }
        }
        val indexed = cases.sortBy(_.subtypes.toList.map(unionMatchOrder(_)).max).toVector
        val predecessors = indexed.indices.map { index =>
          indexed.indices.filter(other => other != index && hasToPrecede(indexed(other), indexed(index))).toSet
        }
        @scala.annotation.tailrec
        def loop(pending: List[Int], ordered: Vector[Int]): Vector[Int] =
          if (pending.isEmpty) ordered
          else
            pending.find(index => !pending.exists(predecessors(index))) match {
              case Some(next) => loop(pending.filterNot(_ == next), ordered :+ next)
              case None       =>
                assertionFailed(
                  "Cases cannot be matched in any order, since each of them has a subtype that has to be matched before " +
                    s"another one, group them differently: ${pending.map(indexed(_)).mkString(", ")}"
                )
            }
        loop(indexed.indices.toList, Vector.empty).map(indexed(_)).toList
      }
    }

    /** What to do with the instances of a non-abstract sealed class that are none of its children, see
      * [[Cases.withRemainders]].
      *
      * @since 0.4.7
      */
    sealed trait RemainderPolicy extends Product with Serializable
    object RemainderPolicy {

      /** There is no `match`: `matchOn` and `matchCases` return `Left` with the reason, without calling the handler.
        * How to report it is up to the caller.
        *
        * To report it together with the errors of other cases, use [[Handle]] and fail in the handler.
        */
      case object Fail extends RemainderPolicy

      /** Pass it to the handler, as a [[Matched.Subtype]] with [[Case.Subtype.isRemainder]].
        *
        * The handler should treat it as a class which is not sealed (a case class, a Java bean, ...): deriving the code
        * for a sealed type again would never end.
        */
      case object Handle extends RemainderPolicy

      /** Do not generate a case: such an instance will be a `MatchError` at runtime. */
      case object Skip extends RemainderPolicy
    }

    /** A [[Case]] together with the value that it matched, passed to the handlers of `matchOn` and [[Enum.matchCases]].
      *
      * @since 0.4.7
      */
    sealed trait Matched[A] extends Product with Serializable
    object Matched {

      /** The value is already typed as the matched subtype. */
      class Subtype[A] private[hearth] (val matchedCase: Case.Subtype[A], val value: Expr_??<:[A]) extends Matched[A] {
        override def productPrefix: String = "Subtype"
        override def productArity: Int = 2
        override def productElement(n: Int): Any = n match {
          case 0 => matchedCase; case 1 => value; case _ => throw new IndexOutOfBoundsException(n.toString)
        }
        override def canEqual(that: Any): Boolean = that.isInstanceOf[Subtype[?]]
        override def equals(other: Any): Boolean = other match {
          case that: Subtype[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
          case _                => false
        }
        override def hashCode: Int = (productPrefix, productIterator.toList).##
        override def toString: String = scala.runtime.ScalaRunTime._toString(this)
      }
      object Subtype {
        @deprecated("Subtype is created by Hearth; it will not be constructible in 1.0", "0.5.0")
        def apply[A](matchedCase: Case.Subtype[A], value: Expr_??<:[A]): Subtype[A] = new Subtype[A](matchedCase, value)

        /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
        def unapply[A](value: Subtype[A]): Some[(Case.Subtype[A], Expr_??<:[A])] = Some(
          (value.matchedCase, value.value)
        )
      }

      /** The value is typed as `A`, since it might be of any of the grouped subtypes. */
      class Group[A] private[hearth] (val matchedCase: Case.Group[A], val value: Expr[A]) extends Matched[A] {

        /** The value typed as `B`, available when every grouped subtype is a subtype of `B`.
          *
          * @since 0.4.7
          */
        def valueAs[B: Type](implicit A: Type[A]): Option[Expr[B]] =
          if (A <:< Type[B]) Some(value.asInstanceOf[Expr[B]])
          else if (
            matchedCase.subtypes.toList.forall { subtype =>
              import subtype.tpe.Underlying as Grouped
              Type[Grouped] <:< Type[B]
            }
          ) Some(cast[A, B](value))
          else None

        /** The value typed as the union of the grouped subtypes. Always `None` on Scala 2, which has no union types.
          *
          * @since 0.4.7
          */
        def valueAsUnion(implicit A: Type[A]): Option[Expr_??<:[A]] =
          UntypedType
            .unionOf(matchedCase.subtypes.map { subtype =>
              import subtype.tpe.Underlying as Grouped
              Type[Grouped].asUntyped
            })
            .map { union =>
              val Union: Type[A] = union.asTyped[A]
              cast[A, A](value)(A, Union).as_??<:[A](Union)
            }

        private def cast[From: Type, To: Type](expr: Expr[From]): Expr[To] = Expr.quote {
          Expr.splice(expr).asInstanceOf[To]
        }
        override def productPrefix: String = "Group"
        override def productArity: Int = 2
        override def productElement(n: Int): Any = n match {
          case 0 => matchedCase; case 1 => value; case _ => throw new IndexOutOfBoundsException(n.toString)
        }
        override def canEqual(that: Any): Boolean = that.isInstanceOf[Group[?]]
        override def equals(other: Any): Boolean = other match {
          case that: Group[?] => that.canEqual(this) && productIterator.sameElements(that.productIterator)
          case _              => false
        }
        override def hashCode: Int = (productPrefix, productIterator.toList).##
        override def toString: String = scala.runtime.ScalaRunTime._toString(this)
      }
      object Group {
        @deprecated("Group is created by Hearth; it will not be constructible in 1.0", "0.5.0")
        def apply[A](matchedCase: Case.Group[A], value: Expr[A]): Group[A] = new Group[A](matchedCase, value)

        /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
        def unapply[A](value: Group[A]): Some[(Case.Group[A], Expr[A])] = Some((value.matchedCase, value.value))
      }
    }
  }

  /** Represents a Java bean.
    *
    * It's a specialization of a [[Class]] that's aware, that there is a default constructor and it's methods should
    * have Java Bean getters and setters ([[beanGetters]]/[[beanSetters]]). Construct instances with
    * [[constructWithoutSetters]] (default constructor only) or `constructWithSetters` (default constructor plus setter
    * calls).
    *
    * @since 0.1.0
    */
  class JavaBean[A] private (
      tpe0: Type[A],
      val defaultConstructor: Method
  ) extends Class[A]()(using tpe0) {

    lazy val beanGetters: List[Method] = sortedMethodsMatching(_.isJavaGetter)
    lazy val beanSetters: List[Method] = sortedMethodsMatching(_.isJavaSetter)

    /** Builds `new A()` via the default constructor, applying no setters.
      *
      * @since 0.1.0
      *
      * @param visibility
      *   the accessibility required of the default constructor (default [[Everywhere]])
      * @return
      *   `Some(new A())`, or `None` if the default constructor is not accessible under `visibility`
      */
    @deprecated("use construction.visibleAt(visibility).constructWithoutSetters", "0.5.0")
    def constructWithoutSetters(visibility: Accessible = Everywhere): Option[Expr[A]] =
      if (!defaultConstructor.isAvailable(visibility)) Option.empty[Expr[A]]
      else {
        val result =
          applyAndBuild(defaultConstructor, Map.empty)
            .getOrElse(throw new AssertionError(s"Failed to call the default constructor of ${tpe.prettyPrint}"))
        import result.Underlying
        Some(result.value.upcast[A])
      }

    /** Builds the bean via [[constructWithoutSetters]], then applies each JavaBean setter with a value obtained from
      * `setField`, in `F`.
      *
      * Returns `None` when the default constructor is not accessible under `visibility`.
      *
      * @since 0.1.0
      *
      * @tparam F
      *   the effect the setter-value resolution runs in
      * @param setField
      *   produces the `Expr` to pass to one setter (see [[JavaBean.SetField]])
      * @param visibility
      *   the accessibility required of the default constructor (default [[Everywhere]])
      * @return
      *   `F` of `Some(bean)`, or `F` of `None` if the default constructor is inaccessible under `visibility`
      */
    @deprecated("use construction.visibleAt(visibility).construct[F](setField)", "0.5.0")
    def constructWithSetters[F[_]: DirectStyle: Applicative](
        setField: JavaBean.SetField[F],
        visibility: Accessible = Everywhere
    ): F[Option[Expr[A]]] =
      constructWithoutSetters(visibility).traverse[F, Expr[A]] { constructorExpr =>
        ValDefs
          .createVal(constructorExpr)
          .traverse { constructorResult =>
            beanSetters
              .traverse(applySetters(constructorResult, setField))
              .map(combineSetterResults(constructorResult))
          }
          .map(_.close)
      }

    /** As the primary `constructWithSetters` overload, but takes a plain `(String, Parameter) => F[Expr_??]` callback
      * and uses the default [[Everywhere]] visibility.
      *
      * @since 0.1.0
      */
    @deprecated(
      "use construction.visibleAt(Accessible.Everywhere).construct[F](JavaBean.SetField(setField))",
      "0.5.0"
    )
    def constructWithSetters[F[_]: DirectStyle: Applicative](
        setField: (String, Parameter) => F[Expr_??]
    ): F[Option[Expr[A]]] =
      constructWithSetters(JavaBean.SetField.apply[F](setField))

    @deprecated("use construction.visibleAt(visibility).parConstruct[F](setField)", "0.5.0")
    def parConstructWithSetters[F[_]: DirectStyle: Parallel](
        setField: JavaBean.SetField[F],
        visibility: Accessible = Everywhere
    ): F[Option[Expr[A]]] =
      constructWithoutSetters(visibility).traverse[F, Expr[A]] { constructorExpr =>
        ValDefs
          .createVal(constructorExpr)
          .parTraverse { constructorResult =>
            beanSetters
              .parTraverse(applySetters(constructorResult, setField))
              .map(combineSetterResults(constructorResult))
          }
          .map(_.close)
      }
    @deprecated(
      "use construction.visibleAt(Accessible.Everywhere).parConstruct[F](JavaBean.SetField(setField))",
      "0.5.0"
    )
    def parConstructWithSetters[F[_]: DirectStyle: Parallel](
        setField: (String, Parameter) => F[Expr_??]
    ): F[Option[Expr[A]]] =
      parConstructWithSetters(JavaBean.SetField.apply[F](setField))

    /** Starts building the bean: choose the accessibility the default constructor needs with
      * [[JavaBean.Construction.visibleAt]], then build it with the setters called with values from a callback
      * ([[JavaBean.Construction.construct]], [[JavaBean.Construction.parConstruct]]) or without calling them
      * ([[JavaBean.Construction.constructWithoutSetters]]).
      *
      * The result says why nothing was built instead of an empty `Option`. Later options (e.g. other setter
      * conventions, such as fluent `withX` methods) become new steps.
      *
      * @since 0.5.0
      */
    final def construction: JavaBean.Construction[A] = new JavaBean.Construction[A](this, Accessible.AtCallSite)

    private def applySetters[F[_]: DirectStyle](constructorResult: Expr[A], setField: JavaBean.SetField[F])(
        setter: Method
    ): F[Expr[Unit]] = {
      val (name, param) = setter.totalParameters.flatten.head
      import param.tpe.Underlying
      DirectStyle[F].scoped { runSafe =>
        val value = runSafe(setField(name, param))
        val afterInstance = setter match {
          case oi: Method.OnInstance => oi.apply(constructorResult.asInstanceOf[Expr[oi.Instance]])
          case other                 =>
            throw new AssertionError(
              s"Setter ${setter.name} of ${tpe.prettyPrint} is not an instance method: ${other.getClass.getSimpleName}"
            )
        }
        applyAndBuild(afterInstance, Map(name -> value.as_??)) match {
          case Right(unitResult) =>
            import unitResult.Underlying as UnitType
            unitResult.value.upcast(using implicitly[Type[UnitType]], Type.of[Unit])
          case Left(error) =>
            throw new AssertionError(
              s"Failed to call the setter ${setter.name} of ${tpe.prettyPrint}: $error"
            )
        }
      }
    }

    private def combineSetterResults[A0: Type](constructorResult: Expr[A0])(setterResults: List[Expr[Unit]]): Expr[A0] =
      setterResults.toVector
        .foldRight(constructorResult) { (setterResult, acc) =>
          // TODO: On Scala 2 the nested blocks look ugly when printed - but it's harmless.
          Expr.quote {
            Expr.splice(setterResult)
            Expr.splice(acc)
          }
        }

    override def toString: String = s"JavaBean(${tpe.plainPrint})"

    override def equals(other: Any): Boolean = other match {
      case that: JavaBean[?] => tpe =:= that.tpe
      case _                 => false
    }
  }
  object JavaBean {

    private type Result[A] = Option[JavaBean[A]]
    private lazy val unapplyCache = new Type.Cache[Result]
    def unapply[A](tpe: Type[A]): Option[JavaBean[A]] =
      unapplyCache.getOrPut(tpe) {
        if (tpe.isJavaBean) tpe.defaultConstructor.map(new JavaBean(tpe, _))
        else None
      }

    /** Parses a type as a [[JavaBean]].
      *
      * @since 0.3.0
      */
    def parse[A: Type]: ClassViewResult[JavaBean[A]] =
      unapply(Type[A]) match {
        case Some(jb) => ClassViewResult.Compatible(jb)
        case None     =>
          if (Type.isPlainOldJavaObject[A] && !Type.isObject[A])
            ClassViewResult.Incompatible(
              s"${Type.prettyPrint[A]} is a POJO but has no public default constructor"
            )
          else
            ClassViewResult.Incompatible(s"${Type.prettyPrint[A]} is not a plain old Java object")
      }

    /** Building a bean from a Java Bean view, started by [[JavaBean.construction]]. Immutable: every step returns a new
      * value, and nothing is built until a terminal is called.
      *
      * @since 0.5.0
      */
    final class Construction[A] private[hearth] (bean: JavaBean[A], val visibility: Accessible) {

      /** The accessibility the default constructor needs ([[Accessible.AtCallSite]] by default). */
      def visibleAt(visibility: Accessible): Construction[A] = new Construction[A](bean, visibility)

      /** Builds `new A()` without calling any setter. */
      def constructWithoutSetters: Either[String, Expr[A]] =
        bean.constructWithoutSetters(visibility).toRight(inaccessible)

      /** Builds `new A()` and calls every setter with the value from `setField`, resolved one after another. */
      def construct[F[_]: DirectStyle: Applicative](setField: SetField[F]): F[Either[String, Expr[A]]] =
        bean.constructWithSetters[F](setField, visibility).map(_.toRight(inaccessible))

      /** Builds `new A()` and calls every setter with the value from `setField`, resolved in parallel, so that the
        * failures of all setters are combined.
        */
      def parConstruct[F[_]: DirectStyle: Parallel](setField: SetField[F]): F[Either[String, Expr[A]]] =
        bean.parConstructWithSetters[F](setField, visibility).map(_.toRight(inaccessible))

      private def inaccessible: String =
        s"The default constructor of ${bean.tpe.plainPrint} is not accessible for $visibility"

      override def toString: String = s"$bean.construction.visibleAt($visibility)"
    }

    @FunctionalInterface
    trait SetField[F[_]] {
      def apply(name: String, input: Parameter): F[Expr[input.tpe.Underlying]]
    }
    object SetField {

      /** Constructs a [[SetField]] from a function that produces an [[Expr_??]] for a given field.
        *
        * Works around the limitation of Scala 2, that Single Abstract Methods cannot be constructed from what should be
        * dependant duntion types (introduced only in Scala 3).
        *
        * @since 0.1.0
        */
      def apply[F[_]: Applicative](makeArgument: (String, Parameter) => F[Expr_??]): SetField[F] =
        new JavaBean.SetField[F] {
          def apply(name: String, input: Parameter): F[Expr[input.tpe.Underlying]] = makeArgument(name, input).map {
            eexpr =>
              import eexpr.{Underlying as ExprType, value as expr}
              import input.tpe.Underlying as FieldType
              expr.upcast[FieldType]
          }
        }
    }
  }

  /** A reason an [[AnonymousInstance]] cannot be parsed or constructed; [[message]] renders the user-facing string
    * (surfaced through [[ClassViewResult.Incompatible]] on parse, or the `Left` errors of
    * `AnonymousInstance.construct`).
    *
    * The cases are:
    *   - [[AnonymousInstanceError.TypeIsFinal]] / [[AnonymousInstanceError.TypeIsSealed]] /
    *     [[AnonymousInstanceError.TypeInaccessible]] — the base type cannot be subtyped anonymously,
    *   - [[AnonymousInstanceError.MultipleClassParents]] — more than one non-trait parent was requested,
    *   - [[AnonymousInstanceError.ConstructorInaccessible]] — the (single) class parent has no accessible constructor,
    *   - [[AnonymousInstanceError.MissingRequiredOverride]] — an abstract member was left without an override,
    *   - [[AnonymousInstanceError.CannotOverrideFinalMethod]] — an override was supplied for a `final` member,
    *   - [[AnonymousInstanceError.DiamondConflict]] — inherited conflicting implementations were not resolved,
    *   - [[AnonymousInstanceError.MissingTypeMemberDefinition]] — an abstract type member was left without a
    *     definition.
    *
    * @since 0.4.0
    */
  sealed trait AnonymousInstanceError extends Product with Serializable {
    def message: String
  }
  object AnonymousInstanceError {

    class TypeIsFinal private[hearth] (val tpe: ??) extends AnonymousInstanceError {
      def message: String = s"Cannot create anonymous instance of final type ${tpe.plainPrint}"
      override def productPrefix: String = "TypeIsFinal"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => tpe; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[TypeIsFinal]
      override def equals(other: Any): Boolean = other match {
        case that: TypeIsFinal => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                 => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object TypeIsFinal {
      @deprecated("TypeIsFinal is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(tpe: ??): TypeIsFinal = new TypeIsFinal(tpe)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: TypeIsFinal): Some[??] = Some(value.tpe)
    }

    class TypeIsSealed private[hearth] (val tpe: ??) extends AnonymousInstanceError {
      def message: String = s"Cannot create anonymous instance of sealed type ${tpe.plainPrint}"
      override def productPrefix: String = "TypeIsSealed"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => tpe; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[TypeIsSealed]
      override def equals(other: Any): Boolean = other match {
        case that: TypeIsSealed => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                  => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object TypeIsSealed {
      @deprecated("TypeIsSealed is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(tpe: ??): TypeIsSealed = new TypeIsSealed(tpe)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: TypeIsSealed): Some[??] = Some(value.tpe)
    }

    class TypeInaccessible private[hearth] (val tpe: ??) extends AnonymousInstanceError {
      def message: String = s"Type ${tpe.plainPrint} is not accessible at the call site"
      override def productPrefix: String = "TypeInaccessible"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => tpe; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[TypeInaccessible]
      override def equals(other: Any): Boolean = other match {
        case that: TypeInaccessible => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                      => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object TypeInaccessible {
      @deprecated("TypeInaccessible is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(tpe: ??): TypeInaccessible = new TypeInaccessible(tpe)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: TypeInaccessible): Some[??] = Some(value.tpe)
    }

    class ConstructorInaccessible private[hearth] (val tpe: ??, val constructor: Method)
        extends AnonymousInstanceError {
      def message: String =
        s"No accessible constructor for ${tpe.plainPrint}: ${constructor.asUntyped.plainPrint(tpe.asUntyped)}"
      override def productPrefix: String = "ConstructorInaccessible"
      override def productArity: Int = 2
      override def productElement(n: Int): Any = n match {
        case 0 => tpe; case 1 => constructor; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[ConstructorInaccessible]
      override def equals(other: Any): Boolean = other match {
        case that: ConstructorInaccessible => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                             => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object ConstructorInaccessible {
      @deprecated("ConstructorInaccessible is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(tpe: ??, constructor: Method): ConstructorInaccessible = new ConstructorInaccessible(tpe, constructor)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: ConstructorInaccessible): Some[(??, Method)] = Some((value.tpe, value.constructor))
    }

    class MultipleClassParents private[hearth] (val types: List[??]) extends AnonymousInstanceError {
      def message: String =
        s"At most one class parent allowed, got: ${types.map(_.plainPrint).mkString(", ")}"
      override def productPrefix: String = "MultipleClassParents"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => types; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[MultipleClassParents]
      override def equals(other: Any): Boolean = other match {
        case that: MultipleClassParents => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                          => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object MultipleClassParents {
      @deprecated("MultipleClassParents is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(types: List[??]): MultipleClassParents = new MultipleClassParents(types)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: MultipleClassParents): Some[List[??]] = Some(value.types)
    }

    class MissingRequiredOverride private[hearth] (val method: Method) extends AnonymousInstanceError {
      def message: String =
        s"Missing required override: ${method.name} (${method.asUntyped.plainPrint(method.untypedInstanceType)})"
      override def productPrefix: String = "MissingRequiredOverride"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => method; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[MissingRequiredOverride]
      override def equals(other: Any): Boolean = other match {
        case that: MissingRequiredOverride => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                             => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object MissingRequiredOverride {
      @deprecated("MissingRequiredOverride is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(method: Method): MissingRequiredOverride = new MissingRequiredOverride(method)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: MissingRequiredOverride): Some[Method] = Some(value.method)
    }

    class CannotOverrideFinalMethod private[hearth] (val method: Method) extends AnonymousInstanceError {
      def message: String =
        s"Cannot override final method: ${method.name} (${method.asUntyped.plainPrint(method.untypedInstanceType)})"
      override def productPrefix: String = "CannotOverrideFinalMethod"
      override def productArity: Int = 1
      override def productElement(n: Int): Any = n match {
        case 0 => method; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[CannotOverrideFinalMethod]
      override def equals(other: Any): Boolean = other match {
        case that: CannotOverrideFinalMethod =>
          that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _ => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object CannotOverrideFinalMethod {
      @deprecated("CannotOverrideFinalMethod is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(method: Method): CannotOverrideFinalMethod = new CannotOverrideFinalMethod(method)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: CannotOverrideFinalMethod): Some[Method] = Some(value.method)
    }

    class DiamondConflict private[hearth] (val methodName: String, val sources: List[??])
        extends AnonymousInstanceError {
      def message: String =
        s"Diamond conflict for method '$methodName' — conflicting implementations from: ${sources.map(_.plainPrint).mkString(", ")}"
      override def productPrefix: String = "DiamondConflict"
      override def productArity: Int = 2
      override def productElement(n: Int): Any = n match {
        case 0 => methodName; case 1 => sources; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[DiamondConflict]
      override def equals(other: Any): Boolean = other match {
        case that: DiamondConflict => that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _                     => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object DiamondConflict {
      @deprecated("DiamondConflict is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(methodName: String, sources: List[??]): DiamondConflict = new DiamondConflict(methodName, sources)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: DiamondConflict): Some[(String, List[??])] = Some((value.methodName, value.sources))
    }

    /** @since 0.4.6 */
    class MissingTypeMemberDefinition private[hearth] (val name: String, val declaredIn: ??)
        extends AnonymousInstanceError {
      def message: String =
        s"Missing definition of abstract type member: $name (declared in ${declaredIn.plainPrint}); define it with " +
          "the `typeMemberDefinitions` of `construct`, or fix it with a refinement of the instantiated type"
      override def productPrefix: String = "MissingTypeMemberDefinition"
      override def productArity: Int = 2
      override def productElement(n: Int): Any = n match {
        case 0 => name; case 1 => declaredIn; case _ => throw new IndexOutOfBoundsException(n.toString)
      }
      override def canEqual(that: Any): Boolean = that.isInstanceOf[MissingTypeMemberDefinition]
      override def equals(other: Any): Boolean = other match {
        case that: MissingTypeMemberDefinition =>
          that.canEqual(this) && productIterator.sameElements(that.productIterator)
        case _ => false
      }
      override def hashCode: Int = (productPrefix, productIterator.toList).##
      override def toString: String = scala.runtime.ScalaRunTime._toString(this)
    }
    object MissingTypeMemberDefinition {
      @deprecated("MissingTypeMemberDefinition is created by Hearth; it will not be constructible in 1.0", "0.5.0")
      def apply(name: String, declaredIn: ??): MissingTypeMemberDefinition =
        new MissingTypeMemberDefinition(name, declaredIn)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(value: MissingTypeMemberDefinition): Some[(String, ??)] = Some((value.name, value.declaredIn))
    }

    /** Not an error: it exists so that a match on [[AnonymousInstanceError]] needs a `case _`, which keeps such a match
      * compiling and working when a later version adds a kind of error.
      */
    private[hearth] case object ReservedForFutureCases extends AnonymousInstanceError {
      def message: String = "reserved"
    }
  }

  /** How a parent method may be treated when building an [[AnonymousInstance]].
    *
    * This drives `AnonymousInstance.construct`'s validation. The four cases are:
    *   - [[MethodClassification.MustOverride]] — an abstract member with no inherited implementation; an override MUST
    *     be supplied (else [[AnonymousInstanceError.MissingRequiredOverride]]),
    *   - [[MethodClassification.MayOverride]] — a concrete member; providing an override is optional,
    *   - [[MethodClassification.CannotOverride]] — a `final` member; providing an override is an error
    *     ([[AnonymousInstanceError.CannotOverrideFinalMethod]]),
    *   - [[MethodClassification.DiamondConflict]] — multiple distinct concrete implementations are inherited; the
    *     conflict MUST be resolved by supplying an override (else [[AnonymousInstanceError.DiamondConflict]]).
    *
    * @since 0.4.0
    */
  sealed trait MethodClassification extends Product with Serializable
  object MethodClassification {

    /** Abstract member with no inherited implementation - an override MUST be supplied. */
    case object MustOverride extends MethodClassification

    /** Concrete member - an override is optional. */
    case object MayOverride extends MethodClassification

    /** `final` member - supplying an override is an error. */
    case object CannotOverride extends MethodClassification

    /** Multiple distinct concrete implementations inherited - an override MUST resolve the conflict. */
    case object DiamondConflict extends MethodClassification
  }

  /** A parent [[Method]] paired with its [[MethodClassification]] and the parent type [[declaredIn]] it came from; the
    * unit that [[AnonymousInstance.classifiedMethods]] and its filtered views ([[AnonymousInstance.mustOverride]] etc.)
    * are built from.
    *
    * @since 0.4.0
    *
    * @param method
    *   the parent method
    * @param classification
    *   how it may be treated when building the anonymous instance
    * @param declaredIn
    *   the parent type the method was declared in
    */
  final class ClassifiedMethod private[hearth] (
      val method: Method,
      val classification: MethodClassification,
      val declaredIn: ??
  ) {

    private def fields: (Method, MethodClassification, ??) = (method, classification, declaredIn)
    override def equals(other: Any): Boolean = other match {
      case that: Classes#ClassifiedMethod => fields == that.fields
      case _                              => false
    }
    override def hashCode: Int = fields.##
    override def toString: String = s"ClassifiedMethod($method, $classification, ${declaredIn.plainPrint})"
  }
  object ClassifiedMethod {

    @deprecated("ClassifiedMethod is created by AnonymousInstance.parse; it will not be public in 1.0", "0.5.0")
    def apply(method: Method, classification: MethodClassification, declaredIn: ??): ClassifiedMethod =
      new ClassifiedMethod(method, classification, declaredIn)

    /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
    def unapply(classified: ClassifiedMethod): Some[(Method, MethodClassification, ??)] =
      Some((classified.method, classified.classification, classified.declaredIn))
  }

  /** Context passed to an [[OverrideBody]] when synthesizing an override for an anonymous instance.
    *
    *   - `self` — a reference to the `$anon` instance being constructed (`this`),
    *   - `method` — the abstract method being overridden,
    *   - `parameters` — references to the override's own value parameters, typed with their resolved types (on Scala 3
    *     with the parameter's singleton type, e.g. `s.type`, which conforms to them). A parameter that a later type of
    *     the method refers to (`f` in `(f: DepFn)(out: f.Out)`) is typed `f.type` on Scala 2 too, so the parameters can
    *     be forwarded to a method expecting `out: f.Out`,
    *   - `returnType` — the override's result type, fully resolved against the instance type and the method's
    *     (re-bound) type parameters. For a generic method with a concrete declared return (e.g. `def f[T](t: T):
    *     String`) this is the concrete type, NOT `Any`; for `def f[T](t: T): T` it is the re-bound `T`. For a result
    *     type mentioning a parameter (`def f(dep: Dep): dep.Out`) it mentions that parameter (`dep.Out`); on Scala 2,
    *     where the override's own parameter does not exist until the generated tree is typechecked, it is the abstract
    *     method's parameter, as in `parameters`, and the body's result is cast to the override's result type,
    *   - `typeParameters` — the override's own type parameters (re-bound to the synthesized member). A body can use
    *     these to name `T` (e.g. for `null.asInstanceOf[T]`) when no parameter already carries it; empty for a
    *     monomorphic method,
    *   - `returnsThisType` — whether the overridden method declares a `this.type` result (e.g. a fluent
    *     `def chain: this.type`). Because `returnType` is the widened parent type (indistinguishable from an ordinary
    *     method by `=:=`/`<:<`), this flag is the reliable way to gate a "return `self`" body: when `true`, return
    *     `self` (the only inhabitant of the subtype's `this.type`) WITHOUT casting it to `returnType`.
    *
    * @since 0.4.0
    */
  final class OverrideContext private[hearth] (
      val self: Expr_??,
      val method: UntypedMethod,
      val parameters: List[Expr_??],
      val returnType: ??,
      val typeParameters: List[??],
      val returnsThisType: Boolean
  ) {

    override def toString: String =
      s"OverrideContext(self = ${self.plainPrint}, method = ${method.name}, parameters = ${parameters.map(_.plainPrint)}, returnType = ${returnType.plainPrint}, typeParameters = ${typeParameters.map(_.plainPrint)}, returnsThisType = $returnsThisType)"
  }
  object OverrideContext {

    @deprecated(
      "OverrideContext is created by AnonymousInstance for an OverrideBody; it will not be public in 1.0",
      "0.5.0"
    )
    def apply(
        self: Expr_??,
        method: UntypedMethod,
        parameters: List[Expr_??],
        returnType: ??,
        typeParameters: List[??],
        returnsThisType: Boolean
    ): OverrideContext = new OverrideContext(self, method, parameters, returnType, typeParameters, returnsThisType)

    /** Extracts the fields of 0.4. Fields added later (e.g. the type members of the new instance) are read through the
      * accessors.
      */
    def unapply(ctx: OverrideContext): Some[(Expr_??, UntypedMethod, List[Expr_??], ??, List[??], Boolean)] =
      Some((ctx.self, ctx.method, ctx.parameters, ctx.returnType, ctx.typeParameters, ctx.returnsThisType))
  }

  /** Callback that produces an override's body from its [[OverrideContext]]; the value side of the
    * `Map[UntypedMethod, OverrideBody]` passed to `AnonymousInstance.construct`.
    *
    * @since 0.4.0
    */
  @FunctionalInterface
  trait OverrideBody {
    def apply(ctx: OverrideContext): Expr_??
  }

  /** A compile-time anonymous subtype view: build `new A with Mixins { overrides }` at macro time (for mocking / proxy
    * generation).
    *
    * Obtain one via [[AnonymousInstance.parse]] (or [[AnonymousInstance.parseWithMixins]] to add extra parents), which
    * returns a [[ClassViewResult]]. On [[ClassViewResult.Compatible]], inspect [[mustOverride]] / [[mayOverride]] /
    * [[cannotOverride]] / [[diamondConflicts]] (filtered views over [[classifiedMethods]] by [[MethodClassification]]),
    * build a `Map[UntypedMethod, OverrideBody]` for the members you want to implement, and finally call `construct` to
    * synthesize the instance.
    *
    * Example - implement every required (abstract) method of a trait and construct the instance:
    *
    * {{{
    * AnonymousInstance.parse[MyTrait] match {
    *   case ClassViewResult.Compatible(ai) =>
    *     val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
    *       cm.method.asUntyped -> new OverrideBody {
    *         def apply(ctx: OverrideContext): Expr_?? = Expr("stub").as_??
    *       }
    *     }.toMap
    *     ai.construct(constructor = None, constructorArgs = Map.empty, overrides = overrides) match {
    *       case Right(expr)   => // expr: Expr[MyTrait]
    *       case Left(errors)  => // NonEmptyVector[String] of validation errors
    *     }
    *   case ClassViewResult.Incompatible(reason) => // A cannot be instantiated anonymously
    * }
    * }}}
    *
    * @see
    *   [[OverrideContext]] for the fluent `this.type` (`returnsThisType`) override gate
    *
    * @since 0.4.0
    *
    * @tparam A
    *   the base type being anonymously instantiated
    * @param classParent
    *   the single class parent (if any) paired with its accessible constructors
    * @param traitParents
    *   the trait parents to mix in
    * @param classifiedMethods
    *   every parent method paired with its [[MethodClassification]]
    */
  class AnonymousInstance[A] private (
      tpe0: Type[A],
      val classParent: Option[(??, List[Method])],
      val traitParents: List[??],
      val classifiedMethods: List[ClassifiedMethod]
  ) extends Class[A]()(using tpe0) {

    /** The [[classifiedMethods]] classified [[MethodClassification.MustOverride]]: abstract members that MUST be given
      * an override for `construct` to succeed.
      *
      * @since 0.4.0
      */
    lazy val mustOverride: List[ClassifiedMethod] =
      classifiedMethods.filter(_.classification == MethodClassification.MustOverride)

    /** The [[classifiedMethods]] classified [[MethodClassification.MayOverride]]: concrete members an override may
      * optionally replace.
      *
      * @since 0.4.0
      */
    lazy val mayOverride: List[ClassifiedMethod] =
      classifiedMethods.filter(_.classification == MethodClassification.MayOverride)

    /** The [[classifiedMethods]] classified [[MethodClassification.CannotOverride]]: `final` members for which
      * supplying an override is an error.
      *
      * @since 0.4.0
      */
    lazy val cannotOverride: List[ClassifiedMethod] =
      classifiedMethods.filter(_.classification == MethodClassification.CannotOverride)

    /** The [[classifiedMethods]] classified [[MethodClassification.DiamondConflict]]: members with conflicting
      * inherited implementations that MUST be resolved by an override.
      *
      * @since 0.4.0
      */
    lazy val diamondConflicts: List[ClassifiedMethod] =
      classifiedMethods.filter(_.classification == MethodClassification.DiamondConflict)

    private def parentTypes: List[??] = classParent.map(_._1).toList ++ traitParents

    /** The abstract type members of the parents (`type T`, `type T <: Bound`, `type F[X]`), sorted by name.
      *
      * The members fixed by a refinement of `A` (`Alg[F] { type T = String }`) are marked
      * [[AnonymousInstance.TypeMember.isFixed]]: `construct` defines them on its own. The others need an
      * [[AnonymousInstance.TypeMemberDefinition]] in the `typeMemberDefinitions` of `construct`.
      *
      * @since 0.4.6
      */
    lazy val abstractTypeMembers: List[AnonymousInstance.TypeMember] =
      UntypedType
        .abstractTypeMembers(UntypedType.fromTyped[A], parentTypes.map(_.asUntyped))
        .map { member =>
          new AnonymousInstance.TypeMember(
            name = member.name,
            declaredIn = member.declaredIn.as_??,
            isFixed = member.isFixedByRefinement,
            isTypeConstructor = member.isTypeConstructor
          )
        }
        .sortBy(_.name)

    // A classified method keeps a single `declaredIn`, so the other parents implementing it are looked up again.
    private def conflictingImplementationSources(conflict: ClassifiedMethod): List[??] = {
      val key = AnonymousInstance.methodSignatureKey(conflict.method)
      val sources = (classParent.map(_._1).toList ++ traitParents).filter { parent =>
        UntypedMethod.unsortedMethods(parent.asUntyped).exists { untyped =>
          val method = untyped.asTyped[A]
          method.name == conflict.method.name && method.isDeclared && !method.isAbstract &&
          AnonymousInstance.methodSignatureKey(method) == key
        }
      }
      if (sources.isEmpty) List(conflict.declaredIn) else sources
    }

    /** Synthesizes the anonymous instance, validating the supplied overrides and returning the expression or the
      * accumulated errors.
      *
      * Validation performed before any tree is generated:
      *   - overriding a `final` member is rejected ([[AnonymousInstanceError.CannotOverrideFinalMethod]]),
      *   - every [[mustOverride]] and every [[diamondConflicts]] entry must have an override
      *     ([[AnonymousInstanceError.MissingRequiredOverride]] / [[AnonymousInstanceError.DiamondConflict]]),
      *   - if there is a class parent, a `constructor` must be selected,
      *   - on Scala 3 an abstract `var` cannot be implemented: Scala 3 accepts only a concrete `var` there, which a
      *     macro cannot synthesize together with its setter (on Scala 2 it is overridden with a getter and a setter).
      *
      * Override bodies receive an [[OverrideContext]]; note its `returnsThisType` gate for fluent (`this.type`)
      * methods.
      *
      * @see
      *   [[OverrideContext]]
      *
      * @since 0.4.0
      *
      * @param constructor
      *   the chosen parent constructor, or `None` for a pure-trait instance
      * @param constructorArgs
      *   arguments for the chosen `constructor`, keyed by parameter name
      * @param overrides
      *   the override bodies, keyed by the parent [[UntypedMethod]] they implement
      * @return
      *   `Right` of the constructed `Expr[A]`, or `Left` of all validation errors
      */
    @deprecated(
      "use construction.withConstructor(constructor, constructorArgs).overriding(overrides).construct",
      "0.5.0"
    )
    def construct(
        constructor: Option[Method],
        constructorArgs: Arguments,
        overrides: Map[UntypedMethod, OverrideBody]
    ): Either[NonEmptyVector[String], Expr[A]] =
      construct(constructor, constructorArgs, overrides, Map.empty[String, AnonymousInstance.TypeMemberDefinition])

    /** As the 3-argument `construct`, but also defines abstract type members.
      *
      * Every [[abstractTypeMembers]] entry that is not [[AnonymousInstance.TypeMember.isFixed]] by a refinement of `A`
      * needs a definition (else [[AnonymousInstanceError.MissingTypeMemberDefinition]]); a definition of a fixed
      * member, or of a name that is not an abstract type member, is an error too. For example, wrapping an instance
      * `source` of the same algebra (`trait Alg[F[_]] { type T; def get: F[T] }`) defines `type T = source.T`:
      *
      * {{{
      * ai.construct(None, Map.empty, overrides, ai.abstractTypeMembers.filterNot(_.isFixed).map { member =>
      *   member.name -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source)
      * }.toMap)
      * }}}
      *
      * Inside an override, the type member is referred to through the new instance (`this.T`), so a body returning
      * `source.get` conforms to the result type `F[this.T]` when `T` is defined as `source.T`.
      *
      * @since 0.4.6
      *
      * @param constructor
      *   the chosen parent constructor, or `None` for a pure-trait instance
      * @param constructorArgs
      *   arguments for the chosen `constructor`, keyed by parameter name
      * @param overrides
      *   the override bodies, keyed by the parent [[UntypedMethod]] they implement
      * @param typeMemberDefinitions
      *   the definitions of the abstract type members that a refinement of `A` does not fix, keyed by their names
      * @return
      *   `Right` of the constructed `Expr[A]`, or `Left` of all validation errors
      */
    @deprecated(
      "use construction.withConstructor(constructor, constructorArgs).overriding(overrides).definingTypeMembers(typeMemberDefinitions).construct",
      "0.5.0"
    )
    def construct(
        constructor: Option[Method],
        constructorArgs: Arguments,
        overrides: Map[UntypedMethod, OverrideBody],
        typeMemberDefinitions: Map[String, AnonymousInstance.TypeMemberDefinition]
    ): Either[NonEmptyVector[String], Expr[A]] = {
      val errors = Vector.newBuilder[String]

      val typeMembersByName = abstractTypeMembers.map(member => member.name -> member).toMap
      abstractTypeMembers.filterNot(member => member.isFixed || typeMemberDefinitions.contains(member.name)).foreach {
        member =>
          errors += new AnonymousInstanceError.MissingTypeMemberDefinition(member.name, member.declaredIn).message
      }
      typeMemberDefinitions.toList.sortBy(_._1).foreach { case (name, definition) =>
        typeMembersByName.get(name) match {
          case None =>
            errors += s"`$name` is not an abstract type member of ${tpe.plainPrint}, so it cannot be defined"
          case Some(member) if member.isFixed =>
            errors += s"Type member `$name` is already fixed by the refinement of ${tpe.plainPrint}, so it cannot be " +
              "defined again"
          case Some(member)
              if member.isTypeConstructor && definition.isInstanceOf[AnonymousInstance.TypeMemberDefinition.Alias] =>
            errors += s"Type member `$name` takes type parameters, so it cannot be an alias of a type; define it as " +
              "`SameAsIn` an existing instance"
          case _ => ()
        }
      }

      val overriddenFinals = overrides.keys.filter(_.isFinal).toList
      overriddenFinals.foreach { m =>
        errors += new AnonymousInstanceError.CannotOverrideFinalMethod(m.asTyped[A]).message
      }

      val missingRequired = mustOverride.filterNot(cm => overrides.contains(cm.method.asUntyped))
      missingRequired.foreach { cm =>
        errors += new AnonymousInstanceError.MissingRequiredOverride(cm.method).message
      }

      val unresolvedDiamonds = diamondConflicts.filterNot(cm => overrides.contains(cm.method.asUntyped))
      unresolvedDiamonds.foreach { cm =>
        errors += new AnonymousInstanceError.DiamondConflict(
          cm.method.name,
          conflictingImplementationSources(cm)
        ).message
      }

      classParent match {
        case Some(_) if constructor.isEmpty =>
          errors += "Class parent requires a constructor selection but none was provided"
        case _ => ()
      }

      if (Environment.isScala3) mustOverride.filter(cm => cm.method.isVar && !cm.method.name.endsWith("_=")).foreach {
        cm =>
          errors += s"Abstract var `${cm.method.name}` cannot be implemented by an anonymous instance on Scala 3: " +
            "Scala 3 lets only a concrete `var` implement an abstract `var` (a getter/setter pair is rejected), " +
            "and a `var` cannot be synthesized with its setter by a macro"
      }

      val allErrors = errors.result()
      NonEmptyVector.fromVector(allErrors) match {
        case Some(nev) => Left(nev)
        case None      =>
          val instanceTpe = UntypedType.fromTyped[A]
          val ctorArgs: List[List[UntypedExpr]] = constructor match {
            case Some(ctor) =>
              UntypedArguments.fromTyped(constructorArgs).adaptToParams(instanceTpe, None, ctor.asUntyped)
            case None => Nil
          }

          val untypedParents = parentTypes.map(_.asUntyped)
          val effectiveParents = if (untypedParents.isEmpty) List(instanceTpe) else untypedParents

          val overrideList = overrides.toList.map { case (untypedMethod, body) =>
            // Scala 2 hands out the parameters as untyped references (typed `Nothing`), so they are typed with the
            // declared parameter types instead. A generic method's are read with the override's own type parameters
            // applied, as a body forwarding to the same method would see them; otherwise they would mention the
            // abstract method's type parameters and not conform to what that forwarding call expects.
            def declaredParamTypes(self: UntypedExpr, typeParams: List[UntypedType]): List[??] = {
              val method = UntypedMethod.toTyped[A](untypedMethod) match {
                case onInstance: Method.OnInstance => onInstance.applyUntyped(self)
                case other                         => other
              }
              method match {
                case applyTypes: Method.ApplyTypes if typeParams.nonEmpty =>
                  val typeArgs = applyTypes.typeParams.flatten.zip(typeParams.map(_.as_??)).toMap
                  applyTypes(typeArgs).expectations.flatMap {
                    case MethodExpectation.NeedsValues(parameters) => parameters.flatMap(_.values.map(_.tpe))
                    case _                                         => Nil
                  }
                case _ => method.totalParameters.flatMap(_.values.map(_.tpe))
              }
            }
            def typedParams(
                self: UntypedExpr,
                params: List[UntypedExpr],
                typeParams: List[UntypedType]
            ): List[Expr_??] = {
              lazy val declared = UntypedType.generatedOverrideParameterTypes(untypedMethod) match {
                case Some(types) => types.map(_.as_??)
                case None        => declaredParamTypes(self, typeParams)
              }
              params.zipWithIndex.map { case (param, idx) =>
                val typed = param.as_??
                if (!(typed.Underlying =:= Type.of[Nothing])) typed
                else declared.lift(idx).fold(typed)(tpe => UntypedExpr.as_??(param, tpe.Underlying.asUntyped))
              }
            }
            UntypedType.UntypedOverride(
              untypedMethod,
              // The platform tree generator supplies the return type and type parameters resolved against the
              // freshly synthesized member symbol — for a generic method these reference NEW type-parameter
              // symbols, which is why they cannot be precomputed here.
              (
                  selfExpr: UntypedExpr,
                  params: List[UntypedExpr],
                  returnTpe: UntypedType,
                  typeParams: List[UntypedType],
                  returnsThisType: Boolean
              ) => {
                val ctx = new OverrideContext(
                  self = selfExpr.as_??,
                  method = untypedMethod,
                  parameters = typedParams(selfExpr, params, typeParams),
                  returnType = returnTpe.as_??,
                  typeParameters = typeParams.map(_.as_??),
                  returnsThisType = returnsThisType
                )
                UntypedExpr.fromTyped(body(ctx).value)
              }
            )
          }

          val typeMemberList = typeMemberDefinitions.toList.sortBy(_._1).map {
            case (name, AnonymousInstance.TypeMemberDefinition.Alias(alias)) =>
              UntypedType.UntypedTypeMemberDefinition.AliasTo(name, alias.asUntyped)
            case (name, AnonymousInstance.TypeMemberDefinition.SameAsIn(source)) =>
              UntypedType.UntypedTypeMemberDefinition.SameAsIn(name, UntypedExpr.fromTyped(source.value))
          }

          UntypedType
            .unsafeNewSubtype(
              instanceTpe,
              effectiveParents,
              constructor.map(_.asUntyped),
              ctorArgs,
              overrideList,
              typeMemberList
            )
            .map { untypedResult =>
              val exprResult = untypedResult.as_??
              import exprResult.Underlying
              exprResult.value.upcast[A]
            }
      }
    }

    /** Starts building the instance: choose the constructor of the class parent
      * ([[AnonymousInstance.Construction.withConstructor]]), add the override bodies
      * ([[AnonymousInstance.Construction.overriding]]) and the type member definitions
      * ([[AnonymousInstance.Construction.definingTypeMembers]]), then build it with
      * [[AnonymousInstance.Construction.construct]].
      *
      * {{{
      * ai.construction.overriding(overrides).construct
      * ai.construction.withConstructor(ctor, Map("name" -> name.as_??)).overriding(overrides).construct
      * ai.construction.overriding(overrides).definingTypeMembers(Map("T" -> TypeMemberDefinition.SameAsIn(source))).construct
      * }}}
      *
      * Later options (e.g. members that override nothing, protected members) become new steps.
      *
      * @since 0.5.0
      */
    final def construction: AnonymousInstance.Construction[A] =
      new AnonymousInstance.Construction[A](this, None, Map.empty, Map.empty, Map.empty)

    override def toString: String = s"AnonymousInstance(${tpe.plainPrint})"

    override def equals(other: Any): Boolean = other match {
      case that: AnonymousInstance[?] => tpe =:= that.tpe
      case _                          => false
    }
  }

  object AnonymousInstance {

    /** Building `new A(...) with Mixins { overrides }`, started by [[AnonymousInstance.construction]]. Immutable: every
      * step returns a new value, and nothing is built until [[construct]] is called.
      *
      * @since 0.5.0
      */
    final class Construction[A] private[hearth] (
        instance: AnonymousInstance[A],
        val constructor: Option[Method],
        val constructorArgs: Arguments,
        val overrides: Map[UntypedMethod, OverrideBody],
        val typeMemberDefinitions: Map[String, TypeMemberDefinition]
    ) {

      /** Calls `constructor` of the class parent with `arguments` (keyed by parameter name). Needed when there is a
        * class parent; without this step the instance extends only traits.
        */
      def withConstructor(constructor: Method, arguments: Arguments): Construction[A] =
        new Construction[A](instance, Some(constructor), arguments, overrides, typeMemberDefinitions)

      /** Adds override bodies, keyed by the parent [[UntypedMethod]] they implement; a later body for the same method
        * replaces an earlier one. Every [[AnonymousInstance.mustOverride]] member needs one.
        */
      def overriding(overrides: Map[UntypedMethod, OverrideBody]): Construction[A] =
        new Construction[A](instance, constructor, constructorArgs, this.overrides ++ overrides, typeMemberDefinitions)

      /** Adds definitions of the abstract type members that a refinement of `A` does not fix, keyed by their names (see
        * [[AnonymousInstance.abstractTypeMembers]]).
        */
      def definingTypeMembers(definitions: Map[String, TypeMemberDefinition]): Construction[A] =
        new Construction[A](instance, constructor, constructorArgs, overrides, typeMemberDefinitions ++ definitions)

      /** Validates the steps and builds the instance.
        *
        * @return
        *   the expression, or all the reasons it could not be built (missing overrides, overridden `final` members,
        *   unresolved diamonds, missing type member definitions, a missing constructor, ...)
        */
      def construct: Either[NonEmptyVector[String], Expr[A]] =
        instance.construct(constructor, constructorArgs, overrides, typeMemberDefinitions)

      override def toString: String =
        s"$instance.construction(constructor = ${constructor.map(_.name)}, overrides = ${overrides.keys.map(_.name).mkString("[", ", ", "]")}, typeMembers = ${typeMemberDefinitions.keys.mkString("[", ", ", "]")})"
    }

    /** An abstract type member of the parents of an [[AnonymousInstance]] (see
      * [[AnonymousInstance.abstractTypeMembers]]).
      *
      * @since 0.4.6
      *
      * @param name
      *   the member's name
      * @param declaredIn
      *   the parent (or its base class) that declares the member
      * @param isFixed
      *   whether a refinement of the instantiated type fixes it to an alias (`Alg[F] { type T = String }`), so that
      *   `construct` defines it without a [[TypeMemberDefinition]]
      * @param isTypeConstructor
      *   whether the member takes type parameters (`type F[X]`), so that only [[TypeMemberDefinition.SameAsIn]] can
      *   define it
      */
    final class TypeMember private[hearth] (
        val name: String,
        val declaredIn: ??,
        val isFixed: Boolean,
        val isTypeConstructor: Boolean
    ) {

      private def fields: (String, ??, Boolean, Boolean) = (name, declaredIn, isFixed, isTypeConstructor)
      override def equals(other: Any): Boolean = other match {
        case that: TypeMember => fields == that.fields
        case _                => false
      }
      override def hashCode: Int = fields.##
      override def toString: String =
        s"TypeMember($name, ${declaredIn.plainPrint}, isFixed = $isFixed, isTypeConstructor = $isTypeConstructor)"
    }
    object TypeMember {

      @deprecated(
        "TypeMember is listed by AnonymousInstance.abstractTypeMembers; it will not be public in 1.0",
        "0.5.0"
      )
      def apply(name: String, declaredIn: ??, isFixed: Boolean, isTypeConstructor: Boolean): TypeMember =
        new TypeMember(name, declaredIn, isFixed, isTypeConstructor)

      /** Extracts the fields of 0.4. Fields added later are read through the accessors. */
      def unapply(member: TypeMember): Some[(String, ??, Boolean, Boolean)] =
        Some((member.name, member.declaredIn, member.isFixed, member.isTypeConstructor))
    }

    /** How `construct` defines an abstract type member that a refinement does not fix.
      *
      * @since 0.4.6
      */
    sealed trait TypeMemberDefinition extends Product with Serializable
    object TypeMemberDefinition {

      /** `type T = tpe` - for a member without type parameters; `tpe` has to be within the member's bounds.
        *
        * @since 0.4.6
        */
      case class Alias(tpe: ??) extends TypeMemberDefinition

      /** `type T = source.T` (`type F[X] = source.F[X]` for a type constructor) - the member of an existing instance,
        * e.g. of the instance being wrapped. `source` has to be a stable reference (a `val`, a parameter, an `object`),
        * because only a stable path can be used as a type's prefix.
        *
        * @since 0.4.6
        */
      case class SameAsIn(source: Expr_??) extends TypeMemberDefinition
    }

    /** Parses `A` as an anonymous-instance target; equivalent to [[parseWithMixins]] with no mixins.
      *
      * Yields [[ClassViewResult.Incompatible]] for `final`/`sealed`/inaccessible types (see
      * [[AnonymousInstanceError.TypeIsFinal]] / [[AnonymousInstanceError.TypeIsSealed]] /
      * [[AnonymousInstanceError.TypeInaccessible]]).
      *
      * @since 0.4.0
      *
      * @tparam A
      *   the base type to instantiate anonymously
      * @return
      *   a [[ClassViewResult]] wrapping the [[AnonymousInstance]] or the reason it is incompatible
      */
    def parse[A: Type]: ClassViewResult[AnonymousInstance[A]] =
      parseWithMixins[A](Nil)

    /** As [[parse]] but adds extra mixin parent types (`new A with M1 with ... { ... }`).
      *
      * At most one non-trait (class) parent is allowed across `A` and `mixins` (else
      * [[AnonymousInstanceError.MultipleClassParents]]); a class parent must have an accessible constructor (else
      * [[AnonymousInstanceError.ConstructorInaccessible]]).
      *
      * @since 0.4.0
      *
      * @tparam A
      *   the primary base type to instantiate anonymously
      * @param mixins
      *   additional parent types to mix in alongside `A`
      * @return
      *   a [[ClassViewResult]] wrapping the [[AnonymousInstance]] or the reason it is incompatible
      */
    def parseWithMixins[A: Type](mixins: List[??]): ClassViewResult[AnonymousInstance[A]] = {
      // A refinement (`Alg[F] { type T = String }`) or an intersection is not a class: the class extends its parts.
      def classParts(tpe: ??): List[??] = UntypedType.refinementParents(tpe.asUntyped).map(_.as_??)
      val targetParts = classParts(Type[A].as_??)
      def firstPart(predicate: ?? => Boolean): Option[??] = targetParts.find(predicate)

      val incompatibility: Option[AnonymousInstanceError] =
        firstPart(_.asUntyped.isFinal)
          .map(new AnonymousInstanceError.TypeIsFinal(_))
          .orElse(firstPart(_.asUntyped.isSealed).map(new AnonymousInstanceError.TypeIsSealed(_)))
          .orElse(firstPart(!_.asUntyped.isAvailable(AtCallSite)).map(new AnonymousInstanceError.TypeInaccessible(_)))
      incompatibility match {
        case Some(error) => ClassViewResult.Incompatible(error.message)
        case None        => parseParents[A](targetParts ++ mixins.flatMap(classParts))
      }
    }

    private def parseParents[A: Type](allParentTypes: List[??]): ClassViewResult[AnonymousInstance[A]] = {
      val tpe = Type[A]
      val classParents = allParentTypes.filter(p => !p.asUntyped.isTrait)
      val traitParentsList = allParentTypes.filter(p => p.asUntyped.isTrait)

      if (classParents.sizeIs > 1)
        ClassViewResult.Incompatible(new AnonymousInstanceError.MultipleClassParents(classParents).message)
      else {
        val classParentValidation: Either[String, Option[(??, List[Method])]] = classParents.headOption match {
          case None     => Right(None)
          case Some(cp) =>
            val ctors = UntypedMethod.constructors(cp.asUntyped).map(_.asTyped[A])
            val accessibleCtors = ctors.filter(_.isAvailable(AtCallSite))
            if (accessibleCtors.isEmpty)
              Left(
                ctors.headOption
                  .map(c => new AnonymousInstanceError.ConstructorInaccessible(cp, c).message)
                  .getOrElse(s"${cp.plainPrint} has no constructors")
              )
            else
              Right(Some((cp, accessibleCtors)))
        }

        classParentValidation match {
          case Left(error)            => ClassViewResult.Incompatible(error)
          case Right(classParentInfo) =>
            val classifiedMethods = classifyMethods[A](allParentTypes)
            ClassViewResult.Compatible(
              new AnonymousInstance[A](tpe, classParentInfo, traitParentsList, classifiedMethods)
            )
        }
      }
    }

    private def classifyMethods[A: Type](parentTypes: List[??]): List[ClassifiedMethod] = {
      val allMethods: List[(Method, ??)] = parentTypes.flatMap { parentType =>
        // order-independent: the result is grouped by (name, signature) and finally sorted below
        val methods = UntypedMethod.unsortedMethods(parentType.asUntyped).map(_.asTyped[A])
        methods
          .filterNot(_.isConstructor)
          .filterNot(_.isSynthetic)
          .map(m => (m, parentType))
      }

      // Group by name AND value-parameter signature so that overloaded methods (same name, different parameter
      // lists) stay distinct ClassifiedMethods, while genuine cross-parent overrides/diamonds (same name AND
      // signature declared in multiple parents) are still collapsed into a single group.
      val grouped: Map[(String, List[List[String]]), List[(Method, ??)]] =
        allMethods.groupBy { case (m, _) => (m.name, methodSignatureKey(m)) }

      grouped.toList
        .sortBy { case ((name, sig), _) =>
          (name, sig.map(_.mkString(",")).mkString(";"))
        }
        .flatMap { case (_, methodsWithParent) =>
          // Every parent lists the members it inherits too, so only the declaring one says where the method comes from.
          val representative = methodsWithParent.find(_._1.isDeclared).getOrElse(methodsWithParent.head)
          val method = representative._1
          val declaredIn = if (method.isDeclared) representative._2 else declaringBaseClass(method, representative._2)

          if (method.isFinal) {
            List(new ClassifiedMethod(method, MethodClassification.CannotOverride, declaredIn))
          } else if (method.isAbstract) {
            val concreteImpls = methodsWithParent.filterNot(_._1.isAbstract)
            if (concreteImpls.isEmpty) {
              List(new ClassifiedMethod(method, MethodClassification.MustOverride, declaredIn))
            } else if (hasDistinctDeclaredImpls(concreteImpls)) {
              List(new ClassifiedMethod(method, MethodClassification.DiamondConflict, declaredIn))
            } else {
              List(new ClassifiedMethod(concreteImpls.head._1, MethodClassification.MayOverride, concreteImpls.head._2))
            }
          } else {
            val concreteImpls = methodsWithParent.filterNot(_._1.isAbstract)
            if (concreteImpls.sizeIs > 1 && hasDistinctDeclaredImpls(concreteImpls)) {
              List(new ClassifiedMethod(method, MethodClassification.DiamondConflict, declaredIn))
            } else {
              List(new ClassifiedMethod(method, MethodClassification.MayOverride, declaredIn))
            }
          }
        }
    }

    /** A structural signature key for a method's value parameters: one inner list per parameter clause, each holding
      * the printed parameter types. Distinguishes overloads (different arity / parameter types) while remaining equal
      * for the same method seen through multiple parents (overrides / diamonds).
      */
    // A method inherited by every listed parent is declared by one of their base classes, not by a listed parent.
    private def declaringBaseClass[A: Type](method: Method, parentType: ??): ?? = {
      val signature = methodSignatureKey(method)
      import parentType.Underlying as Parent
      Type[Parent].baseClasses
        .find { baseClass =>
          UntypedMethod
            .unsortedMethods(baseClass.asUntyped)
            .exists(u => u.isDeclared && u.name == method.name && methodSignatureKey(u.asTyped[A]) == signature)
        }
        .getOrElse(parentType)
    }

    private[Classes] def methodSignatureKey(m: Method): List[List[String]] =
      m.totalParameters.map(_.toList.map { case (_, param) => param.tpe.plainPrint })

    private def hasDistinctDeclaredImpls(impls: List[(Method, ??)]): Boolean = {
      val declared = impls.filter(_._1.isDeclared)
      if (declared.sizeIs > 1) {
        val distinctSources = declared.map(_._2).distinctBy(_.asUntyped.plainPrint)
        distinctSources.sizeIs > 1
      } else false
    }
  }
}
