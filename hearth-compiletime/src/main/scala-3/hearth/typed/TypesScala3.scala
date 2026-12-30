package hearth
package typed

import hearth.fp.Id
import scala.collection.immutable.ListMap

trait TypesScala3 extends Types { this: MacroCommonsScala3 =>

  import quotes.*, quotes.reflect.*

  final override type Type[A] = scala.quoted.Type[A]

  object Type extends TypeModule {

    object platformSpecific {

      final class LiteralCodec[U: Type](lift: U => Constant) extends TypeCodec[U] {
        final def toType[A <: U](value: A): Type[A] =
          ConstantType(lift(value)).asType.asInstanceOf[Type[A]]
        final def fromType[A](A: Type[A]): Option[Existential.UpperBounded[U, Id]] =
          if A <:< Type[U] then quoted.Type
            .valueOfConstant[U](using A.asInstanceOf[Type[U]])
            .map(Existential.UpperBounded[U, Id, U](_))
          else None
      }
    }
    import platformSpecific.*

    override def shortName[A: Type]: String = {
      val repr = TypeRepr.of[A]
      // Use show-based extraction for vals (Java/Scala 3 enum values) and for singleton types of
      // non-module terms (e.g. Enumeration values like WeekDay.Mon.type, where isVal returns false
      // but the term symbol gives the correct name)
      val termSym = repr.termSymbol
      val useTermName = Type[A].isVal || (!termSym.isNoSymbol && !termSym.flags.is(Flags.Module))
      if useTermName then {
        // Type symbol approach for case val would upcast it to the enum type.
        val name = repr.dealias.show(using Printer.TypeReprCode)
        name.lastIndexOf('.') match {
          case -1  => name
          case idx => name.substring(idx + 1)
        }
      } else
        repr.dealias match {
          // A method's own type parameter before its type arguments are applied: its type symbol is its bound's, so
          // it would print as `Any` instead of its name (as Scala 2 does).
          case ref: ParamRef =>
            ref.binder match {
              case pt: PolyType   => pt.paramNames(ref.paramNum)
              case tl: TypeLambda => tl.paramNames(ref.paramNum)
              case _              => (ref.typeSymbol.name: String).replaceAll("\\$", "")
            }
          case ByNameType(underlying) => UntypedType.shortName(underlying.asInstanceOf[UntypedType])
          case dealiased              => (dealiased.typeSymbol.name: String).replaceAll("\\$", "")
        }
    }

    // In Scala 3 typeRepr.dealias dealiases only the "main" type but not types applied as type parameters,
    // while in Scala 2 macros it dealiases everything - to keep the same behavior between them we need to
    // apply recursive dealiasing ourselves.
    //
    // Scala 3 also represents a higher-kinded type constructor (`TypeRepr.of[F]`, e.g. `Type.Ctor1.of[F].asUntyped`)
    // as its eta-expansion `[A >: Nothing <: Any] =>> F[A]`, which would print as such wherever it is used (e.g.
    // `SyncLike[[A >: Nothing <: Any] => SomeF[A]]`), while Scala 2 prints `SyncLike[SomeF]` - so we eta-reduce too.
    private def dealiasAll(tpe: TypeRepr): TypeRepr =
      tpe match {
        // An applied ALIAS constructor (e.g. `type FixedFront[A] = Arity2[Unit, A]`, as applied by `Type.Ctor1.apply`) is
        // expanded as a whole - dealiasing only its constructor would leave an unreduced `([A] =>> ...)[Int]`.
        case AppliedType(tycon, args) =>
          val dealiased = tpe.dealias
          if dealiased != tpe then dealiasAll(dealiased) else AppliedType(dealiasAll(tycon), args.map(dealiasAll(_)))
        case OrType(left, right)  => OrType(dealiasAll(left), dealiasAll(right))
        case AndType(left, right) => AndType(dealiasAll(left), dealiasAll(right))
        case tl: TypeLambda       => etaReduced(tl).fold(tpe)(dealiasAll)
        // An alias of an applied type (`type StringOption = Option[String]`) dealiases into one whose arguments can be
        // aliases themselves (`scala.Predef.String`).
        case _ =>
          val dealiased = tpe.dealias
          if dealiased != tpe then dealiasAll(dealiased) else dealiased
      }

    // `[A1, ..., An] =>> F[A1, ..., An]` -> `F`, only for a PURE eta-expansion: unbounded parameters, applied in order
    // to a plain type reference or to a parameter of an enclosing type lambda. Bounded lambdas (`Ctor.Bounded`) and
    // partial applications (`[B] =>> F[Int, B]`) keep their shape, as it carries information.
    private def etaReduced(tl: TypeLambda): Option[TypeRepr] = tl.resType match {
      case AppliedType(tycon @ (TypeRef(_, _) | _: ParamRef), args)
          if args.size == tl.paramNames.size &&
            args.zipWithIndex.forall { case (arg, idx) => arg == tl.param(idx) } &&
            tl.paramBounds.forall(bounds => bounds.low =:= TypeRepr.of[Nothing] && bounds.hi =:= TypeRepr.of[Any]) =>
        Some(tycon)
      case _ => None
    }

    private def prettyPrintRepr[A: Type](repr: TypeRepr, ansi: Boolean): String =
      scala.util
        .Try {
          val symbolFullName = (repr.typeSymbol.fullName: String).replaceAll("\\$", "")
          val colorlessReprName = repr.show(using Printer.TypeReprCode)
          val colorlessReprNameWithoutParams = colorlessReprName.takeWhile(_ != '[')
          val colorfulReprName = if ansi then repr.show(using Printer.TypeReprAnsiCode) else colorlessReprName

          // Classes defined inside a "class" or "def" have package.name.ClassName removed from the type,
          // so we have to prepend it ourselves to keep behavior consistent with Scala 2.
          //
          // TODO: Currently we only add prefix to the outermost type, type parameters are not fixed this way.
          val result = if symbolFullName != colorlessReprNameWithoutParams then {
            val pkg_Len = symbolFullName.length - colorlessReprNameWithoutParams.length
            (0 to pkg_Len)
              .takeWhile(i => symbolFullName.endsWith(("_" * i) + colorlessReprNameWithoutParams))
              .lastOption match {
              case Some(_Len) => symbolFullName.substring(0, pkg_Len - _Len) + colorfulReprName
              case None       => colorfulReprName
            }
          } else colorfulReprName

          // FIXME: This is a quick workaround for missing .type, we have to fix it properly for nested types.
          // TermRef represents a singleton type (term reference) which should also get .type suffix.
          // We use termSymbol to detect TermRef-like types since TermRef.unapply can throw ClassCastException.
          val isSingletonOfTerm = repr.termSymbol != Symbol.noSymbol && !repr.termSymbol.isNoSymbol
          // Not `contains`: a package named e.g. `typesafe` would hide the missing suffix.
          if (Type[A].isObject || Type[A].isVal || isSingletonOfTerm) && !removeAnsiColors(result).endsWith(".type")
          then result + ".type"
          else result
        }
        .getOrElse(repr.toString)
        // Scala 3 JS/Native renders type lambdas with =>> while JVM uses =>;
        // normalize to => for consistent cross-platform output.
        .replace("=>>", "=>")

    // Macros print the same types over and over (as keys, in logs and errors), and a type does not change within an
    // expansion, so each one is printed once.
    private val plainPrints = new java.util.HashMap[TypeRepr, String]
    private val prettyPrints = new java.util.HashMap[TypeRepr, String]
    private def printedOnce(prints: java.util.HashMap[TypeRepr, String], repr: TypeRepr)(print: => String): String = {
      val cached = prints.get(repr)
      if cached != null then cached
      else {
        val printed = print
        prints.put(repr, printed)
        printed
      }
    }

    override def plainPrint[A: Type]: String = printedOnce(plainPrints, TypeRepr.of[A]) {
      dealiasAll(TypeRepr.of[A]) match {
        case _: TypeLambda                      => removeAnsiColors(prettyPrint[A])
        case repr if needsSourceLikePrint(repr) => removeAnsiColors(prettyPrint[A])
        // Printing without colors is what the colors would be removed from, without printing the type twice.
        case repr => removeAnsiColors(prettyPrintRepr[A](repr, ansi = false))
      }
    }
    override def prettyPrint[A: Type]: String = printedOnce(prettyPrints, TypeRepr.of[A]) {
      dealiasAll(TypeRepr.of[A]) match {
        case tl: TypeLambda => typeLambdaPrint(tl, repr => prettyPrintRepr[A](dealiasAll(repr), ansi = true))
        case repr if needsSourceLikePrint(repr) => sourceLikePrint(repr, prettyPrintRepr[A](_, ansi = true))
        case repr                               => prettyPrintRepr[A](repr, ansi = true)
      }
    }

    // Scala 2 has no syntax for type lambdas, and Scala 3 prints every parameter's bounds and kind in full
    // (`[F >: Nothing <: [_$1 >: Nothing <: Any] => Any] => ...`), so on both a type lambda is printed with its
    // parameters as they would be declared in sources: `[F[_], A <: Bound] =>> ...`.
    private def typeLambdaPrint(tl: TypeLambda, print: TypeRepr => String): String =
      s"[${typeParamsPrint(tl.paramNames, tl.paramBounds, print)}] =>> ${print(tl.resType)}"

    private def typeParamsPrint(names: List[String], allBounds: List[TypeBounds], print: TypeRepr => String): String =
      names
        .zip(allBounds)
        .map { case (name, bounds) =>
          bounds.hi match {
            case kind: TypeLambda => s"$name[${kind.paramNames.map(_ => "_").mkString(", ")}]"
            case hi               =>
              val lower = if bounds.low =:= TypeRepr.of[Nothing] then "" else s" >: ${print(bounds.low)}"
              val upper = if hi =:= TypeRepr.of[Any] then "" else s" <: ${print(hi)}"
              name + lower + upper
          }
        }
        .mkString(", ")

    private def needsSourceLikePrint(repr: TypeRepr): Boolean = repr match {
      case _: Refinement        => true
      case AppliedType(_, args) => args.exists(needsSourceLikePrint)
      case _                    => false
    }

    // The compiler prints refinements with their raw member signatures - with the bounds of an alias
    // (`type T >: String <: String`), and a polymorphic function type as `PolyFunction { def apply... }` (which Scala
    // 3.10 changed from `def apply[A](x: A): R` to `def apply[A]: A => R`) - so we print them as in sources instead,
    // the same as on Scala 2: `Parent {\n  type T = String\n}`, `[A <: B] => A => R`.
    private def sourceLikePrint(repr: TypeRepr, print: TypeRepr => String): String = {
      // A bare type parameter has its bound as its type symbol, which `print` would use to qualify its name.
      def printPart(part: TypeRepr): String = part match {
        case ref: ParamRef =>
          ref.binder match {
            case poly: PolyType     => poly.paramNames(ref.paramNum)
            case method: MethodType => method.paramNames(ref.paramNum)
            case lambda: TypeLambda => lambda.paramNames(ref.paramNum)
            case _                  => print(ref)
          }
        case other => sourceLikePrint(dealiasAll(other), print)
      }
      UntypedType.polyFunctionSignature(repr) match {
        case Some((poly, params, result, isContextual)) =>
          val typeParams = typeParamsPrint(poly.paramNames, poly.paramBounds, printPart)
          val valueParams = params match {
            case List(single) => printPart(single)
            case _            => params.map(printPart).mkString("(", ", ", ")")
          }
          s"[$typeParams] => $valueParams ${if isContextual then "?=>" else "=>"} ${printPart(result)}"
        case None =>
          repr match {
            case refinement: Refinement                                        => refinementPrint(refinement, printPart)
            case AppliedType(tycon, args) if args.exists(needsSourceLikePrint) =>
              s"${print(tycon)}[${args.map(arg => sourceLikePrint(dealiasAll(arg), print)).mkString(", ")}]"
            case _ => print(repr)
          }
      }
    }

    private def refinementPrint(refinement: Refinement, printPart: TypeRepr => String): String = {
      val highlight = hearth.treeprinter.SyntaxHighlight.ANSI
      def collect(tpe: TypeRepr, members: List[(String, TypeRepr)]): (TypeRepr, List[(String, TypeRepr)]) = tpe match {
        case Refinement(parent, name, info) => collect(parent, (name, info) :: members)
        case parent                         => (parent, members)
      }
      def boundsPrint(bounds: TypeBounds): String =
        (if bounds.low =:= TypeRepr.of[Nothing] then "" else s" >: ${printPart(bounds.low)}") +
          (if bounds.hi =:= TypeRepr.of[Any] then "" else s" <: ${printPart(bounds.hi)}")
      def signaturePrint(info: TypeRepr): String = info match {
        case poly: PolyType =>
          s"[${typeParamsPrint(poly.paramNames, poly.paramBounds, printPart)}]${signaturePrint(poly.resType)}"
        case method: MethodType =>
          val implicitKeyword = if method.isImplicit then highlight.highlightKeyword("implicit") + " " else ""
          val params = method.paramNames.zip(method.paramTypes).map { case (name, tpe) => s"$name: ${printPart(tpe)}" }
          s"($implicitKeyword${params.mkString(", ")})${signaturePrint(method.resType)}"
        case ByNameType(result) => s": ${printPart(result)}"
        case result             => s": ${printPart(result)}"
      }
      def memberPrint(name: String, info: TypeRepr): String = info match {
        case bounds: TypeBounds =>
          val definition = if bounds.low =:= bounds.hi then s" = ${printPart(bounds.hi)}" else boundsPrint(bounds)
          s"${highlight.highlightKeyword("type")} ${highlight.highlightTypeDef(name)}$definition"
        case _: MethodType | _: PolyType | _: ByNameType =>
          s"${highlight.highlightKeyword("def")} ${highlight.highlightValDef(name)}${signaturePrint(info)}"
        case _ =>
          s"${highlight.highlightKeyword("val")} ${highlight.highlightValDef(name)}${signaturePrint(info)}"
      }
      val (parent, members) = collect(refinement, Nil)
      s"${printPart(parent)} {\n${members.map { case (name, info) => s"  ${memberPrint(name, info)}\n" }.mkString}}"
    }

    override def runtimePlainPrint[A: Type](overrideForType: ?? => Option[Expr[String]]): Expr[String] =
      runtimeAwareTypePrint(
        dealiasAll(TypeRepr.of[A]),
        rawTpe => overrideForType(UntypedType.toTyped[Any](rawTpe).as_??),
        tpe => removeAnsiColors(prettyPrintRepr[A](tpe, ansi = false))
      )
    override def runtimePrettyPrint[A: Type](overrideForType: ?? => Option[Expr[String]]): Expr[String] =
      runtimeAwareTypePrint(
        dealiasAll(TypeRepr.of[A]),
        rawTpe => overrideForType(UntypedType.toTyped[Any](rawTpe).as_??),
        tpe => prettyPrintRepr[A](tpe, ansi = true)
      )
    override def runtimeShortPrint[A: Type](overrideForType: ?? => Option[Expr[String]]): Expr[String] =
      runtimeAwareTypePrint(
        dealiasAll(TypeRepr.of[A]),
        rawTpe => overrideForType(UntypedType.toTyped[Any](rawTpe).as_??),
        tpe => (tpe.dealias.typeSymbol.name: String).replaceAll("\\$", "")
      )

    override lazy val NullCodec: TypeCodec[Null] = LiteralCodec[Null](_ => NullConstant())
    override lazy val UnitCodec: TypeCodec[Unit] = LiteralCodec[Unit](_ => UnitConstant())
    override lazy val BooleanCodec: TypeCodec[Boolean] = LiteralCodec[Boolean](BooleanConstant(_))
    override lazy val ByteCodec: TypeCodec[Byte] = LiteralCodec[Byte](ByteConstant(_))
    override lazy val ShortCodec: TypeCodec[Short] = LiteralCodec[Short](ShortConstant(_))
    override lazy val IntCodec: TypeCodec[Int] = LiteralCodec[Int](IntConstant(_))
    override lazy val LongCodec: TypeCodec[Long] = LiteralCodec[Long](LongConstant(_))
    override lazy val FloatCodec: TypeCodec[Float] = LiteralCodec[Float](FloatConstant(_))
    override lazy val DoubleCodec: TypeCodec[Double] = LiteralCodec[Double](DoubleConstant(_))
    override lazy val CharCodec: TypeCodec[Char] = LiteralCodec[Char](CharConstant(_))
    override lazy val StringCodec: TypeCodec[String] = LiteralCodec[String](StringConstant(_))

    override def Tuple1Codec[T1: TypeCodec]: TypeCodec[Tuple1[T1]] =
      new TypeCodec[Tuple1[T1]] {
        override def toType[B <: Tuple1[T1]](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          import t1.Underlying as A1
          quoted.Type.of[Tuple1[A1]].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Tuple1[T1], Id]] =
          B match {
            case '[Tuple1[a]] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a]])
              } yield Existential.UpperBounded[Tuple1[T1], Id, Tuple1[T1]](
                Tuple1(v1.value.asInstanceOf[T1])
              )(using B.asInstanceOf[Type[Tuple1[T1]]])
            case _ => None
          }
      }

    override def Tuple2Codec[T1: TypeCodec, T2: TypeCodec]: TypeCodec[(T1, T2)] =
      new TypeCodec[(T1, T2)] {
        override def toType[B <: (T1, T2)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          import t1.Underlying as A1
          import t2.Underlying as A2
          quoted.Type.of[(A1, A2)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2), Id]] =
          B match {
            case '[(a1, a2)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
              } yield Existential.UpperBounded[(T1, T2), Id, (T1, T2)](
                (v1.value.asInstanceOf[T1], v2.value.asInstanceOf[T2])
              )(using B.asInstanceOf[Type[(T1, T2)]])
            case _ => None
          }
      }

    override def Tuple3Codec[T1: TypeCodec, T2: TypeCodec, T3: TypeCodec]: TypeCodec[(T1, T2, T3)] =
      new TypeCodec[(T1, T2, T3)] {
        override def toType[B <: (T1, T2, T3)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          quoted.Type.of[(A1, A2, A3)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3), Id]] =
          B match {
            case '[(a1, a2, a3)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
              } yield Existential.UpperBounded[(T1, T2, T3), Id, (T1, T2, T3)](
                (v1.value.asInstanceOf[T1], v2.value.asInstanceOf[T2], v3.value.asInstanceOf[T3])
              )(using B.asInstanceOf[Type[(T1, T2, T3)]])
            case _ => None
          }
      }

    override def Tuple4Codec[T1: TypeCodec, T2: TypeCodec, T3: TypeCodec, T4: TypeCodec]: TypeCodec[(T1, T2, T3, T4)] =
      new TypeCodec[(T1, T2, T3, T4)] {
        override def toType[B <: (T1, T2, T3, T4)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          quoted.Type.of[(A1, A2, A3, A4)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3, T4), Id]] =
          B match {
            case '[(a1, a2, a3, a4)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
              } yield Existential.UpperBounded[(T1, T2, T3, T4), Id, (T1, T2, T3, T4)](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4)]])
            case _ => None
          }
      }

    override def Tuple5Codec[T1: TypeCodec, T2: TypeCodec, T3: TypeCodec, T4: TypeCodec, T5: TypeCodec]
        : TypeCodec[(T1, T2, T3, T4, T5)] =
      new TypeCodec[(T1, T2, T3, T4, T5)] {
        override def toType[B <: (T1, T2, T3, T4, T5)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          quoted.Type.of[(A1, A2, A3, A4, A5)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
              } yield Existential.UpperBounded[(T1, T2, T3, T4, T5), Id, (T1, T2, T3, T4, T5)](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5)]])
            case _ => None
          }
      }

    override def Tuple6Codec[T1: TypeCodec, T2: TypeCodec, T3: TypeCodec, T4: TypeCodec, T5: TypeCodec, T6: TypeCodec]
        : TypeCodec[(T1, T2, T3, T4, T5, T6)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          quoted.Type.of[(A1, A2, A3, A4, A5, A6)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
              } yield Existential.UpperBounded[(T1, T2, T3, T4, T5, T6), Id, (T1, T2, T3, T4, T5, T6)](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6)]])
            case _ => None
          }
      }

    override def Tuple7Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
              } yield Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7), Id, (T1, T2, T3, T4, T5, T6, T7)](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7)]])
            case _ => None
          }
      }

    override def Tuple8Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
              } yield Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8), Id, (T1, T2, T3, T4, T5, T6, T7, T8)](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8)]])
            case _ => None
          }
      }

    override def Tuple9Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
              } yield Existential
                .UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9), Id, (T1, T2, T3, T4, T5, T6, T7, T8, T9)](
                  (
                    v1.value.asInstanceOf[T1],
                    v2.value.asInstanceOf[T2],
                    v3.value.asInstanceOf[T3],
                    v4.value.asInstanceOf[T4],
                    v5.value.asInstanceOf[T5],
                    v6.value.asInstanceOf[T6],
                    v7.value.asInstanceOf[T7],
                    v8.value.asInstanceOf[T8],
                    v9.value.asInstanceOf[T9]
                  )
                )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9)]])
            case _ => None
          }
      }

    override def Tuple10Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
              } yield Existential
                .UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10), Id, (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)](
                  (
                    v1.value.asInstanceOf[T1],
                    v2.value.asInstanceOf[T2],
                    v3.value.asInstanceOf[T3],
                    v4.value.asInstanceOf[T4],
                    v5.value.asInstanceOf[T5],
                    v6.value.asInstanceOf[T6],
                    v7.value.asInstanceOf[T7],
                    v8.value.asInstanceOf[T8],
                    v9.value.asInstanceOf[T9],
                    v10.value.asInstanceOf[T10]
                  )
                )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)]])
            case _ => None
          }
      }

    override def Tuple11Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11)]])
            case _ => None
          }
      }

    override def Tuple12Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12)]])
            case _ => None
          }
      }

    override def Tuple13Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13)]])
            case _ => None
          }
      }

    override def Tuple14Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14)]])
            case _ => None
          }
      }

    override def Tuple15Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)](
            value: B
        ): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15)].asInstanceOf[Type[B]]
        }
        override def fromType[B](
            B: Type[B]
        ): Option[Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15), Id]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15)]])
            case _ => None
          }
      }

    override def Tuple16Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)](
            value: B
        ): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          quoted.Type.of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16)].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[
          Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16), Id]
        ] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16]
                )
              )(using B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16)]])
            case _ => None
          }
      }

    override def Tuple17Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)](
            value: B
        ): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[
          Existential.UpperBounded[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17), Id]
        ] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17]
                )
              )(using
                B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17)]]
              )
            case _ => None
          }
      }

    override def Tuple18Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec,
        T18: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)] {
        override def toType[B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)](
            value: B
        ): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          val t18 = TypeCodec[T18].toType(value._18)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          import t18.Underlying as A18
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[
          (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18),
          Id
        ]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
                v18 <- TypeCodec[T18].fromType(summon[Type[a18]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17],
                  v18.value.asInstanceOf[T18]
                )
              )(using
                B.asInstanceOf[Type[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18)]]
              )
            case _ => None
          }
      }

    override def Tuple19Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec,
        T18: TypeCodec,
        T19: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)] {
        override def toType[
            B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)
        ](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          val t18 = TypeCodec[T18].toType(value._18)
          val t19 = TypeCodec[T19].toType(value._19)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          import t18.Underlying as A18
          import t19.Underlying as A19
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[
          (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19),
          Id
        ]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
                v18 <- TypeCodec[T18].fromType(summon[Type[a18]])
                v19 <- TypeCodec[T19].fromType(summon[Type[a19]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17],
                  v18.value.asInstanceOf[T18],
                  v19.value.asInstanceOf[T19]
                )
              )(using
                B.asInstanceOf[Type[
                  (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19)
                ]]
              )
            case _ => None
          }
      }

    override def Tuple20Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec,
        T18: TypeCodec,
        T19: TypeCodec,
        T20: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)] {
        override def toType[
            B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)
        ](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          val t18 = TypeCodec[T18].toType(value._18)
          val t19 = TypeCodec[T19].toType(value._19)
          val t20 = TypeCodec[T20].toType(value._20)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          import t18.Underlying as A18
          import t19.Underlying as A19
          import t20.Underlying as A20
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[
          (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20),
          Id
        ]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
                v18 <- TypeCodec[T18].fromType(summon[Type[a18]])
                v19 <- TypeCodec[T19].fromType(summon[Type[a19]])
                v20 <- TypeCodec[T20].fromType(summon[Type[a20]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17],
                  v18.value.asInstanceOf[T18],
                  v19.value.asInstanceOf[T19],
                  v20.value.asInstanceOf[T20]
                )
              )(using
                B.asInstanceOf[Type[
                  (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20)
                ]]
              )
            case _ => None
          }
      }

    override def Tuple21Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec,
        T18: TypeCodec,
        T19: TypeCodec,
        T20: TypeCodec,
        T21: TypeCodec
    ]: TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)] =
      new TypeCodec[(T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)] {
        override def toType[
            B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)
        ](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          val t18 = TypeCodec[T18].toType(value._18)
          val t19 = TypeCodec[T19].toType(value._19)
          val t20 = TypeCodec[T20].toType(value._20)
          val t21 = TypeCodec[T21].toType(value._21)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          import t18.Underlying as A18
          import t19.Underlying as A19
          import t20.Underlying as A20
          import t21.Underlying as A21
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[
          (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21),
          Id
        ]] =
          B match {
            case '[(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21)] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
                v18 <- TypeCodec[T18].fromType(summon[Type[a18]])
                v19 <- TypeCodec[T19].fromType(summon[Type[a19]])
                v20 <- TypeCodec[T20].fromType(summon[Type[a20]])
                v21 <- TypeCodec[T21].fromType(summon[Type[a21]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17],
                  v18.value.asInstanceOf[T18],
                  v19.value.asInstanceOf[T19],
                  v20.value.asInstanceOf[T20],
                  v21.value.asInstanceOf[T21]
                )
              )(using
                B.asInstanceOf[Type[
                  (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21)
                ]]
              )
            case _ => None
          }
      }

    override def Tuple22Codec[
        T1: TypeCodec,
        T2: TypeCodec,
        T3: TypeCodec,
        T4: TypeCodec,
        T5: TypeCodec,
        T6: TypeCodec,
        T7: TypeCodec,
        T8: TypeCodec,
        T9: TypeCodec,
        T10: TypeCodec,
        T11: TypeCodec,
        T12: TypeCodec,
        T13: TypeCodec,
        T14: TypeCodec,
        T15: TypeCodec,
        T16: TypeCodec,
        T17: TypeCodec,
        T18: TypeCodec,
        T19: TypeCodec,
        T20: TypeCodec,
        T21: TypeCodec,
        T22: TypeCodec
    ]: TypeCodec[
      (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)
    ] =
      new TypeCodec[
        (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)
      ] {
        override def toType[
            B <: (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)
        ](value: B): Type[B] = {
          val t1 = TypeCodec[T1].toType(value._1)
          val t2 = TypeCodec[T2].toType(value._2)
          val t3 = TypeCodec[T3].toType(value._3)
          val t4 = TypeCodec[T4].toType(value._4)
          val t5 = TypeCodec[T5].toType(value._5)
          val t6 = TypeCodec[T6].toType(value._6)
          val t7 = TypeCodec[T7].toType(value._7)
          val t8 = TypeCodec[T8].toType(value._8)
          val t9 = TypeCodec[T9].toType(value._9)
          val t10 = TypeCodec[T10].toType(value._10)
          val t11 = TypeCodec[T11].toType(value._11)
          val t12 = TypeCodec[T12].toType(value._12)
          val t13 = TypeCodec[T13].toType(value._13)
          val t14 = TypeCodec[T14].toType(value._14)
          val t15 = TypeCodec[T15].toType(value._15)
          val t16 = TypeCodec[T16].toType(value._16)
          val t17 = TypeCodec[T17].toType(value._17)
          val t18 = TypeCodec[T18].toType(value._18)
          val t19 = TypeCodec[T19].toType(value._19)
          val t20 = TypeCodec[T20].toType(value._20)
          val t21 = TypeCodec[T21].toType(value._21)
          val t22 = TypeCodec[T22].toType(value._22)
          import t1.Underlying as A1
          import t2.Underlying as A2
          import t3.Underlying as A3
          import t4.Underlying as A4
          import t5.Underlying as A5
          import t6.Underlying as A6
          import t7.Underlying as A7
          import t8.Underlying as A8
          import t9.Underlying as A9
          import t10.Underlying as A10
          import t11.Underlying as A11
          import t12.Underlying as A12
          import t13.Underlying as A13
          import t14.Underlying as A14
          import t15.Underlying as A15
          import t16.Underlying as A16
          import t17.Underlying as A17
          import t18.Underlying as A18
          import t19.Underlying as A19
          import t20.Underlying as A20
          import t21.Underlying as A21
          import t22.Underlying as A22
          quoted.Type
            .of[(A1, A2, A3, A4, A5, A6, A7, A8, A9, A10, A11, A12, A13, A14, A15, A16, A17, A18, A19, A20, A21, A22)]
            .asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[
          (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22),
          Id
        ]] =
          B match {
            case '[(
                    a1,
                    a2,
                    a3,
                    a4,
                    a5,
                    a6,
                    a7,
                    a8,
                    a9,
                    a10,
                    a11,
                    a12,
                    a13,
                    a14,
                    a15,
                    a16,
                    a17,
                    a18,
                    a19,
                    a20,
                    a21,
                    a22
                )] =>
              for {
                v1 <- TypeCodec[T1].fromType(summon[Type[a1]])
                v2 <- TypeCodec[T2].fromType(summon[Type[a2]])
                v3 <- TypeCodec[T3].fromType(summon[Type[a3]])
                v4 <- TypeCodec[T4].fromType(summon[Type[a4]])
                v5 <- TypeCodec[T5].fromType(summon[Type[a5]])
                v6 <- TypeCodec[T6].fromType(summon[Type[a6]])
                v7 <- TypeCodec[T7].fromType(summon[Type[a7]])
                v8 <- TypeCodec[T8].fromType(summon[Type[a8]])
                v9 <- TypeCodec[T9].fromType(summon[Type[a9]])
                v10 <- TypeCodec[T10].fromType(summon[Type[a10]])
                v11 <- TypeCodec[T11].fromType(summon[Type[a11]])
                v12 <- TypeCodec[T12].fromType(summon[Type[a12]])
                v13 <- TypeCodec[T13].fromType(summon[Type[a13]])
                v14 <- TypeCodec[T14].fromType(summon[Type[a14]])
                v15 <- TypeCodec[T15].fromType(summon[Type[a15]])
                v16 <- TypeCodec[T16].fromType(summon[Type[a16]])
                v17 <- TypeCodec[T17].fromType(summon[Type[a17]])
                v18 <- TypeCodec[T18].fromType(summon[Type[a18]])
                v19 <- TypeCodec[T19].fromType(summon[Type[a19]])
                v20 <- TypeCodec[T20].fromType(summon[Type[a20]])
                v21 <- TypeCodec[T21].fromType(summon[Type[a21]])
                v22 <- TypeCodec[T22].fromType(summon[Type[a22]])
              } yield Existential.UpperBounded[
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22),
                Id,
                (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)
              ](
                (
                  v1.value.asInstanceOf[T1],
                  v2.value.asInstanceOf[T2],
                  v3.value.asInstanceOf[T3],
                  v4.value.asInstanceOf[T4],
                  v5.value.asInstanceOf[T5],
                  v6.value.asInstanceOf[T6],
                  v7.value.asInstanceOf[T7],
                  v8.value.asInstanceOf[T8],
                  v9.value.asInstanceOf[T9],
                  v10.value.asInstanceOf[T10],
                  v11.value.asInstanceOf[T11],
                  v12.value.asInstanceOf[T12],
                  v13.value.asInstanceOf[T13],
                  v14.value.asInstanceOf[T14],
                  v15.value.asInstanceOf[T15],
                  v16.value.asInstanceOf[T16],
                  v17.value.asInstanceOf[T17],
                  v18.value.asInstanceOf[T18],
                  v19.value.asInstanceOf[T19],
                  v20.value.asInstanceOf[T20],
                  v21.value.asInstanceOf[T21],
                  v22.value.asInstanceOf[T22]
                )
              )(using
                B.asInstanceOf[Type[
                  (T1, T2, T3, T4, T5, T6, T7, T8, T9, T10, T11, T12, T13, T14, T15, T16, T17, T18, T19, T20, T21, T22)
                ]]
              )
            case _ => None
          }
      }

    override def OptionCodec[A: TypeCodec]: TypeCodec[Option[A]] =
      new TypeCodec[Option[A]] {
        private val someCodec = SomeCodec[A]
        private val noneCodec = NoneCodec
        override def toType[B <: Option[A]](value: B): Type[B] = value match {
          case s: Some[A @unchecked] => someCodec.toType(s).asInstanceOf[Type[B]]
          case None                  => noneCodec.toType(None).asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Option[A], Id]] =
          noneCodec
            .fromType(B)
            .map(_.asInstanceOf[Existential.UpperBounded[Option[A], Id]])
            .orElse(someCodec.fromType(B).map(_.asInstanceOf[Existential.UpperBounded[Option[A], Id]]))
            .orElse(B match {
              case '[Option[a]] =>
                // Cannot decode Option[A] without knowing if it is Some or None
                None
              case _ => None
            })
      }

    override def SomeCodec[A: TypeCodec]: TypeCodec[Some[A]] =
      new TypeCodec[Some[A]] {
        override def toType[B <: Some[A]](value: B): Type[B] = {
          val ta = TypeCodec[A].toType(value.value)
          import ta.Underlying as A0
          quoted.Type.of[Some[A0]].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Some[A], Id]] =
          B match {
            case '[Some[a]] =>
              TypeCodec[A].fromType(summon[Type[a]]).map { v =>
                Existential.UpperBounded[Some[A], Id, Some[A]](Some(v.value.asInstanceOf[A]))(using
                  B.asInstanceOf[Type[Some[A]]]
                )
              }
            case _ => None
          }
      }

    override lazy val NoneCodec: TypeCodec[None.type] = new TypeCodec[None.type] {
      override def toType[B <: None.type](value: B): Type[B] = quoted.Type.of[None.type].asInstanceOf[Type[B]]
      override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[None.type, Id]] =
        B match {
          case '[None.type] =>
            Some(Existential.UpperBounded[None.type, Id, None.type](None)(using B.asInstanceOf[Type[None.type]]))
          case _ => None
        }
    }

    override def EitherCodec[L: TypeCodec: Type, R: TypeCodec: Type]: TypeCodec[Either[L, R]] =
      new TypeCodec[Either[L, R]] {
        private val leftCodec = LeftCodec[L, R]
        private val rightCodec = RightCodec[L, R]
        override def toType[B <: Either[L, R]](value: B): Type[B] = value match {
          case l: Left[L @unchecked, R @unchecked]  => leftCodec.toType(l).asInstanceOf[Type[B]]
          case r: Right[L @unchecked, R @unchecked] => rightCodec.toType(r).asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Either[L, R], Id]] =
          leftCodec
            .fromType(B)
            .map(_.asInstanceOf[Existential.UpperBounded[Either[L, R], Id]])
            .orElse(rightCodec.fromType(B).map(_.asInstanceOf[Existential.UpperBounded[Either[L, R], Id]]))
      }

    override def LeftCodec[L: TypeCodec: Type, R: TypeCodec: Type]: TypeCodec[Left[L, R]] =
      new TypeCodec[Left[L, R]] {
        override def toType[B <: Left[L, R]](value: B): Type[B] = {
          val tl = TypeCodec[L].toType(value.value)
          import tl.Underlying as L0
          quoted.Type.of[Left[L0, R]].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Left[L, R], Id]] =
          B match {
            case '[Left[l, ?]] =>
              TypeCodec[L].fromType(summon[Type[l]]).map { v =>
                Existential.UpperBounded[Left[L, R], Id, Left[L, R]](Left(v.value.asInstanceOf[L]))(using
                  B.asInstanceOf[Type[Left[L, R]]]
                )
              }
            case _ => None
          }
      }

    override def RightCodec[L: TypeCodec: Type, R: TypeCodec: Type]: TypeCodec[Right[L, R]] =
      new TypeCodec[Right[L, R]] {
        override def toType[B <: Right[L, R]](value: B): Type[B] = {
          val tr = TypeCodec[R].toType(value.value)
          import tr.Underlying as R0
          quoted.Type.of[Right[L, R0]].asInstanceOf[Type[B]]
        }
        override def fromType[B](B: Type[B]): Option[Existential.UpperBounded[Right[L, R], Id]] =
          B match {
            case '[Right[?, r]] =>
              TypeCodec[R].fromType(summon[Type[r]]).map { v =>
                Existential.UpperBounded[Right[L, R], Id, Right[L, R]](Right(v.value.asInstanceOf[R]))(using
                  B.asInstanceOf[Type[Right[L, R]]]
                )
              }
            case _ => None
          }
      }
  }
}
