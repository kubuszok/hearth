package hearth
package std

import hearth.data.Data

@CrossMacroBundle
trait StdExtensionsFixturesImpl { this: MacroCommons & StdExtensions =>

  private val IntType = Type.of[Int]
  private val StringType = Type.of[String]
  private val DataType = Type.of[Data]
  private val BuilderType = Type.Ctor2.of[scala.collection.mutable.Builder]

  Environment.loadStandardExtensions() match {
    case ExtensionLoadingResult.LoaderFailed(error) =>
      Environment.reportErrorAndAbort("Failed to resolve extensions: " + error.toString)
    case ExtensionLoadingResult.SomeFailed(_, errors) =>
      Environment.reportErrorAndAbort(
        "Failed to load standard extensions: " + errors.toNonEmptyVector.map(_._2).mkString("\n")
      )
    // case ExtensionLoadingResult.AllLoaded(extensions) =>
    //   println("Loaded standard extensions: " + extensions.map(_.getClass.getName).mkString(", "))
    case _ =>
  }

  def testIsCollection[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsMap(isMap) =>
      import isMap.{Underlying as Pair, value as isMapOf}
      import isMapOf.{Key, Value, CtorResult}
      // For returning the result
      implicit val dataType: Type[Data] = DataType
      // For upcasting
      implicit val intType: Type[Int] = IntType
      implicit val stringType: Type[String] = StringType
      // For the builder
      implicit val builderType: Type[scala.collection.mutable.Builder[Pair, CtorResult]] =
        BuilderType[Pair, CtorResult]

      val iteration = Expr.quote {
        val it = Expr.splice(isMapOf.asIterable(value))
        Data(it.map { pair =>
          val key = Expr.splice(isMapOf.key(Expr.quote(pair)))
          val value = Expr.splice(isMapOf.value(Expr.quote(pair)))
          Data.map(
            "key" -> Data(key.toString),
            "value" -> Data(value.toString)
          )
        }.toList)
      }

      val handleBuilder = handleSmartConstructor(isMapOf.build) { a =>
        Expr.quote(Data(Expr.splice(a).toString))
      }
      val building = if (Key <:< IntType && Value <:< StringType) Expr.quote {
        val key = Expr.splice(Expr(1).upcast[Key])
        val value = Expr.splice(Expr("one").upcast[Value])
        val pair = Expr.splice(isMapOf.pair(Expr.quote(key), Expr.quote(value)))
        val b = Expr.splice(isMapOf.factory).newBuilder
        b.addOne(pair)
        Expr.splice(handleBuilder(Expr.quote(b)))
      }
      else Expr(Data("<not a map of int and string>"))

      Expr.quote {
        Data.map(
          "iteration" -> Expr.splice(iteration),
          "building" -> Expr.splice(building)
        )
      }
    case IsCollection(isCollection) =>
      import isCollection.{Underlying as Elem, value as isCollectionOf}
      import isCollectionOf.CtorResult
      // For returning the result
      implicit val dataType: Type[Data] = DataType
      // For upcasting
      implicit val stringType: Type[String] = StringType
      // For the builder
      implicit val builderType: Type[scala.collection.mutable.Builder[Elem, CtorResult]] =
        BuilderType[Elem, CtorResult]

      // Option/Optional are iterated without the provider: on Scala 2 its trees would capture ctx as a free term.
      val iteration =
        if (Type[A].plainPrint.startsWith("scala.Option["))
          Expr.quote {
            val lst = Expr.splice(value).asInstanceOf[scala.Option[Any]].toList
            Data(lst.map(elem => Data(elem.toString)).toList)
          }
        else if (Type[A].plainPrint.startsWith("java.util.Optional["))
          Expr.quote {
            val o = Expr.splice(value).asInstanceOf[java.util.Optional[Any]]
            val lst = if (o.isPresent) List(o.get()) else Nil
            Data(lst.map(elem => Data(elem.toString)).toList)
          }
        else
          Expr.quote {
            val it = Expr.splice(isCollectionOf.asIterable(value))
            Data(it.map { elem =>
              Data(elem.toString)
            }.toList)
          }

      val handleBuilder = handleSmartConstructor(isCollectionOf.build) { a =>
        if (
          Type[A].isArray || Type[A].plainPrint
            .startsWith("scala.IArray") || Type[A].plainPrint.startsWith("java.util.")
        )
          Expr.quote(Data(Expr.splice(a).toString.takeWhile(c => c != ';' && c != '@' && c != '$')))
        else Expr.quote(Data(Expr.splice(a).toString))
      }
      // For Option/Optional, build without using provider's factory/build to avoid free term capture in Scala 2.
      // (EnumSet has a non-String element, so it falls through to the final "<not a collection of string>" branch.)
      val building =
        if (Type[A].plainPrint.startsWith("scala.Option[") && Elem <:< StringType)
          Expr.quote(Data(Option(Expr.splice(Expr("one"))).toString))
        else if (Type[A].plainPrint.startsWith("java.util.Optional[") && Elem <:< StringType)
          Expr.quote(Data(java.util.Optional.of(Expr.splice(Expr("one"))).toString))
        else if (Elem <:< StringType) Expr.quote {
          val b = Expr.splice(isCollectionOf.factory).newBuilder
          val one = Expr.splice(Expr("one").upcast[Elem])
          b.addOne(one)
          Expr.splice(handleBuilder(Expr.quote(b)))
        }
        else Expr(Data("<not a collection of string>"))

      Expr.quote {
        Data.map(
          "iteration" -> Expr.splice(iteration),
          "building" -> Expr.splice(building)
        )
      }
    case _ => Expr(Data("<no collection>"))
  }

  def testIsOption[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsOption(isOption) =>
      import isOption.Underlying as Item
      // For returning the result
      implicit val dataType: Type[Data] = DataType
      // For upcasting
      implicit val stringType: Type[String] = StringType

      // FIXME: when it had a form:
      // val folding = Expr.quote {
      //   val opt = Expr.splice(value)
      //   Expr.splice(
      //     isOption.value.fold[Data](Expr.quote(opt))(
      //       onEmpty = Expr.quote(Data("empty")),
      //       onSome = (item: Expr[Item]) =>
      //         Expr.quote {
      //           val i = Expr.splice(item)
      //           Data(s"some: " + i.toString)
      //         }
      //     )
      //   )
      // }
      // it would fail with:
      //   Exception occurred while executing macro expansion.
      //   scala.quoted.runtime.impl.ScopeException: Expression created in a splice was used outside of that splice.
      // so we have to fix something about our ctx manipulation logic.
      val folding = isOption.value.fold(value)(
        Expr(Data("empty")),
        (item: Expr[Item]) =>
          Expr.quote {
            val i = Expr.splice(item)
            Data(s"some: " + i.toString)
          }
      )

      val getOrElseTest = if (Item <:< StringType) Expr.quote {
        val opt = Expr.splice(value)
        Data(
          Expr
            .splice(
              isOption.value.getOrElse(Expr.quote(opt))(
                Expr("default").upcast[Item]
              )
            )
            .toString
        )
      }
      else Expr(Data("<not an option of string>"))

      val building = if (Item <:< StringType) Expr.quote {
        val some = Expr.splice(isOption.value.of(Expr("test").upcast[Item]))
        val empty = Expr.splice(isOption.value.empty)
        Data.map(
          "some" -> Data(some.toString),
          "empty" -> Data(empty.toString)
        )
      }
      else Expr(Data("<not an option of string>"))

      Expr.quote {
        Data.map(
          "folding" -> Expr.splice(folding),
          "getOrElse" -> Expr.splice(getOrElseTest),
          "building" -> Expr.splice(building)
        )
      }
    case _ => Expr(Data("<no option>"))
  }

  def testIsEither[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsEither(isEither) =>
      import isEither.{LeftValue, RightValue}
      // For returning the result
      implicit val dataType: Type[Data] = DataType
      // For upcasting
      implicit val stringType: Type[String] = StringType
      implicit val intType: Type[Int] = IntType

      val folding = Expr.quote {
        val either = Expr.splice(value)
        Expr.splice(
          isEither.value.fold[Data](Expr.quote(either))(
            onLeft = (left: Expr[LeftValue]) =>
              Expr.quote {
                Data(s"left: ${Expr.splice(left).toString}")
              },
            onRight = (right: Expr[RightValue]) =>
              Expr.quote {
                Data(s"right: ${Expr.splice(right).toString}")
              }
          )
        )
      }

      val getOrElseTest = if (RightValue <:< StringType) Expr.quote {
        val either = Expr.splice(value)
        Data(
          Expr
            .splice(
              isEither.value.getOrElse(Expr.quote(either))(
                Expr("default").upcast[RightValue]
              )
            )
            .toString
        )
      }
      else Expr(Data("<not an either with string right>"))

      val building = if (LeftValue <:< StringType && RightValue <:< IntType) Expr.quote {
        val left = Expr.splice(isEither.value.left(Expr("error").upcast[LeftValue]))
        val right = Expr.splice(isEither.value.right(Expr(42).upcast[RightValue]))
        Data.map(
          "left" -> Data(left.toString),
          "right" -> Data(right.toString)
        )
      }
      else
        Expr(
          Data.map(
            "left" -> Data("<not an either of string and int>"),
            "right" -> Data("<not an either of string and int>")
          )
        )

      Expr.quote {
        Data.map(
          "folding" -> Expr.splice(folding),
          "getOrElse" -> Expr.splice(getOrElseTest),
          "building" -> Expr.splice(building)
        )
      }
    case _ => Expr(Data("<no either>"))
  }

  def testIsValueType[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsValueType(isValueType) =>
      import isValueType.Underlying as Inner
      // For returning the result
      implicit val dataType: Type[Data] = DataType
      // For upcasting
      implicit val stringType: Type[String] = StringType

      val unwrapping = Expr.quote {
        val outer = Expr.splice(value)
        val inner = Expr.splice(isValueType.value.unwrap(Expr.quote(outer)))
        Data(s"unwrapped: ${inner.toString}")
      }

      val handleWrap = handleSmartConstructor(isValueType.value.wrap) { a =>
        Expr.quote(Data(Expr.splice(a).toString))
      }
      val wrapping = if (Inner =:= StringType) Expr.quote {
        val inner = Expr.splice(Expr("test").upcast[Inner])
        Expr.splice(handleWrap(Expr.quote(inner)))
      }
      else Expr(Data("<not a value type of string>"))

      Expr.quote {
        Data.map(
          "unwrapping" -> Expr.splice(unwrapping),
          "wrapping" -> Expr.splice(wrapping)
        )
      }
    case _ => Expr(Data("<no value type>"))
  }

  // Re-wrapping an unwrapped value must produce an expression typed as the value type itself - for an
  // opaque type it must NOT be seen as its underlying representation (which would happen if the companion was
  // referenced through a path from inside the opaque type's defining scope).
  def testIsValueTypeRewrapType[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsValueType(isValueType) =>
      import isValueType.Underlying as Inner
      isValueType.value.wrap match {
        case CtorLikeOf.PlainValue(ctor, _) =>
          val rewrapped = Expr.typeOf(ctor(isValueType.value.unwrap(value)))
          Expr(
            Data.map(
              "rewrappedIsValueType" -> Data(rewrapped =:= Type[A]),
              "rewrappedIsInner" -> Data(rewrapped <:< Type[Inner])
            )
          )
        case _ => Expr(Data("<not a plain value type>"))
      }
    case _ => Expr(Data("<no value type>"))
  }

  private def handleSmartConstructor[Input: Type, Output: Type](
      build: CtorLikeOf[Input, Output]
  )(onValid: Expr[Output] => Expr[Data]): Expr[Input] => Expr[Data] = build match {
    case CtorLikeOf.PlainValue(ctor, _) =>
      (in: Expr[Input]) => onValid(ctor(in))
    case CtorLikeOf.EitherStringOrValue(ctor, _) =>
      (in: Expr[Input]) =>
        Expr.quote {
          Expr.splice(ctor(in)) match {
            case Right(value) => Expr.splice(onValid(Expr.quote(value)))
            case Left(err)    => Data(s"error: $err")
          }
        }
    case CtorLikeOf.EitherIterableStringOrValue(ctor, _) =>
      (in: Expr[Input]) =>
        Expr.quote {
          Expr.splice(ctor(in)) match {
            case Right(value) => Expr.splice(onValid(Expr.quote(value)))
            case Left(errs)   => Data(s"errors: ${errs.mkString(", ")}")
          }
        }
    case CtorLikeOf.EitherThrowableOrValue(ctor, _) =>
      (in: Expr[Input]) =>
        Expr.quote {
          Expr.splice(ctor(in)) match {
            case Right(value) => Expr.splice(onValid(Expr.quote(value)))
            case Left(err)    => Data(s"error: ${err.getMessage}")
          }
        }
    case CtorLikeOf.EitherIterableThrowableOrValue(ctor, _) =>
      (in: Expr[Input]) =>
        Expr.quote {
          Expr.splice(ctor(in)) match {
            case Right(value) => Expr.splice(onValid(Expr.quote(value)))
            case Left(errs)   => Data(s"errors: ${errs.map(_.getMessage).mkString(", ")}")
          }
        }
  }

  def testIsCollectionForeach[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsMap(isMap) =>
      import isMap.{Underlying as Pair, value as isMapOf}
      import isMapOf.{Key, Value}
      implicit val dataType: Type[Data] = DataType

      val foreachExpr = isMapOf.foreach(value) { pair =>
        val keyExpr = isMapOf.key(pair)
        val valueExpr = isMapOf.value(pair)
        Expr.quote {
          ForeachTestHelper.add(Expr.splice(keyExpr).toString + "=" + Expr.splice(valueExpr).toString)
        }
      }
      Expr.quote {
        ForeachTestHelper.reset()
        Expr.splice(foreachExpr)
        Data(ForeachTestHelper.result().map { entry =>
          val parts = entry.split("=", 2)
          Data.map("key" -> Data(parts(0)), "value" -> Data(parts(1)))
        })
      }
    case IsCollection(isCollection) =>
      import isCollection.{Underlying as Elem, value as isCollectionOf}
      implicit val dataType: Type[Data] = DataType

      val foreachExpr = isCollectionOf.foreach(value) { item =>
        Expr.quote {
          ForeachTestHelper.add(Expr.splice(item).toString)
        }
      }
      Expr.quote {
        ForeachTestHelper.reset()
        Expr.splice(foreachExpr)
        Data(ForeachTestHelper.result().map(Data(_)))
      }
    case _ => Expr(Data("<no collection>"))
  }

  def testCtorLikes[A: Type]: Expr[Data] =
    CtorLikes.unapply(Type[A]) match {
      case Some(ctors) =>
        val ctorInfos = ctors.toList.map { existential =>
          import existential.Underlying as Input
          val ctorType = existential.value match {
            case _: CtorLikeOf.PlainValue[?, ?]                     => "PlainValue"
            case _: CtorLikeOf.EitherStringOrValue[?, ?]            => "EitherStringOrValue"
            case _: CtorLikeOf.EitherIterableStringOrValue[?, ?]    => "EitherIterableStringOrValue"
            case _: CtorLikeOf.EitherThrowableOrValue[?, ?]         => "EitherThrowableOrValue"
            case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] => "EitherIterableThrowableOrValue"
            case other                                              => s"Unknown(${other.getClass.getSimpleName})"
          }
          val inputType = Input.plainPrint
          val methodName = existential.value.method.map(_.name).getOrElse("<no method>")
          (ctorType, inputType, methodName)
        }

        val ctorDataList: List[Data] = ctorInfos.map { case (ctorType, inputType, methodName) =>
          Data.map(
            "type" -> Data(ctorType),
            "input" -> Data(inputType),
            "method" -> Data(methodName)
          )
        }

        Expr(
          Data.map(
            "count" -> Data(ctors.size.toString),
            "ctors" -> Data(ctorDataList)
          )
        )
      case None =>
        Expr(Data("<no ctors>"))
    }

  def testParse[A: Type]: Expr[Data] = {
    def resultToData[B](result: ProviderResult[B]): Data = result match {
      case _: ProviderResult.Matched[?]    => Data("matched")
      case ProviderResult.Skipped(reasons) =>
        Data.map(
          "status" -> Data("skipped"),
          "count" -> Data(reasons.toList.size)
        )
    }

    Expr(
      Data.map(
        "IsCollection" -> resultToData(IsCollection.parse[A]),
        "IsOption" -> resultToData(IsOption.parse[A]),
        "IsEither" -> resultToData(IsEither.parse[A]),
        "IsValueType" -> resultToData(IsValueType.parse[A]),
        "CtorLikes" -> resultToData(CtorLikes.parse[A])
      )
    )
  }

  private val CharType = Type.of[Char]
  private val ThrowableType = Type.of[Throwable]

  // Skip reasons are rendered with `prettyPrint`, which colours the type names.
  private def stripAnsi(s: String): String = s.replaceAll("\u001b\\[[0-9;]*m", "")

  private def ctorLikeKind(ctor: CtorLikeOf[?, ?]): String = ctor match {
    case _: CtorLikeOf.PlainValue[?, ?]                     => "PlainValue"
    case _: CtorLikeOf.EitherStringOrValue[?, ?]            => "EitherStringOrValue"
    case _: CtorLikeOf.EitherIterableStringOrValue[?, ?]    => "EitherIterableStringOrValue"
    case _: CtorLikeOf.EitherThrowableOrValue[?, ?]         => "EitherThrowableOrValue"
    case _: CtorLikeOf.EitherIterableThrowableOrValue[?, ?] => "EitherIterableThrowableOrValue"
    case other                                              => s"Unknown(${other.getClass.getSimpleName})"
  }

  private def renderProvenance(provenance: Option[ProviderProvenance]): Data = provenance match {
    case Some(p) => Data.map("provider" -> Data(p.providerName), "isBuiltIn" -> Data(p.isBuiltIn))
    case None    => Data("<none>")
  }

  def testCollectionTypes[A: Type]: Expr[Data] = IsCollection.parse[A] match {
    case ProviderResult.Matched(isCollection) =>
      import isCollection.{Underlying as Item, value as isCollectionOf}
      import isCollectionOf.CtorResult
      val asMap = isCollectionOf.asMap match {
        case Some(isMapOf) =>
          Data.map("key" -> Data(isMapOf.Key.plainPrint), "value" -> Data(isMapOf.Value.plainPrint))
        case None => Data("<not a map>")
      }
      val isMap = IsMap.parse[A] match {
        case ProviderResult.Matched(isMap) =>
          import isMap.value as isMapOf
          Data.map("key" -> Data(isMapOf.Key.plainPrint), "value" -> Data(isMapOf.Value.plainPrint))
        case _: ProviderResult.Skipped => Data("<not a map>")
      }
      Expr(
        Data.map(
          "item" -> Data(Item.plainPrint),
          "ctorResult" -> Data(CtorResult.plainPrint),
          "build" -> Data(ctorLikeKind(isCollectionOf.build)),
          "asMap" -> asMap,
          "IsMap" -> isMap
        )
      )
    case _: ProviderResult.Skipped => Expr(Data("<no collection>"))
  }

  // Builds the collection through the provider's `factory` + `build` from 1 and from 2 items, then iterates the built
  // value through the provider's `asIterable`, so that the whole build-then-read round trip is checked.
  def testBuildAndIterate[A: Type]: Expr[Data] = Type[A] match {
    case IsCollection(isCollection) =>
      import isCollection.{Underlying as Item, value as isCollectionOf}
      import isCollectionOf.CtorResult
      implicit val dataType: Type[Data] = DataType
      implicit val intType: Type[Int] = IntType
      implicit val charType: Type[Char] = CharType
      implicit val stringType: Type[String] = StringType
      implicit val builderType: Type[scala.collection.mutable.Builder[Item, CtorResult]] =
        BuilderType[Item, CtorResult]

      val items: Option[(Expr[Item], Expr[Item])] = isCollectionOf.asMap match {
        case Some(isMapOf) =>
          import isMapOf.{Key, Value}
          if (IntType <:< Key && StringType <:< Value)
            Some(
              (
                isMapOf.pair(Expr(1).upcast[Key], Expr("a").upcast[Value]),
                isMapOf.pair(Expr(2).upcast[Key], Expr("b").upcast[Value])
              )
            )
          else None
        case None =>
          if (IntType <:< Item) Some((Expr(1).upcast[Item], Expr(2).upcast[Item]))
          else if (CharType <:< Item) Some((Expr('a').upcast[Item], Expr('b').upcast[Item]))
          else if (StringType <:< Item) Some((Expr("a").upcast[Item], Expr("b").upcast[Item]))
          else None
      }

      items match {
        case Some((first, second)) =>
          val onBuilt = handleSmartConstructor(isCollectionOf.build) { built =>
            Expr.quote {
              val it = Expr.splice(isCollectionOf.asIterable(built))
              Data(it.map(item => Data(item.toString)).toList)
            }
          }
          Expr.quote {
            val one = {
              val b = Expr.splice(isCollectionOf.factory).newBuilder
              val item1 = Expr.splice(first)
              b.addOne(item1)
              Expr.splice(onBuilt(Expr.quote(b)))
            }
            val two = {
              val b = Expr.splice(isCollectionOf.factory).newBuilder
              val item1 = Expr.splice(first)
              val item2 = Expr.splice(second)
              b.addOne(item1)
              b.addOne(item2)
              Expr.splice(onBuilt(Expr.quote(b)))
            }
            Data.map("one" -> one, "two" -> two)
          }
        case None => Expr(Data("<unsupported item type>"))
      }
    case _ => Expr(Data("<no collection>"))
  }

  def testSizeHint[A: Type](value: Expr[A]): Expr[Data] = Type[A] match {
    case IsCollection(isCollection) =>
      import isCollection.value as isCollectionOf
      implicit val dataType: Type[Data] = DataType
      isCollectionOf.sizeHintForBuilder(value) match {
        case Some(size) => Expr.quote(Data(Expr.splice(size)))
        case None       => Expr(Data("<no size hint>"))
      }
    case _ => Expr(Data("<no collection>"))
  }

  def testIsOptionOrElse[A: Type](value: Expr[A], default: Expr[A]): Expr[Data] = Type[A] match {
    case IsOption(isOption) =>
      implicit val dataType: Type[Data] = DataType
      Expr.quote(Data(Expr.splice(isOption.value.orElse(value)(default)).toString))
    case _ => Expr(Data("<no option>"))
  }

  def testIsEitherOrElse[A: Type](value: Expr[A], default: Expr[A]): Expr[Data] = Type[A] match {
    case IsEither(isEither) =>
      implicit val dataType: Type[Data] = DataType
      Expr.quote(Data(Expr.splice(isEither.value.orElse(value)(default)).toString))
    case _ => Expr(Data("<no either>"))
  }

  def testIsEitherTypes[A: Type]: Expr[Data] = Type[A] match {
    case IsEither(isEither) =>
      import isEither.{LeftValue, RightValue}
      implicit val dataType: Type[Data] = DataType
      implicit val intType: Type[Int] = IntType
      implicit val throwableType: Type[Throwable] = ThrowableType

      val building =
        if (ThrowableType <:< LeftValue && IntType <:< RightValue) Expr.quote {
          val left = Expr.splice(
            isEither.value.left(Expr.quote(new IllegalStateException("boom"): Throwable).upcast[LeftValue])
          )
          val right = Expr.splice(isEither.value.right(Expr(42).upcast[RightValue]))
          Data.map("left" -> Data(left.toString), "right" -> Data(right.toString))
        }
        else Expr(Data("<not an either of throwable and int>"))

      val types = Expr(Data.map("left" -> Data(LeftValue.plainPrint), "right" -> Data(RightValue.plainPrint)))
      Expr.quote {
        Data.map(
          "types" -> Expr.splice(types),
          "building" -> Expr.splice(building)
        )
      }
    case _ => Expr(Data("<no either>"))
  }

  def testIsOptionTypes[A: Type]: Expr[Data] = Type[A] match {
    case IsOption(isOption) =>
      import isOption.Underlying as Item
      Expr(Data.map("item" -> Data(Item.plainPrint)))
    case _ => Expr(Data("<no option>"))
  }

  def testValueTypeInfo[A: Type]: Expr[Data] = IsValueType.parse[A] match {
    case ProviderResult.Matched(isValueType) =>
      import isValueType.Underlying as Inner
      val provenance = IsValueType.lastMatchProvenance
      Expr(
        Data.map(
          "inner" -> Data(Inner.plainPrint),
          "wrap" -> Data(ctorLikeKind(isValueType.value.wrap)),
          "ctors" -> Data(isValueType.value.ctors.toList.map(ctor => ctorLikeKind(ctor.value)).sorted.map(Data(_))),
          "provenance" -> renderProvenance(provenance)
        )
      )
    case _: ProviderResult.Skipped => Expr(Data("<no value type>"))
  }

  private def provenanceAfter(parse: => ProviderResult[Any], provenance: => Option[ProviderProvenance]) = {
    val _ = parse
    provenance
  }

  def testProvenance[A: Type]: Expr[Data] = {
    val collection = provenanceAfter(IsCollection.parse[A], IsCollection.lastMatchProvenance)
    val option = provenanceAfter(IsOption.parse[A], IsOption.lastMatchProvenance)
    val either = provenanceAfter(IsEither.parse[A], IsEither.lastMatchProvenance)
    val valueType = provenanceAfter(IsValueType.parse[A], IsValueType.lastMatchProvenance)
    Expr(
      Data.map(
        "IsCollection" -> renderProvenance(collection),
        "IsOption" -> renderProvenance(option),
        "IsEither" -> renderProvenance(either),
        "IsValueType" -> renderProvenance(valueType)
      )
    )
  }

  def testIsMapProvenance[A: Type]: Expr[Data] = {
    val result = IsMap.parse[A] match {
      case ProviderResult.Matched(_) => "matched"
      case _: ProviderResult.Skipped => "skipped"
    }
    Expr(Data.map("result" -> Data(result), "provenance" -> renderProvenance(IsMap.lastMatchProvenance)))
  }

  def testSkipReasons[A: Type]: Expr[Data] = Expr(
    Data.map(
      "IsCollection" -> renderSkipReasons(IsCollection.parse[A]),
      "IsMap" -> renderSkipReasons(IsMap.parse[A]),
      "IsOption" -> renderSkipReasons(IsOption.parse[A]),
      "IsEither" -> renderSkipReasons(IsEither.parse[A]),
      "IsValueType" -> renderSkipReasons(IsValueType.parse[A]),
      "CtorLikes" -> renderSkipReasons(CtorLikes.parse[A])
    )
  )

  // How many providers each companion has differs between platforms and Scala versions, so tests about one companion
  // only look at the companions involved.
  def testCollectionSkipReasons[A: Type]: Expr[Data] = Expr(
    Data.map(
      "IsCollection" -> renderSkipReasons(IsCollection.parse[A]),
      "IsMap" -> renderSkipReasons(IsMap.parse[A])
    )
  )

  private def renderSkipReasons[B](result: ProviderResult[B]): Data = result match {
    case ProviderResult.Matched(_)       => Data("matched")
    case ProviderResult.Skipped(reasons) =>
      reasons.toList match {
        case (provider, reason) :: Nil =>
          Data.map(provider -> Data(reason.fold(error => s"error: ${error.getMessage}", r => stripAnsi(r()))))
        case _ => Data("<skipped by multiple providers>")
      }
  }

  def testUnapplyFailures[A: Type]: Expr[Data] = {
    def failureAfter(matched: Option[Any], failure: => AnyRef): Data =
      Data.map("matched" -> Data(matched.isDefined), "hasFailure" -> Data(failure != null))
    Expr(
      Data.map(
        "IsMap" -> failureAfter(IsMap.unapply(Type[A]), IsMap.lastUnapplyFailure),
        "IsOption" -> failureAfter(IsOption.unapply(Type[A]), IsOption.lastUnapplyFailure),
        "IsEither" -> failureAfter(IsEither.unapply(Type[A]), IsEither.lastUnapplyFailure),
        "IsValueType" -> failureAfter(IsValueType.unapply(Type[A]), IsValueType.lastUnapplyFailure),
        "CtorLikes" -> failureAfter(CtorLikes.unapply(Type[A]), CtorLikes.lastUnapplyFailure)
      )
    )
  }

  def testLastUnapplyFailure[A: Type]: Expr[Data] = {
    val _ = IsCollection.unapply(Type[A])
    val failure = Option(IsCollection.lastUnapplyFailure)

    failure match {
      case None =>
        Expr(Data.map("status" -> Data("matched"), "hasFailure" -> Data(false)))
      case Some(reasons) =>
        Expr(
          Data.map(
            "status" -> Data("skipped"),
            "hasFailure" -> Data(true),
            "providerCount" -> Data(reasons.toList.size)
          )
        )
    }
  }
}
