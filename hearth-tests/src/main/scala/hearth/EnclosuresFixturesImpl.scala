package hearth

import hearth.data.Data
import hearth.fp.effect.MIO

@CrossMacroBundle
trait EnclosuresFixturesImpl { this: MacroCommons =>

  /** Package enclosures are filtered out of the rendered chain because their names/segmentation differ between Scala 2
    * (one `Enclosure.Package` per package segment) and Scala 3 (a single package def), and the test focuses on the
    * method/class/object structure which is identical across platforms.
    */
  def testEnclosingScope: Expr[Data] = {
    val rendered = enclosingScope.toVector
      .filterNot(_.kind == "package")
      .map(enc => Data.map("kind" -> Data(enc.kind), "name" -> Data(enc.name)))
    Expr(Data.list(rendered*))
  }

  /** Render just the kinds present in the chain (including packages), as a sanity check that we always reach a package
    * at the end.
    */
  def testEnclosingScopeReachesPackage: Expr[Data] =
    Expr(Data(enclosingScope.toVector.lastOption.exists(_.kind == "package")))

  def testCallEnclosingHelper: Expr[Int] = {
    val receiverAndMembers: Option[(Expr_??, List[Method])] = enclosingScope.iterator.collectFirst {
      case enc: Enclosure.Class if enc.thisRef.isDefined => enc.thisRef.get -> enc.members
      case enc: Enclosure.Object                         => enc.thisRef -> enc.members
    }

    val call: Option[Expr[Int]] = receiverAndMembers.flatMap { case (receiver, members) =>
      members.collectFirst {
        case m: Method.OnInstance
            if m.name == "helper" && m.isNullary && m.knownReturning.exists(_.Underlying =:= Type.of[Int]) =>
          import receiver.value as self
          m.apply(self.asInstanceOf[Expr[m.Instance]]) match {
            case r: Method.Result[?] =>
              r.build() match {
                case Right(value) => value.asInstanceOf[Expr[Int]]
                case Left(err)    => Environment.reportErrorAndAbort(s"Failed to build helper call: $err")
              }
            case other =>
              Environment.reportErrorAndAbort(s"Unexpected step after OnInstance: ${other.getClass.getSimpleName}")
          }
      }
    }

    call.getOrElse(Environment.reportErrorAndAbort("No nullary Int-returning `helper` found in the enclosing scope"))
  }

  /** Members declared on a self-type requirement (`this: Provider =>`), not on the trait itself, have to be among the
    * enclosing class's `members` - wiring/DI relies on it.
    */
  def testEnclosingClassHasSelfTypeMember: Expr[Data] = {
    val result = enclosingScope.iterator
      .collectFirst { case enc: Enclosure.Class => enc.members.map(_.name).toSet }
      .map(names => Data(names("fromSelfType")))
      .getOrElse(Data("<no class>"))
    Expr(result)
  }

  /** The enclosing class's own members (`isDeclared`), as opposed to the ones provided by its self-type. */
  def testEnclosingClassDeclaredMembers: Expr[Data] = {
    val result = enclosingScope.iterator
      .collectFirst { case enc: Enclosure.Class =>
        val names = enc.members.filter(_.name.startsWith("dep")).map(m => m.name -> m.isDeclared)
        Data.map(names.sortBy(_._1).map { case (name, declared) => name -> Data(declared) }*)
      }
      .getOrElse(Data("<no class>"))
    Expr(result)
  }

  /** Local `val`s declared before the macro call have to be discoverable - macwire-style wiring builds on them. */
  def testEnclosingLocalValues: Expr[Data] = {
    val locals: List[Enclosure.LocalValue] = enclosingScope.iterator
      .collectFirst { case m: Enclosure.Method => m.localValues }
      .getOrElse(Nil)
    val rendered = locals.map(lv => Data.map("name" -> Data(lv.name), "type" -> Data(lv.tpe.plainPrint)))
    Expr(Data.list(rendered*))
  }

  /** Checks that the `ref`s work in generated code, not only that the local vals are listed. */
  def testSumEnclosingLocalInts: Expr[Int] = {
    val refs: List[Expr[Int]] = enclosingScope.iterator
      .collectFirst { case m: Enclosure.Method => m.localValues }
      .getOrElse(Nil)
      .collect {
        case lv if lv.tpe.Underlying =:= Type.of[Int] =>
          lv.ref.value.asInstanceOf[Expr[Int]]
      }
    refs match {
      case Nil          => Expr(0)
      case head :: tail =>
        tail.foldLeft(head) { (acc, next) =>
          Expr.quote(Expr.splice(acc) + Expr.splice(next))
        }
    }
  }

  def testEnclosingMethodParameters: Expr[Data] =
    Expr(Data.list(Environment.enclosingMethodParameters.map { clause =>
      Data.list(clause.map { p =>
        Data.map(
          "name" -> Data(p.name),
          "type" -> Data(p.tpe.plainPrint),
          "isImplicit" -> Data(p.isImplicit),
          "isByName" -> Data(p.isByName)
        )
      }*)
    }*))

  def testEnclosingMethodParameterNames: Expr[Data] =
    Expr(Data.list(Environment.enclosingMethodParameters.map { clause =>
      Data.list(clause.map(p => Data(if (p.isImplicit) s"implicit ${p.name}" else p.name))*)
    }*))

  /** Checks that the `ref`s work in generated code, not only that the parameters are listed. */
  def testSumEnclosingMethodParameters: Expr[Int] = {
    implicit val IntType: Type[Int] = Type.of[Int]
    implicit val SeqIntType: Type[Seq[Int]] = Type.of[Seq[Int]]
    val refs: List[Expr[Int]] = Environment.enclosingMethodParameters.flatten.collect {
      case p if p.tpe.Underlying =:= Type.of[Int]      => p.ref.value.asInstanceOf[Expr[Int]]
      case p if p.tpe.Underlying =:= Type.of[Seq[Int]] =>
        val seq = p.ref.value.asInstanceOf[Expr[Seq[Int]]]
        Expr.quote(Expr.splice(seq).sum)
    }
    refs match {
      case Nil          => Expr(0)
      case head :: tail =>
        tail.foldLeft(head) { (acc, next) =>
          Expr.quote(Expr.splice(acc) + Expr.splice(next))
        }
    }
  }

  def testEnclosureDetails: Expr[Data] = {
    val rendered = enclosingScope.toVector.filterNot(_.kind == "package").map {
      case m: Enclosure.Method =>
        Data.map(
          "kind" -> Data(m.kind),
          "name" -> Data(m.name),
          "hasPosition" -> Data(m.position.isDefined),
          "hasTpe" -> Data(m.tpe.isDefined)
        )
      case v: Enclosure.Value =>
        Data.map(
          "kind" -> Data(v.kind),
          "name" -> Data(v.name),
          "hasPosition" -> Data(v.position.isDefined)
        )
      case c: Enclosure.Class =>
        Data.map(
          "kind" -> Data(c.kind),
          "name" -> Data(c.name),
          "hasPosition" -> Data(c.position.isDefined),
          "hasThisRef" -> Data(c.thisRef.isDefined)
        )
      case o: Enclosure.Object =>
        Data.map(
          "kind" -> Data(o.kind),
          "name" -> Data(o.name),
          "hasPosition" -> Data(o.position.isDefined)
        )
      case p: Enclosure.Package =>
        Data.map("kind" -> Data(p.kind), "name" -> Data(p.name))
    }
    Expr(Data.list(rendered*))
  }

  def testEnclosingValueType: Expr[String] =
    Expr(
      enclosingScope.iterator
        .collectFirst { case v: Enclosure.Value => v.tpe.plainPrint }
        .getOrElse("<no value enclosure>")
    )

  /** The expansion point is added as `<expansion>`, so the innermost enclosure must sort right before it. */
  def testEnclosurePositionsSorted: Expr[Data] = {
    val named = enclosingScope.toVector
      .filterNot(_.kind == "package")
      .flatMap(enc => enc.position.map(_ -> enc.name)) :+ (Environment.currentPosition -> "<expansion>")
    Expr(Data.list(named.sortBy(_._1).map(pair => Data(pair._2))*))
  }

  /** The names of the members declared in the closest enclosing class/object. */
  def testDeclaredMemberNames: Expr[Data] = {
    val names = enclosingScope.iterator
      .collectFirst {
        case enc: Enclosure.Object => enc.members
        case enc: Enclosure.Class  => enc.members
      }
      .getOrElse(Nil)
      .filter(_.isDeclared)
      .map(member => Data(member.name))
    Expr(Data.list(names*))
  }

  /** The enclosing class/object's members which the compiler has not inferred a type for yet. */
  def testUninferredMembers: Expr[Data] = {
    val rendered = enclosingScope.iterator
      .collectFirst {
        case enc: Enclosure.Object => enc.uninferredMembers
        case enc: Enclosure.Class  => enc.uninferredMembers
      }
      .getOrElse(Nil)
      .map { member =>
        Data.map(
          "name" -> Data(member.name),
          "isBeingTyped" -> Data(member.isBeingTyped),
          "unexpandedType" -> Data(member.unexpandedType.fold("<none>")(_.plainPrint))
        )
      }
    Expr(Data.list(rendered*))
  }

  /** A miniature macwire `wire[A]`: calls the primary constructor of `A` with the parameters of the enclosing method or
    * the declared members of the enclosing object/class whose types conform to the parameters. A member without an
    * inferred type is used only if the type of its unexpanded right-hand side conforms, so wiring never makes the
    * compiler type the right-hand side of a member which is not a dependency.
    */
  def testWire[A: Type]: Expr[A] = {
    val (receiver, members, uninferred) = enclosingScope.iterator
      .collectFirst {
        case enc: Enclosure.Object                         => (enc.thisRef, enc.members, enc.uninferredMembers)
        case enc: Enclosure.Class if enc.thisRef.isDefined => (enc.thisRef.get, enc.members, enc.uninferredMembers)
      }
      .getOrElse(Environment.reportErrorAndAbort("wire has to be used in a class or an object"))
    val uninferredByName = uninferred.map(member => member.name -> member).toMap

    def provides(member: Method, dependency: ??): Boolean = uninferredByName.get(member.name) match {
      case Some(pending) => pending.unexpandedType.exists(_.Underlying <:< dependency.Underlying)
      case None          => member.knownReturning.exists(_.Underlying <:< dependency.Underlying)
    }

    def call(member: Method): Expr_?? = member match {
      case m: Method.OnInstance =>
        import receiver.value as self
        m(self.asInstanceOf[Expr[m.Instance]]) match {
          case r: Method.Result[?] =>
            import r.Returned
            r.build().fold(error => Environment.reportErrorAndAbort(error), _.as_??)
          case _ => Environment.reportErrorAndAbort(s"${member.name} is not nullary")
        }
      case _ => Environment.reportErrorAndAbort(s"${member.name} is not called on an instance")
    }

    val makeArgument: CaseClass.ConstructField[MIO] = CaseClass.ConstructField[MIO] { parameter =>
      Environment.enclosingMethodParameters.flatten.find(_.tpe.Underlying <:< parameter.tpe.Underlying) match {
        case Some(enclosingParameter) => MIO.pure(enclosingParameter.ref)
        case None                     =>
          members.filter(m => m.isDeclared && m.isNullary).find(provides(_, parameter.tpe)) match {
            case Some(member) => MIO.pure(call(member))
            case None         => MIO.fail(new Exception(s"Cannot find a value of type: ${parameter.tpe.plainPrint}"))
          }
      }
    }
    CaseClass
      .parse[A]
      .toOption
      .getOrElse(Environment.reportErrorAndAbort(s"${Type[A].plainPrint} is not a case class"))
      .construct(makeArgument)
      .unsafe
      .runSync
      ._2 match {
      case Right(Some(expr)) => expr
      case Right(None)       => Environment.reportErrorAndAbort(s"${Type[A].plainPrint} cannot be constructed")
      case Left(errors)      => Environment.reportErrorAndAbort(errors.toString)
    }
  }

  /** Computes the enclosing scope and fails, to be read from `compileErrors`. */
  def testEnclosingScopeAsError: Expr[Data] = {
    val enclosures = enclosingScope.size
    Environment.reportErrorAndAbort(s"enclosing scope computed: $enclosures enclosures")
  }
}
