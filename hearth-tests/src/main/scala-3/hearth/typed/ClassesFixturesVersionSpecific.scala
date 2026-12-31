package hearth
package typed

import scala.quoted.*

trait ClassesFixturesVersionSpecific {

  // A plain Scala 3 macro (not using Hearth), printing what the compiler's own API sees.
  inline def testDependentEnumTypeReprDiagnostic[A]: String = ${
    ClassesFixturesVersionSpecific.testDependentEnumTypeReprDiagnosticImpl[A]
  }
}

object ClassesFixturesVersionSpecific {

  def testDependentEnumTypeReprDiagnosticImpl[A: Type](using q: Quotes): Expr[String] = {
    import q.reflect.*

    val parentRepr = TypeRepr.of[A]
    val parentSym = parentRepr.typeSymbol

    if !parentSym.flags.is(Flags.Sealed) then Expr("<not sealed>")
    else {
      val children = parentSym.children
      val lines = children.map { childSym =>
        val childRepr = childSym.typeRef
        val isEnum = childSym.flags.is(Flags.Enum)
        val isStable = childSym.flags.is(Flags.StableRealizable)
        val flagsStr = childSym.flags.show

        val termRefStr = scala.util.Try(childSym.termRef.show).getOrElse("<no termRef>")

        val singletonRepr =
          if isEnum && (isStable || childSym.flags
            .is(Flags.JavaStatic)) then scala.util.Try(childSym.typeRef.show).getOrElse("<error>")
          else "<not a val>"

        val childType = childRepr.asType
        val ofRepr = childType match {
          case '[t] => TypeRepr.of[t].show
        }

        val widenedStr = scala.util.Try(childRepr.widen.show).getOrElse("<error>")

        val approach1 = scala.util
          .Try {
            if isEnum && isStable then Ident(childSym.termRef).show
            else "<n/a>"
          }
          .getOrElse("<error>")

        val approach2 = scala.util
          .Try {
            if isEnum && isStable then {
              val parentModule = parentSym.companionModule
              if !parentModule.isNoSymbol then Select(Ref(parentModule), childSym).show
              else "<no parent module>"
            } else "<n/a>"
          }
          .getOrElse("<error>")

        val approach3 = scala.util
          .Try {
            if isEnum && isStable then Ref(childSym).show
            else "<n/a>"
          }
          .getOrElse("<error>")

        val mirrorInfo = scala.util
          .Try {
            childType match {
              case '[t] =>
                Expr.summon[scala.deriving.Mirror.Of[t]] match {
                  case Some(mirror) => s"mirror=${mirror.asTerm.show}"
                  case None         => "<no mirror>"
                }
            }
          }
          .getOrElse("<mirror error>")

        s"""child=${childSym.name}:
           |  flags=$flagsStr
           |  typeRef=${childRepr.show}
           |  termRef=$termRefStr
           |  TypeRepr.of=$ofRepr
           |  widen=$widenedStr
           |  singletonRepr=$singletonRepr
           |  approach1(Ident(sym.termRef))=$approach1
           |  approach2(Select(parentModule,sym))=$approach2
           |  approach3(Ref(sym))=$approach3
           |  $mirrorInfo""".stripMargin
      }
      Expr(lines.mkString("\n---\n"))
    }
  }
}
