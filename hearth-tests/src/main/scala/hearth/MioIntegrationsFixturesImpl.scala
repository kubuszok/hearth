package hearth

import hearth.data.Data
import hearth.fp.effect.*

trait MioIntegrationsFixturesImpl { this: hearth.MacroTypedCommons =>

  @scala.annotation.nowarn
  def testValDefBuilderBuildCachedWithMIO: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val cacheLocal = ValDefsCache.mlocal

    // format: off
    val def0Builder = ValDefBuilder.ofDef0[Int]("def0Example")
    val def1Builder = ValDefBuilder.ofDef1[Int, Int]("def1Example", "a")
    val def2Builder = ValDefBuilder.ofDef2[Int, Int, Int]("def2Example", "a", "b")
    val def3Builder = ValDefBuilder.ofDef3[Int, Int, Int, Int]("def3Example", "a", "b", "c")
    val def4Builder = ValDefBuilder.ofDef4[Int, Int, Int, Int, Int]("def4Example", "a", "b", "c", "d")
    val def5Builder = ValDefBuilder.ofDef5[Int, Int, Int, Int, Int, Int]("def5Example", "a", "b", "c", "d", "e")
    val def6Builder = ValDefBuilder.ofDef6[Int, Int, Int, Int, Int, Int, Int]("def6Example", "a", "b", "c", "d", "e", "f")
    val def7Builder = ValDefBuilder.ofDef7[Int, Int, Int, Int, Int, Int, Int, Int]("def7Example", "a", "b", "c", "d", "e", "f", "g")
    val def8Builder = ValDefBuilder.ofDef8[Int, Int, Int, Int, Int, Int, Int, Int, Int]("def8Example", "a", "b", "c", "d", "e", "f", "g", "h")
    val def9Builder = ValDefBuilder.ofDef9[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def9Example", "a", "b", "c", "d", "e", "f", "g", "h", "i")
    val def10Builder = ValDefBuilder.ofDef10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def10Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j")
    val def11Builder = ValDefBuilder.ofDef11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def11Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k")
    val def12Builder = ValDefBuilder.ofDef12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def12Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l")
    val def13Builder = ValDefBuilder.ofDef13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def13Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m")
    val def14Builder = ValDefBuilder.ofDef14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def14Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
    val def15Builder = ValDefBuilder.ofDef15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def15Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
    val def16Builder = ValDefBuilder.ofDef16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def16Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
    val def17Builder = ValDefBuilder.ofDef17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def17Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
    val def18Builder = ValDefBuilder.ofDef18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def18Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
    val def19Builder = ValDefBuilder.ofDef19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def19Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
    val def20Builder = ValDefBuilder.ofDef20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def20Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
    val def21Builder = ValDefBuilder.ofDef21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def21Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
    val def22Builder = ValDefBuilder.ofDef22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def22Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
    // format: on

    val result = for {
      _ <- cacheLocal.forwardDeclare("def0Key", def0Builder)
      _ <- cacheLocal.buildCachedWith("def0Key", def0Builder)(_ => Expr.quote(0))
      def0Value <- cacheLocal.get0Ary[Int]("def0Key").map(_.fold(runtimeFail[Int])(identity))

      _ <- cacheLocal.forwardDeclare("def1Key", def1Builder)
      _ <- cacheLocal.buildCachedWith("def1Key", def1Builder) { case (_, a) =>
        Expr.quote(Expr.splice(a) * 10)
      }
      def1Value <- cacheLocal
        .get1Ary[Int, Int]("def1Key")
        .map(_.fold(runtimeFail[Int])(f => f(Expr.quote(1))))

      _ <- cacheLocal.forwardDeclare("def2Key", def2Builder)
      _ <- cacheLocal.buildCachedWith("def2Key", def2Builder) { case (_, (a, b)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b)) * 10)
      }
      def2Value <- cacheLocal
        .get2Ary[Int, Int, Int]("def2Key")
        .map(_.fold(runtimeFail[Int])(f => f(Expr.quote(1), Expr.quote(2))))

      _ <- cacheLocal.forwardDeclare("def3Key", def3Builder)
      _ <- cacheLocal.buildCachedWith("def3Key", def3Builder) { case (_, (a, b, c)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c)) * 10)
      }
      def3Value <- cacheLocal
        .get3Ary[Int, Int, Int, Int]("def3Key")
        .map(_.fold(runtimeFail[Int])(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3))))

      _ <- cacheLocal.forwardDeclare("def4Key", def4Builder)
      _ <- cacheLocal.buildCachedWith("def4Key", def4Builder) { case (_, (a, b, c, d)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d)) * 10)
      }
      def4Value <- cacheLocal
        .get4Ary[Int, Int, Int, Int, Int]("def4Key")
        .map(_.fold(runtimeFail[Int])(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4))))

      _ <- cacheLocal.forwardDeclare("def5Key", def5Builder)
      _ <- cacheLocal.buildCachedWith("def5Key", def5Builder) { case (_, (a, b, c, d, e)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e)) * 10)
      }
      def5Value <- cacheLocal
        .get5Ary[Int, Int, Int, Int, Int, Int]("def5Key")
        .map(
          _.fold(runtimeFail[Int])(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5)))
        )

      _ <- cacheLocal.forwardDeclare("def6Key", def6Builder)
      _ <- cacheLocal.buildCachedWith("def6Key", def6Builder) { case (_, (a, b, c, d, e, f)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f)) * 10
        )
      }
      def6Value <- cacheLocal
        .get6Ary[Int, Int, Int, Int, Int, Int, Int]("def6Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6))
          )
        )

      _ <- cacheLocal.forwardDeclare("def7Key", def7Builder)
      _ <- cacheLocal.buildCachedWith("def7Key", def7Builder) { case (_, (a, b, c, d, e, f, g)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g)) * 10
        )
      }
      def7Value <- cacheLocal
        .get7Ary[Int, Int, Int, Int, Int, Int, Int, Int]("def7Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7))
          )
        )

      _ <- cacheLocal.forwardDeclare("def8Key", def8Builder)
      _ <- cacheLocal.buildCachedWith("def8Key", def8Builder) { case (_, (a, b, c, d, e, f, g, h)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h)) * 10
        )
      }
      def8Value <- cacheLocal
        .get8Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int]("def8Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def9Key", def9Builder)
      _ <- cacheLocal.buildCachedWith("def9Key", def9Builder) { case (_, (a, b, c, d, e, f, g, h, i)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i)) * 10
        )
      }
      def9Value <- cacheLocal
        .get9Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def9Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def10Key", def10Builder)
      _ <- cacheLocal.buildCachedWith("def10Key", def10Builder) { case (_, (a, b, c, d, e, f, g, h, i, j)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j)) * 10
        )
      }
      def10Value <- cacheLocal
        .get10Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def10Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def11Key", def11Builder)
      _ <- cacheLocal.buildCachedWith("def11Key", def11Builder) { case (_, (a, b, c, d, e, f, g, h, i, j, k)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k)) * 10
        )
      }
      def11Value <- cacheLocal
        .get11Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def11Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def12Key", def12Builder)
      _ <- cacheLocal.buildCachedWith("def12Key", def12Builder) { case (_, (a, b, c, d, e, f, g, h, i, j, k, l)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
            .splice(l)) * 10
        )
      }
      def12Value <- cacheLocal
        .get12Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def12Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def13Key", def13Builder)
      _ <- cacheLocal.buildCachedWith("def13Key", def13Builder) { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m)) =>
        Expr.quote(
          (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
            .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
            .splice(l) + Expr.splice(m)) * 10
        )
      }
      def13Value <- cacheLocal
        .get13Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def13Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def14Key", def14Builder)
      _ <- cacheLocal.buildCachedWith("def14Key", def14Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n)) * 10
          )
      }
      def14Value <- cacheLocal
        .get14Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def14Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def15Key", def15Builder)
      _ <- cacheLocal.buildCachedWith("def15Key", def15Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o)) * 10
          )
      }
      def15Value <- cacheLocal
        .get15Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def15Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def16Key", def16Builder)
      _ <- cacheLocal.buildCachedWith("def16Key", def16Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p)) * 10
          )
      }
      def16Value <- cacheLocal
        .get16Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def16Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def17Key", def17Builder)
      _ <- cacheLocal.buildCachedWith("def17Key", def17Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q)) * 10
          )
      }
      def17Value <- cacheLocal
        .get17Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def17Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def18Key", def18Builder)
      _ <- cacheLocal.buildCachedWith("def18Key", def18Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr
              .splice(r)) * 10
          )
      }
      def18Value <- cacheLocal
        .get18Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int](
          "def18Key"
        )
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17),
              Expr.quote(18)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def19Key", def19Builder)
      _ <- cacheLocal.buildCachedWith("def19Key", def19Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr
              .splice(r) + Expr.splice(s)) * 10
          )
      }
      def19Value <- cacheLocal
        .get19Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int](
          "def19Key"
        )
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17),
              Expr.quote(18),
              Expr.quote(19)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def20Key", def20Builder)
      _ <- cacheLocal.buildCachedWith("def20Key", def20Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr
              .splice(r) + Expr.splice(s) + Expr.splice(t)) * 10
          )
      }
      def20Value <- cacheLocal
        .get20Ary[
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int
        ]("def20Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17),
              Expr.quote(18),
              Expr.quote(19),
              Expr.quote(20)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def21Key", def21Builder)
      _ <- cacheLocal.buildCachedWith("def21Key", def21Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr
              .splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u)) * 10
          )
      }
      def21Value <- cacheLocal
        .get21Ary[
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int
        ]("def21Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17),
              Expr.quote(18),
              Expr.quote(19),
              Expr.quote(20),
              Expr.quote(21)
            )
          )
        )

      _ <- cacheLocal.forwardDeclare("def22Key", def22Builder)
      _ <- cacheLocal.buildCachedWith("def22Key", def22Builder) {
        case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) =>
          Expr.quote(
            (Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr
              .splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr
              .splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr
              .splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u) + Expr.splice(v)) * 10
          )
      }
      def22Value <- cacheLocal
        .get22Ary[
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int,
          Int
        ]("def22Key")
        .map(
          _.fold(runtimeFail[Int])(f =>
            f(
              Expr.quote(1),
              Expr.quote(2),
              Expr.quote(3),
              Expr.quote(4),
              Expr.quote(5),
              Expr.quote(6),
              Expr.quote(7),
              Expr.quote(8),
              Expr.quote(9),
              Expr.quote(10),
              Expr.quote(11),
              Expr.quote(12),
              Expr.quote(13),
              Expr.quote(14),
              Expr.quote(15),
              Expr.quote(16),
              Expr.quote(17),
              Expr.quote(18),
              Expr.quote(19),
              Expr.quote(20),
              Expr.quote(21),
              Expr.quote(22)
            )
          )
        )

      cache <- cacheLocal.get
    } yield cache.toValDefs.use { _ =>
      Expr.quote {
        Data.map(
          "def0" -> Data(Expr.splice(def0Value)),
          "def1" -> Data(Expr.splice(def1Value)),
          "def2" -> Data(Expr.splice(def2Value)),
          "def3" -> Data(Expr.splice(def3Value)),
          "def4" -> Data(Expr.splice(def4Value)),
          "def5" -> Data(Expr.splice(def5Value)),
          "def6" -> Data(Expr.splice(def6Value)),
          "def7" -> Data(Expr.splice(def7Value)),
          "def8" -> Data(Expr.splice(def8Value)),
          "def9" -> Data(Expr.splice(def9Value)),
          "def10" -> Data(Expr.splice(def10Value)),
          "def11" -> Data(Expr.splice(def11Value)),
          "def12" -> Data(Expr.splice(def12Value)),
          "def13" -> Data(Expr.splice(def13Value)),
          "def14" -> Data(Expr.splice(def14Value)),
          "def15" -> Data(Expr.splice(def15Value)),
          "def16" -> Data(Expr.splice(def16Value)),
          "def17" -> Data(Expr.splice(def17Value)),
          "def18" -> Data(Expr.splice(def18Value)),
          "def19" -> Data(Expr.splice(def19Value)),
          "def20" -> Data(Expr.splice(def20Value)),
          "def21" -> Data(Expr.splice(def21Value)),
          "def22" -> Data(Expr.splice(def22Value))
        )
      }
    }

    result.runToExprOrFail("testValDefBuilderBuildCachedWithMIO")((_, _) => "")
  }

  private def renderErrors(logs: String, errors: fp.data.NonEmptyVector[Throwable]): String =
    s"rendered errors: ${errors.toVector.map(_.getMessage).mkString(", ")}\nrendered logs: $logs"

  def testRunToExprOrFailRendersFailure: Expr[Int] =
    (Log.error("error log of the failed derivation") >> MIO.fail[Expr[Int]](
      new RuntimeException("first derivation error"),
      new RuntimeException("second derivation error")
    )).runToExprOrFail("FailingMacro")(renderErrors)

  def testRunToExprOrFailFailsOnErrorLog: Expr[Int] =
    (Log.error("error log failing the expansion") >> MIO(Expr(1)))
      .runToExprOrFail("ErrorLogMacro", warnRendering = DontRender, failOnErrorLog = true)(renderErrors)

  def testRunToExprOrFailIgnoresErrorLogByDefault: Expr[Int] =
    (Log.error("error log not failing the expansion") >> MIO(Expr(1)))
      .runToExprOrFail("ErrorLogMacro", warnRendering = DontRender)(renderErrors)

  def testRunToExprOrFailTimeout: Expr[Int] = {
    def loopForever: MIO[Expr[Int]] = MIO.defer(loopForever)
    loopForever.runToExprOrFail(
      "LoopingMacro",
      timeout = scala.concurrent.duration.FiniteDuration(100, java.util.concurrent.TimeUnit.MILLISECONDS)
    )(renderErrors)
  }

  def testRunToExprOrFailDefaultTimeoutSeconds: Expr[Int] =
    MIO {
      val remainingNanos = MIO.timeoutDeadlineNanos - System.nanoTime()
      Expr(math.ceil(remainingNanos / 1e9).toInt)
    }.runToExprOrFail("DefaultTimeoutMacro")(renderErrors)

  def testRunToExprOrFailStackOverflow: Expr[Int] = {
    def recurseForever(depth: Int): Int = recurseForever(depth + 1) + 1
    MIO(Expr(recurseForever(0))).runToExprOrFail("OverflowingMacro")(renderErrors)
  }

  def testRunToExprOrFailNested: Expr[Int] =
    MIO(MIO(Expr(1)).runToExprOrFail("InnerMacro")(renderErrors)).runToExprOrFail("OuterMacro")(renderErrors)

  /** Runs [[runToExprOrFailOfAnotherExpansion]] on a cake of its own, as a macro the compiler expands meanwhile would.
    */
  protected def runAnotherExpansion(): String

  def runToExprOrFailOfAnotherExpansion: String =
    Expr.plainPrint(MIO(Expr(1)).runToExprOrFail("InnerMacro")(renderErrors))

  def testRunToExprOrFailWithAnotherExpansionInside: Expr[Data] =
    MIO {
      val deadlineBefore = MIO.timeoutDeadlineNanos
      val innerResult = runAnotherExpansion()
      val deadlineAfter = MIO.timeoutDeadlineNanos
      Expr(
        Data.map(
          "innerResult" -> Data(innerResult),
          "outerDeadlineKept" -> Data(deadlineAfter != Long.MaxValue && deadlineAfter >= deadlineBefore)
        )
      )
    }.runToExprOrFail("OuterMacro")(renderErrors)

  def testDirectChildrenNames[A: Type]: Expr[String] =
    MIO(Expr(Enum.parse[A].toOption.fold("not sealed")(_.directChildren.keys.mkString(","))))
      .runToExprOrFail("DirectChildren")(renderErrors)

  def testExtensionLoadingResultToMIO: Expr[Data] = {
    def processResult[A](result: MIO[ExtensionLoadingResult.Loaded[A]]): MIO[Data] =
      result.redeem(loaded =>
        Data.map(
          "loaded" -> Data.list(loaded.toSeq.map(e => Data(e.getClass.getName))*)
        )
      )(errors =>
        Data.map(
          "errors" -> Data.list(errors.toList.map(e => Data(e.getMessage))*)
        )
      )

    val program = for {
      successfulDontAllowFailures <- processResult(Environment.loadMacroExtensions[SuccessfulMacroExtension].toMIO())
      successfulAllowFailures <- processResult(
        Environment.loadMacroExtensions[SuccessfulMacroExtension].toMIO(allowFailures = true)
      )
      runningFailedDontAllowFailures <- processResult(
        Environment.loadMacroExtensions[PartiallyFailedMacroExtension].toMIO()
      )
      runningFailedAllowFailures <- processResult(
        Environment.loadMacroExtensions[PartiallyFailedMacroExtension].toMIO(allowFailures = true)
      )
      loadingFailedDontAllowFailures <- processResult(
        Environment.loadMacroExtensions[TotallyFailedMacroExtension].toMIO()
      )
      loadingFailedAllowFailures <- processResult(
        Environment.loadMacroExtensions[TotallyFailedMacroExtension].toMIO(allowFailures = true)
      )
    } yield Data.map(
      "successfulDontAllowFailures" -> successfulDontAllowFailures,
      "successfulAllowFailures" -> successfulAllowFailures,
      "runningFailedDontAllowFailures" -> runningFailedDontAllowFailures,
      "runningFailedAllowFailures" -> runningFailedAllowFailures,
      "loadingFailedDontAllowFailures" -> loadingFailedDontAllowFailures,
      "loadingFailedAllowFailures" -> loadingFailedAllowFailures
    )

    val (state, result) = program.unsafe.runSync
    val data = result.getOrElse(Environment.reportErrorAndAbort("Failed to run program"))
    val logs = state.logs.render.fromInfo("Logs")
    Expr(
      Data.map(
        "data" -> data,
        "logs" -> Data(logs)
      )
    )
  }

  /** With `MLocal.unsafeSharedParallel` the ValDefsCache is shared across parallel branches, so branch B finds the
    * entry branch A built and reuses it - the output must contain a single `lazy val`, not a duplicate.
    */
  @scala.annotation.nowarn
  def testValDefsCacheParMap2SharesEntry: Expr[Data] = {
    implicit val intType: Type[Int] = IntType

    val cacheLocal = ValDefsCache.mlocal

    val branchA: MIO[Expr[Int]] = for {
      _ <- cacheLocal.buildCachedWith("shared-lazy-int", ValDefBuilder.ofLazy[Int]("lazyInt"))(_ => Expr.quote(42))
      value <- cacheLocal.get0Ary[Int]("shared-lazy-int").map(_.fold(runtimeFail[Int])(identity))
    } yield value

    val branchB: MIO[Expr[Int]] = for {
      existing <- cacheLocal.get0Ary[Int]("shared-lazy-int")
      value <- existing match {
        case Some(v) => MIO.pure(v)
        case None    =>
          for {
            _ <- cacheLocal.buildCachedWith("shared-lazy-int", ValDefBuilder.ofLazy[Int]("lazyInt"))(_ =>
              Expr.quote(42)
            )
            v <- cacheLocal.get0Ary[Int]("shared-lazy-int").map(_.fold(runtimeFail[Int])(identity))
          } yield v
      }
    } yield value

    val result = for {
      values <- branchA.parMap2(branchB)((a, b) => (a, b))
      cache <- cacheLocal.get
    } yield cache.toValDefs.use { _ =>
      Expr.quote(Data(Expr.splice(values._1) + Expr.splice(values._2)))
    }

    result.runToExprOrFail("testValDefsCacheParMap2SharesEntry")((_, _) => "")
  }

  /** With a shared cache, building an already-built key+signature is an error (a [[HearthRequirementError]]) rather
    * than a silent duplicate definition - users have to check the cache with `get*` first.
    */
  @scala.annotation.nowarn
  def testValDefsCacheParMap2DuplicateBuildError: Expr[Data] = {
    implicit val intType: Type[Int] = IntType

    val cacheLocal = ValDefsCache.mlocal

    // Both branches blindly build the same key — branch B should fail.
    val branchA: MIO[Expr[Int]] = for {
      _ <- cacheLocal.buildCachedWith("dup-key", ValDefBuilder.ofLazy[Int]("dupVal"))(_ => Expr.quote(1))
      value <- cacheLocal.get0Ary[Int]("dup-key").map(_.fold(runtimeFail[Int])(identity))
    } yield value

    val branchB: MIO[Expr[Int]] = for {
      _ <- cacheLocal.buildCachedWith("dup-key", ValDefBuilder.ofLazy[Int]("dupVal"))(_ => Expr.quote(1))
      value <- cacheLocal.get0Ary[Int]("dup-key").map(_.fold(runtimeFail[Int])(identity))
    } yield value

    val result = branchA
      .parMap2(branchB)((_, _) => ())
      .redeem(_ => Data("no-error"))(errors =>
        Data(
          if (errors.toList.exists(_.getMessage.contains("buildCachedWith('dup-key')"))) "duplicate-build-detected"
          else "wrong-error"
        )
      )

    val (_, outcome) = result.unsafe.runSync
    Expr(outcome.getOrElse(Data("mio-failed")))
  }

  private val IntType = Type.of[Int]

  private def runtimeFail[A: Type]: Expr[A] = Expr.quote(???)
}
