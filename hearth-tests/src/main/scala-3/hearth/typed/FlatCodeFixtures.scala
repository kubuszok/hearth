package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class FlatCodeFixtures(q: Quotes) extends MacroCommonsScala3(using q), FlatCodeFixturesImpl

object FlatCodeFixtures {

  inline def testMatchOnString(name: String, dynamic: String, inline chunkSize: Int): Data =
    ${ testMatchOnStringImpl('name, 'dynamic, 'chunkSize) }
  private def testMatchOnStringImpl(name: Expr[String], dynamic: Expr[String], chunkSize: Expr[Int])(using
      q: Quotes
  ): Expr[Data] = new FlatCodeFixtures(q).testMatchOnString(name, dynamic, chunkSize)

  inline def testMatchOnStringOfMany(name: String, inline count: Int): Data =
    ${ testMatchOnStringOfManyImpl('name, 'count) }
  private def testMatchOnStringOfManyImpl(name: Expr[String], count: Expr[Int])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnStringOfMany(name, count)

  inline def testFoldRightChunked(isTarget: Int => Boolean, inline count: Int, inline chunkSize: Int): Data =
    ${ testFoldRightChunkedImpl('isTarget, 'count, 'chunkSize) }
  private def testFoldRightChunkedImpl(isTarget: Expr[Int => Boolean], count: Expr[Int], chunkSize: Expr[Int])(using
      q: Quotes
  ): Expr[Data] = new FlatCodeFixtures(q).testFoldRightChunked(isTarget, count, chunkSize)

  inline def testConcatLists(inline count: Int): List[Int] = ${ testConcatListsImpl('count) }
  private def testConcatListsImpl(count: Expr[Int])(using q: Quotes): Expr[List[Int]] =
    new FlatCodeFixtures(q).testConcatLists(count)

  inline def testListOf(inline count: Int): List[Int] = ${ testListOfImpl('count) }
  private def testListOfImpl(count: Expr[Int])(using q: Quotes): Expr[List[Int]] =
    new FlatCodeFixtures(q).testListOf(count)
}
