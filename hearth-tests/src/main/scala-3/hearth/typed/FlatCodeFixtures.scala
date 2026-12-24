package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class FlatCodeFixtures(q: Quotes) extends MacroCommonsScala3(using q), FlatCodeFixturesImpl

object FlatCodeFixtures {

  inline def testMatchOnValues(name: String, dynamic: String): Data = ${ testMatchOnValuesImpl('name, 'dynamic) }
  private def testMatchOnValuesImpl(name: Expr[String], dynamic: Expr[String])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnValues(name, dynamic)

  inline def testMatchOnValuesInChunks(name: String, dynamic: String): Data =
    ${ testMatchOnValuesInChunksImpl('name, 'dynamic) }
  private def testMatchOnValuesInChunksImpl(name: Expr[String], dynamic: Expr[String])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnValuesInChunks(name, dynamic)

  inline def testMatchOnValuesOfMany(name: String, inline count: Int): Data =
    ${ testMatchOnValuesOfManyImpl('name, 'count) }
  private def testMatchOnValuesOfManyImpl(name: Expr[String], count: Expr[Int])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnValuesOfMany(name, count)

  inline def testMatchOnIntValues(key: Int, inline count: Int): Data = ${ testMatchOnIntValuesImpl('key, 'count) }
  private def testMatchOnIntValuesImpl(key: Expr[Int], count: Expr[Int])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnIntValues(key, count)

  inline def testMatchOnCharValues(key: Char): Data = ${ testMatchOnCharValuesImpl('key) }
  private def testMatchOnCharValuesImpl(key: Expr[Char])(using q: Quotes): Expr[Data] =
    new FlatCodeFixtures(q).testMatchOnCharValues(key)

  inline def testFoldRightChunked(isTarget: Int => Boolean, inline count: Int): Data =
    ${ testFoldRightChunkedImpl('isTarget, 'count) }
  private def testFoldRightChunkedImpl(isTarget: Expr[Int => Boolean], count: Expr[Int])(using
      q: Quotes
  ): Expr[Data] = new FlatCodeFixtures(q).testFoldRightChunked(isTarget, count)

  inline def testConcatLists(inline count: Int): List[Int] = ${ testConcatListsImpl('count) }
  private def testConcatListsImpl(count: Expr[Int])(using q: Quotes): Expr[List[Int]] =
    new FlatCodeFixtures(q).testConcatLists(count)

  inline def testListOfVarArgs(inline count: Int): List[Int] = ${ testListOfVarArgsImpl('count) }
  private def testListOfVarArgsImpl(count: Expr[Int])(using q: Quotes): Expr[List[Int]] =
    new FlatCodeFixtures(q).testListOfVarArgs(count)
}
