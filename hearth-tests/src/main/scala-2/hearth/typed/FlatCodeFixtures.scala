package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class FlatCodeFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with FlatCodeFixturesImpl {

  def testMatchOnStringImpl(name: c.Expr[String], dynamic: c.Expr[String], chunkSize: c.Expr[Int]): c.Expr[Data] =
    testMatchOnString(name, dynamic, chunkSize)

  def testMatchOnStringOfManyImpl(name: c.Expr[String], count: c.Expr[Int]): c.Expr[Data] =
    testMatchOnStringOfMany(name, count)

  def testFoldRightChunkedImpl(
      isTarget: c.Expr[Int => Boolean],
      count: c.Expr[Int],
      chunkSize: c.Expr[Int]
  ): c.Expr[Data] = testFoldRightChunked(isTarget, count, chunkSize)

  def testConcatListsImpl(count: c.Expr[Int]): c.Expr[List[Int]] = testConcatLists(count)

  def testListOfImpl(count: c.Expr[Int]): c.Expr[List[Int]] = testListOf(count)
}

object FlatCodeFixtures {

  def testMatchOnString(name: String, dynamic: String, chunkSize: Int): Data =
    macro FlatCodeFixtures.testMatchOnStringImpl

  def testMatchOnStringOfMany(name: String, count: Int): Data = macro FlatCodeFixtures.testMatchOnStringOfManyImpl

  def testFoldRightChunked(isTarget: Int => Boolean, count: Int, chunkSize: Int): Data =
    macro FlatCodeFixtures.testFoldRightChunkedImpl

  def testConcatLists(count: Int): List[Int] = macro FlatCodeFixtures.testConcatListsImpl

  def testListOf(count: Int): List[Int] = macro FlatCodeFixtures.testListOfImpl
}
