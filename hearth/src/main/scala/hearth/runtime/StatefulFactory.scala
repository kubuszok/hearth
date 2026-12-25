package hearth
package runtime

import scala.collection.Factory
import scala.collection.mutable.Builder

/** A [[scala.collection.Factory]] whose builders add elements to a mutable state and turn it into the result.
  *
  * Hearth's standard extensions use it for collections with no `Factory` of their own (e.g. Java collections), so that
  * the code generated for them passes 3 lambdas to this class instead of defining a new anonymous `Factory` and
  * `Builder` at every use: lambdas need no `.class` file of their own.
  *
  * Every builder starts with a fresh state from `newState`, and `clear()` replaces its state with a fresh one.
  *
  * @since 0.4.8
  *
  * @tparam Item
  *   the type of the elements
  * @tparam State
  *   the type of the mutable state the elements are added to (e.g. a `java.util.ArrayList`)
  * @tparam Result
  *   the type of the built collection
  * @param newState
  *   creates an empty state, once per builder and on every `clear()`
  * @param addItem
  *   adds an element to the state
  * @param toResult
  *   turns the state into the result
  */
final class StatefulFactory[Item, State, Result](
    newState: () => State,
    addItem: (State, Item) => Unit,
    toResult: State => Result
) extends Factory[Item, Result] {

  override def fromSpecific(items: IterableOnce[Item]): Result = newBuilder.addAll(items).result()

  override def newBuilder: Builder[Item, Result] = new StatefulFactory.StatefulBuilder(newState, addItem, toResult)
}
object StatefulFactory {

  /** Creates a factory whose state is the result itself, e.g. a mutable Java collection.
    *
    * @since 0.4.8
    */
  def ofResult[Item, Result](
      newResult: () => Result,
      addItem: (Result, Item) => Unit
  ): StatefulFactory[Item, Result, Result] =
    new StatefulFactory[Item, Result, Result](newResult, addItem, identity[Result])

  final private class StatefulBuilder[Item, State, Result](
      newState: () => State,
      addItem: (State, Item) => Unit,
      toResult: State => Result
  ) extends Builder[Item, Result] {

    private var state: State = newState()

    override def clear(): Unit = state = newState()
    override def result(): Result = toResult(state)
    override def addOne(item: Item): this.type = {
      addItem(state, item)
      this
    }
  }
}
