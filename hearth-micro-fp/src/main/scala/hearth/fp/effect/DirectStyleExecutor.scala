package hearth
package fp
package effect

import java.util.concurrent.ExecutorService
import java.util.concurrent.locks.LockSupport
import scala.concurrent.*

private[hearth] object DirectStyleExecutor {

  /** Run the thunk in a separate thread to avoid StackOverflowError when using recursive MIO with direct style.
    *
    * @since 0.1.0
    */
  def apply[A](thunk: => A): A = virtualThreads match {
    case Some(ec) => runOnVirtualThread(thunk)(ec)
    case None     => reusableThreads.run(thunk)
  }

  private def runOnVirtualThread[A](thunk: => A)(implicit ec: ExecutionContext): A =
    Await
      .result(
        Future {
          blocking {
            try
              Right(thunk)
            catch {
              // Catch _everything_ including fatal errors to rethrow them outside,
              // to prevent hanging infinitely on e.g. DirectStyle's `PassError` OR `hearthRequirementFailed`.
              case e: Throwable => Left(e)
            }
          }
        },
        duration.Duration.Inf
      )
      .fold(throw _, identity)

  /** Virtual threads are only available on JVM and only from JDK 21+.
    *
    * So we need to discover if they are available and fall back if they are not.
    */
  private val virtualThreads: Option[ExecutionContext] =
    try
      Some(ExecutionContext.fromExecutorService(newVirtualThreadPerTaskExecutor()))
    catch {
      case _: Throwable => None
    }

  private def newVirtualThreadPerTaskExecutor(): ExecutorService = {
    val method = classOf[java.util.concurrent.Executors].getDeclaredMethod("newVirtualThreadPerTaskExecutor")
    method.setAccessible(true)
    method.invoke(null).asInstanceOf[java.util.concurrent.ExecutorService]
  }

  private lazy val reusableThreads = new ReusableThreads(keepAliveNanos = 1000000000L)

  /** Runs each thunk on a platform thread with an empty stack, reusing the threads whose thunks have already finished.
    *
    * The caller always waits for its thunk, so N nested calls need N threads, no matter what: a pool with an upper
    * limit would deadlock. What we can avoid is starting a new thread for each of the calls made one after another.
    *
    * An idle thread ends after `keepAliveNanos`: it pins the class loader of the macro which started it, and the values
    * which thunks left in `ThreadLocal`s.
    */
  final private[effect] class ReusableThreads(keepAliveNanos: Long) {

    // Used as a stack: the most recently used threads are taken first, so the surplus ones stay idle and can expire.
    // Guards also `Worker.assigned` of the idle workers, so that a worker cannot expire while it is being given a task.
    private val idle = new java.util.ArrayDeque[Worker]

    def run[A](thunk: => A): A = {
      val task = new Task(() => thunk)
      val reused = idle.synchronized {
        val worker = idle.pollLast()
        if (worker ne null) worker.assigned = task
        worker
      }
      if (reused ne null) LockSupport.unpark(reused)
      else new Worker(task).start()
      task.await()
    }

    final private class Task[A](thunk: () => A) {

      // A new thread would inherit these from the caller, a reused one has to be given them.
      private val contextClassLoader = Thread.currentThread().getContextClassLoader
      private val consoleOut = Console.out
      private val consoleErr = Console.err

      private val caller = Thread.currentThread()
      private var result: Either[Throwable, A] = null
      @volatile private var isDone = false

      def execute(): Unit =
        try {
          Thread.currentThread().setContextClassLoader(contextClassLoader)
          result = Right(Console.withOut(consoleOut)(Console.withErr(consoleErr)(thunk())))
        } catch {
          // Catch _everything_ including fatal errors: the caller has to be woken up, and it decides what to do with them.
          case e: Throwable => result = Left(e)
        }

      def complete(): Unit = {
        isDone = true
        LockSupport.unpark(caller)
      }

      def await(): A = {
        // `blocking` lets the caller's thread pool (if it has one) compensate for the blocked thread.
        if (!isDone) blocking {
          while (!isDone) {
            LockSupport.park(this)
            if (!isDone && Thread.interrupted()) throw new InterruptedException
          }
        }
        result.fold(throw _, identity)
      }
    }

    final private class Worker(@volatile var assigned: Task[?]) extends Thread("Hearth MIO direct-style runner") {

      // An idle thread must not delay the JVM's exit.
      setDaemon(true)

      override def run(): Unit = while (awaitTask()) runTask()

      // A separate method, because a local variable of `run` would keep the last task (and its result) reachable for as
      // long as the worker is idle.
      private def runTask(): Unit = {
        val task = assigned
        assigned = null
        // An interruption aimed at the previous thunk would terminate this one.
        ignore(Thread.interrupted())
        task.execute()
        // Before waking the caller up, so that its next call already finds this worker.
        try idle.synchronized(idle.addLast(this))
        finally task.complete()
      }

      /** Returns false if there was no task for `keepAliveNanos` and the thread should end. */
      private def awaitTask(): Boolean = {
        val idleSince = System.nanoTime()
        while (assigned eq null) {
          val remaining = keepAliveNanos - (System.nanoTime() - idleSince)
          if (remaining > 0) {
            LockSupport.parkNanos(ReusableThreads.this, remaining)
            // An interrupted thread does not park, so this loop would be spinning.
            ignore(Thread.interrupted())
          } else if (idle.synchronized(idle.removeFirstOccurrence(this))) return false
        }
        true
      }
    }
  }
}
