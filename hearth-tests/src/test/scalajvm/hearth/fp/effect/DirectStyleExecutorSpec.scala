package hearth
package fp
package effect

import java.io.{ByteArrayOutputStream, PrintStream}
import java.lang.ref.WeakReference
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.locks.LockSupport
import scala.util.control.ControlThrowable

// `ReusableThreads` are tested directly, because `DirectStyleExecutor` uses them only before JDK 21.
final class DirectStyleExecutorSpec extends Suite {

  import DirectStyleExecutor.ReusableThreads

  private def newThreads(keepAliveMillis: Long = 10000L) = new ReusableThreads(keepAliveMillis * 1000000L)

  /** Threads used by `depth` nested calls, from the outermost to the innermost. */
  private def nested(threads: ReusableThreads, depth: Int): List[Thread] =
    if (depth == 0) Nil
    else threads.run(Thread.currentThread() :: nested(threads, depth - 1))

  private def eventually(condition: => Boolean): Boolean =
    Iterator.continually(condition || { Thread.sleep(10); false }).take(1000).contains(true)

  private def thrownBy(thunk: => Any): Option[Throwable] =
    try { ignore(thunk); None }
    catch { case e: Throwable => Some(e) }

  /** Runs `body` on a thread of its own, returning it together with a function which waits for its result. */
  private def fork[A](body: => A): (Thread, () => Option[Either[Throwable, A]]) = {
    @volatile var result: Option[Either[Throwable, A]] = None
    val thread = new Thread(() =>
      result = Some(
        try Right(body)
        catch { case e: Throwable => Left(e) }
      )
    )
    thread.setDaemon(true)
    thread.start()
    (thread, () => { thread.join(30000L); result })
  }

  group("DirectStyleExecutor") {

    test("should return the result and rethrow the same exception") {
      val error = new OutOfMemoryError("expected")
      DirectStyleExecutor(1) ==> 1
      assert(thrownBy(DirectStyleExecutor(throw error)).exists(_ eq error))
    }
  }

  group("DirectStyleExecutor.ReusableThreads") {

    test("should run the thunk on another thread and return its result") {
      val threads = newThreads()
      threads.run(42) ==> 42
      threads.run[String](null) ==> null
      assert(threads.run(Thread.currentThread()) ne Thread.currentThread())
    }

    test("should reuse the same thread for consecutive calls") {
      val threads = newThreads()
      (1 to 1000).map(_ => threads.run(Thread.currentThread())).distinct.size ==> 1
    }

    test("should use a separate thread for each nested call, and reuse all of them in the next nested calls") {
      val threads = newThreads()
      val first = nested(threads, 100)
      val second = nested(threads, 100)
      first.distinct.size ==> 100
      second.toSet ==> first.toSet
    }

    test("should give each nested call an empty stack") {
      val threads = newThreads()
      def deepStack(n: Int): Int = if (n == 0) 0 else deepStack(n - 1) + 1
      // The frames of `deepStack` are still on the stack when the next nested call is made.
      def loop(depth: Int, n: Int): Int =
        if (n > 0) loop(depth, n - 1) + 1
        else if (depth == 0) deepStack(1000)
        else threads.run(loop(depth - 1, 1000))
      loop(200, 0) ==> 201000
    }

    test("should rethrow the very same exception, including the fatal ones, and keep the thread usable") {
      val threads = newThreads()
      val thread = threads.run(Thread.currentThread())
      List[Throwable](
        new RuntimeException("expected"),
        new OutOfMemoryError("expected"),
        new InterruptedException("expected"),
        new MIO.MioTimeoutException(MState.empty, "expected"),
        new MIO.MioTerminationException("expected"),
        new ControlThrowable {}
      ).foreach { error =>
        assert(thrownBy(threads.run(throw error)).exists(_ eq error))
        assert(threads.run(Thread.currentThread()) eq thread)
      }
    }

    test("should pass an exception through nested calls") {
      val threads = newThreads()
      val error = new ControlThrowable {}
      def loop(depth: Int): Int = threads.run(if (depth == 0) throw error else loop(depth - 1))
      assert(thrownBy(loop(50)).exists(_ eq error))
    }

    test("should survive StackOverflowError") {
      val threads = newThreads()
      def countDown(n: Int): Int = if (n == 0) 0 else countDown(n - 1) + 1
      assert(thrownBy(threads.run(countDown(Int.MaxValue))).exists(_.isInstanceOf[StackOverflowError]))
      threads.run(1) ==> 1
    }

    test("should end threads that stay idle") {
      val threads = newThreads(keepAliveMillis = 50L)
      val used = nested(threads, 20)
      assert(eventually(used.forall(!_.isAlive)), "idle threads are still alive")
      threads.run(1) ==> 1
    }

    test("should not lose a task given to a thread which is about to end") {
      val threads = newThreads(keepAliveMillis = 1L)
      val (_, result) = fork((1 to 500).map { i =>
        // Around the moment when the idle thread expires.
        LockSupport.parkNanos(900000L + (i % 20) * 10000L)
        threads.run(i)
      }.sum)
      result() ==> Some(Right(125250))
    }

    test("should not keep the last thunk and its result reachable from an idle thread") {
      val threads = newThreads(keepAliveMillis = 60000L)
      def runAndForget(): (Thread, WeakReference[AnyRef], WeakReference[AnyRef]) = {
        val captured = new Array[Byte](1024)
        val (thread, result) = threads.run((Thread.currentThread(), new Array[Byte](captured.length)))
        (thread, new WeakReference[AnyRef](captured), new WeakReference[AnyRef](result))
      }
      val (thread, captured, result) = runAndForget()
      assert(
        eventually { System.gc(); (captured.get eq null) && (result.get eq null) },
        "idle thread keeps a reference to its last task"
      )
      assert(thread.isAlive)
    }

    test("should use the current Console and context class loader of the caller on a reused thread") {
      val threads = newThreads()
      val thread = threads.run(Thread.currentThread())
      val out = new ByteArrayOutputStream
      val err = new ByteArrayOutputStream
      val loader = new ClassLoader(getClass.getClassLoader) {}
      val previousLoader = Thread.currentThread().getContextClassLoader
      Thread.currentThread().setContextClassLoader(loader)
      try
        Console.withOut(new PrintStream(out, true))(Console.withErr(new PrintStream(err, true))(threads.run {
          assert(Thread.currentThread() eq thread)
          assert(Thread.currentThread().getContextClassLoader eq loader)
          Console.out.print("out")
          Console.err.print("err")
          Console.out.flush()
          Console.err.flush()
        }))
      finally Thread.currentThread().setContextClassLoader(previousLoader)
      out.toString ==> "out"
      err.toString ==> "err"
      assert(threads.run(Thread.currentThread().getContextClassLoader) eq previousLoader)
    }

    test("should not pass an interruption of one thunk to the next one") {
      val threads = newThreads()
      val thread = threads.run {
        Thread.currentThread().interrupt()
        Thread.currentThread()
      }
      threads.run((Thread.currentThread() eq thread, Thread.currentThread().isInterrupted)) ==> (true -> false)
    }

    test("should throw InterruptedException when the waiting caller is interrupted, and reuse the thread afterwards") {
      val threads = newThreads()
      val started = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      @volatile var worker: Thread = null
      val (caller, result) = fork(threads.run {
        worker = Thread.currentThread()
        started.countDown()
        release.await()
      })
      assert(started.await(10, TimeUnit.SECONDS))
      caller.interrupt()
      assert(result().exists(_.left.exists(_.isInstanceOf[InterruptedException])))
      release.countDown()
      assert(eventually(threads.run(Thread.currentThread()) eq worker), "the thread was not reused")
    }

    test("should keep results of concurrent callers separate") {
      val threads = newThreads()
      val callers = (1 to 8).map { c =>
        fork((1 to 2000).forall(i => threads.run(threads.run(c * 10000 + i)) == c * 10000 + i))
      }
      callers.foreach { case (_, result) => result() ==> Some(Right(true)) }
    }
  }
}
