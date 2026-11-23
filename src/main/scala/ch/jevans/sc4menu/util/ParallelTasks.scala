package ch.jevans.sc4menu.util

import java.util.concurrent.{Executors, LinkedBlockingQueue}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

object Parallelism:
  val nativeThreadCount: Int =
    Runtime.getRuntime.availableProcessors()

  val defaultCpuParallelism: Int =
    math.max(2, nativeThreadCount)

  val defaultIoParallelism: Int =
    math.max(2, math.min(8, nativeThreadCount))

  val defaultMetadataParallelism: Int =
    math.max(4, math.min(24, nativeThreadCount))

  val defaultDbpfParallelism: Int =
    math.max(2, math.min(12, nativeThreadCount))

object ParallelTasks:
  def mapOrdered[A, B](
      items: Vector[A],
      parallelism: Int
  )(
      task: A => B
  ): Vector[B] =
    mapOrderedWithProgress(items, parallelism)(task)((_, _) => ())

  def mapOrderedWithProgress[A, B](
      items: Vector[A],
      parallelism: Int
  )(
      task: A => B
  )(
      completed: (Int, B) => Unit
  ): Vector[B] =
    if items.isEmpty then Vector.empty
    else if parallelism <= 1 || items.size <= 1 then
      items.zipWithIndex.map { case (item, index) =>
        val result = task(item)
        completed(index + 1, result)
        result
      }
    else
      val workerCount = math.min(parallelism, items.size)
      val executor = Executors.newVirtualThreadPerTaskExecutor()
      val nextIndex = AtomicInteger(0)
      val stop = AtomicBoolean(false)
      val completion = LinkedBlockingQueue[WorkerMessage[B]]()
      var callerInterrupted = false
      try
        (0 until workerCount).foreach { _ =>
          executor.submit(new Runnable:
            override def run(): Unit =
              var keepRunning = true
              while keepRunning && !stop.get() do
                val index = nextIndex.getAndIncrement()
                if index >= items.size then keepRunning = false
                else
                  try
                    val result = task(items(index))
                    completion.add(WorkerMessage.Completed(index, result))
                    ()
                  catch
                    case error: Throwable =>
                      stop.set(true)
                      completion.add(WorkerMessage.Failed(error))
                      keepRunning = false
          )
        }

        val results = Array.ofDim[Any](items.size)
        var done = 0
        var failure: Option[Throwable] = None
        while done < items.size && failure.isEmpty do
          val message = try completion.take()
          catch case error: InterruptedException =>
            callerInterrupted = true
            throw error
          message match
            case WorkerMessage.Completed(index, result) =>
              done += 1
              results(index) = result.asInstanceOf[Any]
              completed(done, result)
            case WorkerMessage.Failed(error) =>
              failure = Some(error)
        failure.foreach(error => throw error)
        results.iterator.map(_.asInstanceOf[B]).toVector
      finally
        stop.set(true)
        executor.shutdownNow()
        // Own worker side effects until physical exit. All parallel callers must run off EDT.
        try executor.close()
        finally if callerInterrupted then Thread.currentThread().interrupt()

private enum WorkerMessage[+B]:
  case Completed(index: Int, result: B)
  case Failed(error: Throwable)
