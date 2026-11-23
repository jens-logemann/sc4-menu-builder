package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Path
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingUtilities, SwingWorker, Timer}

class ManagedProjectAutosaveLifecycleSuite extends munit.FunSuite:
  private val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
  private val review = "0xAAAA0001" -> entry
  private val oldDraft = MenuEditDraft(MenuAssignmentIndex.Empty).add(review._1, entry)
  private val newerDraft = oldDraft.add("0xBBBB0002", entry)
  private val load = ManagedProjectLoad(ManagedMenuProject.empty("saved"), Path.of("unused.properties"), true, Vector.empty)
  private type Worker = SwingWorker[Either[String, ManagedProjectLoad], Unit]

  test("physically completed autosave retains its lease until EDT completion") {
    withController((_, _) => Right(load)) { c =>
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        val old = worker(c).get
        old.get(5, TimeUnit.SECONDS)
        c.schedule(newerDraft)
        start(c)
        assert(worker(c).contains(old), "Physical completion must not admit a replacement before settlement")
      }
    }
  }

  test("failed close flush cannot be restarted by a delayed worker callback") {
    withController((_, _) => Left("synthetic failure")) { c =>
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        val old = worker(c).get
        old.get(5, TimeUnit.SECONDS)
        c.close()
        deliverDone(old)
        assert(!timer(c).isRunning, "Delayed completion must not restart a closed timer")
      }
    }
  }

  test("schedule after close cannot create another pending save") {
    val saves = AtomicInteger()
    withController((_, _) => { saves.incrementAndGet(); Right(load) }) { c =>
      SwingDispatch.onEdtAndWait {
        c.close()
        c.schedule(newerDraft)
        c.close()
      }
      assertEquals(saves.get(), 0)
    }
  }

  test("close does not revive a generation invalidated by explicit cancellation") {
    val saves = AtomicInteger()
    withController((_, _) => { saves.incrementAndGet(); Left("synthetic failure") }) { c =>
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        worker(c).get.get(5, TimeUnit.SECONDS)
        c.cancelPendingAndAwait()
        c.close()
      }
      assertEquals(saves.get(), 1)
    }
  }

  test("off-EDT close performs synchronous flush and status settlement on EDT") {
    val saves = AtomicInteger()
    withController((_, _) => {
      require(SwingUtilities.isEventDispatchThread, "Close flush must own EDT state")
      saves.incrementAndGet()
      Right(load)
    }) { c =>
      SwingDispatch.onEdtAndWait(c.schedule(oldDraft))
      c.close()
      assertEquals(saves.get(), 1)
    }
  }

  test("failed in-flight save carries relevant reviews into newest close flush") {
    val saves = AtomicInteger()
    val accepted = AtomicInteger()
    withController((draft, reviews) =>
      if saves.incrementAndGet() == 1 then Left("synthetic failure")
      else
        require(draft == newerDraft && reviews.contains(review))
        accepted.incrementAndGet()
        Right(load)
    ) { c =>
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft, Vector(review))
        start(c)
        worker(c).get.get(5, TimeUnit.SECONDS)
        c.schedule(newerDraft)
        c.close()
      }
      assertEquals(saves.get(), 2)
      assertEquals(accepted.get(), 1)
    }
  }

  test("late export drain preserves failed close reviews for explicit close retry") {
    val saves = AtomicInteger()
    withController((draft, reviews) =>
      require(draft == oldDraft && reviews == Vector(review))
      if saves.incrementAndGet() == 1 then Left("synthetic failure") else Right(load)
    ) { c =>
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft, Vector(review))
        c.close()
        assertEquals(c.drainPendingForExportAndAwait(oldDraft), Vector.empty)
        start(c)
        assertEquals(saves.get(), 1)
        c.close()
      }
      assertEquals(saves.get(), 2)
    }
  }

  test("reentrant result observer cannot admit work before completion settlement") {
    val saves = AtomicInteger()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val c = ManagedProjectAutosaveController((_, _) => { saves.incrementAndGet(); Right(load) }, JLabel(), logger, 60000)
    var observe = true
    val handler = new Handler:
      override def publish(record: LogRecord): Unit =
        if observe then
          observe = false
          c.schedule(newerDraft)
          start(c)
      override def flush(): Unit = ()
      override def close(): Unit = ()
    logger.addHandler(handler)
    try
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        val old = worker(c).get
        old.get(5, TimeUnit.SECONDS)
        deliverDone(old)
        assert(worker(c).isEmpty, "Reentrant observer must leave new intent pending during settlement")
        assertEquals(saves.get(), 1)
        c.close()
      }
      assertEquals(saves.get(), 2)
    finally SwingDispatch.onEdtAndWait(c.close())
  }

  test("successful physical save is not retried when result logging throws") {
    val saves = AtomicInteger()
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    var throwOnce = true
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        if throwOnce then
          throwOnce = false
          throw IllegalStateException("synthetic observer failure")
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val c = ManagedProjectAutosaveController((_, _) => { saves.incrementAndGet(); Right(load) }, JLabel(), logger, 60000)
    try
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        val old = worker(c).get
        old.get(5, TimeUnit.SECONDS)
        deliverDone(old)
        c.close()
      }
      assertEquals(saves.get(), 1)
    finally SwingDispatch.onEdtAndWait(c.close())
  }

  test("result observer closing the controller prevents late status publication") {
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val label = JLabel()
    val c = ManagedProjectAutosaveController((_, _) => Right(load), label, logger, 60000)
    logger.addHandler(new Handler:
      override def publish(record: LogRecord): Unit =
        c.close()
        label.setText("closed marker")
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    try
      SwingDispatch.onEdtAndWait {
        c.schedule(oldDraft)
        start(c)
        val old = worker(c).get
        old.get(5, TimeUnit.SECONDS)
        deliverDone(old)
        assertEquals(label.getText, "closed marker")
      }
    finally SwingDispatch.onEdtAndWait(c.close())
  }

  for newerPending <- Vector(false, true) do
    test(s"failure observer close retries newest intent with relevant reviews (newer=$newerPending)") {
      val saves = AtomicInteger()
      val accepted = AtomicInteger()
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      val c = ManagedProjectAutosaveController((draft, reviews) =>
        if saves.incrementAndGet() == 1 then Left("synthetic failure")
        else
          require(draft == (if newerPending then newerDraft else oldDraft) && reviews == Vector(review))
          accepted.incrementAndGet()
          Right(load),
        JLabel(), logger, 60000)
      var observe = true
      logger.addHandler(new Handler:
        override def publish(record: LogRecord): Unit =
          if observe then
            observe = false
            c.close()
        override def flush(): Unit = ()
        override def close(): Unit = ()
      )
      try
        SwingDispatch.onEdtAndWait {
          c.schedule(oldDraft, Vector(review))
          start(c)
          val old = worker(c).get
          old.get(5, TimeUnit.SECONDS)
          if newerPending then c.schedule(newerDraft)
          deliverDone(old)
          assertEquals(saves.get(), 2)
          assertEquals(accepted.get(), 1)
          assert(!timer(c).isRunning)
        }
      finally SwingDispatch.onEdtAndWait(c.close())
    }

  private def withController(save: (MenuEditDraft, Vector[(String, MenuEntryRef)]) => Either[String, ManagedProjectLoad])(
      body: ManagedProjectAutosaveController => Unit
  ): Unit =
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val c = ManagedProjectAutosaveController(save, JLabel(), logger, debounceMillis = 60000)
    try body(c)
    finally SwingDispatch.onEdtAndWait(c.close())

  // Hold EDT delivery while real background workers finish; invoke the actual callback deterministically.
  private def field[A](c: ManagedProjectAutosaveController, suffix: String): A =
    val f = c.getClass.getDeclaredFields.find(_.getName.endsWith(suffix)).get
    f.setAccessible(true)
    f.get(c).asInstanceOf[A]
  private def worker(c: ManagedProjectAutosaveController): Option[Worker] = field(c, "worker")
  private def timer(c: ManagedProjectAutosaveController): Timer = field(c, "timer")
  private def start(c: ManagedProjectAutosaveController): Unit =
    val method = c.getClass.getDeclaredMethods.find(_.getName.endsWith("startSaveIfIdle")).get
    method.setAccessible(true)
    method.invoke(c)
  private def deliverDone(w: Worker): Unit =
    val method = w.getClass.getDeclaredMethod("done")
    method.setAccessible(true)
    method.invoke(w)
