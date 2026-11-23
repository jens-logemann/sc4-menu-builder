package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuExportPlan}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.Logger
import javax.swing.{SwingUtilities, SwingWorker}

class ExportWriteSourceCaptureSuite extends munit.FunSuite:
  for managed <- Vector(false, true) do
    test(s"actual write retains EDT source capture through modal turnover and retired preparation ($managed)") {
      val folder = Files.createTempDirectory("sc4-captured-write")
      val output = folder.resolve("output.dat")
      val epoch = AtomicInteger()
      val captures = AtomicInteger()
      val reservedEpoch = AtomicInteger(-1)
      val aliasEpoch = AtomicInteger(-1)
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val done = CountDownLatch(1)
      val saved = AtomicInteger()
      val busy = MainWindowBusySlot(_ => {
        val operation = new MainWindowBusyOperation(null, 0L)
        val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
        field.setAccessible(true)
        field.setBoolean(operation, true)
        operation
      })
      val controller = ExportWriteController(null, () => folder, () => {
        require(SwingUtilities.isEventDispatchThread)
        captures.incrementAndGet()
        val captured = epoch.get()
        ExportWriteSources(Some(FloraCycleIndex.Empty), path => {
          require(!SwingUtilities.isEventDispatchThread)
          require(path == output)
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
          reservedEpoch.set(captured)
          Set.empty
        }, aliases => {
          require(!SwingUtilities.isEventDispatchThread)
          aliasEpoch.set(captured)
          aliases
        })
      }, _.targetTgi.display, identity, _ => (), null, Logger.getAnonymousLogger(),
        interactions = Some(ExportWriteInteractions(
          () => { epoch.incrementAndGet(); Some(NativeFileChooser.SaveSelection(output, true)) },
          (_, _, _, _, _, _) => true,
          (_, _, _, _, _, _) => { epoch.incrementAndGet(); true }
        )), busySlot = Some(busy))
      var worker: SwingWorker[?, ?] = null
      try
        SwingDispatch.onEdtAndWait {
          val plan = MenuExportPlan(Vector.empty, Vector.empty)
          val persist: java.nio.file.Path => Vector[String] = path => {
            require(!SwingUtilities.isEventDispatchThread && Files.size(path) > 0)
            saved.incrementAndGet()
            Vector.empty
          }
          if managed then controller.writeManagedOutput(plan, output = output, afterWrite = persist)
          else controller.write(plan, afterWrite = persist)
          val ownerField = controller.getClass.getDeclaredFields.find(_.getName.endsWith("writeWorker")).get
          ownerField.setAccessible(true)
          val owner = ownerField.get(controller)
          val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
          field.setAccessible(true)
          worker = field.get(owner).asInstanceOf[Option[SwingWorker[?, ?]]].get
          worker.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
        }
        assert(entered.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait { epoch.incrementAndGet(); controller.retire() }
        release.countDown()
        assert(done.await(5, TimeUnit.SECONDS))
        assertEquals(captures.get(), 1)
        assertEquals(reservedEpoch.get(), 0)
        assertEquals(aliasEpoch.get(), 0)
        assertEquals(saved.get(), 1)
        assert(Files.size(output) > 0)
      finally
        release.countDown()
        if worker != null then worker.get(5, TimeUnit.SECONDS)
        Files.deleteIfExists(output)
        Files.deleteIfExists(folder)
    }
