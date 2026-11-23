package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuExportPlan}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.Logger
import javax.swing.SwingWorker

class ExportWritePhysicalLifecycleSuite extends munit.FunSuite:
  for saveThrows <- Vector(false, true) do
    test(s"actual DAT survives retired persistence completion and failure ($saveThrows)") {
      val folder = Files.createTempDirectory("sc4-write-physical")
      val output = folder.resolve("output.dat")
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val saves = AtomicInteger()
      val aliasResolutions = AtomicInteger()
      val refreshes = AtomicInteger()
      var open = true
      var modalCalls = 0
      val busy = MainWindowBusySlot(_ => {
        val operation = new MainWindowBusyOperation(null, 0L)
        val field = classOf[MainWindowBusyOperation].getDeclaredField("closed")
        field.setAccessible(true)
        field.setBoolean(operation, true)
        operation
      })
      val controller = ExportWriteController(null, () => folder, () => ExportWriteSources(Some(FloraCycleIndex.Empty), _ => Set.empty,
        aliases => { require(!javax.swing.SwingUtilities.isEventDispatchThread); aliasResolutions.incrementAndGet(); aliases }),
        _.targetTgi.display, identity, _ => refreshes.incrementAndGet(), null, Logger.getAnonymousLogger(),
        interactions = Some(ExportWriteInteractions(
          () => { modalCalls += 1; Some(NativeFileChooser.SaveSelection(output, true)) },
          (_, _, _, _, _, _) => true, (_, _, _, _, _, _) => { modalCalls += 1; true }
        )), isOpen = () => open, busySlot = Some(busy))
      val plan = MenuExportPlan(Vector.empty, Vector.empty)
      var worker: SwingWorker[?, ?] = null
      val done = CountDownLatch(1)
      try
        SwingDispatch.onEdtAndWait {
          controller.write(plan, afterWrite = path => {
            require(!javax.swing.SwingUtilities.isEventDispatchThread)
            require(path == output)
            require(Files.size(output) > 0)
            saves.incrementAndGet()
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
            if saveThrows then throw IllegalStateException("synthetic persistence failure")
            Vector.empty
          })
          val ownerField = controller.getClass.getDeclaredFields.find(_.getName.endsWith("writeWorker")).get
          ownerField.setAccessible(true)
          val owner = ownerField.get(controller)
          val field = owner.getClass.getDeclaredFields.find(_.getName.endsWith("worker")).get
          field.setAccessible(true)
          worker = field.get(owner).asInstanceOf[Option[SwingWorker[?, ?]]].get
          worker.addPropertyChangeListener(event => if event.getPropertyName == "state" && event.getNewValue == SwingWorker.StateValue.DONE then done.countDown())
        }
        assert(entered.await(5, TimeUnit.SECONDS))
        SwingDispatch.onEdtAndWait {
          controller.retire()
          assert(!worker.isCancelled && !busy.isActive)
          controller.writeManagedOutput(plan, output = output)
          assertEquals(modalCalls, 1)
          open = false
        }
        release.countDown()
        assert(done.await(5, TimeUnit.SECONDS))
        assertEquals(saves.get(), 1)
        assertEquals(aliasResolutions.get(), 1)
        val outcome = worker.get(5, TimeUnit.SECONDS).asInstanceOf[Either[ch.jevans.sc4menu.menu.MenuExportWriteFailure, ExportWriteCompletion]]
        val completion = outcome.fold(failure => fail(s"Committed output reported as blocked: $failure"), identity)
        assertEquals(completion.result.output, output)
        assertEquals(completion.warnings.nonEmpty, saveThrows)
        assertEquals(refreshes.get(), 0)
        require(Files.size(output) > 0)
      finally
        release.countDown()
        if worker != null then worker.get(5, TimeUnit.SECONDS)
        Files.deleteIfExists(output)
        Files.deleteIfExists(folder)
    }
