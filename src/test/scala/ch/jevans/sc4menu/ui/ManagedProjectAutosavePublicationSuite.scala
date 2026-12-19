package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSaveOutcome, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.Logger
import javax.swing.JLabel

class ManagedProjectAutosavePublicationSuite extends munit.FunSuite:
  private val saved = ManagedProjectLoad(ManagedMenuProject.empty("saved"), java.nio.file.Path.of("project"), true, Vector.empty)
  private val publicationError = IllegalStateException("publish failed")
  for (outcome, onClose) <- Vector(ManagedProjectSaveOutcome.Unpublished(saved),
      ManagedProjectSaveOutcome.PublicationFailed(saved, publicationError), ManagedProjectSaveOutcome.Failed("disk full"))
      .flatMap(value => Vector(value -> false, value -> true)) do
    test(s"autosave status matches what reached the disk (${outcome.productPrefix}, onClose=$onClose)") {
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      val label = JLabel()
      val settled = CountDownLatch(1)
      label.addPropertyChangeListener("text", _ => settled.countDown())
      val controller = ManagedProjectAutosaveController(
        save = (_, _) => throw IllegalStateException("Legacy adapter must not run"),
        saveOutcome = Some((_, _) => outcome),
        statusLabel = label, logger = logger, debounceMillis = if onClose then 60000 else 1)
      try
        SwingDispatch.onEdtAndWait {
          controller.schedule(MenuEditDraft(MenuAssignmentIndex.Empty))
          if onClose then controller.close()
        }
        assert(settled.await(5, TimeUnit.SECONDS))
        val text = SwingDispatch.onEdtAndWait(label.getText)
        val failed = ch.jevans.sc4menu.i18n.I18n.text("managedProject.status.autosaveFailed", "disk full")
        outcome match
          case ManagedProjectSaveOutcome.Failed(_) => assertEquals(text, failed)
          case ManagedProjectSaveOutcome.PublicationFailed(_, error) => assertEquals(text, ManagedSaveFollowUpFailure.message(error))
          case other => assertEquals(text, ManagedSaveFollowUpFailure.message(IllegalStateException(other.toEither.swap.toOption.get)))
      finally SwingDispatch.onEdtAndWait(controller.close())
    }

  for (outcome, onDisk) <- Vector(ManagedProjectSaveOutcome.Rejected("stale") -> false, ManagedProjectSaveOutcome.Unpublished(saved) -> true) do
    test(s"a reporting failure says saved only when the file was written (${outcome.productPrefix})") {
      val error = IllegalStateException("reporting failed")
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      var first = true
      logger.addHandler(new java.util.logging.Handler:
        override def publish(record: java.util.logging.LogRecord): Unit = if first then { first = false; throw error }
        override def flush(): Unit = ()
        override def close(): Unit = ())
      val label = JLabel()
      val controller = ManagedProjectAutosaveController(
        save = (_, _) => throw IllegalStateException("Legacy adapter must not run"),
        saveOutcome = Some((_, _) => outcome), statusLabel = label, logger = logger, debounceMillis = 60000)
      SwingDispatch.onEdtAndWait {
        controller.schedule(MenuEditDraft(MenuAssignmentIndex.Empty))
        controller.close()
      }
      val failed = ch.jevans.sc4menu.i18n.I18n.text("managedProject.status.autosaveFailed", "reporting failed")
      assertEquals(SwingDispatch.onEdtAndWait(label.getText), if onDisk then ManagedSaveFollowUpFailure.message(error) else failed)
    }

  for newerSave <- Vector(false, true) do
    test(s"stale autosave is not retried into a replacement session (newerSave=$newerSave)") {
      val root = Files.createTempDirectory("sc4-autosave-publication")
      val path = ManagedProjectStore.defaultPath(root)
      val entered = CountDownLatch(1)
      val release = CountDownLatch(1)
      val saves = AtomicInteger()
      val session = ManagedProjectSession(() => root, store = (project, target, authority) =>
        if saves.incrementAndGet() == 1 then
          ManagedProjectStore.saveWithStore(project, target, authority = Some(authority)) { (props, output) =>
            props.store(output, "held")
            entered.countDown()
            require(release.await(5, TimeUnit.SECONDS))
          }
        else ManagedProjectStore.saveIfCurrent(project, target, authority))
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      val controller = ManagedProjectAutosaveController(
        save = (_, _) => throw IllegalStateException("Legacy adapter must not run"),
        saveOutcome = Some((draft, reviews) => session.saveDraftOutcome(draft, reviews)),
        statusLabel = JLabel(), logger = logger, debounceMillis = 1)
      val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8))
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
      val replacement = ManagedProjectLoad(ManagedMenuProject.empty("replacement"), path, true, Vector.empty)
      try
        SwingDispatch.onEdtAndWait(controller.schedule(draft))
        assert(entered.await(5, TimeUnit.SECONDS))
        val current =
          if newerSave then session.saveProject(ManagedMenuProject.empty("newer")).toOption.get
          else
            SwingDispatch.onEdtAndWait(session.set(replacement))
            replacement
        val newerBytes = if newerSave then Some(Files.readAllBytes(path).toVector) else None
        release.countDown()
        controller.close()
        assertEquals(saves.get(), if newerSave then 2 else 1)
        assertEquals(session.current, Some(current))
        newerBytes.foreach(bytes => assertEquals(Files.readAllBytes(path).toVector, bytes))
      finally
        release.countDown()
        controller.close()
        Files.deleteIfExists(path)
        Files.deleteIfExists(root)
    }
