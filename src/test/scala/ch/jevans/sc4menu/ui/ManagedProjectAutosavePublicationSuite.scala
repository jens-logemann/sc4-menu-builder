package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad, ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.Logger
import javax.swing.JLabel

class ManagedProjectAutosavePublicationSuite extends munit.FunSuite:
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
