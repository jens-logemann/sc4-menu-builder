package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedProjectSession, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import java.awt.Toolkit
import java.nio.file.Files
import java.util.logging.{Handler, LogRecord, Logger}
import javax.swing.{JLabel, SwingUtilities}

class ManagedWorkspaceChangeSaveSuite extends munit.FunSuite:
  test("workspace paths use normalized origins while locale and UI changes retain the fast path") {
    val base = ch.jevans.sc4menu.config.AppConfig.Default.copy(pluginsFolder = java.nio.file.Path.of("/tmp/plugins"),
      outputFolder = java.nio.file.Path.of("/tmp/output"), gameDataFolder = Some(java.nio.file.Path.of("/tmp/game")))
    assert(!ManagedWorkspaceChangeSave.pathsChanged(base, base.copy(outputFolder = java.nio.file.Path.of("/tmp/output/../output"))))
    assert(!ManagedWorkspaceChangeSave.pathsChanged(base, base.copy(uiLanguageTag = "de", localeDatFile = Some(java.nio.file.Path.of("/tmp/locale.dat")))))
    for changed <- Vector(base.copy(outputFolder = java.nio.file.Path.of("/tmp/other")),
        base.copy(pluginsFolder = java.nio.file.Path.of("/tmp/other")),
        base.copy(gameDataFolder = None), base.copy(canonicalTreeSourceFolder = Some(java.nio.file.Path.of("/tmp/canonical"))),
        base.copy(buttonOverlaySourceFolder = Some(java.nio.file.Path.of("/tmp/overlay")))) do
      assert(ManagedWorkspaceChangeSave.pathsChanged(base, changed))
  }

  for scenario <- Vector("success", "failure", "closed", "replaced during reporting", "reporting throws", "closed after modal", "presenter returns early", "presenter throws") do
    test(s"workspace config continuation requires current published save ($scenario)") {
      val root = Files.createTempDirectory("sc4-workspace-presave")
      val path = ManagedProjectStore.defaultPath(root)
      val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001",
        MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2), Some(8)))
      var open = scenario != "closed"
      var stores = 0
      var configWrites = 0
      val logger = Logger.getAnonymousLogger()
      logger.setUseParentHandlers(false)
      val session = ManagedProjectSession(() => root, store = (project, destination, authority) =>
        require(!SwingUtilities.isEventDispatchThread)
        stores += 1
        if scenario == "failure" then Left("controlled failure") else ManagedProjectStore.saveIfCurrent(project, destination, authority))
      val autosave = ManagedProjectAutosaveController((d, reviews) => session.saveDraft(d, reviews), JLabel(), logger,
        debounceMillis = 60000, prepareSave = Some(d => session.prepareDraftSave(d)))
      if scenario == "replaced during reporting" || scenario == "reporting throws" then
        logger.addHandler(new Handler:
          override def publish(record: LogRecord): Unit =
            if scenario == "reporting throws" then throw IllegalStateException("reporting failure")
            session.clear()
          override def flush(): Unit = ()
          override def close(): Unit = ()
        )
      try
        val result = SwingDispatch.onEdtAndWait {
          autosave.schedule(draft)
          val request = ManagedSnapshotReloadSave.prepare(session, autosave, draft, () => open,
            () => Some(draft), logger)
          val saved = ManagedWorkspaceChangeSave.await(request, logger) { start =>
            val loop = Toolkit.getDefaultToolkit.getSystemEventQueue.createSecondaryLoop()
            start(() => { loop.exit(); () })
            if scenario == "presenter throws" then throw IllegalStateException("presentation failure")
            if scenario != "presenter returns early" then require(loop.enter())
            if scenario == "closed after modal" then open = false
          }
          saved.foreach { _ =>
            require(Files.exists(path), "Configuration must follow the durable old-workspace save")
            configWrites += 1
          }
          saved
        }
        assertEquals(result.isRight, scenario == "success")
        assertEquals(configWrites, if scenario == "success" then 1 else 0)
        assertEquals(stores, if scenario == "closed" then 0 else 1)
        if scenario == "failure" then
          SwingDispatch.onEdtAndWait {
            val field = autosave.getClass.getDeclaredFields.find(_.getName.endsWith("pendingDraft")).get
            field.setAccessible(true)
            assertEquals(field.get(autosave), Some(draft))
          }
      finally
        SwingDispatch.onEdtAndWait(autosave.cancelPending())
        autosave.close()
        Files.deleteIfExists(path)
        Files.deleteIfExists(root)
    }
