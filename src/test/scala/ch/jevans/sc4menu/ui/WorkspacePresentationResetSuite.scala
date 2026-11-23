package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{CoreMenuIconResolution, LocatedSubmenuButton, SubmenuButtonDefinition, EntryDisplayResolution, EntryDisplayResolveOptions, FloraCycleIndex, NativeBuildingOrdering, NativeFloraOrdering, PatchTargetResolution, VanillaMenuEntryIndex}
import ch.jevans.sc4menu.model.TgiKey
import java.nio.file.Path
import scala.concurrent.duration.Duration

class WorkspacePresentationResetSuite extends munit.FunSuite:
  private class Fixture extends WorkspacePresentationReset.Host, WorkspacePresentationReset.View, TreeIconPresentation.Host:
    var events = Vector.empty[String]
    var inputs: Option[WorkspacePresentationReset.AnalysisInputs] = None
    var selection = SnapshotLoadTreeSelection(Some("menu"))
    var first: Option[Boolean] = None
    var imageCalls = 0
    var duringCancel: () => Unit = () => ()
    val analysis = TargetAnalysisSession()
    val icons = TreeIconPresentation(this)
    val button = LocatedSubmenuButton(SubmenuButtonDefinition(TgiKey(TgiKey.ExemplarType, 1, 2),
      Some("menu"), None, None, None, None, None, None), Path.of("fixture.dat"))
    val payload = MenuTreePayload.button("fixture", button)
    def coreIcons: Option[CoreMenuIconResolution] = None
    def children(parent: String): Vector[LocatedSubmenuButton] = Vector.empty
    def buttonImage(button: LocatedSubmenuButton): Option[ImageResourceSnapshot] = { imageCalls += 1; None }
    val workers = SnapshotWorkerReset(new SnapshotWorkerResetHost:
      def cancelForeground(scope: SnapshotForegroundResetScope): Unit = { events :+= s"cancel:$scope"; duringCancel() }
      def cancelRowSnapshotPrewarm(): Unit = events :+= "row-prewarm"
      def finishBusy(): Unit = events :+= "old-busy"
      def cancelPluginPrewarm(): Unit = events :+= "plugin-prewarm"
      def cancelManifestValidation(): Unit = events :+= "cancel-manifest"
      def forgetForeground(scope: SnapshotForegroundResetScope): Unit = events :+= "forget"
      def resetManifestValidation(): Unit = events :+= "reset-manifest")
    val owner = WorkspacePresentationReset(workers, analysis, icons, this, this)
    val busy = new MainWindowBusyOperation(null, 0L)
    def prepareSelection(config: AppConfig): SnapshotLoadTreeSelection = { events :+= "selection"; selection }
    def invalidateSource(): Unit = events :+= "source"
    def cancelAutosave(): Unit = events :+= "autosave"
    def clearAnalysisInputs(value: WorkspacePresentationReset.AnalysisInputs): Unit = { inputs = Some(value); events :+= "inputs" }
    def invalidateRowsAndBatch(rows: Boolean): Unit =
      require(analysis.generation == 1L)
      events :+= s"rows:$rows"
    def clearEditing(full: Boolean): Unit = events :+= s"editing:$full"
    def clearGlobalIcons(): Unit = events :+= "global-icons"
    def refreshChrome(): Unit = events :+= "chrome"
    def renderProvisional(selectFirst: Boolean): Unit = { first = Some(selectFirst); events :+= "provisional" }
    def beginReload(): MainWindowBusyOperation = { events :+= "new-busy"; busy }
    def clearInspection(): Unit = events :+= "inspection"
    def clearPatchRows(): Unit = events :+= "patches"
    def clearTargetReferences(): Unit = events :+= "references"
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))

  test("full reload phase order and target reset precede provisional rendering") {
    fixture { f =>
      val operation = f.owner.full(AppConfig.Default)
      require(operation eq f.busy)
      require(f.events == Vector("selection", "source", "autosave", "cancel:All", "old-busy", "plugin-prewarm",
        "cancel-manifest", "forget", "reset-manifest", "inputs", "new-busy", "inspection", "global-icons", "patches",
        "rows:false", "editing:true", "references", "chrome", "provisional"))
      require(f.inputs.contains(WorkspacePresentationReset.AnalysisInputs(true, true, true, false)))
      require(f.first.contains(false))
    }
  }
  test("empty reload selection alone selects first provisional row") {
    fixture { f =>
      f.selection = SnapshotLoadTreeSelection(None)
      f.owner.full(AppConfig.Default)
      require(f.first.contains(true))
    }
  }
  test("generated delta retains core and replaces summary startup and row presentation") {
    fixture { f =>
      f.owner.generatedDelta()
      require(f.events == Vector("cancel:All", "row-prewarm", "old-busy", "plugin-prewarm", "forget", "inputs",
        "rows:true", "editing:false", "global-icons", "references"))
      require(f.inputs.contains(WorkspacePresentationReset.AnalysisInputs(true, false, false, true)))
      require(f.first.isEmpty)
    }
  }
  test("locale keeps summary startup and tree presentation while clearing core") {
    fixture { f =>
      f.owner.locale()
      require(f.events == Vector("cancel:EntryAnalysisAndRows", "row-prewarm", "old-busy", "plugin-prewarm", "forget",
        "inputs", "rows:true", "editing:false", "global-icons", "references"))
      require(f.inputs.contains(WorkspacePresentationReset.AnalysisInputs(false, true, false, false)))
    }
  }
  test("generated delta captures display fallback before worker cancellation mutates analysis") {
    fixture { f =>
      val original = result(None)
      f.analysis.cacheResult(original)
      val expected = f.analysis.cache.withoutAnalysesPreservingDisplayFallbacks.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly)
      f.duringCancel = () => f.analysis.cacheResult(result(Some("intervening")))
      f.owner.generatedDelta()
      require(f.analysis.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly) == expected)
      require(f.analysis.cache.visible(Some("intervening")).isEmpty)
    }
  }
  for profile <- Vector("full", "delta", "locale") do
    test(s"$profile retains the exact tree icon cache policy") {
      fixture { f =>
        f.icons.payloadIcon(f.payload)
        require(f.imageCalls == 1)
        profile match
          case "full" => f.owner.full(AppConfig.Default)
          case "delta" => f.owner.generatedDelta()
          case "locale" => f.owner.locale()
        f.icons.payloadIcon(f.payload)
        require(f.imageCalls == (if profile == "locale" then 1 else 2))
      }
    }

  test("background reset cannot mutate any phase") {
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    intercept[IllegalArgumentException](f.owner.full(AppConfig.Default))
    intercept[IllegalArgumentException](f.owner.generatedDelta())
    intercept[IllegalArgumentException](f.owner.locale())
    assert(f.events.isEmpty)
  }
  private def result(parentId: Option[String]): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = parentId,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(Map.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = true,
      entryDisplaysIncludeNames = true,
      entryDisplaysIncludeIcons = false,
      entryDisplaysIncludeDescriptions = false
    )
