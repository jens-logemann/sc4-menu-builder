package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{DisplaySnapshotRequest, TreeEntrySummaryCacheStatus}
import ch.jevans.sc4menu.managed.{ManagedGeneratedMenuButtons, ManagedMenuProject}
import ch.jevans.sc4menu.menu.{MenuButtonDraftIndex, MenuEditDraft}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.{PerformanceRecorder, PerformanceSpan}
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginVanillaAnalysis}
import java.nio.file.Path
import PerformanceScenarioReporting.filterLabel

private[ui] object PerformanceTreeScenario:
  trait Shared:
    def coreAnalysis(): CoreAnalysisCache
    def pluginAnalysis(request: DisplaySnapshotRequest): PluginVanillaAnalysis
    def generatedOutputRelativePath(): Path
    def buttonLabels(): Map[TgiKey, String]
    def resolveParentId(parentId: String): Option[String]

  def run(
      snapshot: MenuBuilderSnapshot,
      project: ManagedMenuProject,
      draft: MenuEditDraft,
      recorder: PerformanceRecorder,
      options: PerformanceScenarioOptions,
      shared: Shared,
      summaryCache: TreeEntrySummaryCacheSupport = TreeEntrySummaryCacheSupport()
  ): Unit =
    val summary =
      recorder.time("tree entry summary cache load") {
        summaryCache.load(snapshot, draft)
      } match
        case load if load.status == TreeEntrySummaryCacheStatus.Hit && load.summary.nonEmpty =>
          recorder.event("tree entry summary cache", "status" -> "Hit", "parents" -> load.summary.get.countsByParentId.size)
          load.summary.get
        case load =>
          recorder.event("tree entry summary cache", "status" -> load.status, "message" -> load.message.getOrElse(""))
          val core = shared.coreAnalysis()
          val plugin = shared.pluginAnalysis(TargetAnalysisBuilder.treeSummaryDisplaySnapshotRequest(draft))
          val treeProgress = PerformanceScenarioProgress("tree filters", options.printProgress)
          var treeSummarySpans = Vector.empty[PerformanceSpan]
          val result =
            recorder.time("tree entry summary", treeProgress.details) {
              summaryCache.resolveLoadedOrBuildAndSave(snapshot, draft, load) {
                val built =
                  TargetAnalysisBuilder.buildTreeEntrySummaryWithTimings(snapshot, draft, core, plugin, treeProgress.accept)
                treeSummarySpans = built.phaseTimings
                built
              }
            }
          recorder.addSpans(treeSummarySpans)
          recorder.event("tree entry summary cache persistence", "saveSkipped" -> result.saveSkipped, "sourceComplete" -> result.sourceComplete)
          result.saveMessage.foreach(message =>
            recorder.event("tree entry summary cache save", "status" -> "failed", "message" -> message)
          )
          result.summary
    val generatedButtons = ManagedGeneratedMenuButtons.fromProject(project)
    val generatedLocated = GeneratedMenuButtonUiSupport.locatedButtons(generatedButtons, shared.generatedOutputRelativePath())
    val buttonDraftIndex =
      recorder.time("button draft index for tree") {
        MenuButtonDraftIndex.fromDraft(snapshot.topology, draft, generatedLocated)
      }
    val overlay =
      recorder.time("generated button tree overlay") {
        GeneratedMenuButtonUiSupport.treeOverlayFromEffectiveChildren(
          buttonDraftIndex.childrenByParentId,
          snapshot.topology.childrenByParentId,
          generatedButtons,
          shared.generatedOutputRelativePath()
        )
      }
    val managedParentIds =
      ManagedTreeFilterScope.parentIds(draft, generatedButtons, overlay.childrenByParentId, overlay.buttonStates)
    val defaultVisibleManagedParentIds =
      ManagedTreeFilterScope.defaultVisibleParentIds(draft, generatedButtons, overlay.childrenByParentId, overlay.buttonStates)
    val canonicalParentIds = CanonicalMenuScope.parentIds(snapshot, defaultVisibleManagedParentIds)
    val result =
      recorder.time(
        "tree model build",
        Vector(
          "visible" -> "pending",
          "filters" -> filterLabel(snapshot.config.treeFilters),
          "draftMode" -> options.draftMode.label
        )
      ) {
        MenuTreeModelBuilder.build(
          MenuTreeModelBuilder.Input(
            value = snapshot,
            filters = snapshot.config.treeFilters,
            entrySummary = Some(summary),
            query = SearchTextQuery.fromUserInput(options.treeSearch),
            buttonLabels = shared.buttonLabels(),
            buttonChildrenByParentId = overlay.childrenByParentId,
            buttonStates = overlay.buttonStates,
            pinnedParentIds = overlay.pinnedParentIds,
            managedParentIds = managedParentIds,
            canonicalParentIds = canonicalParentIds
          )
        )
      }
    recorder.event(
      "tree model result",
      "visibleMenus" -> result.visibleCount,
      "totalMenus" -> result.totalCount,
      "summaryParents" -> summary.countsByParentId.size
    )
    options.parentId.flatMap(shared.resolveParentId).foreach { parentId =>
      val counts = summary.countsFor(parentId)
      recorder.event(
        "tree parent inspection",
        "parent" -> parentId,
        "visible" -> treeContainsParent(result.root, parentId),
        "summaryTotal" -> counts.totalEntries,
        "summaryInstalled" -> counts.installedEntries,
        "canonical" -> canonicalParentIds.contains(parentId),
        "managed" -> managedParentIds.contains(parentId),
        "defaultVisibleManaged" -> defaultVisibleManagedParentIds.contains(parentId),
        "children" -> overlay.childrenByParentId.getOrElse(parentId, Vector.empty).size,
        "pinned" -> overlay.pinnedParentIds.contains(parentId)
      )
    }

  private def treeContainsParent(root: javax.swing.tree.DefaultMutableTreeNode, parentId: String): Boolean =
    val enumeration = root.depthFirstEnumeration()
    var found = false
    while !found && enumeration.hasMoreElements do
      enumeration.nextElement() match
        case node: javax.swing.tree.DefaultMutableTreeNode =>
          node.getUserObject match
            case payload: MenuTreePayload if payload.parentId.contains(parentId) =>
              found = true
            case _ =>
              ()
        case _ =>
          ()
    found
