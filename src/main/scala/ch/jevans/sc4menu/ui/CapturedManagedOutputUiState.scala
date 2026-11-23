package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedOutputPathMatcher
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuEditDraft, MenuExportBaseState, MenuExportDraftScope, MenuExportGeneratedTargetKey, MenuExportPlan, MenuEditOperation, VanillaMenuEntryIndex}

/** Lazy row state built solely from captured sources. Cache access is read-only and explicitly supplied. */
object CapturedManagedOutputUiState:
  final case class ImplicitSources(
      cached: Option[VanillaMenuEntryIndex],
      core: Option[CoreAnalysisCache],
      plugin: Option[ch.jevans.sc4menu.workspace.PluginVanillaAnalysis],
      allEntryBaseline: Option[VanillaMenuEntryIndex]
  ):
    def sameReferences(other: ImplicitSources): Boolean =
      def same[A <: AnyRef](left: Option[A], right: Option[A]): Boolean = (left, right) match
        case (Some(l), Some(r)) => l eq r
        case (None, None) => true
        case _ => false
      same(cached, other.cached) && same(core, other.core) && same(plugin, other.plugin) && same(allEntryBaseline, other.allEntryBaseline)

    @volatile private var resolved: Option[Option[VanillaMenuEntryIndex]] = None
    def resolvedEntries: Option[VanillaMenuEntryIndex] = resolved.flatten
    lazy val entries: Option[VanillaMenuEntryIndex] =
      val result = cached.orElse {
        for c <- core; p <- plugin yield TargetAnalysisBuilder.combinedActiveVanillaEntries(c, p)
      }.orElse(allEntryBaseline)
      resolved = Some(result)
      result

  final case class ResolvedPlan(base: MenuExportBaseState, operations: Vector[MenuEditOperation], plan: MenuExportPlan)

  /** Worker-local staged values. Evaluating state never publishes application caches. */
  final class Preparation private[CapturedManagedOutputUiState] (
      buildState: (ResolvedPlan => Unit) => ManagedOutputUiState,
      val implicitSources: ImplicitSources
  ):
    @volatile private var resolved: Option[ResolvedPlan] = None
    val state: ManagedOutputUiState = buildState(value => resolved = Some(value))
    def resolvedPlan: Option[ResolvedPlan] = resolved

  def prepare(
      matcher: ManagedOutputPathMatcher,
      signature: Int,
      draft: => MenuEditDraft,
      explicitBase: () => MenuExportBaseState,
      implicitSources: ImplicitSources,
      floraCycles: Option[FloraCycleIndex],
      cachedPlan: Option[ResolvedPlan]
  ): Preparation =
    new Preparation(publish => deferred(matcher, signature, draft, explicitBase, implicitSources, floraCycles,
      (base, operations) => cachedPlan.filter(value => value.base == base && value.operations == operations).map(_.plan),
      (base, operations, plan) => publish(ResolvedPlan(base, operations, plan))), implicitSources)

  def emptyPreparation: Preparation =
    new Preparation(_ => ManagedOutputUiState.Empty, ImplicitSources(None, None, None, None))

  def deferred(
      matcher: ManagedOutputPathMatcher,
      signature: Int,
      draft: => MenuEditDraft,
      explicitBase: () => MenuExportBaseState,
      implicitSources: ImplicitSources,
      floraCycles: Option[FloraCycleIndex],
      cachedPlan: (MenuExportBaseState, Vector[ch.jevans.sc4menu.menu.MenuEditOperation]) => Option[MenuExportPlan],
      resolvedPlan: (MenuExportBaseState, Vector[ch.jevans.sc4menu.menu.MenuEditOperation], MenuExportPlan) => Unit = (_, _, _) => ()
  ): ManagedOutputUiState =
    lazy val capturedDraft = draft
    ManagedOutputUiState.deferred(matcher, signature) {
      val implicitEntries = implicitSources.entries
      val base = explicitBase()
      val merged = implicitEntries.fold(base)(base.withImplicitEntries)
      val operations = MenuExportDraftScope.entryOperations(capturedDraft)
      val plan = cachedPlan(merged, operations).getOrElse(MenuExportPlan.fromDraft(capturedDraft, merged))
      resolvedPlan(merged, operations, plan)
      MenuExportGeneratedTargetKey.forManagedOutputPlan(plan, floraCycles)
    }
