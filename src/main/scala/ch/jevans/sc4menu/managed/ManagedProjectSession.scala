package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{
  GeneratedEntryAlias,
  GeneratedMenuButton,
  LocatedSubmenuButton,
  MenuAssignmentIndex,
  MenuButtonRef,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportBaseState,
  MenuTopology
}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceTarget}

import java.nio.file.Path
import java.time.{Clock, Instant}
import java.util.UUID
import scala.util.control.NonFatal

final class ManagedProjectSession(
    outputFolder: () => Path,
    val sessionId: String = ManagedProjectSession.newSessionId(),
    clock: Clock = Clock.systemUTC(),
    private val store: (ManagedMenuProject, Path, ManagedProjectReplacementAuthority) => Either[String, Unit] = ManagedProjectStore.saveIfCurrent
):
  private val state = ManagedProjectSessionState(sessionId)
  private def loaded: Option[ManagedProjectLoad] = state.snapshot.loaded
  private def activeDraftSessionId: String = state.snapshot.draftSessionId

  def current: Option[ManagedProjectLoad] = loaded

  /** Exact state publication token; changes on set, clear and accepted save, including ABA. */
  private[sc4menu] def editIdentity: AnyRef = state.snapshot.identity

  def set(load: ManagedProjectLoad): Unit =
    state.set(Some(load))

  def clear(): Unit =
    state.set(None)

  def initialDraft(
      base: MenuAssignmentIndex,
      topology: Option[MenuTopology] = None,
      extraButtons: Vector[LocatedSubmenuButton] = Vector.empty,
      entryBaseState: Option[MenuExportBaseState] = None
  ): MenuEditDraft =
    loaded match
      case Some(load) if load.diagnostics.isEmpty && load.project.changes.nonEmpty =>
        val managedDraft = ManagedPendingDraftProjection.pendingDraft(load.project, base, topology, extraButtons, entryBaseState)
        if managedDraft.isDirty && hasPendingDraftWork(managedDraft, topology, extraButtons, entryBaseState) then managedDraft
        else MenuEditDraft(base)
      case _ =>
        MenuEditDraft(base)

  def previewDraft(
      base: MenuAssignmentIndex,
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = false
  ): MenuEditDraft =
    capturePreviewDraft(base, currentDraft, replaceCurrentSession)()

  /** Capture immutable projection inputs now; callers may compute off the EDT without live session reads. */
  private[sc4menu] def capturePreviewDraft(base: MenuAssignmentIndex, currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean): () => MenuEditDraft =
    val captured = state.snapshot
    val timestamp = Option.when(replaceCurrentSession && captured.loaded.exists(load =>
      load.diagnostics.isEmpty && (load.project.changes.nonEmpty || load.project.draftOverlay.nonEmpty)))(now())
    () => captured.loaded match
      case Some(load) if load.diagnostics.isEmpty && (load.project.changes.nonEmpty || load.project.draftOverlay.nonEmpty) =>
        if replaceCurrentSession then
          ManagedMenuProject.replaceSessionDraft(load.project.projectId, Some(load.project), currentDraft,
            captured.draftSessionId, timestamp.get).toReversibleDraft(base)
        else load.project.toReversibleDraft(base)
      case _ => currentDraft

  def previewChangeCount(currentDraft: MenuEditDraft, replaceCurrentSession: Boolean = false): Int =
    val project = previewProject(currentDraft, replaceCurrentSession)
    project.draftOverlay match
      case Some(overlay) => (overlay.baselineChanges ++ overlay.changes).count(_.enabled)
      case None          => project.changes.count(_.enabled)

  def previewProject(currentDraft: MenuEditDraft, replaceCurrentSession: Boolean = false): ManagedMenuProject =
    projectForPreviewState(currentDraft, replaceCurrentSession)

  def loadedStatusText(baseText: String, draft: MenuEditDraft): String =
    loaded match
      case Some(load) if load.diagnostics.nonEmpty =>
        s"$baseText; managed project needs attention"
      case Some(load) if load.existed =>
        val pendingTargets = ManagedPendingDraftProjection.pendingTargetCount(draft)
        if pendingTargets > 0 then s"$baseText; managed project has $pendingTargets pending target${if pendingTargets == 1 then "" else "s"}"
        else s"$baseText; ${load.project.changes.size} managed change${if load.project.changes.size == 1 then "" else "s"} tracked"
      case _ =>
        baseText

  def hasPendingDraftWork(
      draft: MenuEditDraft,
      topology: Option[MenuTopology],
      extraButtons: Vector[LocatedSubmenuButton],
      entryBaseState: Option[MenuExportBaseState] = None
  ): Boolean =
    ManagedPendingDraftProjection.hasPendingDraftWork(draft, topology, extraButtons, entryBaseState)

  /** Source lifetime only: ordinary draft saves do not invalidate output indexing. */
  private[sc4menu] def captureWorkspaceCurrentness(): () => Boolean =
    val captured = captureSaveContext()
    val lifetime = captured.snapshot.lifetime
    val sessionId = captured.draftSessionId
    val root = captured.outputRoot
    () =>
      val current = captureSaveContext()
      (current.snapshot.lifetime eq lifetime) && current.draftSessionId == sessionId && current.outputRoot == root

  private[sc4menu] def captureMigrationAuthority(): ManagedMigrationAuthority =
    val context = captureSaveContext()
    val project = context.existingProject.getOrElse(ManagedMenuProject.empty(context.projectId))
    new ManagedMigrationAuthority(this, context.snapshot.lifetime, context.draftSessionId, context.projectId,
      context.snapshot.loaded.map(_.path.toAbsolutePath.normalize()).getOrElse(context.path), context.outputRoot,
      ManagedMigrationAuthority.declarations(project))

  private[sc4menu] def isMigrationAuthorityCurrent(request: ManagedMigrationAuthority): Boolean =
    val current = captureSaveContext()
    val project = current.existingProject.getOrElse(ManagedMenuProject.empty(current.projectId))
    (request.owner eq this) && (request.lifetime eq current.snapshot.lifetime) &&
      request.sessionId == current.draftSessionId && request.root == current.outputRoot && request.projectId == current.projectId &&
      request.projectFile == current.snapshot.loaded.map(_.path.toAbsolutePath.normalize()).getOrElse(current.path) &&
      request.declarations == ManagedMigrationAuthority.declarations(project)

  private[sc4menu] def captureExportSaveRequest(draft: MenuEditDraft, replaceCurrentSession: Boolean,
      preserveDraftOverlay: Boolean): ManagedExportSaveRequest =
    ManagedExportSaveRequest(this, captureSaveContext(), draft, replaceCurrentSession, preserveDraftOverlay)

  private[sc4menu] def saveCapturedAfterExport(request: ManagedExportSaveRequest, output: Path,
      reviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty,
      acknowledgedLoad: Option[ManagedProjectLoad] = None,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): Either[String, ManagedProjectLoad] =
    saveCapturedAfterExportOutcome(request, output, reviewedLocations, acknowledgedLoad, isIntentCurrent, publishIfCurrent).toEither

  private[sc4menu] def saveCapturedAfterExportOutcome(request: ManagedExportSaveRequest, output: Path,
      reviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty,
      acknowledgedLoad: Option[ManagedProjectLoad] = None,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action(),
      onPersisted: () => Unit = () => ()): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    val original = request.context
    val successor = current.snapshot.draftPublication.exists { publication =>
      (publication.predecessor eq original.snapshot.identity) && sameDraftIntent(publication.draft, request.draft) &&
        acknowledgedLoad.exists(load => current.snapshot.loaded.exists(_ eq load) && load.path.toAbsolutePath.normalize() == original.path)
    }
    if !(request.owner eq this) || current.outputRoot != original.outputRoot ||
        current.draftSessionId != original.draftSessionId ||
        (!(current.snapshot eq original.snapshot) && !successor) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Managed export registration was rejected because its captured session, output folder or intent changed.")
    else
      saveAfterExportInContext(output, request.draft, request.replaceCurrentSession, reviewedLocations,
        request.preserveDraftOverlay, current, isIntentCurrent, publishIfCurrent, onPersisted)

  private[sc4menu] def canRestoreCapturedExportReviews(request: ManagedExportSaveRequest): Boolean =
    val current = captureSaveContext()
    (request.owner eq this) && (current.snapshot.lifetime eq request.context.snapshot.lifetime) &&
      current.draftSessionId == request.context.draftSessionId && current.outputRoot == request.context.outputRoot &&
      current.snapshot.loaded.forall(_.path.toAbsolutePath.normalize() == request.context.path)

  private[sc4menu] def isCurrentLoad(load: ManagedProjectLoad): Boolean = loaded.exists(_ eq load)

  private def sameDraftIntent(left: MenuEditDraft, right: MenuEditDraft): Boolean =
    (left eq right) || ((left.base eq right.base) && left.operations == right.operations)

  def saveAfterExport(
      output: Path,
      draft: MenuEditDraft,
      replaceCurrentSession: Boolean = true,
      reviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty,
      preserveDraftOverlay: Boolean = false
  ): Either[String, ManagedProjectLoad] =
    saveAfterExportInContext(output, draft, replaceCurrentSession, reviewedLocations, preserveDraftOverlay,
      captureSaveContext(), () => true, action => action()).toEither

  private def saveAfterExportInContext(output: Path, draft: MenuEditDraft, replaceCurrentSession: Boolean,
      reviewedLocations: Vector[(String, MenuEntryRef)], preserveDraftOverlay: Boolean,
      context: ManagedProjectSaveContext, isIntentCurrent: () => Boolean,
      publishIfCurrent: (() => Boolean) => Boolean, onPersisted: () => Unit = () => ()): ManagedProjectSaveOutcome =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val project =
      if replaceCurrentSession then
        ManagedMenuProject
          .replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp)
          .withDefaultExportSet(outputFileName = output.getFileName.toString)
      else
        existingProject
          .getOrElse(ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp))
          .withDefaultExportSet(outputFileName = output.getFileName.toString)
    val persistedProject = if preserveDraftOverlay then project else project.commitDraftOverlay
    persistProjectOutcome(
      persistedProject.withLocationReviews(reviewedLocations, draftSessionId, timestamp),
      context, rotateDraftSession = true, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent, onPersisted = onPersisted
    )

  def saveDraft(draft: MenuEditDraft): Either[String, ManagedProjectLoad] =
    saveDraft(draft, Vector.empty)

  def saveDraft(
      draft: MenuEditDraft,
      reviewedLocations: Vector[(String, MenuEntryRef)]
  ): Either[String, ManagedProjectLoad] =
    saveDraftOutcome(draft, reviewedLocations).toEither

  def saveDraftOutcome(
      draft: MenuEditDraft,
      reviewedLocations: Vector[(String, MenuEntryRef)] = Vector.empty
  ): ManagedProjectSaveOutcome =
    saveDraftInContext(draft, reviewedLocations, captureSaveContext())

  /** Captured before scheduling; ordinary saves may advance the same workspace lifetime. */
  private[sc4menu] def prepareDraftSave(draft: MenuEditDraft): Vector[(String, MenuEntryRef)] => ManagedProjectSaveOutcome =
    val request = captureDraftSaveRequest(draft)
    reviews => saveCapturedDraftOutcome(request, reviews)

  private[sc4menu] def captureDraftSaveRequest(draft: MenuEditDraft): ManagedDraftSaveRequest =
    val captured = captureSaveContext()
    ManagedDraftSaveRequest(this, captured.snapshot.lifetime, captured.draftSessionId, captured.outputRoot, draft)

  private[sc4menu] def isDraftSaveOriginCurrent(request: ManagedDraftSaveRequest): Boolean =
    matchesDraftSaveOrigin(request, captureSaveContext())

  private def matchesDraftSaveOrigin(request: ManagedDraftSaveRequest, current: ManagedProjectSaveContext): Boolean =
    (request.owner eq this) && (current.snapshot.lifetime eq request.lifetime) &&
      current.draftSessionId == request.sessionId && current.outputRoot == request.root

  private[sc4menu] def saveCapturedDraftOutcome(request: ManagedDraftSaveRequest,
      reviews: Vector[(String, MenuEntryRef)], isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action(),
      onPersisted: () => Unit = () => ()): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    if !matchesDraftSaveOrigin(request, current) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Managed autosave was rejected because its scheduled workspace, session or output folder changed.")
    else saveDraftInContext(request.draft, reviews, current, isIntentCurrent, publishIfCurrent, onPersisted)

  private def saveDraftInContext(draft: MenuEditDraft, reviewedLocations: Vector[(String, MenuEntryRef)],
      context: ManagedProjectSaveContext, isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action(),
      onPersisted: () => Unit = () => ()): ManagedProjectSaveOutcome =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val project =
      ManagedMenuProject
        .replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp)
        .withLocationReviews(reviewedLocations, draftSessionId, timestamp)
    persistProjectOutcome(project, context, draftPublication = Some(draft), isIntentCurrent = isIntentCurrent,
      publishIfCurrent = publishIfCurrent, onPersisted = onPersisted)

  def saveDisplayResourceEdit(
      target: DisplayResourceTarget,
      binding: DisplayResourceBinding,
      edits: Vector[DisplayResourceEdit],
      currentDraft: Option[MenuEditDraft] = None,
      replaceCurrentSession: Boolean = false
  ): Either[String, ManagedProjectLoad] =
    saveDisplayResourceEditInContext(target, binding, edits, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureDisplayResourceSaveRequest(target: DisplayResourceTarget,
      binding: DisplayResourceBinding, edits: Vector[DisplayResourceEdit], draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedDisplayResourceSaveRequest =
    new ManagedDisplayResourceSaveRequest(this, captureSaveContext(), target, binding, edits, draft, replaceCurrentSession)

  private def matchesDisplayResourceSave(request: ManagedDisplayResourceSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isDisplayResourceSaveOriginCurrent(request: ManagedDisplayResourceSaveRequest): Boolean =
    matchesDisplayResourceSave(request, captureSaveContext(), requireOrigin = true)

  private[sc4menu] def isDisplayResourceSavePublicationCurrent(request: ManagedDisplayResourceSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesDisplayResourceSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedDisplayResourceOutcome(request: ManagedDisplayResourceSaveRequest,
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    if !matchesDisplayResourceSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Display resource save was rejected because its captured project, workspace or intent changed.")
    else saveDisplayResourceEditInContext(request.target, request.binding, request.edits, Some(request.draft),
      request.replaceCurrentSession, current, isIntentCurrent, publishIfCurrent)

  private def saveDisplayResourceEditInContext(target: DisplayResourceTarget, binding: DisplayResourceBinding,
      edits: Vector[DisplayResourceEdit], currentDraft: Option[MenuEditDraft], replaceCurrentSession: Boolean,
      context: ManagedProjectSaveContext, isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedProjectSaveOutcome =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val base =
      currentDraft match
        case Some(draft) if replaceCurrentSession =>
          ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp)
        case _ =>
          existingProject.getOrElse(ManagedMenuProject.empty(projectId))
    val project = base.withDisplayResourceEdit(target, binding, edits, draftSessionId, timestamp)
    persistProjectOutcome(project, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent)

  def saveGeneratedButton(
      button: GeneratedMenuButton,
      currentDraft: Option[MenuEditDraft] = None,
      replaceCurrentSession: Boolean = false
  ): Either[String, ManagedProjectLoad] =
    saveGeneratedButtonInContext(button, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureGeneratedButtonSaveRequest(button: GeneratedMenuButton, draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedGeneratedButtonSaveRequest =
    new ManagedGeneratedButtonSaveRequest(this, captureSaveContext(), button, draft, replaceCurrentSession)

  private[sc4menu] def isGeneratedButtonSaveOriginCurrent(request: ManagedGeneratedButtonSaveRequest): Boolean =
    matchesGeneratedButtonSaveOrigin(request, captureSaveContext())

  /** Publication owns a new project origin, but must retain the request's workspace lifetime. */
  private[sc4menu] def isGeneratedButtonSavePublicationCurrent(request: ManagedGeneratedButtonSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId && current.snapshot.loaded.exists(_ eq load)

  private def matchesGeneratedButtonSaveOrigin(request: ManagedGeneratedButtonSaveRequest,
      current: ManagedProjectSaveContext): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId && (current.snapshot.projectOrigin eq original.snapshot.projectOrigin)

  private[sc4menu] def saveCapturedGeneratedButtonOutcome(request: ManagedGeneratedButtonSaveRequest,
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    if !matchesGeneratedButtonSaveOrigin(request, current) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Generated button save was rejected because its captured project, workspace or intent changed.")
    else saveGeneratedButtonInContext(request.button, Some(request.draft), request.replaceCurrentSession, current,
      isIntentCurrent, publishIfCurrent)

  private def saveGeneratedButtonInContext(button: GeneratedMenuButton, currentDraft: Option[MenuEditDraft],
      replaceCurrentSession: Boolean, context: ManagedProjectSaveContext,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedProjectSaveOutcome =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val base =
      currentDraft match
        case Some(draft) if replaceCurrentSession =>
          ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp)
        case _ =>
          existingProject.getOrElse(ManagedMenuProject.empty(projectId))
    val project = base.withGeneratedButton(button, draftSessionId, timestamp)
    persistProjectOutcome(project, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent)

  def saveGeneratedEntryAlias(
      alias: GeneratedEntryAlias,
      currentDraft: Option[MenuEditDraft] = None,
      replaceCurrentSession: Boolean = false
  ): Either[String, ManagedProjectLoad] =
    saveGeneratedEntryAliasInContext(alias, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureGeneratedEntryAliasSaveRequest(alias: GeneratedEntryAlias, draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedGeneratedEntryAliasSaveRequest =
    new ManagedGeneratedEntryAliasSaveRequest(this, captureSaveContext(), alias, draft, replaceCurrentSession)

  private def matchesGeneratedEntryAliasSave(request: ManagedGeneratedEntryAliasSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isGeneratedEntryAliasSaveOriginCurrent(request: ManagedGeneratedEntryAliasSaveRequest): Boolean =
    matchesGeneratedEntryAliasSave(request, captureSaveContext(), requireOrigin = true)

  private[sc4menu] def isGeneratedEntryAliasSavePublicationCurrent(request: ManagedGeneratedEntryAliasSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesGeneratedEntryAliasSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedGeneratedEntryAliasOutcome(request: ManagedGeneratedEntryAliasSaveRequest,
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    if !matchesGeneratedEntryAliasSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Generated entry alias origin or intent changed before save.")
    else saveGeneratedEntryAliasInContext(request.alias, Some(request.draft), request.replaceCurrentSession, current,
      isIntentCurrent, publishIfCurrent)

  private def saveGeneratedEntryAliasInContext(alias: GeneratedEntryAlias, currentDraft: Option[MenuEditDraft],
      replaceCurrentSession: Boolean, context: ManagedProjectSaveContext,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedProjectSaveOutcome =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val base =
      currentDraft match
        case Some(draft) if replaceCurrentSession =>
          ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, timestamp)
        case _ =>
          existingProject.getOrElse(ManagedMenuProject.empty(projectId))
    val project = base.withGeneratedEntryAlias(alias, draftSessionId, timestamp)
    persistProjectOutcome(project, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent)

  def replaceCopyChangesWithGeneratedEntryAliases(
      removal: ManagedChangeRemoval,
      aliases: Vector[GeneratedEntryAlias],
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = true
  ): Either[String, ManagedChangeRemovalResult] =
    replaceCopyChangesWithGeneratedEntryAliases(Vector(removal), aliases, currentDraft, replaceCurrentSession)

  def replaceCopyChangesWithGeneratedEntryAliases(
      removals: Vector[ManagedChangeRemoval],
      aliases: Vector[GeneratedEntryAlias],
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean
  ): Either[String, ManagedChangeRemovalResult] =
    replaceCopyChangesWithAliasesInContext(removals, aliases, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureAliasConversionSaveRequest(draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedAliasConversionSaveRequest =
    new ManagedAliasConversionSaveRequest(this, captureSaveContext(), draft, replaceCurrentSession)

  private def matchesAliasConversionSave(request: ManagedAliasConversionSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isAliasConversionSaveOriginCurrent(request: ManagedAliasConversionSaveRequest): Boolean =
    matchesAliasConversionSave(request, captureSaveContext(), requireOrigin = true)

  private[sc4menu] def isAliasConversionSavePublicationCurrent(request: ManagedAliasConversionSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesAliasConversionSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedAliasConversionOutcome(request: ManagedAliasConversionSaveRequest,
      removals: Vector[ManagedChangeRemoval], aliases: Vector[GeneratedEntryAlias],
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedAliasConversionSaveOutcome =
    val current = captureSaveContext()
    if !matchesAliasConversionSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedAliasConversionSaveOutcome.Rejected("Alias conversion origin or intent changed before save.")
    else replaceCopyChangesWithAliasesInContext(removals, aliases, request.draft, request.replaceCurrentSession,
      current, isIntentCurrent, publishIfCurrent)

  private def replaceCopyChangesWithAliasesInContext(removals: Vector[ManagedChangeRemoval], aliases: Vector[GeneratedEntryAlias],
      currentDraft: MenuEditDraft, replaceCurrentSession: Boolean, context: ManagedProjectSaveContext,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedAliasConversionSaveOutcome =
    val project = projectForCurrentState(currentDraft, replaceCurrentSession, context)
    val timestamp = now()
    val draftSessionId = context.draftSessionId
    val removalResult =
      removals.foldLeft(ManagedChangeRemovalResult(project, Vector.empty, Vector.empty, directMatches = 0)) { (current, removal) =>
        val next = current.project.removeChanges(removal, timestamp)
        ManagedChangeRemovalResult(
          project = next.project,
          removedChanges = current.removedChanges ++ next.removedChanges,
          updatedChanges = current.updatedChanges ++ next.updatedChanges,
          directMatches = current.directMatches + next.directMatches
        )
      }
    val nextProject = removalResult.project.withGeneratedEntryAliases(aliases, draftSessionId, timestamp)
    if removalResult.affectedChanges == 0 && aliases.isEmpty then ManagedAliasConversionSaveOutcome.Unchanged(removalResult)
    else
      ManagedAliasConversionSaveOutcome.Saved(
        persistProjectOutcome(nextProject, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent),
        removalResult.copy(project = nextProject, previousProject = Some(project)))

  def saveLocationReviews(parentEntries: Vector[(String, MenuEntryRef)]): Either[String, ManagedProjectLoad] =
    saveLocationReviewsWithHistory(parentEntries).map(_.load)

  def removeLocationReviews(parentEntries: Vector[(String, MenuEntryRef)]): Either[String, ManagedProjectLoad] =
    removeLocationReviewsWithHistory(parentEntries).map(_.load)

  def saveLocationReviewsWithHistory(parentEntries: Vector[(String, MenuEntryRef)]): Either[String, ManagedLocationReviewSaveResult] =
    val result = saveLocationReviewsInContext(ManagedLocationReviewIntent.Mark, parentEntries, captureSaveContext())
    result.persistence.toEither.map(load => ManagedLocationReviewSaveResult(load, result.previousProject))

  def removeLocationReviewsWithHistory(parentEntries: Vector[(String, MenuEntryRef)]): Either[String, ManagedLocationReviewSaveResult] =
    val result = saveLocationReviewsInContext(ManagedLocationReviewIntent.Clear, parentEntries, captureSaveContext())
    result.persistence.toEither.map(load => ManagedLocationReviewSaveResult(load, result.previousProject))

  private[sc4menu] def captureLocationReviewSaveRequest(intent: ManagedLocationReviewIntent,
      targets: Vector[(String, MenuEntryRef)]): ManagedLocationReviewSaveRequest =
    new ManagedLocationReviewSaveRequest(this, captureSaveContext(), intent, targets)

  private[sc4menu] def isLocationReviewSaveOriginCurrent(request: ManagedLocationReviewSaveRequest): Boolean =
    matchesLocationReviewSave(request, captureSaveContext(), requireOrigin = true)

  private def matchesLocationReviewSave(request: ManagedLocationReviewSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isLocationReviewSavePublicationCurrent(request: ManagedLocationReviewSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesLocationReviewSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedLocationReviewOutcome(request: ManagedLocationReviewSaveRequest,
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedLocationReviewSaveOutcome =
    val current = captureSaveContext()
    if !matchesLocationReviewSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedLocationReviewSaveOutcome(ManagedProjectSaveOutcome.Rejected("Location review origin or intent changed before save."), None)
    else saveLocationReviewsInContext(request.intent, request.targets, current, isIntentCurrent, publishIfCurrent)

  private def saveLocationReviewsInContext(intent: ManagedLocationReviewIntent, targets: Vector[(String, MenuEntryRef)],
      context: ManagedProjectSaveContext, isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedLocationReviewSaveOutcome =
    val base = context.existingProject.getOrElse(ManagedMenuProject.empty(context.projectId))
    val nextProject = intent match
      case ManagedLocationReviewIntent.Mark => base.withLocationReviews(targets, context.draftSessionId, now())
      case ManagedLocationReviewIntent.Clear => base.withoutLocationReviews(targets)
    ManagedLocationReviewSaveOutcome(
      persistProjectOutcome(nextProject, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent),
      previousProject(base, nextProject))

  private def previousProject(base: ManagedMenuProject, nextProject: ManagedMenuProject): Option[ManagedMenuProject] =
    Option.when(base != nextProject)(base)

  def previewRemoveChanges(
      removal: ManagedChangeRemoval,
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = true
  ): ManagedChangeRemovalPreview =
    projectForCurrentState(currentDraft, replaceCurrentSession).previewRemoval(removal)

  def removeChanges(
      removal: ManagedChangeRemoval,
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = true
  ): Either[String, ManagedChangeRemovalResult] =
    removeChangesInContext(removal, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureChangeRemovalSaveRequest(removal: ManagedChangeRemoval, draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedChangeRemovalSaveRequest =
    new ManagedChangeRemovalSaveRequest(this, captureSaveContext(), removal, draft, replaceCurrentSession)

  private def matchesChangeRemovalSave(request: ManagedChangeRemovalSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isChangeRemovalSaveOriginCurrent(request: ManagedChangeRemovalSaveRequest): Boolean =
    matchesChangeRemovalSave(request, captureSaveContext(), requireOrigin = true)

  private[sc4menu] def isChangeRemovalSavePublicationCurrent(request: ManagedChangeRemovalSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesChangeRemovalSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedChangeRemovalOutcome(request: ManagedChangeRemovalSaveRequest,
      isIntentCurrent: () => Boolean, publishIfCurrent: (() => Boolean) => Boolean): ManagedChangeRemovalSaveOutcome =
    val current = captureSaveContext()
    if !matchesChangeRemovalSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedChangeRemovalSaveOutcome.Rejected("Managed removal was rejected because its captured project, workspace or intent changed.")
    else removeChangesInContext(request.removal, request.draft, request.replaceCurrentSession, current,
      isIntentCurrent, publishIfCurrent)

  private def removeChangesInContext(removal: ManagedChangeRemoval, draft: MenuEditDraft,
      replaceCurrentSession: Boolean, context: ManagedProjectSaveContext,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedChangeRemovalSaveOutcome =
    val project = projectForCurrentState(draft, replaceCurrentSession, context)
    val result = project.removeChanges(removal, now())
    if result.affectedChanges == 0 then ManagedChangeRemovalSaveOutcome.Unchanged(result)
    else ManagedChangeRemovalSaveOutcome.Saved(
      persistProjectOutcome(result.project, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent),
      result.copy(previousProject = Some(project)))

  def previewRemoveCreatedButton(
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = true
  ): ManagedButtonRemovalResult =
    projectForCurrentState(currentDraft, replaceCurrentSession).previewRemoveCreatedButton(button, disposition)

  def removeCreatedButton(
      button: MenuButtonRef,
      disposition: ManagedButtonRemovalDisposition,
      currentDraft: MenuEditDraft,
      replaceCurrentSession: Boolean = true
  ): Either[String, ManagedButtonRemovalResult] =
    removeCreatedButtonInContext(button, disposition, currentDraft, replaceCurrentSession, captureSaveContext()).toEither

  private[sc4menu] def captureCreatedButtonRemovalSaveRequest(button: MenuButtonRef, draft: MenuEditDraft,
      replaceCurrentSession: Boolean): ManagedCreatedButtonRemovalSaveRequest =
    new ManagedCreatedButtonRemovalSaveRequest(this, captureSaveContext(), button, draft, replaceCurrentSession)

  private def matchesCreatedButtonRemovalSave(request: ManagedCreatedButtonRemovalSaveRequest,
      current: ManagedProjectSaveContext, requireOrigin: Boolean): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId &&
      (!requireOrigin || (current.snapshot.projectOrigin eq original.snapshot.projectOrigin))

  private[sc4menu] def isCreatedButtonRemovalSaveOriginCurrent(request: ManagedCreatedButtonRemovalSaveRequest): Boolean =
    matchesCreatedButtonRemovalSave(request, captureSaveContext(), requireOrigin = true)

  private[sc4menu] def isCreatedButtonRemovalSavePublicationCurrent(request: ManagedCreatedButtonRemovalSaveRequest,
      load: ManagedProjectLoad): Boolean =
    val current = captureSaveContext()
    matchesCreatedButtonRemovalSave(request, current, requireOrigin = false) && current.snapshot.loaded.exists(_ eq load)

  private[sc4menu] def saveCapturedCreatedButtonRemovalOutcome(request: ManagedCreatedButtonRemovalSaveRequest,
      disposition: ManagedButtonRemovalDisposition, isIntentCurrent: () => Boolean,
      publishIfCurrent: (() => Boolean) => Boolean): ManagedCreatedButtonRemovalSaveOutcome =
    val current = captureSaveContext()
    if !matchesCreatedButtonRemovalSave(request, current, requireOrigin = true) || !isIntentCurrent() then
      ManagedCreatedButtonRemovalSaveOutcome.Rejected("Created button removal was rejected because its captured project, workspace or intent changed.")
    else removeCreatedButtonInContext(request.button, disposition, request.draft, request.replaceCurrentSession, current,
      isIntentCurrent, publishIfCurrent)

  private def removeCreatedButtonInContext(button: MenuButtonRef, disposition: ManagedButtonRemovalDisposition,
      draft: MenuEditDraft, replaceCurrentSession: Boolean, context: ManagedProjectSaveContext,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedCreatedButtonRemovalSaveOutcome =
    val project = projectForCurrentState(draft, replaceCurrentSession, context)
    val result = project.removeCreatedButton(button, disposition, now())
    if result.affectedChanges == 0 then ManagedCreatedButtonRemovalSaveOutcome.Unchanged(result)
    else ManagedCreatedButtonRemovalSaveOutcome.Saved(
      persistProjectOutcome(result.project, context, isIntentCurrent = isIntentCurrent, publishIfCurrent = publishIfCurrent),
      result.copy(previousProject = Some(project)))

  /** Capture before a dialog or queue. Only undo's preceding autosaves may advance the origin. */
  private[sc4menu] def captureProjectSaveRequest(project: ManagedMenuProject,
      allowDraftSuccessors: Boolean = false): ManagedProjectSaveRequest =
    new ManagedProjectSaveRequest(this, captureSaveContext(), project, allowDraftSuccessors)

  private[sc4menu] def isProjectSaveOriginCurrent(request: ManagedProjectSaveRequest): Boolean =
    matchesProjectSaveOrigin(request, captureSaveContext())

  private def matchesProjectSaveOrigin(request: ManagedProjectSaveRequest, current: ManagedProjectSaveContext): Boolean =
    val original = request.context
    (request.owner eq this) && (current.snapshot.lifetime eq original.snapshot.lifetime) &&
      current.draftSessionId == original.draftSessionId && current.outputRoot == original.outputRoot &&
      current.projectId == original.projectId && request.project.projectId == original.projectId &&
      ((current.snapshot eq original.snapshot) || (request.allowDraftSuccessors &&
        (current.snapshot.projectOrigin eq original.snapshot.projectOrigin)))

  private[sc4menu] def saveCapturedProjectOutcome(request: ManagedProjectSaveRequest,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action()): ManagedProjectSaveOutcome =
    val current = captureSaveContext()
    if !matchesProjectSaveOrigin(request, current) || !isIntentCurrent() then
      ManagedProjectSaveOutcome.Rejected("Managed project restore was rejected because its captured workspace, project or intent changed.")
    else persistProjectOutcome(request.project, current, isIntentCurrent = isIntentCurrent,
      publishIfCurrent = publishIfCurrent)

  def saveProject(project: ManagedMenuProject): Either[String, ManagedProjectLoad] =
    persistProject(project, captureSaveContext())

  private def persistProject(
      project: ManagedMenuProject,
      context: ManagedProjectSaveContext,
      rotateDraftSession: Boolean = false
  ): Either[String, ManagedProjectLoad] =
    persistProjectOutcome(project, context, rotateDraftSession).toEither

  private def persistProjectOutcome(
      project: ManagedMenuProject,
      context: ManagedProjectSaveContext,
      rotateDraftSession: Boolean = false,
      draftPublication: Option[MenuEditDraft] = None,
      isIntentCurrent: () => Boolean = () => true,
      publishIfCurrent: (() => Boolean) => Boolean = action => action(),
      onPersisted: () => Unit = () => ()
  ): ManagedProjectSaveOutcome =
    val expected = context.snapshot
    val path = context.path
    if !isSaveContextCurrent(context) || !isIntentCurrent() then
      return ManagedProjectSaveOutcome.Rejected(s"Managed project save to $path was rejected because its session, output folder or intent changed during construction.")
    expected.loaded.flatMap(load => Option.when(load.diagnostics.nonEmpty)(load)) match
      case Some(load) =>
        ManagedProjectSaveOutcome.Failed(
          s"Managed project file ${load.path} has load diagnostics and was not overwritten. " +
            "Preserve or repair that file before saving new managed changes."
        )
      case None =>
        val authority = new ManagedProjectReplacementAuthority(
          () => outputFolder().toAbsolutePath.normalize() == context.outputRoot,
          replace => state.replaceIfCurrent(expected)(replace))
        store(project, path, authority) match
          case Left(message) =>
            if isSaveContextCurrent(context) && isIntentCurrent() then ManagedProjectSaveOutcome.Failed(message)
            else ManagedProjectSaveOutcome.Rejected(s"$message; session or save intent changed and the obsolete attempt was not retried.")
          case Right(_) =>
            val next = ManagedProjectLoad(project, path, existed = true, Vector.empty)
            val nextDraftSessionId = Option.when(rotateDraftSession)(ManagedProjectSession.newSessionId())
            try
              // Release undurable ownership before publication can wait on the UI thread.
              onPersisted()
              if publishIfCurrent(() => isSaveContextCurrent(context) && isIntentCurrent() && state.publish(expected, next, nextDraftSessionId, draftPublication)) then ManagedProjectSaveOutcome.Published(next)
              else ManagedProjectSaveOutcome.Unpublished(next)
            catch
              case error: InterruptedException =>
                Thread.currentThread().interrupt()
                ManagedProjectSaveOutcome.PublicationFailed(next, error)
              case NonFatal(error) => ManagedProjectSaveOutcome.PublicationFailed(next, error)

  private def captureSaveContext(): ManagedProjectSaveContext =
    ManagedProjectSaveContext(state.snapshot, outputFolder().toAbsolutePath.normalize())

  private def isSaveContextCurrent(context: ManagedProjectSaveContext): Boolean =
    state.isCurrent(context.snapshot) && outputFolder().toAbsolutePath.normalize() == context.outputRoot

  private def projectForCurrentState(
      draft: MenuEditDraft,
      replaceCurrentSession: Boolean,
      context: ManagedProjectSaveContext = captureSaveContext()
  ): ManagedMenuProject =
    val existingProject = context.existingProject
    val projectId = context.projectId
    val draftSessionId = context.draftSessionId
    if replaceCurrentSession then ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, now())
    else existingProject.getOrElse(ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, now()))

  private def projectForPreviewState(draft: MenuEditDraft, replaceCurrentSession: Boolean): ManagedMenuProject =
    val existingProject = loaded.map(_.project)
    val outputRoot = outputFolder()
    val projectId = existingProject.map(_.projectId).getOrElse(ManagedProjectStore.projectIdFor(outputRoot))
    val draftSessionId = activeDraftSessionId
    if replaceCurrentSession then ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, now())
    else
      loaded match
        case Some(load) if load.diagnostics.isEmpty && load.project.changes.nonEmpty =>
          load.project
        case _ =>
          ManagedMenuProject.replaceSessionDraft(projectId, existingProject, draft, draftSessionId, now())

  private def now(): Instant =
    clock.instant()

object ManagedProjectSession:
  def newSessionId(): String =
    s"session-${UUID.randomUUID()}"
