package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence, TgiOverrideChain}
import ch.jevans.sc4menu.model.{Hex, TgiKey}

import java.nio.file.Path

final case class PatchTargetReference(groupId: Int, instanceId: Int):
  def exemplarTgi: TgiKey = TgiKey(TgiKey.ExemplarType, groupId, instanceId)
  def display: String = s"${Hex.u32(groupId)}:${Hex.u32(instanceId)}"

object PatchTargetReference:
  def parse(groupId: String, instanceId: String): Option[PatchTargetReference] =
    for
      gid <- Hex.parseU32(groupId).toOption
      iid <- Hex.parseU32(instanceId).toOption
    yield PatchTargetReference(gid, iid)

final case class UnparseablePatchTarget(
    patchTgi: TgiKey,
    groupId: String,
    instanceId: String
)

enum PatchTargetInstallStatus:
  case Installed
  case NotInstalled

final case class ResolvedPatchTarget(
    patchTgi: TgiKey,
    assignment: PatchAssignment,
    target: PatchTargetReference,
    overrideChain: Option[TgiOverrideChain],
    patchFile: Option[Path] = None
):
  def targetTgi: TgiKey = target.exemplarTgi
  def effectiveOccurrence: Option[TgiOccurrence] = overrideChain.map(_.effective)
  def installStatus: PatchTargetInstallStatus =
    if overrideChain.nonEmpty then PatchTargetInstallStatus.Installed
    else PatchTargetInstallStatus.NotInstalled
  def isInstalled: Boolean = installStatus == PatchTargetInstallStatus.Installed
  def isNotInstalled: Boolean = installStatus == PatchTargetInstallStatus.NotInstalled
  def isOverwritten: Boolean = overrideChain.exists(_.overwriteCount > 0)

final case class PatchCleanupCandidate(target: ResolvedPatchTarget):
  def patchTgi: TgiKey = target.patchTgi
  def targetTgi: TgiKey = target.targetTgi
  def reason: String = "Target exemplar is not installed"

final case class PatchTargetResolution(
    targets: Vector[ResolvedPatchTarget],
    unparseableTargets: Vector[UnparseablePatchTarget]
):
  def installedCount: Int = targets.count(_.isInstalled)
  def notInstalledCount: Int = targets.count(_.isNotInstalled)
  def overwrittenTargetCount: Int = targets.count(_.isOverwritten)
  def cleanupCandidates: Vector[PatchCleanupCandidate] =
    targets.filter(_.isNotInstalled).map(PatchCleanupCandidate.apply)

  def byKind: Map[PatchedItemKind, Vector[ResolvedPatchTarget]] =
    targets.groupBy(_.assignment.itemKind)

object PatchTargetResolver:
  def resolveAssignments(assignments: Vector[MenuEntryAssignment], tgiIndex: TgiLookup): PatchTargetResolution =
    val targets = assignments.map { assignment =>
      ResolvedPatchTarget(
        patchTgi = assignment.patchTgi,
        assignment = PatchAssignment(
          parentId = assignment.parentId,
          itemKind = assignment.itemKind,
          buttonClass = assignment.buttonClass,
          sourcePropertyId = assignment.sourcePropertyId
        ),
        target = assignment.target,
        overrideChain = overrideChain(assignment.targetTgi, tgiIndex),
        patchFile = Some(assignment.patchFile)
      )
    }
    PatchTargetResolution(targets, Vector.empty)

  def resolve(patchCohorts: Vector[PatchCohortDefinition], tgiIndex: TgiLookup): PatchTargetResolution =
    val resolved = Vector.newBuilder[ResolvedPatchTarget]
    val unparseable = Vector.newBuilder[UnparseablePatchTarget]

    patchCohorts.foreach { cohort =>
      cohort.targetPairs.foreach { case (rawGroupId, rawInstanceId) =>
        parseTarget(rawGroupId, rawInstanceId) match {
          case Some(target) =>
            val chain = overrideChain(target.exemplarTgi, tgiIndex)
            cohort.assignments.foreach { assignment =>
              resolved += ResolvedPatchTarget(
                patchTgi = cohort.entryTgi,
                assignment = assignment,
                target = target,
                overrideChain = chain
              )
            }
          case None =>
            unparseable += UnparseablePatchTarget(cohort.entryTgi, rawGroupId, rawInstanceId)
        }
      }
    }

    PatchTargetResolution(resolved.result(), unparseable.result())

  private def parseTarget(groupId: String, instanceId: String): Option[PatchTargetReference] =
    PatchTargetReference.parse(groupId, instanceId)

  private def overrideChain(tgi: TgiKey, index: TgiLookup): Option[TgiOverrideChain] =
    index.occurrences(tgi) match
      case Vector()    => None
      case occurrences => Some(TgiOverrideChain(tgi, occurrences))
