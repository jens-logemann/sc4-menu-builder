package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot, TgiLookup}
import ch.jevans.sc4menu.model.{ExemplarTypes, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.Path
import scala.collection.mutable

final case class FloraCycle(primary: TgiKey, members: Vector[TgiKey]):
  require(members.nonEmpty, "flora cycle members must not be empty")

  def contains(tgi: TgiKey): Boolean =
    members.contains(tgi)

  def relatedTo(tgi: TgiKey): Vector[TgiKey] =
    members.filterNot(_ == tgi)

final case class FloraCycleIndex(
    cyclesByPrimary: Map[TgiKey, FloraCycle],
    primaryByMember: Map[TgiKey, TgiKey]
):
  def size: Int = cyclesByPrimary.size

  def cycleFor(tgi: TgiKey): Option[FloraCycle] =
    primaryByMember.get(tgi).flatMap(cyclesByPrimary.get)

  def primaryFor(tgi: TgiKey): Option[TgiKey] =
    primaryByMember.get(tgi)

object FloraCycleIndex:
  val Empty: FloraCycleIndex = FloraCycleIndex(Map.empty, Map.empty)

  val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.ExemplarType,
      Sc4SubmenuProperties.ExemplarId,
      Sc4SubmenuProperties.ExemplarName,
      Sc4SubmenuProperties.ItemIcon,
      Sc4SubmenuProperties.ItemButtonId,
      Sc4SubmenuProperties.UserVisibleNameKey,
      Sc4SubmenuProperties.ItemDescriptionKey,
      Sc4SubmenuProperties.FloraClusterType
    )

  def fromSnapshots(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): FloraCycleIndex =
    val nodes = floraNodes(packageSnapshots, tgiIndex)
    val nodesByIid =
      nodes
        .flatMap(node => node.references.map(reference => reference.iid -> reference))
        .groupMap(_._1)(_._2)
    val claimedMembers = mutable.Set.empty[TgiKey]
    val cycles = Vector.newBuilder[FloraCycle]

    nodes
      .filter(_.isMenuVisible)
      .sortBy(node => (PluginLoadOrder.sortKey(node.relativePath), node.snapshot.entryOrdinal, node.tgi.display))
      .foreach { root =>
        val members = followCycle(root, nodesByIid)
        if members.size > 1 && !members.exists(member => claimedMembers.contains(member.tgi)) then
          val cycle = FloraCycle(root.tgi, members.map(_.tgi).distinct)
          cycles += cycle
          claimedMembers ++= cycle.members
      }

    fromCycles(cycles.result())

  def fromCycles(cycles: Vector[FloraCycle]): FloraCycleIndex =
    FloraCycleIndex(
      cyclesByPrimary = cycles.map(cycle => cycle.primary -> cycle).toMap,
      primaryByMember = cycles.flatMap(cycle => cycle.members.map(_ -> cycle.primary)).toMap
    )

  private def floraNodes(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])],
      tgiIndex: TgiLookup
  ): Vector[FloraNode] =
    packageSnapshots.flatMap { case (packageIndex, snapshots) =>
      snapshots
        .filter(snapshot => !snapshot.isCohort)
        .filter(snapshot => isFlora(snapshot))
        .filter(snapshot => isEffective(packageIndex, snapshot, tgiIndex))
        .map(snapshot => FloraNode(packageIndex, snapshot))
    }

  private def isFlora(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarType)
      .contains(ExemplarTypes.Flora)

  private def isEffective(
      packageIndex: DbpfPackageIndex,
      snapshot: ExemplarPropertySnapshot,
      tgiIndex: TgiLookup
  ): Boolean =
    tgiIndex.effectiveOccurrence(snapshot.entryTgi).exists(occurrence =>
      occurrence.file.path == packageIndex.file.path &&
        occurrence.entryOrdinal == snapshot.entryOrdinal
    )

  private def followCycle(root: FloraNode, nodesByIid: Map[Int, Vector[FloraReference]]): Vector[FloraNode] =
    val members = Vector.newBuilder[FloraNode]
    val seen = mutable.Set.empty[TgiKey]
    var current = Option(root)

    while current.nonEmpty do
      val node = current.get
      if seen.contains(node.tgi) then current = None
      else
        members += node
        seen += node.tgi
        current = node.nextIid.flatMap(resolveNext(node, nodesByIid, seen))

    members.result()

  private def resolveNext(
      node: FloraNode,
      nodesByIid: Map[Int, Vector[FloraReference]],
      seen: mutable.Set[TgiKey]
  )(iid: Int): Option[FloraNode] =
    val candidatesByPriority =
      nodesByIid
        .getOrElse(iid, Vector.empty)
        .filterNot(reference => seen.contains(reference.node.tgi))
        .groupBy(_.priority)

    FloraReferencePriority.values.iterator
      .map(priority => candidatesByPriority.getOrElse(priority, Vector.empty))
      .find(_.nonEmpty)
      .flatMap(resolveUniqueCandidate(node, _))

  private def resolveUniqueCandidate(node: FloraNode, candidates: Vector[FloraReference]): Option[FloraNode] =
    val sameFileCandidates = candidates.filter(reference => reference.node.sourcePath == node.sourcePath)
    sameFileCandidates match
      case Vector(candidate) => Some(candidate.node)
      case _                 => Option.when(candidates.size == 1)(candidates.head.node)

  private final case class FloraNode(packageIndex: DbpfPackageIndex, snapshot: ExemplarPropertySnapshot):
    def tgi: TgiKey = snapshot.entryTgi
    def sourcePath: Path = packageIndex.file.path
    def relativePath: Path = packageIndex.file.relativePath
    def references: Vector[FloraReference] =
      val resourceReference = Vector(FloraReference(tgi.iid, FloraReferencePriority.ResourceIid, this))
      val exemplarIdReferences =
        ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ExemplarId)
          .toVector
          .filter(iid => iid != 0 && iid != tgi.iid)
          .map(iid => FloraReference(iid, FloraReferencePriority.ExemplarIdAlias, this))
      resourceReference ++ exemplarIdReferences
    def nextIid: Option[Int] =
      ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.FloraClusterType)
        .filter(_ != 0)
    def isMenuVisible: Boolean =
      hasNonZero(Sc4SubmenuProperties.ItemIcon) || hasNonZero(Sc4SubmenuProperties.ItemButtonId)

    private def hasNonZero(propertyId: Int): Boolean =
      ExemplarProperties.firstU32(snapshot, propertyId).exists(_ != 0)

  private enum FloraReferencePriority:
    case ResourceIid
    case ExemplarIdAlias

  private final case class FloraReference(iid: Int, priority: FloraReferencePriority, node: FloraNode)
