package ch.jevans.sc4menu.cache

import ch.jevans.sc4menu.model.TgiKey

enum DisplaySnapshotRequest:
  case None
  case Targeted(targets: Set[TgiKey])
  case All

  def targetCount: Int =
    this match
      case DisplaySnapshotRequest.None              => 0
      case DisplaySnapshotRequest.Targeted(targets) => targets.size
      case DisplaySnapshotRequest.All               => Int.MaxValue

  def label: String =
    this match
      case DisplaySnapshotRequest.None       => "none"
      case DisplaySnapshotRequest.Targeted(_) => "targeted"
      case DisplaySnapshotRequest.All        => "all"

object DisplaySnapshotRequest:
  def targeted(targets: Set[TgiKey]): DisplaySnapshotRequest =
    if targets.isEmpty then DisplaySnapshotRequest.None
    else DisplaySnapshotRequest.Targeted(targets)

enum DisplaySnapshotCoverage:
  case None
  case Targeted(targets: Set[TgiKey])
  case All

  def satisfies(request: DisplaySnapshotRequest): Boolean =
    (this, request) match
      case (_, DisplaySnapshotRequest.None) => true
      case (DisplaySnapshotCoverage.All, _) => true
      case (DisplaySnapshotCoverage.Targeted(covered), DisplaySnapshotRequest.Targeted(requested)) =>
        requested.subsetOf(covered)
      case _ => false

  def label: String =
    this match
      case DisplaySnapshotCoverage.None        => "none"
      case DisplaySnapshotCoverage.Targeted(_) => "targeted"
      case DisplaySnapshotCoverage.All         => "all"

object DisplaySnapshotCoverage:
  def forRequest(request: DisplaySnapshotRequest): DisplaySnapshotCoverage =
    request match
      case DisplaySnapshotRequest.None              => DisplaySnapshotCoverage.None
      case DisplaySnapshotRequest.Targeted(targets) => DisplaySnapshotCoverage.Targeted(targets)
      case DisplaySnapshotRequest.All               => DisplaySnapshotCoverage.All
