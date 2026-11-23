package ch.jevans.sc4menu.ui

private[ui] object ExportRevealVisibilitySupport:
  def allTargetsVisible[Target, Candidate](
      targets: Vector[Target],
      candidates: Vector[Candidate]
  )(matches: (Candidate, Target) => Boolean): Boolean =
    targets.nonEmpty && targets.forall(target => candidates.exists(candidate => matches(candidate, target)))

  def resolveAllTargets[Target, Resolved](
      targets: Vector[Target]
  )(resolve: Target => Option[Resolved]): Option[Vector[Resolved]] =
    if targets.isEmpty then None
    else
      val resolved = targets.map(resolve)
      Option.when(resolved.forall(_.nonEmpty))(resolved.flatten)

  def commonSelectablePreferredId[Target](
      targets: Vector[Target]
  )(preferredIds: Target => Vector[String], isSelectable: String => Boolean): Option[String] =
    targets.headOption.toVector
      .flatMap(preferredIds)
      .distinct
      .find(id => isSelectable(id) && targets.forall(target => preferredIds(target).contains(id)))
