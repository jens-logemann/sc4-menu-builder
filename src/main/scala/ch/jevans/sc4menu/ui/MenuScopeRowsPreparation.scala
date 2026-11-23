package ch.jevans.sc4menu.ui

final case class MenuScopeRowsBuild(
    rows: Vector[EntryTableRow],
    builtBaseRows: Option[EntryTableRowsBuilder.BaseRows] = None,
    reviewTargets: Vector[(String, ch.jevans.sc4menu.menu.MenuEntryRef)] = Vector.empty
)

/** Window state/cache reads are captured on EDT; only build runs in the background. */
final case class MenuScopeRowsPreparation(
    ready: Option[MenuScopeRowsBuild],
    build: (() => Boolean) => MenuScopeRowsBuild,
    isCurrent: () => Boolean,
    publish: MenuScopeRowsBuild => Unit = _ => ()
)

object MenuScopeRowsPreparation:
  def ready(rows: Vector[EntryTableRow]): MenuScopeRowsPreparation =
    MenuScopeRowsPreparation(Some(MenuScopeRowsBuild(rows)), _ => MenuScopeRowsBuild(rows), () => true)

  def captured(
      input: EntryTableRowsBuilder.Input,
      cachedBaseRows: Option[EntryTableRowsBuilder.BaseRows],
      isCurrent: () => Boolean,
      publish: MenuScopeRowsBuild => Unit
  ): MenuScopeRowsPreparation =
    MenuScopeRowsPreparation(None, isCancelled => {
      val cancellable = input.copy(isCancelled = isCancelled)
      val base = cachedBaseRows.getOrElse(EntryTableRowsBuilder.buildBaseRows(cancellable))
      MenuScopeRowsBuild(EntryTableRowsBuilder.projectRows(base, cancellable).menuScopeRows,
        Option.when(cachedBaseRows.isEmpty)(base))
    }, isCurrent, publish)
