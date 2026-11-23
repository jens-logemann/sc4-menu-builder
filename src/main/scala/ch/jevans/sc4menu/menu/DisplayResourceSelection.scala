package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.LTextSnapshot
import ch.jevans.sc4menu.model.TgiKey

import scala.collection.mutable

object DisplayResourceSelection:
  def firstLTextsByTgi(snapshots: Iterable[LTextSnapshot]): Map[TgiKey, LTextSnapshot] =
    val byTgi = mutable.LinkedHashMap.empty[TgiKey, LTextSnapshot]
    snapshots.foreach(snapshot => byTgi.getOrElseUpdate(snapshot.entryTgi, snapshot))
    byTgi.toMap

  def firstTextByTgi(snapshots: Iterable[LTextSnapshot]): Map[TgiKey, String] =
    firstLTextsByTgi(snapshots).view.mapValues(_.text).toMap
