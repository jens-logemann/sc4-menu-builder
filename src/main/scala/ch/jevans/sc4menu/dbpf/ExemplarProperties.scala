package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.{Hex, TgiKey}

import java.util.Locale

object ExemplarProperties:
  def first(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[String] =
    snapshot.property(propertyId).flatMap(first)

  def first(value: DbpfPropertyValue): Option[String] =
    value match
      case DbpfPropertyValue.Single(atom)  => Some(atom)
      case DbpfPropertyValue.Multi(values) => values.headOption

  def values(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[String] =
    snapshot.property(propertyId).fold(Vector.empty)(values)

  def values(value: DbpfPropertyValue): Vector[String] =
    value match
      case DbpfPropertyValue.Single(atom)  => Vector(atom)
      case DbpfPropertyValue.Multi(values) => values

  def valueGroups(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[Vector[String]] =
    snapshot.property(propertyId) match
      case Some(DbpfPropertyValue.Single(value))  => Vector(Vector(value))
      case Some(DbpfPropertyValue.Multi(values))  => Vector(values)
      case None                                   => Vector.empty

  def parseU32(value: String): Option[Int] =
    Hex.parseU32(value).toOption

  def parseLong(value: String): Option[Long] =
    val trimmed = value.trim
    if trimmed.startsWith("0x") || trimmed.startsWith("0X") then
      val parsed = BigInt(trimmed.drop(2), 16)
      Option.when(parsed.isValidLong)(parsed.toLong)
    else trimmed.toLongOption

  def firstU32(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[Int] =
    first(snapshot, propertyId).flatMap(parseU32)

  def firstLong(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[Long] =
    first(snapshot, propertyId).flatMap(parseLong)

  def parseBoolean(value: String): Option[Boolean] =
    value.trim.toLowerCase(Locale.ROOT) match
      case "true" | "1" | "0x1" | "0x01" | "0x00000001"  => Some(true)
      case "false" | "0" | "0x0" | "0x00" | "0x00000000" => Some(false)
      case other                                           => parseLong(other).map(_ != 0L)

  def firstBoolean(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[Boolean] =
    first(snapshot, propertyId).flatMap(parseBoolean)

  def u32Values(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[Int] =
    values(snapshot, propertyId).flatMap(parseU32)

  def containsU32(snapshot: ExemplarPropertySnapshot, propertyId: Int, expected: Int): Boolean =
    u32Values(snapshot, propertyId).contains(expected)

  def ltextKey(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[TgiKey] =
    ltextKeys(snapshot, propertyId).headOption

  def ltextKeys(snapshot: ExemplarPropertySnapshot, propertyId: Int): Vector[TgiKey] =
    snapshot.property(propertyId).flatMap {
      case DbpfPropertyValue.Multi(values) if values.size >= 3 =>
        for
          tid <- parseU32(values(0))
          gid <- parseU32(values(1))
          iid <- parseU32(values(2))
        yield TgiKey(tid, gid, iid)
      case DbpfPropertyValue.Single(value) =>
        parseU32(value).map(instanceId => TgiKey(TgiKey.LTextType, 0, instanceId))
      case _ =>
        None
    }.toVector.flatMap(ltextCandidates).distinct

  private def ltextCandidates(key: TgiKey): Vector[TgiKey] =
    if key.tid == TgiKey.LTextType then Vector(key)
    else Vector(key, TgiKey(TgiKey.LTextType, key.gid, key.iid))
