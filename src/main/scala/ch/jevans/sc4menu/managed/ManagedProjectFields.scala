package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.Hex
import java.nio.file.Path
import java.time.Instant
import java.util.Base64
import java.util.Properties

/** Bounded project schema fields shared by envelope and operation codecs. */
private[managed] object ManagedProjectFields:
  def entryVector(props: Properties, prefix: String): Either[String, Vector[MenuEntryRef]] =
    readCollection(props, s"$prefix.count")(index => entryProperty(props, s"$prefix.$index"))

  def writeEntries(props: Properties, prefix: String, entries: Vector[MenuEntryRef]): Unit =
    props.setProperty(s"$prefix.count", entries.size.toString)
    entries.zipWithIndex.foreach { case (entry, index) => writeEntry(props, s"$prefix.$index", entry) }

  def buttonVector(props: Properties, prefix: String): Either[String, Vector[MenuButtonRef]] =
    readCollection(props, s"$prefix.count")(index => buttonProperty(props, s"$prefix.$index"))

  def writeButtons(props: Properties, prefix: String, buttons: Vector[MenuButtonRef]): Unit =
    props.setProperty(s"$prefix.count", buttons.size.toString)
    buttons.zipWithIndex.foreach { case (button, index) => writeButton(props, s"$prefix.$index", button) }

  def optionalIntVector(props: Properties, prefix: String): Either[String, Vector[Int]] =
    Option(props.getProperty(s"$prefix.count")).map(_.trim).filter(_.nonEmpty) match
      case None => Right(Vector.empty)
      case Some(_) =>
        readCollection(props, s"$prefix.count")(index => intProperty(props, s"$prefix.$index"))

  def writeIntVector(props: Properties, prefix: String, values: Vector[Int]): Unit =
    props.setProperty(s"$prefix.count", values.size.toString)
    values.zipWithIndex.foreach { case (value, index) => props.setProperty(s"$prefix.$index", value.toString) }

  def entryProperty(props: Properties, prefix: String): Either[String, MenuEntryRef] =
    for
      itemKind <- itemKindProperty(props, s"$prefix.itemKind")
      groupId <- u32Property(props, s"$prefix.groupId")
      instanceId <- u32Property(props, s"$prefix.instanceId")
      buttonClass <- optionalU32Property(props, s"$prefix.buttonClass")
    yield MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), buttonClass)

  def writeEntry(props: Properties, prefix: String, entry: MenuEntryRef): Unit =
    props.setProperty(s"$prefix.itemKind", entry.itemKind.toString)
    props.setProperty(s"$prefix.groupId", Hex.u32(entry.target.groupId))
    props.setProperty(s"$prefix.instanceId", Hex.u32(entry.target.instanceId))
    entry.buttonClass.foreach(value => props.setProperty(s"$prefix.buttonClass", Hex.u32(value)))

  def buttonProperty(props: Properties, prefix: String): Either[String, MenuButtonRef] =
    tgiProperty(props, s"$prefix.entryTgi").map(MenuButtonRef.apply)

  def writeButton(props: Properties, prefix: String, button: MenuButtonRef): Unit =
    writeTgi(props, s"$prefix.entryTgi", button.entryTgi)

  private def itemKindProperty(props: Properties, key: String): Either[String, PatchedItemKind] =
    required(props, key).flatMap { value =>
      PatchedItemKind.values.find(_.toString == value).toRight(s"$key has unsupported item kind '$value'")
    }

  def intProperty(props: Properties, key: String): Either[String, Int] =
    required(props, key).flatMap { value =>
      try Right(value.toInt)
      catch case _: NumberFormatException => Left(s"$key is not an integer: '$value'")
    }

  def optionalIntProperty(props: Properties, key: String): Either[String, Option[Int]] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty) match
      case Some(value) =>
        try Right(Some(value.toInt))
        catch case _: NumberFormatException => Left(s"$key is not an integer: '$value'")
      case None =>
        Right(None)

  def pathProperty(props: Properties, key: String): Either[String, Path] =
    requiredRaw(props, key).map(Path.of(_))

  def u32Property(props: Properties, key: String): Either[String, Int] =
    required(props, key).flatMap(value => Hex.parseU32(value).left.map(error => s"$key is invalid: $error"))

  def optionalU32Property(props: Properties, key: String): Either[String, Option[Int]] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty) match
      case Some(value) => Hex.parseU32(value).left.map(error => s"$key is invalid: $error").map(Some(_))
      case None        => Right(None)

  def tgiProperty(props: Properties, prefix: String): Either[String, ch.jevans.sc4menu.model.TgiKey] =
    for
      tid <- u32Property(props, s"$prefix.tid")
      gid <- u32Property(props, s"$prefix.gid")
      iid <- u32Property(props, s"$prefix.iid")
    yield ch.jevans.sc4menu.model.TgiKey(tid, gid, iid)

  def optionalTgiProperty(props: Properties, prefix: String): Either[String, Option[ch.jevans.sc4menu.model.TgiKey]] =
    Option(props.getProperty(s"$prefix.tid")).map(_.trim).filter(_.nonEmpty) match
      case Some(_) => tgiProperty(props, prefix).map(Some(_))
      case None    => Right(None)

  def writeTgi(props: Properties, prefix: String, tgi: ch.jevans.sc4menu.model.TgiKey): Unit =
    props.setProperty(s"$prefix.tid", Hex.u32(tgi.tid))
    props.setProperty(s"$prefix.gid", Hex.u32(tgi.gid))
    props.setProperty(s"$prefix.iid", Hex.u32(tgi.iid))

  def base64BytesProperty(props: Properties, key: String): Either[String, Vector[Byte]] =
    required(props, key).flatMap { value =>
      try Right(Base64.getDecoder.decode(value).toVector)
      catch case _: IllegalArgumentException => Left(s"$key is not valid Base64 data")
    }

  def optionalString(props: Properties, key: String): Option[String] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty)

  def booleanProperty(props: Properties, key: String): Either[String, Boolean] =
    required(props, key).flatMap {
      case "true"  => Right(true)
      case "false" => Right(false)
      case value   => Left(s"$key is not a boolean: '$value'")
    }

  def instantProperty(props: Properties, key: String): Either[String, Instant] =
    required(props, key).flatMap { value =>
      try Right(Instant.parse(value))
      catch case _: java.time.format.DateTimeParseException => Left(s"$key is not an ISO-8601 instant: '$value'")
    }

  def required(props: Properties, key: String): Either[String, String] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty).toRight(s"Missing required property $key")

  def requiredRaw(props: Properties, key: String): Either[String, String] =
    Option(props.getProperty(key)).toRight(s"Missing required property $key")

  def readCollection[A](props: Properties, key: String)(read: Int => Either[String, A]): Either[String, Vector[A]] =
    intProperty(props, key).flatMap(count => ManagedProjectCollections.read(count, props.size(), key)(read))
