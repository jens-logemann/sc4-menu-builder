package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceTarget, DisplayTextField}

import java.io.ByteArrayInputStream
import javax.imageio.ImageIO
import scala.util.control.NonFatal

final case class DisplayResourceEditorSubject(
    title: String,
    target: DisplayResourceTarget,
    binding: DisplayResourceBinding,
    name: String,
    description: String,
    icon: Option[ImageResourceSnapshot],
    canEdit: Boolean,
    editBlockReason: Option[String],
    details: String,
    itemOrder: Option[DisplayResourceEditorItemOrder] = None
)

final case class DisplayResourceEditorItemOrder(currentValue: Int)

final case class DisplayResourceEditRequest(
    target: DisplayResourceTarget,
    binding: DisplayResourceBinding,
    edits: Vector[DisplayResourceEdit]
)

final case class DisplayResourceEditorApplyRequest(
    displayRequest: Option[DisplayResourceEditRequest],
    itemOrder: Option[Int]
):
  def nonEmpty: Boolean =
    displayRequest.nonEmpty || itemOrder.nonEmpty

object DisplayResourceEditorSupport:
  def textValue(subject: DisplayResourceEditorSubject, edit: Option[ManagedDisplayResourceEdit], field: DisplayTextField): String =
    edit.flatMap(textEdit(_, field)).getOrElse {
      field match
        case DisplayTextField.Name        => subject.name
        case DisplayTextField.Description => subject.description
    }

  def iconBytes(edit: Option[ManagedDisplayResourceEdit]): Option[Vector[Byte]] =
    edit.flatMap(iconBytes)

  def iconBytes(edit: ManagedDisplayResourceEdit): Option[Vector[Byte]] =
    edit.edits.collect { case DisplayResourceEdit.IconPng(bytes) => bytes }.lastOption

  def requestFor(
      subject: DisplayResourceEditorSubject,
      name: String,
      description: String,
      iconPng: Option[Vector[Byte]]
  ): Option[DisplayResourceEditRequest] =
    val edits =
      Vector(
        Option.when(name != subject.name)(DisplayResourceEdit.Text(DisplayTextField.Name, name)),
        Option.when(description != subject.description)(DisplayResourceEdit.Text(DisplayTextField.Description, description)),
        iconPng.map(DisplayResourceEdit.IconPng.apply)
      ).flatten
    Option.when(edits.nonEmpty)(DisplayResourceEditRequest(subject.target, subject.binding, edits))

  def requestDiffersFromManaged(
      request: DisplayResourceEditRequest,
      edit: Option[ManagedDisplayResourceEdit]
  ): Boolean =
    edit.forall(_.edits != request.edits)

  def imageSnapshot(subject: DisplayResourceEditorSubject, bytes: Vector[Byte]): Option[ImageResourceSnapshot] =
    try
      val image = ImageIO.read(ByteArrayInputStream(bytes.toArray))
      Option(image).map { buffered =>
        val iconIid = subject.binding.iconInstanceId.getOrElse(0)
        ImageResourceSnapshot(
          entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iconIid),
          kind = ResourceKind.PngImage,
          byteSize = bytes.size,
          width = Some(buffered.getWidth),
          height = Some(buffered.getHeight),
          bytes = bytes.toArray
        )
      }
    catch
      case NonFatal(_) => None

  def textEdit(edit: ManagedDisplayResourceEdit, field: DisplayTextField): Option[String] =
    edit.edits.collect { case DisplayResourceEdit.Text(candidate, value) if candidate == field => value }.lastOption
