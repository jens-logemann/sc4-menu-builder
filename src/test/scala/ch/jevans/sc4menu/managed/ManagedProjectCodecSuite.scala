package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.Instant
import scala.jdk.CollectionConverters.*

class ManagedProjectCodecSuite extends munit.FunSuite:
  test("schema properties and stored escaping preserve raw display text and icon bytes") {
    val target = TgiKey(TgiKey.ExemplarType, 1, 2)
    val text = "  Café\n火\\station= :  "
    val operation = ManagedMenuOperation.EditDisplayResources(
      DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target), DisplayResourceBinding(target),
      Vector(DisplayResourceEdit.Text(DisplayTextField.Name, text), DisplayResourceEdit.IconPng(Vector[Byte](0, -1, 1))))
    val project = ManagedMenuProject(12, "wire-project", Vector(ManagedMenuChange("resource", operation,
      metadata = ManagedChangeMetadata(Instant.EPOCH, Instant.EPOCH, "wire-session"))), Vector.empty)
    val expected = Map(
      "schemaVersion" -> "12", "projectId" -> "wire-project", "change.count" -> "1",
      "change.0.id" -> "resource", "change.0.enabled" -> "true",
      "change.0.createdAt" -> "1970-01-01T00:00:00Z", "change.0.updatedAt" -> "1970-01-01T00:00:00Z",
      "change.0.sessionId" -> "wire-session", "change.0.kind" -> "displayResource",
      "change.0.target.ownerKind" -> "Entry", "change.0.target.tgi.tid" -> "0x6534284A",
      "change.0.target.tgi.gid" -> "0x00000001", "change.0.target.tgi.iid" -> "0x00000002",
      "change.0.binding.targetTgi.tid" -> "0x6534284A", "change.0.binding.targetTgi.gid" -> "0x00000001",
      "change.0.binding.targetTgi.iid" -> "0x00000002", "change.0.edit.count" -> "2",
      "change.0.edit.0.type" -> "text", "change.0.edit.0.field" -> "Name", "change.0.edit.0.value" -> text,
      "change.0.edit.1.type" -> "iconPng", "change.0.edit.1.bytes" -> "AP8B",
      "exportSet.count" -> "0", "draftOverlay.present" -> "false", "locationReview.count" -> "0")
    val encoded = ManagedProjectCodec.encode(project)
    assertEquals(encoded.stringPropertyNames().asScala.map(key => key -> encoded.getProperty(key)).toMap, expected)
    val decodedProject = project.copy(exportSets = Vector(ManagedExportSet(
      "default", "Managed changes", "sc4-menu-builder-patches.dat", Vector("resource"))))
    assertEquals(ManagedProjectCodec.decode(encoded), Right(decodedProject))
    val root = Files.createTempDirectory("sc4-project-codec-wire")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      assertEquals(ManagedProjectStore.save(project, path), Right(()))
      val stored = Files.readString(path, StandardCharsets.ISO_8859_1)
      assert(stored.startsWith("#SC4 Menu Builder managed project\n"))
      assert(stored.contains("\\u00E9"))
      assert(stored.contains("\\u706B"))
      assertEquals(ManagedProjectStore.load(path), Right(decodedProject))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }
