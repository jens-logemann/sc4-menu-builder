package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{CoreMenuIconResolution, LocatedSubmenuButton, SubmenuButtonDefinition}
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, Hex, ResourceKind, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.testing.CoreMenuIconFixture
import java.nio.file.Path
import javax.swing.Icon

class TreeIconPresentationSuite extends munit.FunSuite:
  private val parent = Hex.u32(TopLevelMenuIds.Fire)
  private val group = CoreGameMenuGroups.ZoneTools.label
  private def button(id: Int): LocatedSubmenuButton = LocatedSubmenuButton(
    SubmenuButtonDefinition(TgiKey(TgiKey.ExemplarType, 1, id), Some(Hex.u32(id)), Some(parent),
      None, None, None, None, None), Path.of(s"button-$id.dat"))
  private val first = button(1)
  private val second = button(2)
  private def image(id: Int, width: Int = 176, height: Int = 44): ImageResourceSnapshot =
    val bytes = CoreMenuIconFixture.png(width, height)
    ImageResourceSnapshot(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, id), ResourceKind.PngImage,
      bytes.length, Some(width), Some(height), bytes)
  private def dimensions(icon: Option[Icon]): (Int, Int) =
    val value = icon.get
    value.getIconWidth -> value.getIconHeight
  private class Fixture extends TreeIconPresentation.Host:
    var icons: Option[CoreMenuIconResolution] = None
    var images = Map.empty[LocatedSubmenuButton, ImageResourceSnapshot]
    var descendants = Map.empty[String, Vector[LocatedSubmenuButton]]
    var imageCalls = Vector.empty[LocatedSubmenuButton]
    var coreCalls = 0
    var childCalls = Vector.empty[String]
    val owner = TreeIconPresentation(this)
    def coreIcons: Option[CoreMenuIconResolution] =
      coreCalls += 1
      icons
    def children(id: String): Vector[LocatedSubmenuButton] =
      childCalls :+= id
      descendants.getOrElse(id, Vector.empty)
    def buttonImage(button: LocatedSubmenuButton): Option[ImageResourceSnapshot] =
      imageCalls :+= button
      images.get(button)
    def core(parentImage: Option[ImageResourceSnapshot] = None, groupImage: Option[ImageResourceSnapshot] = None): Unit =
      icons = Some(CoreMenuIconResolution(parentImage.map(parent -> _).toMap, groupImage.map(group -> _).toMap, Vector.empty))

  test("button hit is memoized and keeps parent/group fallback lazy") {
    val f = new Fixture
    f.images = Map(first -> image(1))
    val payload = MenuTreePayload(group, Some(parent), Some(first))
    val result = f.owner.payloadIcon(payload)
    assertEquals(dimensions(result), 24 -> 24)
    assertEquals(f.owner.payloadIcon(payload), result)
    assertEquals(f.imageCalls, Vector(first))
    assertEquals(f.coreCalls, 0)
    assert(f.childCalls.isEmpty)
  }

  test("button None stays cached until explicit clear even when image becomes available") {
    val f = new Fixture
    val payload = MenuTreePayload("unknown", None, Some(first))
    assert(f.owner.payloadIcon(payload).isEmpty)
    f.images = Map(first -> image(2))
    assert(f.owner.payloadIcon(payload).isEmpty)
    assertEquals(f.imageCalls, Vector(first))
    f.owner.clear()
    assert(f.owner.payloadIcon(payload).nonEmpty)
    assertEquals(f.imageCalls, Vector(first, first))
  }

  test("missing core parent/group remain retryable without clear after snapshot publication") {
    val f = new Fixture
    val parentPayload = MenuTreePayload.parent("parent", parent)
    val groupPayload = MenuTreePayload.group(group)
    assert(f.owner.payloadIcon(parentPayload).isEmpty)
    assert(f.owner.payloadIcon(groupPayload).isEmpty)
    f.core(Some(image(3)), Some(image(4)))
    assert(f.owner.payloadIcon(parentPayload).nonEmpty)
    assert(f.owner.payloadIcon(groupPayload).nonEmpty)
    val calls = f.coreCalls
    f.owner.payloadIcon(parentPayload)
    f.owner.payloadIcon(groupPayload)
    assertEquals(f.coreCalls, calls)
  }

  test("core parent precedes all child fallback and group remains unused on parent success") {
    val f = new Fixture
    f.core(Some(image(5)), Some(image(6)))
    f.descendants = Map(parent -> Vector(first, second))
    f.images = Map(first -> image(7), second -> image(8))
    assert(f.owner.payloadIcon(MenuTreePayload(group, Some(parent), None)).nonEmpty)
    assertEquals(f.coreCalls, 1)
    assert(f.childCalls.isEmpty && f.imageCalls.isEmpty)
  }

  test("child fallback retains full enumeration and first available child selection") {
    val f = new Fixture
    f.descendants = Map(parent -> Vector(first, second))
    f.images = Map(first -> image(9, 80, 40), second -> image(10))
    val payload = MenuTreePayload.parent("parent", parent)
    val result = f.owner.payloadIcon(payload)
    assertEquals(dimensions(result), 24 -> 12)
    assertEquals(f.imageCalls, Vector(first, second))
    assertEquals(f.childCalls, Vector(parent))
    assertEquals(f.owner.payloadIcon(payload), result)
    assertEquals(f.imageCalls, Vector(first, second))
  }

  test("missing button falls through parent then group with separate cache namespaces") {
    val f = new Fixture
    f.core(groupImage = Some(image(11, 120, 60)))
    val payload = MenuTreePayload(group, Some(parent), Some(first))
    assertEquals(dimensions(f.owner.payloadIcon(payload)), 32 -> 16)
    assertEquals(f.imageCalls, Vector(first))
    assert(f.childCalls.contains(parent))
    val coreCalls = f.coreCalls
    assertEquals(dimensions(f.owner.payloadIcon(MenuTreePayload.group(group))), 32 -> 16)
    assertEquals(f.coreCalls, coreCalls)
  }

  test("clear invalidates both successful button and core caches at view refresh") {
    val f = new Fixture
    f.images = Map(first -> image(12))
    f.core(Some(image(13)), Some(image(14)))
    f.owner.payloadIcon(MenuTreePayload.button("first", first))
    f.owner.payloadIcon(MenuTreePayload.parent("parent", parent))
    f.owner.payloadIcon(MenuTreePayload.group(group))
    val calls = f.coreCalls
    f.images = Map(first -> image(15, 80, 40))
    f.core(Some(image(16, 80, 40)), Some(image(17, 120, 60)))
    f.owner.clear()
    assertEquals(dimensions(f.owner.payloadIcon(MenuTreePayload.button("first", first))), 24 -> 12)
    assertEquals(dimensions(f.owner.payloadIcon(MenuTreePayload.parent("parent", parent))), 24 -> 12)
    assertEquals(dimensions(f.owner.payloadIcon(MenuTreePayload.group(group))), 32 -> 16)
    assertEquals(f.imageCalls, Vector(first, first))
    assertEquals(f.coreCalls, calls + 2)
  }

  test("tooltip uses live display image and natural size without populating renderer cache") {
    val f = new Fixture
    f.images = Map(first -> image(18))
    val payload = MenuTreePayload.button("first", first)
    assertEquals(dimensions(f.owner.payloadTooltipIcon(payload, true)), 44 -> 44)
    f.images = Map(first -> image(19, 80, 40)) // Same live supplier used for generated/managed display overrides.
    assertEquals(dimensions(f.owner.payloadTooltipIcon(payload, true)), 80 -> 40)
    assertEquals(dimensions(f.owner.payloadIcon(payload)), 24 -> 12)
    assertEquals(f.imageCalls, Vector(first, first, first))
  }

  test("loaded missing button tooltip deliberately has no parent/group fallback") {
    val f = new Fixture
    f.core(Some(image(20)), Some(image(21)))
    val payload = MenuTreePayload(group, Some(parent), Some(first))
    assert(f.owner.payloadTooltipIcon(payload, true).isEmpty)
    assertEquals(f.imageCalls, Vector(first))
    assertEquals(f.coreCalls, 0)
    assert(f.owner.payloadIcon(payload).nonEmpty)
  }

  test("no-snapshot button tooltip uses parent/group fallback without querying button") {
    val f = new Fixture
    f.core(Some(image(22)))
    val payload = MenuTreePayload(group, Some(parent), Some(first))
    assertEquals(dimensions(f.owner.payloadTooltipIcon(payload, false)), 44 -> 44)
    assert(f.imageCalls.isEmpty)
  }

  test("parent/group tooltips are uncached and retain tooltip maximum size") {
    val f = new Fixture
    f.core(Some(image(23, 160, 80)), Some(image(24, 240, 120)))
    val parentPayload = MenuTreePayload.parent("parent", parent)
    val groupPayload = MenuTreePayload.group(group)
    assertEquals(dimensions(f.owner.payloadTooltipIcon(parentPayload, true)), 96 -> 48)
    assertEquals(dimensions(f.owner.payloadTooltipIcon(groupPayload, true)), 96 -> 48)
    f.owner.payloadTooltipIcon(parentPayload, true)
    f.owner.payloadTooltipIcon(groupPayload, true)
    assertEquals(f.coreCalls, 4)
    assert(f.imageCalls.isEmpty)
  }

  test("child tooltip fallback re-resolves every child without button cache reuse") {
    val f = new Fixture
    f.descendants = Map(parent -> Vector(first, second))
    f.images = Map(first -> image(25), second -> image(26))
    val payload = MenuTreePayload.parent("parent", parent)
    f.owner.payloadIcon(payload)
    f.owner.payloadTooltipIcon(payload, true)
    f.owner.payloadTooltipIcon(payload, true)
    assertEquals(f.imageCalls, Vector(first, second, first, second, first, second))
    assertEquals(f.childCalls, Vector(parent, parent, parent))
  }
