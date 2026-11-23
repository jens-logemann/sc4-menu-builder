package ch.jevans.sc4menu.testing

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexer, DbpfPackageWriter, DbpfPngResource, DbpfWritableEntry}
import ch.jevans.sc4menu.menu.CoreMenuIconCatalog
import ch.jevans.sc4menu.scan.CoreGameScanner

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO

/** Generated solid-colour strips, with no game artwork or installed-data dependency. */
object CoreMenuIconFixture:
  def png(width: Int = 176, height: Int = 44): Array[Byte] =
    val image = BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    try
      graphics.setColor(java.awt.Color.BLUE)
      graphics.fillRect(0, 0, width, height)
    finally graphics.dispose()
    val output = ByteArrayOutputStream()
    ImageIO.write(image, "png", output)
    output.toByteArray

  def writeGame(root: Path): Unit =
    Files.createDirectories(root)
    val entries = (CoreMenuIconCatalog.ParentIconDescriptors ++ CoreMenuIconCatalog.GroupIconDescriptors).map { case (_, descriptor) =>
      DbpfWritableEntry.Png(DbpfPngResource(descriptor.entryTgi, png()))
    }
    CoreGameScanner.CoreDatNames.zipWithIndex.foreach { case (name, index) =>
      DbpfPackageWriter.write(root.resolve(name), if index == 0 then entries else Vector.empty) match
        case Left(message) => throw IllegalStateException(message)
        case Right(_)      => ()
    }

  def indexed(root: Path) =
    val scan = CoreGameScanner().scan(Some(root))
    scan -> DbpfPackageIndexer(parallelism = 1).index(scan.files, includeDisabled = true)

  def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val paths = Files.walk(root)
      try paths.sorted(java.util.Comparator.reverseOrder()).forEach(path => Files.deleteIfExists(path))
      finally paths.close()
