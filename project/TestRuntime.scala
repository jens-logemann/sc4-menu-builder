import java.io.File
import java.nio.file.{Files, Path, SimpleFileVisitor, FileVisitResult}
import java.nio.file.attribute.BasicFileAttributes

object TestRuntime {
  def createHome(): File = Files.createTempDirectory("sc4-test-home-").toFile

  /** Only the freshly created home is owned; never follow test-created symlinks. */
  def removeHome(home: File): Unit = {
    Files.walkFileTree(home.toPath, new SimpleFileVisitor[Path] {
      override def visitFile(path: Path, attributes: BasicFileAttributes): FileVisitResult = {
        Files.delete(path)
        FileVisitResult.CONTINUE
      }
      override def postVisitDirectory(path: Path, error: java.io.IOException): FileVisitResult = {
        if (error != null) throw error
        Files.delete(path)
        FileVisitResult.CONTINUE
      }
    })
  }
}
