package backup

import cats.effect.{IO, Resource}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{FileAlreadyExistsException, Files, NoSuchFileException, Path, StandardCopyOption}
import java.util.zip.{ZipEntry, ZipException, ZipFile, ZipOutputStream}
import scala.collection.mutable.ListBuffer
import scala.util.Using
import scala.util.control.NonFatal

object ContainerFile:
  val MetaEntry = "meta/filerecords.json"
  val BlobPrefix = "blobs/"

  // Resource закрывает ZIP после use, в том числе при ошибке.
  private[backup] def openZip(path: Path): Resource[IO, ZipFile] =
    val open = IO.blocking(new ZipFile(path.toFile))
    Resource.make(open)(zip => IO.blocking(zip.close()))

  def entryBytes(zip: ZipFile, name: String): IO[Either[AppError, Array[Byte]]] =
    IO.blocking {
      try
        val entry = zip.getEntry(name)
        if entry == null then Left(AppError.DamagedStorage(s"Отсутствует запись $name"))
        else
          val input = zip.getInputStream(entry)
          try Right(input.readAllBytes())
          finally input.close()
      catch case NonFatal(_) => Left(AppError.ReadFailed(name))
    }

  def readMeta(path: Path): IO[Either[AppError, StorageMeta]] =
    openZip(path).use { zip =>
      entryBytes(zip, MetaEntry).map {
        case Left(error) => Left(error)
        case Right(bytes) =>
          try
            val text = new String(bytes, UTF_8)
            val json = ujson.read(text)
            StorageMeta.fromJson(json, path)
          catch case NonFatal(_) => Left(AppError.DamagedStorage("Неверный JSON метаданных"))
      }
    }.handleError {
      case _: NoSuchFileException => Left(AppError.FileMissing(path.toString))
      case _: ZipException => Left(AppError.DamagedStorage("Неверный ZIP-контейнер"))
      case _ => Left(AppError.ReadFailed(path.toString))
    }

  private[backup] def referencedHashes(meta: StorageMeta): List[String] =
    val hashes = ListBuffer.empty[String]
    for version <- meta.versions do
      for file <- version.snapshot.values do
        file.hash match
          case Some(hash) => hashes += hash
          case None => ()
    hashes.toList.distinct

  // Блоки шифруем по одному. Ошибка останавливает подготовку до записи архива.
  private def encryptBlocks(hashes: List[String], blocks: Map[String, Array[Byte]],
                            key: String): IO[Either[AppError, Map[String, Array[Byte]]]] =
    if hashes.isEmpty then IO.pure(Right(blocks))
    else
      val hash = hashes.head
      Crypto.encrypt(key, blocks(hash)).flatMap {
        case Left(error) => IO.pure(Left(error))
        case Right(bytes) =>
          val updated = blocks.updated(hash, bytes)
          encryptBlocks(hashes.tail, updated, key)
      }

  def write(meta: StorageMeta, blobs: Map[String, Array[Byte]],
            key: Option[String], replacing: Boolean): IO[Either[AppError, Unit]] =
    val oldHashes = ListBuffer.empty[String]
    var newBlocks = Map.empty[String, Array[Byte]]
    for hash <- referencedHashes(meta) do
      blobs.get(hash) match
        case None => oldHashes += hash
        case Some(bytes) => newBlocks = newBlocks.updated(hash, bytes)

    key match
      case None => writePrepared(meta, oldHashes.toList, newBlocks, replacing)
      case Some(value) =>
        val hashes = newBlocks.keys.toList.sorted
        encryptBlocks(hashes, newBlocks, value).flatMap {
          case Left(error) => IO.pure(Left(error))
          case Right(encrypted) => writePrepared(meta, oldHashes.toList, encrypted, replacing)
        }

  private def writePrepared(meta: StorageMeta, oldHashes: List[String],
                            newBlocks: Map[String, Array[Byte]], replacing: Boolean): IO[Either[AppError, Unit]] =
    IO.blocking {
      try
        val target = meta.containerPath.toAbsolutePath
        val temp = Files.createTempFile(target.getParent, "backup-", ".tmp")
        try
          val output = new ZipOutputStream(Files.newOutputStream(temp))
          // Using.resource закрывает поток, когда весь блок закончит работу.
          Using.resource(output) { out =>
            if replacing then
              Using.resource(new ZipFile(target.toFile)) { old =>
                for hash <- oldHashes do
                  val name = BlobPrefix + hash
                  val entry = old.getEntry(name)
                  if entry != null then
                    out.putNextEntry(new ZipEntry(name))
                    val input = old.getInputStream(entry)
                    try input.transferTo(out)
                    finally input.close()
                    out.closeEntry()
              }
            for hash <- newBlocks.keys.toList.sorted do
              out.putNextEntry(new ZipEntry(BlobPrefix + hash))
              out.write(newBlocks(hash))
              out.closeEntry()

            val json = ujson.write(StorageMeta.toJson(meta), indent = 2)
            out.putNextEntry(new ZipEntry(MetaEntry))
            out.write(json.getBytes(UTF_8))
            out.closeEntry()
          }
          // ZIP уже закрыт. Только теперь можно заменить исходный файл.
          if replacing then Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
          else Files.move(temp, target)
          Right(())
        finally Files.deleteIfExists(temp)
      catch
        case _: FileAlreadyExistsException => Left(AppError.FileExists(meta.containerPath.toString))
        case _: NoSuchFileException => Left(AppError.FileMissing(meta.containerPath.toString))
        case NonFatal(_) => Left(AppError.WriteFailed(meta.containerPath.toString))
    }
