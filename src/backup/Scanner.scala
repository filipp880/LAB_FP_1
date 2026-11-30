package backup

import cats.effect.IO
import cats.syntax.traverse.*
import java.nio.file.{Files, LinkOption, Path, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

object Scanner:
  private case class ScanResult(
      files: List[WalkedFile],
      problems: List[AppError],
      unavailable: List[String],
      scannedSources: List[Int]
  )

  // Внутри контейнера пути начинаются с номера источника: s0/photo.jpg.
  def sourceIndexOf(rel: String): Option[Int] =
    val parts = rel.split("/", 2)
    if parts.length != 2 || !parts(0).startsWith("s") then None
    else parts(0).drop(1).toIntOption.filter(_ >= 0)

  def resolveRel(meta: StorageMeta, rel: String): IO[Option[Path]] = IO.blocking {
    try
      sourceIndexOf(rel) match
        case Some(index) if index < meta.sources.size =>
          val base = Paths.get(meta.sources(index).path)
          val relative = rel.split("/", 2)(1)
          if Files.isRegularFile(base) && relative == base.getFileName.toString then Some(base)
          else Some(base.resolve(relative))
        case _ => None
    catch case NonFatal(_) => None
  }

  private def excluded(source: Source, relative: String, defaults: List[String]): Boolean =
    val names = relative.split("/")
    (source.exclusions ++ defaults).exists { pattern =>
      Glob.matches(pattern, relative) || names.exists(name => Glob.matches(pattern, name))
    }

  private case class FileToScan(path: Path, relative: String)

  private def listSource(source: Source, defaults: List[String],
                         protectedRoots: List[Path]): IO[List[Either[AppError, FileToScan]]] = IO.blocking {
    val base = Paths.get(source.path)
    val firstName = if Files.isDirectory(base) then "" else base.getFileName.toString
    val pending = ArrayBuffer(FileToScan(base, firstName))
    val entries = ArrayBuffer.empty[Either[AppError, FileToScan]]
    var position = 0
    // Каждый каталог добавляет дочерние пути в конец списка.
    while position < pending.size do
      val next = pending(position)
      val path = next.path
      val relative = next.relative
      position += 1
      val absolute = path.toAbsolutePath.normalize()
      val skip = protectedRoots.exists(root => absolute.startsWith(root)) ||
        Files.isSymbolicLink(path) || excluded(source, relative, defaults)

      if !skip then
        if !Files.isDirectory(path) then entries += Right(next)
        else if path == base || source.includeSubdirs then
          try
            val children = Using.resource(Files.newDirectoryStream(path)) { directory =>
              directory.iterator.asScala.toList.sortBy(_.getFileName.toString)
            }
            for child <- children do
              val name = child.getFileName.toString
              val childRelative = if relative.isEmpty then name else relative + "/" + name
              pending += FileToScan(child, childRelative)
          catch case NonFatal(_) => entries += Left(AppError.FileListFailed(path.toString))
    entries.toList
  }

  private def inspectFile(file: FileToScan, sourceIndex: Int, algorithm: String): IO[Either[AppError, WalkedFile]] = IO.blocking {
    val path = file.path
    try
      val size = Files.size(path)
      val modified = Files.getLastModifiedTime(path).toMillis
      // После обхода каталогов файл могли заменить ссылкой.
      val bytes = Using.resource(Files.newInputStream(path, LinkOption.NOFOLLOW_LINKS))(_.readAllBytes())
      Crypto.hash(algorithm, bytes) match
        case Left(error) => Left(error)
        case Right(hash) =>
          val sameSize = size == Files.size(path)
          val sameTime = modified == Files.getLastModifiedTime(path).toMillis
          val storagePath = s"s$sourceIndex/${file.relative}"
          if sameSize && sameTime then Right(WalkedFile(storagePath, size, modified, hash))
          else Left(AppError.FileChanged(path.toString))
    catch case NonFatal(_) => Left(AppError.ReadFailed(path.toString))
  }

  private def scanSource(source: Source, index: Int, algorithm: String, defaults: List[String],
                         protectedRoots: List[Path]): IO[ScanResult] =
    source.available.flatMap { available =>
      if !available then IO.pure(ScanResult(Nil, Nil, List(source.path), Nil))
      else
        for
          entries <- listSource(source, defaults, protectedRoots)
          actions = entries.map {
            case Right(file) => inspectFile(file, index, algorithm)
            case Left(error) => IO.pure(Left(error))
          }
          // При запуске IO метод sequence выполняет действия по порядку списка.
          checked <- actions.sequence
        yield
          val files = ArrayBuffer.empty[WalkedFile]
          val problems = ArrayBuffer.empty[AppError]
          for result <- checked do
            result match
              case Right(file) => files += file
              case Left(error) => problems += error
          val scanned = if problems.isEmpty then List(index) else Nil
          ScanResult(files.toList, problems.toList, Nil, scanned)
    }

  private def collectFiles(meta: StorageMeta, algorithm: String, defaults: List[String],
                           protectedPaths: List[Path]): IO[ScanResult] =
    val protectedRoots = IO.blocking {
      val paths = meta.containerPath :: protectedPaths
      paths.map(path => path.toAbsolutePath.normalize())
    }
    for
      roots <- protectedRoots
      actions = for
        (source, index) <- meta.sources.zipWithIndex
        if source.enabled && !source.removed
      yield scanSource(source, index, algorithm, defaults, roots)
      results <- actions.sequence
    yield ScanResult(
      files = results.flatMap(_.files).sortBy(_.rel),
      problems = results.flatMap(_.problems),
      unavailable = results.flatMap(_.unavailable),
      scannedSources = results.flatMap(_.scannedSources)
    )

  private def previousFiles(meta: StorageMeta): List[LastRecord] =
    meta.lastVersion match
      case None => Nil
      case Some(version) =>
        val records = ArrayBuffer.empty[LastRecord]
        for (relative, file) <- version.snapshot do
          file.hash match
            case Some(hash) => records += LastRecord(relative, hash, file.size, sourceIndexOf(relative))
            case None => () // В снимке удалённый файл не имеет хеша.
        records.toList

  private def confirmDeletion(meta: StorageMeta, record: LastRecord): IO[Option[LastRecord]] =
    resolveRel(meta, record.rel).flatMap {
      case None => IO.pure(None)
      case Some(path) => IO.blocking {
        if Files.notExists(path) || Files.isDirectory(path) then Some(record)
        else None
      }
    }

  private def findDeleted(meta: StorageMeta, previous: List[LastRecord], scan: ScanResult,
                          defaults: List[String]): IO[List[LastRecord]] =
    val currentPaths = scan.files.map(file => file.rel).toSet
    val checks = ArrayBuffer.empty[IO[Option[LastRecord]]]
    for record <- previous if !currentPaths.contains(record.rel) do
      record.srcIndex match
        // Проверяем удаление только в успешно прочитанном источнике.
        case Some(index) if scan.scannedSources.contains(index) =>
          val source = meta.sources(index)
          val relative = record.rel.split("/", 2)(1)
          val inScope = source.includeSubdirs || !relative.contains('/')
          if inScope && !excluded(source, relative, defaults) then
            checks += confirmDeletion(meta, record)
        case _ => ()
    checks.toList.sequence.map(results => results.flatten.sortBy(record => record.rel))

  private def findRenames(added: List[WalkedFile], deleted: List[LastRecord]): List[(LastRecord, WalkedFile)] =
    val renamed = ArrayBuffer.empty[(LastRecord, WalkedFile)]
    val matchedPaths = ArrayBuffer.empty[String]
    for old <- deleted do
      val replacement = added.find { file =>
        file.hash == old.hash && file.size == old.size && !matchedPaths.contains(file.rel)
      }
      replacement match
        case Some(file) =>
          renamed += ((old, file))
          matchedPaths += file.rel
        case None => ()
    renamed.toList

  private def buildPlan(scan: ScanResult, previous: List[LastRecord], deleted: List[LastRecord]): ScanPlan =
    val previousByPath = previous.map(record => (record.rel, record)).toMap
    val added = ArrayBuffer.empty[WalkedFile]
    val changed = ArrayBuffer.empty[(LastRecord, WalkedFile)]
    for file <- scan.files do
      previousByPath.get(file.rel) match
        case None => added += file
        case Some(old) =>
          if old.hash != file.hash then changed += ((old, file))

    val newFiles = added.toList
    val report = ChangeReport(
      newFiles = newFiles,
      changed = changed.toList,
      deleted = deleted,
      renamed = findRenames(newFiles, deleted),
      unreadable = scan.problems.map(error => error.message),
      unavailableSources = scan.unavailable,
      scannedCount = scan.files.size
    )
    val missingSources = scan.unavailable.map(path => AppError.SourceMissing(path))
    ScanPlan(report, scan.problems ++ missingSources, scan.scannedSources)

  def scan(meta: StorageMeta, algo: String, defaults: List[String],
           protectedPaths: List[Path] = Nil): IO[Either[AppError, ScanPlan]] =
    Crypto.normalize(algo) match
      case Left(error) => IO.pure(Left(error))
      case Right(algorithm) =>
        val result: IO[Either[AppError, ScanPlan]] = for
          current <- collectFiles(meta, algorithm, defaults, protectedPaths)
          previous = previousFiles(meta)
          deleted <- findDeleted(meta, previous, current, defaults)
        yield Right(buildPlan(current, previous, deleted))
        result.handleError(_ => Left(AppError.ScanFailed))
