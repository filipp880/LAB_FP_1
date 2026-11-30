package backup

import cats.effect.IO
import cats.syntax.all.*
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import java.util.zip.ZipFile
import scala.collection.mutable.ListBuffer

case class VerifyResult(ok: Int, damaged: List[String], missing: List[String])
case class RestoreResult(restored: Int, skipped: Int, problems: List[AppError])

object Container:
  def now(): IO[String] =
    IO.delay {
      val time = LocalDateTime.now()
      val format = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
      time.format(format)
    }

  def readMeta(path: Path): IO[Either[AppError, StorageMeta]] = ContainerFile.readMeta(path)

  private def keyFor(meta: StorageMeta, key: Option[String]): Either[AppError, Option[String]] =
    if !meta.encrypted then Right(None)
    else key match
      case None => Left(AppError.KeyRequired)
      case Some(value) =>
        if value.isEmpty then Left(AppError.KeyRequired)
        else if meta.keyCheck.contains(Crypto.keyCheck(value, meta.name)) then Right(Some(value))
        else Left(AppError.WrongKey)

  def open(path: Path, key: Option[String]): IO[Either[AppError, StorageMeta]] =
    readMeta(path).map {
      case Left(error) => Left(error)
      case Right(meta) =>
        keyFor(meta, key) match
          case Left(error) => Left(error)
          case Right(_) => Right(meta)
    }

  def create(path: Path, name: String, encrypted: Boolean, key: Option[String],
             sources: List[Source]): IO[Either[AppError, StorageMeta]] =
    IO.blocking(Files.exists(path)).flatMap { exists =>
      if exists then IO.pure(Left(AppError.FileExists(path.toString)))
      else if name.trim.isEmpty then IO.pure(Left(AppError.InvalidInput("Название хранилища пустое")))
      else if encrypted && (key.isEmpty || key.contains("")) then IO.pure(Left(AppError.KeyRequired))
      else for
        timestamp <- now()
        meta = StorageMeta(
          name = name, containerPath = path, encrypted = encrypted,
          keyCheck = if encrypted then key.map(value => Crypto.keyCheck(value, name)) else None,
          created = timestamp, sources = sources, versions = Nil
        )
        written <- ContainerFile.write(meta, Map.empty, key = None, replacing = false)
      yield written.map(_ => meta)
    }

  def save(meta: StorageMeta, key: Option[String]): IO[Either[AppError, Unit]] =
    IO.blocking(Files.notExists(meta.containerPath)).flatMap { missing =>
      if missing then IO.pure(Left(AppError.FileMissing(meta.containerPath.toString)))
      else keyFor(meta, key) match
        case Left(error) => IO.pure(Left(error))
        case Right(verifiedKey) => ContainerFile.write(meta, Map.empty, verifiedKey, replacing = true)
    }

  private def retain(meta: StorageMeta, maximum: Int): StorageMeta =
    // Идём от новых версий к старым и оставляем до maximum разных хешей для каждого пути.
    var keep = Map.empty[String, Set[String]]
    for version <- meta.versions.reverse do
      for (path, record) <- version.snapshot do
        record.hash match
          case None => ()
          case Some(hash) =>
            val hashes = keep.getOrElse(path, Set.empty[String])
            if hashes.size < maximum then keep = keep.updated(path, hashes + hash)

    val versions = ListBuffer.empty[VersionInfo]
    for version <- meta.versions do
      var snapshot = version.snapshot
      for (path, record) <- version.snapshot do
        record.hash match
          case None => ()
          case Some(hash) =>
            if !keep(path).contains(hash) then snapshot = snapshot - path
      var result = version.result
      if snapshot.size < version.snapshot.size then result = "partial: старые данные удалены по лимиту"
      versions += version.copy(snapshot = snapshot, result = result)
    meta.copy(versions = versions.toList)

  private def readSource(meta: StorageMeta, cfg: Config, file: WalkedFile): IO[Either[AppError, Array[Byte]]] =
    Scanner.resolveRel(meta, file.rel).flatMap {
      case None => IO.pure(Left(AppError.FileChanged(file.rel)))
      case Some(path) =>
        IO.blocking {
          val protectedPaths = List(Paths.get(cfg.keyDirectory), Paths.get(cfg.logFile), Config.defaultPath, meta.containerPath)
          val absolutePath = path.toAbsolutePath.normalize
          var protectedFile = false
          for root <- protectedPaths do
            if absolutePath.startsWith(root.toAbsolutePath.normalize) then protectedFile = true
          if protectedFile then
            Left(AppError.InvalidInput("Служебные файлы и ключи не включаются в резервную копию"))
          else
            val sizeBefore = Files.size(path)
            val timeBefore = Files.getLastModifiedTime(path).toMillis
            val bytes = Files.readAllBytes(path)
            val sizeAfter = Files.size(path)
            val timeAfter = Files.getLastModifiedTime(path).toMillis
            Crypto.hash(cfg.hashAlgorithm, bytes) match
              case Left(error) => Left(error)
              case Right(hash) =>
                val stableRead = sizeBefore == sizeAfter && timeBefore == timeAfter
                val matchesScan = sizeAfter == file.size && timeAfter == file.mtime && hash == file.hash
                if stableRead && matchesScan then Right(bytes)
                else Left(AppError.FileChanged(path.toString))
        }.handleError(_ => Left(AppError.ReadFailed(path.toString)))
    }

  private def checkDeletion(meta: StorageMeta, record: LastRecord): IO[Either[AppError, LastRecord]] =
    val changed = Left(AppError.FileChanged(record.rel))
    val sourceForRecord = record.srcIndex.flatMap(index => meta.sources.lift(index))
    sourceForRecord match
      case None => IO.pure(changed)
      case Some(source) => source.available.flatMap { available =>
        if !available then IO.pure(Left(AppError.SourceMissing(source.path)))
        else Scanner.resolveRel(meta, record.rel).flatMap {
          case None => IO.pure(changed)
          case Some(path) => IO.blocking {
            if Files.notExists(path) || Files.isDirectory(path) then Right(record) else changed
          }
        }
      }

  private case class Changes(
      saved: List[WalkedFile],
      blobs: Map[String, Array[Byte]],
      deleted: List[String],
      failures: List[(String, AppError)]
  )

  private def readChanges(meta: StorageMeta, cfg: Config, plan: ScanPlan): IO[Changes] =
    // У каждого запуска свои результаты. Содержимое с одним хешем хранится один раз.
    IO.defer {
      val saved = ListBuffer.empty[WalkedFile]
      var blobs = Map.empty[String, Array[Byte]]
      val deleted = ListBuffer.empty[String]
      val failures = ListBuffer.empty[(String, AppError)]
      val actions = ListBuffer.empty[IO[Unit]]

      val files = ListBuffer.from(plan.report.newFiles)
      for (oldFile, currentFile) <- plan.report.changed do files += currentFile
      for file <- files do
        val read: IO[Unit] = readSource(meta, cfg, file).map {
          case Left(error) => failures += ((file.rel, error))
          case Right(bytes) =>
            saved += file
            blobs = blobs.updated(file.hash, bytes)
        }
        actions += read

      for record <- plan.report.deleted do
        val check: IO[Unit] = checkDeletion(meta, record).map {
          case Left(error) => failures += ((record.rel, error))
          case Right(_) => deleted += record.rel
        }
        actions += check

      actions.toList.sequence_.map { _ =>
        Changes(saved.toList, blobs, deleted.toList, failures.toList)
      }
    }

  private def summarize(meta: StorageMeta, plan: ScanPlan, changes: Changes,
                        comment: Option[String], timestamp: String): BackupResult =
    // Неудачная попытка чтения не должна стереть прежнюю копию.
    var snapshot = Map.empty[String, FileRef]
    var number = 1
    meta.lastVersion match
      case None => ()
      case Some(previous) =>
        snapshot = previous.snapshot
        number = previous.number + 1

    var newPaths = Set.empty[String]
    for file <- plan.report.newFiles do newPaths += file.rel
    val added = ListBuffer.empty[String]
    val modified = ListBuffer.empty[String]
    var totalBytes = 0L
    for file <- changes.saved do
      snapshot = snapshot.updated(file.rel, FileRef(Some(file.hash), file.size))
      if newPaths.contains(file.rel) then added += file.rel else modified += file.rel
      totalBytes += file.size

    for path <- changes.deleted do snapshot = snapshot.updated(path, FileRef(None, 0L))
    val renamed = ListBuffer.empty[(String, String)]
    for (oldFile, newFile) <- plan.report.renamed do
      if changes.deleted.contains(oldFile.rel) && added.contains(newFile.rel) then
        renamed += ((oldFile.rel, newFile.rel))

    val problems = ListBuffer.from(plan.problems)
    for (path, error) <- changes.failures do problems += error

    val version = VersionInfo(
      number = number, timestamp = timestamp, comment = comment,
      result = if problems.isEmpty then "success" else "partial",
      added = added.toList, modified = modified.toList, deleted = changes.deleted,
      renamed = renamed.toList, bytes = totalBytes, snapshot = snapshot
    )
    BackupResult(version, added.size, modified.size, changes.deleted.size, problems.size, totalBytes, problems.toList)

  private def updateSourceDates(meta: StorageMeta, plan: ScanPlan, changes: Changes,
                                timestamp: String): IO[List[Source]] =
    var failedSources = Set.empty[Int]
    for (path, error) <- changes.failures do
      Scanner.sourceIndexOf(path) match
        case Some(index) => failedSources += index
        case None => ()

    val actions = ListBuffer.empty[IO[Source]]
    for (source, index) <- meta.sources.zipWithIndex do
      if plan.scannedSources.contains(index) && !failedSources.contains(index) then
        val update = source.available.map { available =>
          if available then source.copy(lastBackup = Some(timestamp)) else source
        }
        actions += update
      else actions += IO.pure(source)
    actions.toList.sequence

  def backup(meta: StorageMeta, key: Option[String], cfg: Config, plan: ScanPlan,
             comment: Option[String]): IO[Either[AppError, (StorageMeta, BackupResult)]] =
    if cfg.maximumVersionsPerFile < 1 then
      IO.pure(Left(AppError.InvalidConfig("Максимальное количество версий меньше единицы")))
    else keyFor(meta, key) match
      case Left(error) => IO.pure(Left(error))
      case Right(actualKey) =>
        for
          changes <- readChanges(meta, cfg, plan)
          timestamp <- now()
          sources <- updateSourceDates(meta, plan, changes, timestamp)
          result = summarize(meta, plan, changes, comment, timestamp)
          next = meta.copy(versions = meta.versions :+ result.version, sources = sources)
          updated = retain(next, cfg.maximumVersionsPerFile)
          missing <- IO.blocking(Files.notExists(meta.containerPath))
          written <- if missing then IO.pure(Left(AppError.FileMissing(meta.containerPath.toString)))
                     else ContainerFile.write(updated, changes.blobs, actualKey, replacing = true)
        yield written.map(_ => (updated, result))

  private def checkBytes(stored: Array[Byte], hash: String, key: Option[String]): Either[AppError, Array[Byte]] =
    var bytes = stored
    key match
      case None => ()
      case Some(value) =>
        Crypto.decrypt(value, stored) match
          case Left(error) => return Left(error)
          case Right(decrypted) => bytes = decrypted

    val algorithm = if hash.length == 32 then "MD5" else "SHA-256"
    Crypto.hash(algorithm, bytes) match
      case Left(error) => Left(error)
      case Right(actual) =>
        if actual == hash then Right(bytes)
        else Left(AppError.DamagedStorage(s"Повреждён блок $hash"))

  private def plainBlob(zip: ZipFile, hash: String, key: Option[String]): IO[Either[AppError, Array[Byte]]] =
    val name = ContainerFile.BlobPrefix + hash
    ContainerFile.entryBytes(zip, name).map {
      case Left(error) => Left(error)
      case Right(stored) => checkBytes(stored, hash, key)
    }

  private def versionOf(meta: StorageMeta, number: Int): Either[AppError, VersionInfo] =
    meta.versions.find(version => version.number == number) match
      case None => Left(AppError.VersionNotFound(number))
      case Some(version) => Right(version)

  private case class RestoreTarget(path: Path, exists: Boolean)

  private def inspectTarget(dest: Path, rel: String): IO[Either[AppError, RestoreTarget]] =
    IO.blocking {
      val root = dest.toAbsolutePath.normalize
      val target = root.resolve(rel).normalize
      if Scanner.sourceIndexOf(rel).isEmpty || !target.startsWith(root) || target == root then
        Left(AppError.DamagedStorage(s"Путь выходит за каталог восстановления: $rel"))
      else
        var current = target
        while current != root && !Files.isSymbolicLink(current) do
          current = current.getParent
        if Files.isSymbolicLink(current) then Left(AppError.DamagedStorage(s"В пути восстановления есть ссылка: $rel"))
        else Right(RestoreTarget(target, Files.exists(target)))
    }.handleError(_ => Left(AppError.InvalidPath("Не удалось получить путь восстановления: " + rel)))

  private def findConflicts(paths: List[String], dest: Path, found: List[String]): IO[Either[AppError, List[String]]] =
    if paths.isEmpty then IO.pure(Right(found.sorted))
    else
      val path = paths.head
      inspectTarget(dest, path).flatMap {
        case Left(error) => IO.pure(Left(error))
        case Right(target) =>
          val conflicts = if target.exists then path :: found else found
          findConflicts(paths.tail, dest, conflicts)
      }

  def restoreConflicts(meta: StorageMeta, number: Int, dest: Path): IO[Either[AppError, List[String]]] =
    versionOf(meta, number) match
      case Left(error) => IO.pure(Left(error))
      case Right(version) =>
        val paths = ListBuffer.empty[String]
        for (path, file) <- version.snapshot do
          if file.hash.nonEmpty then paths += path
        findConflicts(paths.toList, dest, Nil)

  private def writeRestoredFile(target: Path, bytes: Array[Byte], overwrite: Boolean): IO[Unit] =
    IO.blocking {
      Files.createDirectories(target.getParent)
      val temp = Files.createTempFile(target.getParent, "restore-", ".tmp")
      try
        Files.write(temp, bytes)
        if overwrite then Files.move(temp, target, StandardCopyOption.REPLACE_EXISTING)
        else Files.move(temp, target)
        ()
      finally Files.deleteIfExists(temp)
    }

  private def restoreFile(zip: ZipFile, key: Option[String], dest: Path,
                          rel: String, hash: String, overwrite: Boolean): IO[Either[AppError, Boolean]] =
    inspectTarget(dest, rel).flatMap {
      case Left(error) => IO.pure(Left(error))
      case Right(target) if target.exists && !overwrite => IO.pure(Right(false))
      case Right(target) =>
        plainBlob(zip, hash, key).flatMap {
          case Left(error) => IO.pure(Left(error))
          case Right(bytes) =>
            writeRestoredFile(target.path, bytes, overwrite).attempt.map {
              case Right(_) => Right(true)
              case Left(_) => Left(AppError.RestoreFailed(rel))
            }
        }
    }

  private def restoreVersion(zip: ZipFile, version: VersionInfo, key: Option[String], dest: Path,
                             overwrite: List[String], skipExisting: Boolean): IO[RestoreResult] =
    val actions = ListBuffer.empty[IO[Either[AppError, Boolean]]]
    for path <- version.snapshot.keys.toList.sorted do
      val file = version.snapshot(path)
      file.hash match
        case None => () // Файл был удалён до создания этой версии.
        case Some(hash) =>
          val replace = !skipExisting || overwrite.contains(path)
          actions += restoreFile(zip, key, dest, path, hash, replace)

    actions.toList.sequence.map { results =>
      var restored = 0
      var skipped = 0
      val problems = ListBuffer.empty[AppError]
      for result <- results do
        result match
          case Right(written) =>
            if written then restored += 1 else skipped += 1
          case Left(error) =>
            skipped += 1
            problems += error
      RestoreResult(restored, skipped, problems.toList)
    }

  def restore(meta: StorageMeta, key: Option[String], versionNumber: Int,
              destDir: Path, overwrite: List[String] = Nil,
              skipExisting: Boolean = true): IO[Either[AppError, RestoreResult]] =
    val actualKey = keyFor(meta, key) match
      case Left(error) => return IO.pure(Left(error))
      case Right(value) => value
    val version = versionOf(meta, versionNumber) match
      case Left(error) => return IO.pure(Left(error))
      case Right(value) => value

    IO.blocking(Files.isDirectory(destDir)).flatMap { available =>
      if !available then IO.pure(Left(AppError.DestinationUnavailable(destDir.toString)))
      else
        val restoreFiles = ContainerFile.openZip(meta.containerPath).use { zip =>
          restoreVersion(zip, version, actualKey, destDir, overwrite, skipExisting)
        }
        restoreFiles.attempt.map {
          case Right(result) => Right(result)
          case Left(_) => Left(AppError.ReadFailed(meta.containerPath.toString))
        }
    }

  private def verifyArchive(zip: ZipFile, meta: StorageMeta, key: Option[String]): IO[VerifyResult] =
    IO.defer {
      var ok = 0
      val damaged = ListBuffer.empty[String]
      val missing = ListBuffer.empty[String]
      val actions = ListBuffer.empty[IO[Unit]]
      for hash <- ContainerFile.referencedHashes(meta) do
        val name = ContainerFile.BlobPrefix + hash
        val check: IO[Unit] = IO.blocking(zip.getEntry(name) == null).flatMap { absent =>
          if absent then IO.delay { missing += hash; () }
          else plainBlob(zip, hash, key).map {
            case Left(error) => damaged += hash
            case Right(bytes) => ok += 1
          }
        }
        actions += check

      actions.toList.sequence_.map { _ =>
        VerifyResult(ok, damaged.toList, missing.toList)
      }
    }

  def verify(meta: StorageMeta, key: Option[String]): IO[Either[AppError, VerifyResult]] =
    keyFor(meta, key) match
      case Left(error) => IO.pure(Left(error))
      case Right(actualKey) =>
        val checkAll = ContainerFile.openZip(meta.containerPath).use { zip =>
          verifyArchive(zip, meta, actualKey)
        }
        checkAll.attempt.map {
          case Left(_) => Left(AppError.ReadFailed(meta.containerPath.toString))
          case Right(result) => Right(result)
        }
