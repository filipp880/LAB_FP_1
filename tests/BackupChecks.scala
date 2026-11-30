package backup

import cats.effect.{IO, IOApp, Resource}
import cats.syntax.all.*
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipFile, ZipOutputStream}
import scala.jdk.CollectionConverters.*
import scala.util.Using

object backupChecks extends IOApp.Simple:
  private def expectSuccess[A](action: IO[Either[AppError, A]]): IO[A] =
    action.map {
      case Right(value) => value
      case Left(error)  => throw new AssertionError(error.message)
    }

  private def tempDirectory: Resource[IO, Path] =
    Resource.make(IO.blocking(Files.createTempDirectory("backup-io-check-"))) { root =>
      IO.blocking {
        val paths = Using.resource(Files.walk(root))(_.iterator.asScala.toList)
        paths.sortBy(_.getNameCount).reverse.foreach(Files.delete)
      }
    }

  private def put(path: Path, content: String): IO[Unit] = IO.blocking {
    Files.createDirectories(path.getParent)
    Files.writeString(path, content, UTF_8)
    ()
  }

  private def read(path: Path): IO[String] = IO.blocking(Files.readString(path, UTF_8))

  private def readFiles(folder: Path, names: List[String]): IO[List[String]] =
    val actions = names.map(name => read(folder.resolve(name)))
    actions.sequence

  private def exists(path: Path): IO[Boolean] = IO.blocking(Files.exists(path))
  private def directory(path: Path): IO[Path] = IO.blocking(Files.createDirectories(path))

  private def check(name: String)(test: Path => IO[Unit]): IO[Unit] =
    for
      _ <- tempDirectory.use(test)
      _ <- IO.println(s"OK  $name")
    yield ()

  private def config(root: Path): Config = Config.Default.copy(
    logFile = root.resolve("backup.log").toString, keyDirectory = root.resolve("keys").toString,
    defaultExclusions = List("*.tmp", "cache"), maximumVersionsPerFile = 3
  )

  private def create(root: Path, sources: List[Path], key: Option[String] = None): IO[StorageMeta] =
    val sourceList = sources.map(path => Source(path.toString, true, Nil))
    expectSuccess(Container.create(root.resolve("data.store"), "Проверка", key.isDefined, key, sourceList))

  private def scan(meta: StorageMeta, cfg: Config): IO[ScanPlan] =
    expectSuccess(Scanner.scan(meta, cfg.hashAlgorithm, cfg.defaultExclusions))

  private def backup(meta: StorageMeta, cfg: Config, key: Option[String] = None): IO[StorageMeta] =
    for
      plan <- scan(meta, cfg)
      saved <- expectSuccess(Container.backup(meta, key, cfg, plan, None))
      (newMeta, _) = saved
    yield newMeta

  private def restore(meta: StorageMeta, version: Int, dest: Path, key: Option[String] = None): IO[RestoreResult] =
    for
      _ <- directory(dest)
      result <- expectSuccess(Container.restore(meta, key, version, dest))
    yield result

  private def archiveEntries(path: Path): IO[List[(String, Array[Byte])]] = IO.blocking {
    Using.resource(new ZipFile(path.toFile)) { zip =>
      zip.entries.asScala.map { entry =>
        entry.getName -> Using.resource(zip.getInputStream(entry))(_.readAllBytes())
      }.toList
    }
  }

  private def writeArchive(path: Path, entries: List[(String, Array[Byte])]): IO[Unit] = IO.blocking {
    Using.resource(new ZipOutputStream(Files.newOutputStream(path))) { zip =>
      entries.foreach { case (name, bytes) =>
        zip.putNextEntry(new ZipEntry(name))
        zip.write(bytes)
        zip.closeEntry()
      }
    }
  }

  private def deferredConfig(root: Path): IO[Unit] =
    val cfg = config(root)
    val path = root.resolve("config.json")
    val save = Config.save(path, cfg)
    val load = Config.load(path)
    for
      existsBeforeSave <- exists(path)
      beforeSave <- load
      _ <- expectSuccess(save)
      afterSave <- load
    yield
      assert(!existsBeforeSave)
      assert(beforeSave == Left(AppError.FileMissing(path.toString)))
      assert(afterSave == Right(cfg))

  private def repeatedActions(root: Path): IO[Unit] =
    val cfg = config(root)
    val logger = new Logger(cfg.logFile)
    val append = expectSuccess(logger.info("повтор"))
    val middle = expectSuccess(logger.info("середина"))
    val storePath = root.resolve("new.store")
    val createStore = Container.create(storePath, "Новый", false, None, Nil)
    val key = Crypto.generateKey()
    val file = root.resolve("пример.txt")
    val available = Source(file.toString, false, Nil).available
    val hash = Crypto.hash("SHA-256", file)
    for
      storeExistsBeforeCreate <- exists(storePath)
      logExistsBeforeAppend <- exists(root.resolve("backup.log"))
      _ <- expectSuccess(createStore)
      duplicate <- createStore
      _ <- append
      _ <- middle
      _ <- append
      lines <- read(root.resolve("backup.log"))
      firstKey <- key
      secondKey <- key
      absent <- available
      _ <- put(file, "первая запись")
      present <- available
      oldHash <- expectSuccess(hash)
      _ <- put(file, "вторая запись")
      newHash <- expectSuccess(hash)
    yield
      assert(!storeExistsBeforeCreate && !logExistsBeforeAppend)
      assert(duplicate.isLeft)
      val messages = lines.linesIterator.map(line => line.split(" \\[INFO\\] ")(1)).toList
      assert(messages == List("повтор", "середина", "повтор"))
      assert(firstKey != secondKey)
      assert(!absent && present && oldHash != newHash)

  private def configuration(root: Path): IO[Unit] =
    val cfg = config(root)
    val path = root.resolve("cfg.json")
    val invalid = List(cfg.copy(maximumVersionsPerFile = 0), cfg.copy(logFile = ""),
      cfg.copy(hashAlgorithm = "unknown"), cfg.copy(defaultExclusions = List("[bad")))
    val malformed = List("logFile" -> ujson.Null, "keyDirectory" -> ujson.Null,
      "defaultContainerName" -> ujson.Null, "hashAlgorithm" -> ujson.Null,
      "defaultExclusions" -> ujson.Null, "defaultExclusions" -> ujson.Arr(1),
      "defaultExclusions" -> ujson.Arr(ujson.Null), "defaultExclusions" -> ujson.Str("*.tmp"),
      "maximumVersionsPerFile" -> ujson.Str("10"), "checkOnStorageOpen" -> ujson.Str("yes"))
    val malformedChecks = for (field, replacement) <- malformed yield
      val json = Config.toJson(cfg)
      json(field) = replacement
      for
        _ <- put(path, ujson.write(json))
        result <- Config.load(path)
      yield assert(result.isLeft, field)

    for
      _ <- expectSuccess(Config.validate(cfg))
      keysExist <- exists(root.resolve("keys"))
      rejected <- invalid.map(Config.validate).sequence
      _ <- malformedChecks.sequence_
      _ <- put(root.resolve("file-instead-of-folder"), "текст")
      invalidKeyFolder = root.resolve("file-instead-of-folder/keys")
      cannotCreateKeys <- Config.validate(cfg.copy(keyDirectory = invalidKeyFolder.toString))
      _ <- put(path, "{broken")
      broken <- Config.load(path)
      badLog <- new Logger(root.toString).info("ошибка записи")
    yield
      assert(!keysExist && rejected.forall(_.isLeft) && broken.isLeft && badLog.isLeft)
      assert(cannotCreateKeys.isLeft)
      val commands = List("create", "open", "info", "sources", "scan", "backup", "versions", "restore", "verify", "reload", "exit")
      assert(commands.forall(Command.parse(_).isRight) && Command.parse("xyz").isLeft)
      assert(Command.parse("5") == Right(Command.Scan))
      assert(Command.parse("backup  первая   копия") == Right(Command.Backup(Some("первая копия"))))
      assert(Command.parse("restore 2") == Right(Command.Restore(Some(2))))
      assert(Command.parse("sources disable 3") == Right(Command.Sources(SourceAction.SetEnabled(3, false))))
      assert(Command.parse("sources edit 0").isLeft)

  private def versions(root: Path): IO[Unit] =
    val src = root.resolve("source")
    val cfg = config(root)
    val old = root.resolve("old")
    val latest = root.resolve("latest")
    for
      _ <- put(src.resolve("a.txt"), "A")
      _ <- put(src.resolve("b.txt"), "A")
      _ <- put(src.resolve("cache/file"), "A")
      _ <- put(src.resolve("ignore.tmp"), "A")
      _ <- put(src.resolve("sub/deep.txt"), "D")
      empty <- create(root, List(src))
      plan <- scan(empty, cfg)
      shallow <- scan(empty.copy(sources = empty.sources.map(_.copy(includeSubdirs = false))), cfg)
      first <- expectSuccess(Container.backup(empty, None, cfg, plan, Some("первая")))
      (meta, result) = first
      _ <- expectSuccess(Container.save(meta, None))
      reopened <- expectSuccess(Container.open(meta.containerPath, None))
      verified <- expectSuccess(Container.verify(reopened, None))
      quiet <- scan(reopened, cfg)
      _ <- put(src.resolve("copy.txt"), "A")
      second <- backup(reopened, cfg)
      entries <- archiveEntries(second.containerPath)
      _ <- put(src.resolve("a.txt"), "A2")
      _ <- IO.blocking(Files.delete(src.resolve("b.txt")))
      _ <- IO.blocking(Files.move(src.resolve("sub/deep.txt"), src.resolve("moved.txt")))
      changes <- scan(second, cfg)
      third <- backup(second, cfg)
      _ <- restore(third, 1, old)
      _ <- restore(third, 3, latest)
      oldFiles <- readFiles(old.resolve("s0"), List("a.txt", "b.txt", "sub/deep.txt"))
      latestFiles <- readFiles(latest.resolve("s0"), List("a.txt", "moved.txt"))
      gone <- exists(latest.resolve("s0/b.txt"))
      _ <- put(latest.resolve("s0/a.txt"), "local edits")
      conflicts <- expectSuccess(Container.restoreConflicts(third, 3, latest))
      _ <- expectSuccess(Container.restore(third, None, 3, latest))
      kept <- read(latest.resolve("s0/a.txt"))
      _ <- expectSuccess(Container.restore(third, None, 3, latest, List("s0/a.txt")))
      replaced <- read(latest.resolve("s0/a.txt"))
      absent <- Container.restore(third, None, 999, latest)
    yield
      assert(plan.report.newFiles.map(_.rel) == List("s0/a.txt", "s0/b.txt", "s0/sub/deep.txt"))
      assert(plan.report.totalNewBytes == 3 && shallow.report.newFiles.size == 2)
      assert(result.added == 3 && result.bytes == 3 && result.skipped == 0)
      assert(reopened == meta && reopened.sources.head.lastBackup.nonEmpty && quiet.report.isEmpty)
      val blobCount = entries.count { case (name, _) => name.startsWith("blobs/") }
      val changedPaths = for (_, file) <- changes.report.changed yield file.rel
      assert(verified == VerifyResult(2, Nil, Nil) && blobCount == 2)
      assert(changedPaths == List("s0/a.txt"))
      assert(changes.report.deleted.exists(_.rel == "s0/b.txt"))
      assert(changes.report.renamed.exists { case (from, to) => from.rel == "s0/sub/deep.txt" && to.rel == "s0/moved.txt" })
      assert(oldFiles == List("A", "A", "D") && latestFiles == List("A2", "D") && !gone)
      assert(conflicts.contains("s0/a.txt") && kept == "local edits" && replaced == "A2" && absent.isLeft)

  private def formats(root: Path): IO[Unit] =
    val path = root.resolve("data.store")
    def checkFormat(format: Int, meta: StorageMeta, entries: List[(String, Array[Byte])]): IO[Unit] =
      val invalid = StorageMeta.toJson(meta)
      invalid("format") = format
      val dest = root.resolve(s"format-$format.store")
      val replaced = for (name, bytes) <- entries yield
        if name == ContainerFile.MetaEntry then (name, ujson.write(invalid).getBytes(UTF_8))
        else (name, bytes)
      for
        _ <- writeArchive(dest, replaced)
        opened <- Container.open(dest, None)
      yield assert(opened == Left(AppError.DamagedStorage("Поддерживается только формат 2")))

    for
      _ <- put(root.resolve("file"), "содержимое")
      empty <- create(root, List(root.resolve("file")))
      meta <- backup(empty, config(root))
      entries <- archiveEntries(path)
      missing <- Container.open(root.resolve("absent.store"), None)
      _ <- put(root.resolve("broken.store"), "broken")
      broken <- Container.readMeta(root.resolve("broken.store"))
      _ <- checkFormat(1, meta, entries)
      _ <- checkFormat(3, meta, entries)
    yield
      val json = StorageMeta.toJson(meta)
      assert(json("format").num == 2 && !json.obj.contains("fileVersions"))
      assert(StorageMeta.fromJson(json, path) == Right(meta))
      json("fileVersions") = ujson.Obj()
      assert(StorageMeta.fromJson(json, path) == Right(meta))
      json.obj.remove("cipher")
      assert(StorageMeta.fromJson(json, path).isLeft)
      val incomplete = StorageMeta.toJson(meta)
      incomplete("sources").arr.head.obj.remove("removed")
      assert(StorageMeta.fromJson(incomplete, path).isLeft && missing.isLeft && broken.isLeft)

  private def protectedFiles(root: Path): IO[Unit] =
    val src = root.resolve("protected")
    val keys = src.resolve("keys")
    val log = src.resolve("backup.log")
    val cfg = config(root).copy(keyDirectory = keys.toString, logFile = log.toString, defaultExclusions = Nil)
    for
      key <- Crypto.generateKey()
      _ <- put(keys.resolve("secret.key"), key)
      _ <- put(log, "log")
      _ <- put(src.resolve("ordinary"), "copy")
      empty <- create(root, List(src))
      safe <- expectSuccess(Scanner.scan(empty, cfg.hashAlgorithm, Nil, List(keys, log, Config.defaultPath)))
      unfiltered <- scan(empty, cfg)
      saved <- expectSuccess(Container.backup(empty, None, cfg, unfiltered, None))
      (meta, result) = saved
      entries <- archiveEntries(meta.containerPath)
    yield
      assert(safe.report.newFiles.map(_.rel) == List("s0/ordinary"))
      assert(unfiltered.report.newFiles.exists(_.rel == "s0/keys/secret.key"))
      assert(result.skipped == 2 && result.added == 1)
      assert(!entries.exists { case (_, bytes) => new String(bytes, UTF_8).contains(key) })

  private def offline(root: Path): IO[Unit] =
    val src = root.resolve("source")
    val cfg = config(root)
    val file = src.resolve("old")
    for
      _ <- put(file, "копия")
      empty <- create(root, List(src))
      first <- backup(empty, cfg)
      disabled <- scan(first.copy(sources = first.sources.map(_.copy(enabled = false))), cfg)
      removed <- scan(first.copy(sources = first.sources.map(_.copy(removed = true, enabled = false))), cfg)
      _ <- IO.blocking(Files.delete(file))
      deletion <- scan(first, cfg)
      _ <- IO.blocking(Files.delete(src))
      unavailable <- scan(first, cfg)
      saved <- expectSuccess(Container.backup(first, None, cfg, deletion, None))
      (meta, result) = saved
    yield
      assert(disabled.report.deleted.isEmpty && removed.report.deleted.isEmpty)
      assert(unavailable.report.unavailableSources.nonEmpty && unavailable.report.deleted.isEmpty)
      assert(deletion.report.deleted.nonEmpty && result.deleted == 0)
      assert(result.problems.exists(_.isInstanceOf[AppError.SourceMissing]))
      assert(meta.lastVersion.flatMap(_.snapshot.get("s0/old")).exists(_.hash.nonEmpty))

  private def retention(root: Path): IO[Unit] =
    val src = root.resolve("source")
    val cfg = config(root).copy(maximumVersionsPerFile = 2)
    val dest = root.resolve("restore")
    def saveChange(meta: StorageMeta, content: String): IO[StorageMeta] =
      for
        _ <- put(src.resolve("file"), content)
        updated <- backup(meta, cfg.copy(hashAlgorithm = "MD5"))
      yield updated

    for
      _ <- put(src.resolve("untouched"), "constant")
      _ <- put(src.resolve("file"), "v0")
      empty <- create(root, List(src))
      first <- backup(empty, cfg)
      second <- saveChange(first, "v1")
      third <- saveChange(second, "v2")
      fourth <- saveChange(third, "v3")
      last <- saveChange(fourth, "v4")
      verified <- expectSuccess(Container.verify(last, None))
      restored <- restore(last, last.lastVersion.get.number, dest)
      current <- read(dest.resolve("s0/file"))
      stable <- read(dest.resolve("s0/untouched"))
    yield
      val hashes = for
        version <- last.versions
        file <- version.snapshot.get("s0/file")
        hash <- file.hash
      yield hash
      assert(hashes.distinct.size == 2)
      assert(verified.damaged.isEmpty && verified.missing.isEmpty && restored.problems.isEmpty)
      assert(current == "v4" && stable == "constant")

  private def encryption(root: Path): IO[Unit] =
    val file = root.resolve("secret.txt")
    val dest = root.resolve("restore")
    for
      _ <- put(file, "secret content")
      key <- Crypto.generateKey().map(Some(_))
      empty <- create(root, List(file), key)
      meta <- backup(empty, config(root), key)
      required <- Container.open(meta.containerPath, None)
      wrong <- Container.open(meta.containerPath, Some("wrong"))
      opened <- expectSuccess(Container.open(meta.containerPath, key))
      verified <- expectSuccess(Container.verify(opened, key))
      _ <- restore(opened, 1, dest, key)
      content <- read(dest.resolve("s0/secret.txt"))
      entries <- archiveEntries(meta.containerPath)
      corrupted = entries.map { case (name, bytes) =>
        name -> (if name.startsWith("blobs/") then bytes.updated(bytes.length - 1, (bytes.last ^ 1).toByte) else bytes)
      }
      _ <- writeArchive(meta.containerPath, corrupted)
      damaged <- expectSuccess(Container.verify(opened, key))
      _ <- put(dest.resolve("s0/secret.txt"), "local")
      failed <- expectSuccess(Container.restore(opened, key, 1, dest, List("s0/secret.txt")))
      local <- read(dest.resolve("s0/secret.txt"))
    yield
      assert(required == Left(AppError.KeyRequired) && wrong == Left(AppError.WrongKey))
      assert(opened.encrypted && verified.ok == 1 && content == "secret content")
      assert(damaged.damaged.nonEmpty && failed.problems.nonEmpty && local == "local")

  private def replacements(root: Path): IO[Unit] =
    val src = root.resolve("src")
    val item = src.resolve("item")
    val cfg = config(root)
    def checkFile(meta: StorageMeta, version: Int, name: String, expected: String): IO[Unit] =
      val destination = root.resolve(s"restore-$version")
      for
        _ <- restore(meta, version, destination)
        actual <- read(destination.resolve(name))
      yield assert(actual == expected)

    for
      _ <- put(item, "original")
      empty <- create(root, List(src))
      first <- backup(empty, cfg)
      _ <- IO.blocking(Files.delete(item))
      _ <- put(item.resolve("child"), "child")
      directories <- scan(first, cfg)
      second <- backup(first, cfg)
      _ <- IO.blocking(Files.delete(item.resolve("child")))
      _ <- IO.blocking(Files.delete(item))
      _ <- put(item, "again")
      files <- scan(second, cfg)
      third <- backup(second, cfg)
      _ <- IO.blocking(Files.delete(item))
      _ <- IO.blocking(Files.delete(src))
      _ <- put(src, "root file")
      fourth <- backup(third, cfg)
      _ <- checkFile(fourth, 1, "s0/item", "original")
      _ <- checkFile(fourth, 2, "s0/item/child", "child")
      _ <- checkFile(fourth, 3, "s0/item", "again")
      _ <- checkFile(fourth, 4, "s0/src", "root file")
    yield
      assert(directories.report.deleted.map(_.rel) == List("s0/item"))
      assert(files.report.deleted.map(_.rel) == List("s0/item/child"))

  private def partial(root: Path): IO[Unit] =
    val good = root.resolve("good")
    val changing = root.resolve("changing")
    val cfg = config(root)
    for
      _ <- put(good.resolve("ok"), "ok")
      _ <- put(changing.resolve("file"), "before")
      empty <- create(root, List(good, changing, root.resolve("offline")))
      plan <- scan(empty, cfg)
      _ <- put(changing.resolve("file"), "changed after scan")
      saved <- expectSuccess(Container.backup(empty, None, cfg, plan, None))
      (meta, result) = saved
      reopened <- expectSuccess(Container.open(meta.containerPath, None))
      version = meta.lastVersion.get
      invalid = version.copy(snapshot = Map("s0/../../outside.txt" -> version.snapshot("s0/ok")))
      invalidMeta = meta.copy(versions = List(invalid))
      dest <- directory(root.resolve("restore"))
      conflicts <- Container.restoreConflicts(invalidMeta, version.number, dest)
      restored <- expectSuccess(Container.restore(invalidMeta, None, version.number, dest))
      outside <- exists(root.resolve("outside.txt"))
    yield
      assert(result.added == 1 && result.problems.size == 2)
      assert(meta.sources.head.lastBackup.contains(result.version.timestamp) && meta.sources.tail.forall(_.lastBackup.isEmpty))
      assert(reopened.sources == meta.sources)
      assert(conflicts.isLeft && restored.restored == 0 && restored.problems.nonEmpty && !outside)

  private def mixedBackup(root: Path): IO[Unit] =
    val src = root.resolve("source")
    val cfg = config(root)
    val before = List("updated" -> "old", "deleted" -> "remove", "racing" -> "safe", "unchanged" -> "keep")
    val after = List("new" -> "new data", "updated" -> "changed", "racing" -> "safe", "unchanged" -> "keep")
    def checkVersion(meta: StorageMeta, version: Int, expected: List[(String, String)], absent: String): IO[Unit] =
      val dest = root.resolve(s"restore-$version")
      val source = dest.resolve("s0")
      val names = for (name, _) <- expected yield name
      val contents = for (_, content) <- expected yield content
      for
        result <- restore(meta, version, dest)
        actual <- readFiles(source, names)
        extra <- exists(source.resolve(absent))
      yield
        assert(result.restored == 4 && result.problems.isEmpty)
        assert(actual == contents && !extra)

    val writes = for (name, content) <- before yield put(src.resolve(name), content)
    for
      _ <- writes.sequence_
      empty <- create(root, List(src))
      first <- backup(empty, cfg)
      previous = first.copy(sources = first.sources.map(_.copy(lastBackup = Some("2000-01-01 00:00:00"))))
      _ <- expectSuccess(Container.save(previous, None))
      _ <- put(src.resolve("new"), "new data")
      _ <- put(src.resolve("updated"), "changed")
      _ <- IO.blocking(Files.delete(src.resolve("deleted")))
      _ <- put(src.resolve("racing"), "planned")
      plan <- scan(previous, cfg)
      _ <- put(src.resolve("racing"), "changed after scan")
      saved <- expectSuccess(Container.backup(previous, None, cfg, plan, None))
      (meta, result) = saved
      reopened <- expectSuccess(Container.open(meta.containerPath, None))
      verified <- expectSuccess(Container.verify(reopened, None))
      _ <- checkVersion(reopened, 1, before, "new")
      _ <- checkVersion(reopened, 2, after, "deleted")
    yield
      assert((result.added, result.updated, result.deleted, result.skipped, result.bytes) == (1, 1, 1, 1, 15L))
      assert(result.version.added == List("s0/new") && result.version.modified == List("s0/updated"))
      assert(result.version.deleted == List("s0/deleted") && result.version.renamed.isEmpty)
      assert(result.problems == List(AppError.FileChanged(src.resolve("racing").toString)))
      assert(meta.sources == previous.sources && reopened == meta && verified == VerifyResult(6, Nil, Nil))

  def run: IO[Unit] =
    val checks = List(
      check("Когда IO читает и записывает настройки")(deferredConfig),
      check("Повторное выполнение записи, генерации ключа и проверки файла")(repeatedActions),
      check("Настройки, ошибки ввода и команды")(configuration),
      check("Сканирование, версии, дедупликация и конфликты восстановления")(versions),
      check("Совместимость формата 2 и отказ от повреждённых архивов")(formats),
      check("Исключение ключей, журнала и служебных файлов")(protectedFiles),
      check("Отключение источника между сканированием и записью")(offline),
      check("Лимит истории и смена алгоритма хеширования")(retention),
      check("Шифрование, проверка ключа и восстановление повреждённого блока")(encryption),
      check("Замена файла каталогом и обратно")(replacements),
      check("Частичная копия и проверка пути восстановления")(partial),
      check("Смешанные изменения и восстановление двух снимков")(mixedBackup)
    )
    checks.sequence_
