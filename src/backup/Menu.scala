package backup

import cats.effect.IO
import cats.syntax.foldable.*
import java.nio.file.{Files, Path, Paths, StandardOpenOption}

object Menu:
  def run(config: Config): IO[Unit] =
    // Каждый запуск IO создаёт новое меню со своим состоянием.
    IO.defer(new Menu(config).run())

  val help = """1. Создать новое хранилище
2. Открыть существующее хранилище
3. Сведения о хранилище
4. Выбрать файлы и папки для копирования
5. Показать изменения файлов
6. Сохранить резервную копию
7. Показать сохранённые версии
8. Восстановить файлы из копии
9. Проверить целостность копий
10. Перезагрузить настройки из backup.json
11. Показать меню
0. Выйти из программы
Можно также вводить команды: create, open, info, sources, scan,
backup [комментарий], versions, restore [номер], verify, reload, exit."""

final class Menu private (initialConfig: Config):
  private val input = new MenuInput
  private var config = initialConfig
  private var opened: Option[StorageMeta] = None
  private var currentKey: Option[String] = None

  private def run(): IO[Unit] =
    for
      _ <- event("Запуск приложения; конфигурация загружена и проверена")
      // Не записываем текст неожиданного исключения в журнал: в нём может быть ввод пользователя.
      _ <- mainLoop().handleErrorWith(_ => showError(AppError.InternalError))
      _ <- event("Завершение приложения")
    yield ()

  private def mainLoop(): IO[Unit] =
    input.isOpen.flatMap { active =>
      if active then mainStep().flatMap(_ => mainLoop()) else IO.unit
    }

  private def mainStep(): IO[Unit] =
    for
      _ <- IO.blocking {
        println("\n=== РЕЗЕРВНОЕ КОПИРОВАНИЕ ===")
        opened match
          case Some(meta) => println(s"Открыто хранилище: ${meta.name}")
          case None => println("Хранилище не открыто. Начните с пункта 1 или 2.")
        println(Menu.help)
      }
      answer <- input.read("Выберите пункт (0–11): ")
      _ <- answer match
        case None | Some("") => IO.unit
        case Some(line) =>
          Command.parse(line) match
            case Left(problem) => showError(problem)
            case Right(command) => execute(command)
    yield ()

  private def execute(command: Command): IO[Unit] = IO.defer {
    command match
      case Command.Exit => input.stop()
      case Command.Help => IO.println(Menu.help)
      case Command.Create => create()
      case Command.Open => open()
      case Command.Reload => reload()
      case _ => opened match
        case None => showError(AppError.NoStorage)
        case Some(meta) => command match
          case Command.Info => info(meta)
          case Command.Sources(action) => changeSources(meta, action)
          case Command.Scan => scan(meta).map(_ => ())
          case Command.Backup(comment) => backup(meta, comment)
          case Command.Versions => showVersions(meta)
          case Command.Restore(version) => restore(meta, version)
          case Command.Verify => verify(meta)
          case _ => IO.unit
  }

  private def reload(): IO[Unit] =
    Config.load(Config.defaultPath).flatMap {
      case Left(problem) => showError(problem)
      case Right(next) =>
        for
          _ <- IO { config = next }
          _ <- event("Конфигурация загружена и проверена повторно")
          _ <- IO.println("Конфигурация перезагружена.")
        yield ()
    }

  private def event(message: String): IO[Unit] = IO.defer {
    new Logger(config.logFile).info(message).flatMap {
      case Right(_) => IO.unit
      case Left(problem) => IO.blocking(Console.err.println(problem.message))
    }
  }

  private def showError(problem: AppError): IO[Unit] =
    for
      _ <- IO.println(problem.message)
      _ <- event(s"Ошибка: ${problem.message}")
    yield ()

  // Если операция не удалась, показываем причину и возвращаем None.
  private def checked[A](action: IO[Either[AppError, A]]): IO[Option[A]] =
    action.flatMap {
      case Right(value) => IO.pure(Some(value))
      case Left(problem) => showError(problem).map(_ => None)
    }

  private def info(meta: StorageMeta): IO[Unit] = IO.blocking {
    println(s"Хранилище: ${meta.name}\nФайл: ${meta.containerPath}")
    println(s"Шифрование: ${if meta.encrypted then "включено" else "выключено"}")
    println(s"Источников: ${meta.sources.count(source => !source.removed)}")
    println(s"Последняя копия: ${meta.lastVersion.map(_.timestamp).getOrElse("нет")}")
    println(s"Сохранённых версий: ${meta.versions.size}")
  }

  private def sources(meta: StorageMeta): IO[Unit] =
    val actions = for
      (source, index) <- meta.sources.zipWithIndex
      if !source.removed
    yield printSource(source, index + 1)
    if actions.isEmpty then IO.println("Источников пока нет.")
    else actions.sequence_

  private def printSource(source: Source, number: Int): IO[Unit] =
    for
      status <- source.status
      _ <- IO.blocking {
        val nested = if source.includeSubdirs then "да" else "нет"
        val enabled = if source.enabled then "да" else "нет"
        println(s"$number. ${source.path}")
        println(s"   Вложенные папки: $nested; копировать: $enabled; $status")
        println(s"   Исключения: ${source.exclusions.mkString(", ")}; последняя копия: ${source.lastBackup.getOrElse("нет")}")
      }
    yield ()

  private def readSource(): IO[Option[Source]] = IO.defer {
    input.source(config).flatMap {
      case None => IO.pure(None)
      case Some(source) => checked(Source.validate(source))
    }
  }

  private def readSources(): IO[Option[List[Source]]] =
    readSource().flatMap {
      case None => IO.pure(None)
      case Some(source) =>
        input.yes("Добавить ещё файл или папку?").flatMap {
          case None => IO.pure(None)
          case Some(false) => IO.pure(Some(List(source)))
          case Some(true) =>
            readSources().map {
              case Some(items) => Some(source :: items)
              case None => None
            }
        }
    }

  private def saveSources(meta: StorageMeta, updated: List[Source]): IO[Unit] = IO.defer {
    val next = meta.copy(sources = updated)
    Container.save(next, currentKey).flatMap {
      case Left(problem) => showError(problem)
      case Right(_) =>
        for
          _ <- IO { opened = Some(next) }
          _ <- event("Изменение списка источников")
          _ <- sources(next)
        yield ()
    }
  }

  private def changeSources(meta: StorageMeta, action: SourceAction): IO[Unit] =
    action match
      case SourceAction.Menu => sourcesMenu()
      case SourceAction.ListAll => sources(meta)
      case SourceAction.Add =>
        readSource().flatMap {
          case None => IO.unit
          case Some(source) => saveSources(meta, meta.sources :+ source)
        }
      case SourceAction.Edit(number) => editSource(meta, number, action)
      case SourceAction.Remove(number) => editSource(meta, number, action)
      case SourceAction.SetEnabled(number, _) => editSource(meta, number, action)

  private def editSource(meta: StorageMeta, number: Int, action: SourceAction): IO[Unit] =
    meta.sources.lift(number - 1) match
      case Some(old) if !old.removed =>
        action match
          case SourceAction.Edit(_) =>
            readSource().flatMap {
              case None => IO.unit
              case Some(source) =>
                val lastBackup = if source.path == old.path then old.lastBackup else None
                val updated = source.copy(enabled = old.enabled, lastBackup = lastBackup)
                saveSources(meta, meta.sources.updated(number - 1, updated))
            }
          case SourceAction.Remove(_) =>
            saveSources(meta, meta.sources.updated(number - 1, old.copy(removed = true, enabled = false)))
          case SourceAction.SetEnabled(_, enabled) =>
            saveSources(meta, meta.sources.updated(number - 1, old.copy(enabled = enabled)))
          case _ => IO.unit
      case _ => showError(AppError.SourceNotFound(number))

  private def sourcesMenu(): IO[Unit] =
    input.isOpen.flatMap { active =>
      if !active then IO.unit
      else opened match
        case None => showError(AppError.NoStorage)
        case Some(meta) =>
          for
            _ <- IO.println("\n=== ФАЙЛЫ И ПАПКИ ДЛЯ КОПИРОВАНИЯ ===")
            _ <- sources(meta)
            _ <- IO.println("\n1. Добавить файл или папку\n2. Изменить источник\n3. Удалить из списка\n4. Включить копирование\n5. Отключить копирование\n0. Назад в главное меню")
            choice <- input.read("Выберите действие (0–5): ")
            _ <- choice match
              case None | Some("0" | "") => IO.unit
              case Some(text) => sourceChoice(meta, text).flatMap(_ => sourcesMenu())
          yield ()
    }

  private def sourceChoice(meta: StorageMeta, choice: String): IO[Unit] =
    choice match
      case "1" => changeSources(meta, SourceAction.Add)
      case "2" | "3" | "4" | "5" =>
        input.sourceNumber().flatMap {
          case None => IO.unit
          case Some(number) =>
            val action = choice match
              case "2" => SourceAction.Edit(number)
              case "3" => SourceAction.Remove(number)
              case "4" => SourceAction.SetEnabled(number, true)
              case _ => SourceAction.SetEnabled(number, false)
            changeSources(meta, action)
        }
      case _ => IO.println("Такого пункта нет. Выберите номер от 0 до 5.")

  private def create(): IO[Unit] =
    for
      _ <- IO.println("\n=== СОЗДАНИЕ ХРАНИЛИЩА ===")
      _ <- event("Обнаружение доступных устройств")
      directory <- input.chooseDirectory()
      target <- directory match
        case None => IO.pure(None)
        case Some(path) => input.storageName(path, config.defaultContainerName)
      _ <- target match
        case None => IO.unit
        case Some((name, path)) => chooseEncryption(name, path)
    yield ()

  private def chooseEncryption(name: String, path: Path): IO[Unit] =
    IO.blocking(Files.exists(path)).flatMap { exists =>
      if exists then showError(AppError.FileExists(path.toString))
      else
        input.yes("Зашифровать копии? Для открытия потребуется ключ.").flatMap {
          case None => IO.unit
          case Some(false) => createStorage(name, path, None)
          case Some(true) =>
            newKey(name).flatMap {
              case None => IO.unit
              case Some(key) => createStorage(name, path, Some(key))
            }
        }
    }

  private def createStorage(name: String, path: Path, key: Option[String]): IO[Unit] =
    for
      addSources <- input.yes("Добавить файлы или папки для копирования сейчас?", true)
      initial <- addSources match
        case None => IO.pure(None)
        case Some(false) => IO.pure(Some(List.empty[Source]))
        case Some(true) => readSources()
      created <- initial match
        case None => IO.pure(None)
        case Some(items) => checked(Container.create(path, name, key.nonEmpty, key, items))
      _ <- created match
        case None => IO.unit
        case Some(meta) =>
          for
            _ <- selectStorage(meta, key)
            _ <- event("Создание хранилища")
            _ <- IO.println("Хранилище создано.")
            _ <- info(meta)
          yield ()
    yield ()

  private def selectStorage(meta: StorageMeta, key: Option[String]): IO[Unit] = IO {
    opened = Some(meta)
    currentKey = key
  }

  private def keyFile(config: Config, name: String): Path =
    val safeName = name.replaceAll("[\\\\/:*?\"<>|]", "_")
    Paths.get(config.keyDirectory).resolve(safeName + ".key")

  private def newKey(name: String): IO[Option[String]] =
    for
      key <- Crypto.generateKey()
      _ <- IO.println(s"Как хранить ключ?\n1. Сохранить в каталоге ${config.keyDirectory}\n2. Показать ключ, чтобы вы сохранили его сами")
      choice <- input.read("Выберите 1 или 2 (Enter — отмена): ")
      result <- choice match
        case Some("1") => saveNewKey(config, name, key)
        case Some("2") =>
          for
            _ <- IO.println(s"Ключ: $key\nПрограмма его не сохранит. Без ключа открыть хранилище невозможно.")
            saved <- input.yes("Вы сохранили показанный ключ?")
          yield if saved.contains(true) then Some(key) else None
        case None | Some("") => IO.pure(None)
        case _ => IO.println("Нужно выбрать 1 или 2.").map(_ => None)
    yield result

  private def saveNewKey(config: Config, name: String, key: String): IO[Option[String]] =
    val write = IO.blocking {
      val file = keyFile(config, name)
      Files.createDirectories(file.toAbsolutePath.getParent)
      Files.writeString(file, key, StandardOpenOption.CREATE_NEW)
    }
    write.attempt.flatMap {
      case Right(file) =>
        IO.println(s"Ключ сохранён: $file. Потеря ключа сделает хранилище недоступным.").map(_ => Some(key))
      case Left(_) => showError(AppError.WriteFailed(config.keyDirectory)).map(_ => None)
    }

  private def open(): IO[Unit] =
    for
      target <- input.readPath("Путь к файлу хранилища (Enter — отмена): ")
      header <- target match
        case Some(path) => checked(Container.readMeta(path))
        case None => IO.pure(None)
      _ <- (target, header) match
        case (Some(path), Some(meta)) =>
          if meta.encrypted then openEncrypted(path, meta.name) else openStorage(path, None)
        case _ => IO.unit
    yield ()

  private def openEncrypted(path: Path, name: String): IO[Unit] =
    for
      entered <- input.read("Ключ доступа (Enter — загрузить сохранённый ключ): ")
      key <- entered match
        case Some("") => savedKey(name)
        case _ => IO.pure(entered)
      _ <- key match
        case Some(value) => openStorage(path, Some(value))
        case None => IO.unit
    yield ()

  private def savedKey(name: String): IO[Option[String]] =
    IO.blocking(Files.readString(keyFile(config, name)).trim).attempt.flatMap {
      case Right(key) => IO.pure(Some(key))
      case Left(_) => showError(AppError.ReadFailed(config.keyDirectory)).map(_ => None)
    }

  private def openStorage(path: Path, key: Option[String]): IO[Unit] =
    Container.open(path, key).flatMap {
      case Left(problem) => showError(problem)
      case Right(meta) =>
        for
          _ <- selectStorage(meta, key)
          _ <- event("Открытие хранилища")
          _ <- info(meta)
          _ <- if config.checkOnStorageOpen then scan(meta).map(_ => ()) else IO.unit
        yield ()
    }

  private def printChanges(report: ChangeReport): IO[Unit] = IO.blocking {
    println(s"Новые: ${report.newFiles.size}; изменённые: ${report.changed.size}; удалённые: ${report.deleted.size}; переименованные: ${report.renamed.size}")
    println(s"Недоступные источники: ${report.unavailableSources.size}; ошибки чтения: ${report.unreadable.size}; новых данных: ${report.totalNewBytes} байт")
    for file <- report.newFiles do println(s"+ ${file.rel}")
    for (_, file) <- report.changed do println(s"~ ${file.rel}")
    for file <- report.deleted do println(s"- ${file.rel}")
    for (old, file) <- report.renamed do println(s"${old.rel} -> ${file.rel}")
    report.unavailableSources.foreach(println)
    report.unreadable.foreach(println)
  }

  private def scan(meta: StorageMeta): IO[Option[ScanPlan]] =
    for
      _ <- event("Начало проверки изменений")
      protectedPaths = List(Paths.get(config.keyDirectory), Paths.get(config.logFile), Config.defaultPath)
      result <- checked(Scanner.scan(meta, config.hashAlgorithm, config.defaultExclusions, protectedPaths))
      _ <- result match
        case None => IO.unit
        case Some(plan) =>
          val report = plan.report
          for
            _ <- printChanges(report)
            _ <- plan.problems.map(problem => event(s"Ошибка: ${problem.message}")).sequence_
            _ <- event(s"Проверка завершена: новые=${report.newFiles.size}, изменённые=${report.changed.size}, удалённые=${report.deleted.size}, ошибки=${plan.problems.size}")
          yield ()
    yield result

  private def backup(meta: StorageMeta, comment: Option[String]): IO[Unit] =
    val note = comment match
      case Some(_) => IO.pure(comment)
      case None => input.read("Комментарий к копии (Enter — без комментария): ")
    for
      answer <- note
      plan <- answer match
        case None => IO.pure(None)
        case Some(_) => scan(meta)
      _ <- plan match
        case None => IO.unit
        case Some(changes) if changes.report.isEmpty => IO.println("Изменений нет.")
        case Some(changes) =>
          val allow =
            if config.confirmBeforeBackup then input.yes("Сохранить эти изменения в резервную копию?")
            else IO.pure(Some(true))
          allow.flatMap {
            case Some(true) => saveVersion(meta, changes, answer.filter(_.nonEmpty))
            case _ => IO.unit
          }
    yield ()

  private def saveVersion(meta: StorageMeta, plan: ScanPlan, comment: Option[String]): IO[Unit] =
    for
      _ <- event("Начало резервного копирования")
      saved <- Container.backup(meta, currentKey, config, plan, comment)
      _ <- saved match
        case Left(problem) => showError(problem)
        case Right((next, result)) =>
          for
            _ <- IO { opened = Some(next) }
            _ <- IO.println(s"Версия ${result.version.number}: добавлено ${result.added}, обновлено ${result.updated}, удалено ${result.deleted}, пропущено ${result.skipped}, записано ${result.bytes} байт")
            _ <- result.problems.map(showError).sequence_
            _ <- event(s"Копирование завершено; новая версия ${result.version.number}; успешно=${result.added + result.updated}, пропущено=${result.skipped}")
          yield ()
    yield ()

  private def showVersions(meta: StorageMeta): IO[Unit] = IO.blocking {
    if meta.versions.isEmpty then println("Копий пока нет. Создайте первую через пункт 6.")
    else meta.versions.foreach(version => println(version.summary))
  }

  private def restore(meta: StorageMeta, selected: Option[Int]): IO[Unit] =
    if meta.versions.isEmpty then showError(AppError.NoVersions)
    else
      input.version(meta, selected).flatMap {
        case None => IO.unit
        case Some(number) =>
          for
            _ <- IO.blocking {
              for version <- meta.versions.find(_.number == number) do
                println(s"Результат сохранения версии: ${version.result}")
            }
            directory <- input.readPath("Каталог восстановления (Enter — отмена): ")
            _ <- directory match
              case None => IO.unit
              case Some(path) => restoreVersion(meta, number, path)
          yield ()
      }

  private def restoreVersion(meta: StorageMeta, number: Int, path: Path): IO[Unit] =
    for
      directory <- IO.blocking(Files.createDirectories(path)).attempt
      conflicts <- directory match
        case Left(_) => showError(AppError.DirectoryCreateFailed(path.toString)).map(_ => None)
        case Right(_) => checked(Container.restoreConflicts(meta, number, path))
      overwrite <- conflicts match
        case None => IO.pure(None)
        case Some(files) => input.overwrites(files, config.confirmBeforeRestoreOverwrite)
      restored <- overwrite match
        case None => IO.pure(None)
        case Some(files) => checked(Container.restore(meta, currentKey, number, path, files))
      _ <- restored match
        case None => IO.unit
        case Some(result) =>
          for
            _ <- IO.println(s"Восстановлено: ${result.restored}; пропущено: ${result.skipped}")
            _ <- result.problems.map(showError).sequence_
            _ <- event(s"Восстановление версии $number: успешно=${result.restored}, пропущено=${result.skipped}")
          yield ()
    yield ()

  private def verify(meta: StorageMeta): IO[Unit] = IO.defer {
    Container.verify(meta, currentKey).flatMap {
      case Left(problem) => showError(problem)
      case Right(result) =>
        for
          _ <- IO.blocking {
            println(s"Целых блоков: ${result.ok}; повреждено: ${result.damaged.size}; отсутствует: ${result.missing.size}")
            for hash <- result.damaged do println(s"Повреждён: $hash")
            for hash <- result.missing do println(s"Отсутствует: $hash")
          }
          _ <- event(s"Проверка целостности: целых=${result.ok}, повреждений=${result.damaged.size + result.missing.size}")
        yield ()
    }
  }
