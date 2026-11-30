package backup

import cats.effect.IO
import java.nio.file.{FileSystems, Files, Path, Paths}
import scala.io.StdIn
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

// Один экземпляр обслуживает один запуск меню. None означает отмену или конец ввода.
private[backup] final class MenuInput:
  private var closed = false

  def isOpen: IO[Boolean] = IO { !closed }
  def stop(): IO[Unit] = IO { closed = true }

  def read(prompt: String): IO[Option[String]] = IO.blocking {
    if closed then None
    else
      print(prompt)
      Console.flush()
      val text = StdIn.readLine()
      if text == null then
        closed = true
        None
      else Some(text.trim)
  }

  def yes(question: String, default: Boolean = false): IO[Option[Boolean]] =
    val hint = if default then "Да" else "Нет"
    for
      _ <- IO.println(s"$question  1 — Да, 2 — Нет (Enter — $hint)")
      answer <- readYesOrNo(default)
    yield answer

  private def readYesOrNo(default: Boolean): IO[Option[Boolean]] =
    read("Ваш ответ: ").flatMap { answer =>
      answer.map(text => text.toLowerCase(java.util.Locale.ROOT)) match
        case None => IO.pure(None)
        case Some("") => IO.pure(Some(default))
        case Some("1" | "да") => IO.pure(Some(true))
        case Some("2" | "нет") => IO.pure(Some(false))
        case Some(_) =>
          for
            _ <- IO.println("Введите 1 (да), 2 (нет) или нажмите Enter.")
            next <- readYesOrNo(default)
          yield next
    }

  def sourceNumber(): IO[Option[Int]] =
    read("Номер источника (Enter — отмена): ").flatMap {
      case None | Some("") => IO.pure(None)
      case Some(text) =>
        Command.positiveInt(text) match
          case Some(number) => IO.pure(Some(number))
          case None =>
            for
              _ <- IO.println("Введите целый положительный номер. Enter — отмена.")
              number <- sourceNumber()
            yield number
    }

  private def parsePath(text: String): IO[Option[Path]] = IO.blocking {
    try Some(Paths.get(text).toAbsolutePath.normalize())
    catch
      case NonFatal(_) =>
        println("Неправильный путь.")
        None
  }

  def readPath(prompt: String): IO[Option[Path]] =
    read(prompt).flatMap {
      case None | Some("") => IO.pure(None)
      case Some(text) => parsePath(text)
    }

  def source(config: Config): IO[Option[Source]] =
    readPath("Путь к файлу или каталогу (Enter — отмена): ").flatMap {
      case None => IO.pure(None)
      case Some(path) =>
        for
          recursive <- yes("Копировать также вложенные папки?", true)
          exclusions <- read("Исключения через запятую (Enter — из конфигурации): ")
        yield
          (recursive, exclusions) match
            case (Some(includeSubdirs), Some(text)) =>
              val patterns = if text.isEmpty then config.defaultExclusions else text.split(",").toList.map(_.trim)
              Some(Source(path.toString, includeSubdirs, patterns))
            case _ => None
    }

  def chooseDirectory(): IO[Option[Path]] =
    for
      roots <- IO.blocking(FileSystems.getDefault.getRootDirectories.asScala.toList)
      _ <- IO.blocking {
        println("\nГде сохранить файл хранилища? Диски:")
        for (root, index) <- roots.zipWithIndex do println(s"${index + 1}. $root")
      }
      directory <- readDirectory(roots)
    yield directory

  private def readDirectory(roots: List[Path]): IO[Option[Path]] =
    read("Номер диска или полный путь к папке (Enter — отмена): ").flatMap {
      case None | Some("") => IO.pure(None)
      case Some(text) =>
        val candidate = Command.positiveInt(text) match
          case Some(number) => IO.pure(roots.lift(number - 1))
          case None => parsePath(text)
        for
          path <- candidate
          writable <- IO.blocking(path.exists(dir => Files.isDirectory(dir) && Files.isWritable(dir)))
          result <- if writable then IO.pure(path) else
            for
              _ <- IO.println("Укажите существующую папку, в которую можно записать файл.")
              retry <- readDirectory(roots)
            yield retry
        yield result
    }

  def storageName(directory: Path, defaultFile: String): IO[Option[(String, Path)]] =
    read("Название хранилища: ").flatMap {
      case None | Some("") => IO.pure(None)
      case Some(name) =>
        read(s"Имя файла (Enter — $defaultFile): ").flatMap {
          case None => IO.pure(None)
          case Some(text) =>
            val file = if text.isEmpty then defaultFile else text
            parsePath(directory.toString + "/" + file).map {
              case Some(path) => Some((name, path))
              case None => None
            }
        }
    }

  def version(meta: StorageMeta, selected: Option[Int]): IO[Option[Int]] =
    selected match
      case Some(_) => IO.pure(selected)
      case None =>
        for
          _ <- IO.blocking { for item <- meta.versions do println(item.summary) }
          answer <- read("Номер версии (Enter — последняя): ")
          number <- answer match
            case None => IO.pure(None)
            case Some("") => IO.pure(meta.lastVersion.map(_.number))
            case Some(text) =>
              Command.positiveInt(text) match
                case Some(n) => IO.pure(Some(n))
                case None => IO.println("Нужен целый положительный номер версии.").map(_ => None)
        yield number

  def overwrites(files: List[String], confirm: Boolean): IO[Option[List[String]]] =
    if !confirm then IO.pure(Some(files))
    else files match
      case Nil => IO.pure(Some(Nil))
      case file :: remaining =>
        yes(s"Файл $file уже существует. Заменить его?").flatMap {
          case None => IO.pure(None)
          case Some(false) => overwrites(remaining, confirm)
          case Some(true) =>
            overwrites(remaining, confirm).map {
              case Some(paths) => Some(file :: paths)
              case None => None
            }
        }
