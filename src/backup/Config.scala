package backup

import cats.effect.IO
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, NoSuchFileException, Path, Paths}
import scala.util.control.NonFatal

case class Config(
    logFile: String,
    keyDirectory: String,
    defaultContainerName: String,
    checkOnStorageOpen: Boolean,
    confirmBeforeBackup: Boolean,
    confirmBeforeRestoreOverwrite: Boolean,
    maximumVersionsPerFile: Int,
    hashAlgorithm: String,
    defaultExclusions: List[String]
)

object Config:
  val Default = Config(
    logFile = "backup.log",
    keyDirectory = "keys",
    defaultContainerName = "backup.store",
    checkOnStorageOpen = true,
    confirmBeforeBackup = true,
    confirmBeforeRestoreOverwrite = true,
    maximumVersionsPerFile = 10,
    hashAlgorithm = "SHA-256",
    defaultExclusions = List("*.tmp", "*.log", "cache", "node_modules")
  )
  val defaultPath: Path = Paths.get("backup.json")

  // str читает строку JSON, bool — логическое значение, num — число.
  private def parse(text: String): Either[AppError, Config] =
    try
      val json = ujson.read(text)
      val maximum = json("maximumVersionsPerFile").num
      val wholeNumber = maximum.toInt
      val exclusions = ModelJson.readStrings(json("defaultExclusions"))
      if maximum != wholeNumber.toDouble then
        Left(AppError.InvalidConfig("Число версий должно быть целым Int"))
      else
        val config = Config(
          logFile = json("logFile").str,
          keyDirectory = json("keyDirectory").str,
          defaultContainerName = json("defaultContainerName").str,
          checkOnStorageOpen = json("checkOnStorageOpen").bool,
          confirmBeforeBackup = json("confirmBeforeBackup").bool,
          confirmBeforeRestoreOverwrite = json("confirmBeforeRestoreOverwrite").bool,
          maximumVersionsPerFile = wholeNumber,
          hashAlgorithm = json("hashAlgorithm").str,
          defaultExclusions = exclusions
        )
        Right(config)
    catch case NonFatal(_) => Left(AppError.InvalidConfig("Неправильный формат JSON или тип поля"))

  def toJson(config: Config): ujson.Value =
    val json = ujson.Obj()
    json("logFile") = config.logFile
    json("keyDirectory") = config.keyDirectory
    json("defaultContainerName") = config.defaultContainerName
    json("checkOnStorageOpen") = config.checkOnStorageOpen
    json("confirmBeforeBackup") = config.confirmBeforeBackup
    json("confirmBeforeRestoreOverwrite") = config.confirmBeforeRestoreOverwrite
    json("maximumVersionsPerFile") = config.maximumVersionsPerFile
    json("hashAlgorithm") = config.hashAlgorithm
    json("defaultExclusions") = ujson.Arr.from(config.defaultExclusions)
    json

  private def readConfig(path: Path): IO[Either[AppError, Config]] = IO.blocking {
    try parse(Files.readString(path, UTF_8))
    catch
      case _: NoSuchFileException => Left(AppError.FileMissing(path.toString))
      case NonFatal(_) => Left(AppError.ReadFailed(path.toString))
  }

  def load(path: Path): IO[Either[AppError, Config]] =
    readConfig(path).flatMap {
      case Left(error) => IO.pure(Left(error))
      case Right(config) =>
        validate(config).map {
          case Left(error) => Left(error)
          case Right(_) => Right(config)
        }
    }

  def validate(config: Config): IO[Either[AppError, Unit]] =
    validateFields(config) match
      case Left(error) => IO.pure(Left(error))
      case Right(_) => validatePaths(config)

  private def validateFields(config: Config): Either[AppError, Unit] =
    if config.logFile.trim.isEmpty then Left(AppError.InvalidConfig("Путь к журналу не указан"))
    else if config.keyDirectory.trim.isEmpty then Left(AppError.InvalidConfig("Каталог для ключей не указан"))
    else if config.defaultContainerName.trim.isEmpty then Left(AppError.InvalidConfig("Имя контейнера не указано"))
    else if config.maximumVersionsPerFile < 1 then Left(AppError.InvalidConfig("Максимальное количество версий меньше единицы"))
    else
      Crypto.normalize(config.hashAlgorithm) match
        case Left(error) => Left(error)
        case Right(_) =>
          val invalid = config.defaultExclusions.find(pattern => !Glob.isValidPattern(pattern))
          invalid match
            case Some(pattern) => Left(AppError.InvalidPattern(pattern))
            case None => Right(())

  private def validatePaths(config: Config): IO[Either[AppError, Unit]] = IO.blocking {
    try
      val log = Paths.get(config.logFile)
      val keys = Paths.get(config.keyDirectory).toAbsolutePath.normalize()
      val name = config.defaultContainerName
      val invalidName = name.contains("/") || name.contains("\\") || name == "." || name == ".."
      if invalidName then
        Left(AppError.InvalidConfig("Имя контейнера должно быть именем файла без каталога"))
      else if Files.exists(keys) && !Files.isDirectory(keys) then
        Left(AppError.InvalidConfig("По пути каталога ключей находится файл"))
      else if Files.isDirectory(log) then
        Left(AppError.InvalidConfig("Вместо файла журнала указан каталог"))
      else if Files.isDirectory(keys) then Right(())
      else
        // Папки ключей пока нет. Проверяем, можно ли создать её в ближайшей существующей папке.
        var parent = keys
        while parent != parent.getRoot && Files.notExists(parent) do
          parent = parent.getParent
        if Files.isDirectory(parent) && Files.isWritable(parent) then Right(())
        else Left(AppError.InvalidConfig("Невозможно создать каталог для ключей"))
    catch case NonFatal(_) => Left(AppError.InvalidConfig("Некорректный путь в настройках"))
  }

  def save(path: Path, config: Config): IO[Either[AppError, Unit]] =
    validate(config).flatMap {
      case Left(error) => IO.pure(Left(error))
      case Right(_) => writeConfig(path, config)
    }

  private def writeConfig(path: Path, config: Config): IO[Either[AppError, Unit]] = IO.blocking {
    try
      val text = ujson.write(toJson(config), indent = 2)
      Files.writeString(path, text, UTF_8)
      Right(())
    catch case NonFatal(_) => Left(AppError.WriteFailed(path.toString))
  }
