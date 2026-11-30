package backup

import java.nio.file.Path
import scala.util.control.NonFatal

object ModelJson:
  def optionalText(value: Option[String]): ujson.Value = value match
    case Some(text) => ujson.Str(text)
    case None => ujson.Null

  def readOptionalText(value: ujson.Value): Option[String] =
    if value == ujson.Null then None else Some(value.str)

  def readStrings(array: ujson.Value): List[String] =
    array.arr.toList.map(item => item.str)

// hash = None — маркер удаления в снимке.
case class FileRef(hash: Option[String], size: Long)

case class VersionInfo(
    number: Int,
    timestamp: String,
    comment: Option[String],
    result: String,
    added: List[String],
    modified: List[String],
    deleted: List[String],
    renamed: List[(String, String)],
    bytes: Long,
    snapshot: Map[String, FileRef]
):
  def summary: String =
    s"$number  $timestamp  +${added.size}  ~${modified.size}  -${deleted.size}  $result  ${comment.getOrElse("")}"

case class StorageMeta(
    name: String,
    containerPath: Path,
    encrypted: Boolean,
    keyCheck: Option[String],
    created: String,
    sources: List[Source],
    versions: List[VersionInfo],
    cipher: String = "AES/GCM/NoPadding"
):
  def lastVersion: Option[VersionInfo] =
    // При пустой истории результат None, иначе берём версию с самым большим номером.
    versions.maxByOption(version => version.number)

object StorageMeta:
  private def versionToJson(version: VersionInfo): ujson.Value =
    val snapshot = ujson.Obj()
    for (path, file) <- version.snapshot do
      val record = ujson.Obj()
      record("hash") = ModelJson.optionalText(file.hash)
      record("size") = ujson.Num(file.size.toDouble)
      snapshot(path) = record
    val renamed = ujson.Arr()
    for (from, to) <- version.renamed do
      val pair = ujson.Obj()
      pair("from") = from
      pair("to") = to
      renamed.value += pair
    val json = ujson.Obj()
    json("number") = version.number
    json("timestamp") = version.timestamp
    json("comment") = ModelJson.optionalText(version.comment)
    json("result") = version.result
    json("added") = ujson.Arr.from(version.added)
    json("modified") = ujson.Arr.from(version.modified)
    json("deleted") = ujson.Arr.from(version.deleted)
    json("renamed") = renamed
    json("bytes") = ujson.Num(version.bytes.toDouble)
    json("snapshot") = snapshot
    json

  private def versionFromJson(value: ujson.Value): VersionInfo =
    var snapshot = Map.empty[String, FileRef]
    for (path, file) <- value("snapshot").obj do
      val hash = ModelJson.readOptionalText(file("hash"))
      val size = file("size").num.toLong
      snapshot = snapshot.updated(path, FileRef(hash, size))
    val renamedValues = value("renamed").arr.toList
    val renamed = renamedValues.map { pair =>
      (pair("from").str, pair("to").str)
    }
    VersionInfo(
      number = value("number").num.toInt,
      timestamp = value("timestamp").str,
      comment = ModelJson.readOptionalText(value("comment")),
      result = value("result").str,
      added = ModelJson.readStrings(value("added")),
      modified = ModelJson.readStrings(value("modified")),
      deleted = ModelJson.readStrings(value("deleted")),
      renamed = renamed,
      bytes = value("bytes").num.toLong,
      snapshot = snapshot
    )

  def toJson(meta: StorageMeta): ujson.Value =
    // Путь файла не сохраняем: контейнер можно перенести в другую папку.
    val sources = meta.sources.map(source => Source.toJson(source))
    val versions = meta.versions.map(version => versionToJson(version))
    val json = ujson.Obj()
    json("format") = 2
    json("name") = meta.name
    json("encrypted") = meta.encrypted
    json("keyCheck") = ModelJson.optionalText(meta.keyCheck)
    json("created") = meta.created
    json("sources") = ujson.Arr.from(sources)
    json("versions") = ujson.Arr.from(versions)
    json("cipher") = meta.cipher
    json

  private def validVersion(version: VersionInfo): Boolean =
    val validFiles = version.snapshot.values.forall { file =>
      file.size >= 0 && !file.hash.contains("")
    }
    version.number >= 1 && version.bytes >= 0 && validFiles

  private def validMetadata(meta: StorageMeta): Boolean =
    if meta.name.trim.isEmpty || meta.created.isEmpty then return false

    if meta.encrypted then
      if meta.keyCheck.isEmpty || meta.keyCheck.contains("") then return false
      if meta.cipher != "AES/GCM/NoPadding" then return false

    val versionNumbers = meta.versions.map(version => version.number)
    if versionNumbers.distinct.size != versionNumbers.size then return false
    meta.versions.forall(validVersion)

  def fromJson(value: ujson.Value, path: Path): Either[AppError, StorageMeta] =
    try
      val format = value("format").num
      if format != 2 then Left(AppError.DamagedStorage("Поддерживается только формат 2"))
      else
        val encrypted = value("encrypted").bool
        val meta = StorageMeta(
          name = value("name").str,
          containerPath = path,
          encrypted = encrypted,
          keyCheck = if encrypted then ModelJson.readOptionalText(value("keyCheck")) else None,
          created = value("created").str,
          sources = value("sources").arr.toList.map(Source.fromJson),
          versions = value("versions").arr.toList.map(versionFromJson),
          cipher = value("cipher").str
        )
        if validMetadata(meta) then Right(meta)
        else Left(AppError.DamagedStorage("Некорректные метаданные"))
    catch case NonFatal(_) => Left(AppError.DamagedStorage("Некорректный JSON хранилища"))

case class WalkedFile(rel: String, size: Long, mtime: Long, hash: String)
case class LastRecord(rel: String, hash: String, size: Long, srcIndex: Option[Int])

case class ChangeReport(
    newFiles: List[WalkedFile],
    changed: List[(LastRecord, WalkedFile)],
    deleted: List[LastRecord],
    renamed: List[(LastRecord, WalkedFile)],
    unreadable: List[String],
    unavailableSources: List[String],
    scannedCount: Int
):
  def totalNewBytes: Long =
    var bytes = 0L
    for file <- newFiles do bytes += file.size
    for (_, newFile) <- changed do bytes += newFile.size
    bytes
  def isEmpty: Boolean =
    newFiles.isEmpty && changed.isEmpty && deleted.isEmpty && renamed.isEmpty &&
      unreadable.isEmpty && unavailableSources.isEmpty

case class ScanPlan(
    report: ChangeReport,
    problems: List[AppError],
    scannedSources: List[Int]
)
case class BackupResult(
    version: VersionInfo,
    added: Int,
    updated: Int,
    deleted: Int,
    skipped: Int,
    bytes: Long,
    problems: List[AppError] = Nil
)
