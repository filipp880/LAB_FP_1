package backup

enum SourceAction:
  case Menu, ListAll, Add
  case Edit(number: Int)
  case Remove(number: Int)
  case SetEnabled(number: Int, enabled: Boolean)

enum Command:
  case Help, Create, Open, Info, Scan, Versions, Verify, Reload, Exit
  case Sources(action: SourceAction)
  case Backup(comment: Option[String])
  case Restore(version: Option[Int])

object Command:
  def positiveInt(text: String): Option[Int] =
    text.toIntOption match
      case Some(number) if number > 0 => Some(number)
      case _ => None

  private def menuCommand(name: String): Either[AppError, Command] =
    name match
      case "1"  | "create"   => Right(Create)
      case "2"  | "open"     => Right(Open)
      case "3"  | "info"     => Right(Info)
      case "4"  | "sources"  => Right(Sources(SourceAction.Menu))
      case "5"  | "scan"     => Right(Scan)
      case "6"  | "backup"   => Right(Backup(None))
      case "7"  | "versions" => Right(Versions)
      case "8"  | "restore"  => Right(Restore(None))
      case "9"  | "verify"   => Right(Verify)
      case "10" | "reload"   => Right(Reload)
      case "11" | "help" | "" => Right(Help)
      case "0"  | "exit"     => Right(Exit)
      case _ => Left(AppError.UnknownCommand)

  private def number(text: String): Either[AppError, Int] =
    positiveInt(text) match
      case Some(value) => Right(value)
      case None => Left(AppError.InvalidInput("Нужен положительный целый номер"))

  def parse(line: String): Either[AppError, Command] =
    val words = line.trim.split("\\s+").toList
    words match
      case List(name) => menuCommand(name)
      case List("restore", text) => number(text).map(n => Restore(Some(n)))
      case List("sources", "list") => Right(Sources(SourceAction.ListAll))
      case List("sources", "add") => Right(Sources(SourceAction.Add))
      case List("sources", "edit", text) => number(text).map(n => Sources(SourceAction.Edit(n)))
      case List("sources", "remove", text) => number(text).map(n => Sources(SourceAction.Remove(n)))
      case List("sources", "enable", text) => number(text).map(n => Sources(SourceAction.SetEnabled(n, true)))
      case List("sources", "disable", text) => number(text).map(n => Sources(SourceAction.SetEnabled(n, false)))
      case "backup" :: commentWords => Right(Backup(Some(commentWords.mkString(" "))))
      case _ => Left(AppError.UnknownCommand)
