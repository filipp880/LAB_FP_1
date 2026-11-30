package backup

import cats.effect.{IO, IOApp}

object backupApp extends IOApp.Simple:
  // Cats Effect запускает действие, которое возвращает run.
  def run: IO[Unit] =
    Config.load(Config.defaultPath).flatMap {
      case Right(config) => Menu.run(config)
      case Left(AppError.FileMissing(_)) => firstRun()
      case Left(error) => IO.blocking(Console.err.println(error.message))
    }

  private def firstRun(): IO[Unit] =
    Config.save(Config.defaultPath, Config.Default).flatMap {
      case Right(_) => Menu.run(Config.Default)
      case Left(error) => IO.blocking(Console.err.println(error.message))
    }
