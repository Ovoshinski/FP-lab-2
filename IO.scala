package lab2

final case class IO[A](unsafeRun: () => Either[AppError, A]):

  def map[B](f: A => B): IO[B] =
    IO { () =>
      unsafeRun() match {
        case Right(value) => Right(f(value))
        case Left(error)  => Left(error)
      }
    }

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO { () =>
      unsafeRun() match {
        case Right(value) => f(value).unsafeRun()
        case Left(error)  => Left(error)
      }
    }

  def handleErrorWith(f: AppError => IO[A]): IO[A] =
    IO { () =>
      unsafeRun() match {
        case Right(value) => Right(value)
        case Left(error)  => f(error).unsafeRun()
      }
    }

object IO:
  def pure[A](a: => A): IO[A] = IO(() => Right(a))

  def fail[A](err: AppError): IO[A] = IO(() => Left(err))

  def effect[A](code: => A): IO[A] =
    IO { () =>
      try Right(code)
      catch case e: Throwable => Left(ExecutionFailed(e.getMessage))
    }