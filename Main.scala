package lab2

import java.time.format.DateTimeFormatter

object Main:

  private val dateFmt = DateTimeFormatter.ofPattern("d MMMM yyyy, HH:mm")

  def main(args: Array[String]): Unit =
    val configPath = if args.nonEmpty then args(0) else "config.json"

    val program = for {
      _ <- IO.effect {
        System.setOut(new java.io.PrintStream(System.out, true, "UTF-8"))
        System.setErr(new java.io.PrintStream(System.err, true, "UTF-8"))
        System.setProperty("file.encoding", "UTF-8")
      }

      config <- ConfigLoader.load(configPath)

      _ <- IO.effect {
        val errors = ConfigLoader.validate(config)
        if errors.nonEmpty then {
          println("Ошибки конфигурации:")
          errors.foreach(e => println(s"  - $e"))
          println("Используется конфигурация по умолчанию.\n")
        }
      }

      effectiveConfig = {
        val errors = ConfigLoader.validate(config)
        if errors.nonEmpty then AppConfig.default else config
      }

      _ <- Logger.init(effectiveConfig.logFile)
      
      session <- IO.effect(new SessionManager(effectiveConfig, os.pwd.toString))
      engine = new RuleEngine(effectiveConfig)

      _ <- IO.effect {
        os.makeDir.all(os.Path(effectiveConfig.reportDirectory, os.pwd))
        os.makeDir.all(os.Path(effectiveConfig.sessionDirectory, os.pwd))
      }

      loadedSession <- session.loadSessionFromDisk()

      _ <- loadedSession match {
        case Some(s) if s.status == "active" => handleUnfinishedSession(s, session, effectiveConfig, engine)
        case _ => IO.pure(())
      }

      _ <- IO.effect {
        println("====================================================")
        println("Лабораторная работа - 2: Грязные операции и IO")
        println("Вариант 9")
        println("====================================================\n")
      }

      _ <- Instructions.getText(Nil).flatMap(text => IO.effect(println(text)))

      _ <- mainLoop(session, effectiveConfig, engine)

      _ <- Logger.close()
      _ <- IO.effect(println("До новых запусков программы!"))
    } yield ()

    program.unsafeRun() match {
      case Left(err) => println(s"Критическая ошибка приложения: ${formatError(err)}")
      case Right(_)  => ()
    }

  def mainLoop(session: SessionManager, config: AppConfig, engine: RuleEngine): IO[Unit] =
    IO.effect {
      print("report-shell> ")
      scala.io.StdIn.readLine()
    }.flatMap { line =>
      if line == null then IO.pure(())
      else {
        val trimmed = line.trim
        if trimmed.isEmpty then mainLoop(session, config, engine)
        else {
          CommandParser.parse(trimmed) match {
            case Left(err) => IO.effect(println(formatError(err))).flatMap(_ => mainLoop(session, config, engine))
            case Right(Exit) => IO.pure(())
            case Right(cmd) =>
              CommandHandler.handle(cmd, session, config, engine)
                .handleErrorWith(err => IO.effect(println(formatError(err))).map(_ => SilentSuccess))
                .flatMap {
                  case TextOutput(text) => IO.effect { println(text); println() }
                  case ExecResult(stdout, stderr, code) => IO.effect {
                    if stdout.nonEmpty then print(stdout)
                    if stderr.nonEmpty then System.err.print(stderr)
                    if code != 0 then println(s"\nКоманда завершилась с кодом $code.")
                    println()
                  }
                  case SilentSuccess => IO.pure(())
                }
                .flatMap(_ => mainLoop(session, config, engine))
          }
        }
      }
    }

  private def handleUnfinishedSession(s: Session, session: SessionManager, config: AppConfig, engine: RuleEngine): IO[Unit] =
    for {
      _ <- IO.effect {
        println("Обнаружена незавершённая сессия:")
        println(s"  Название: ${s.name}")
        println(s"  Начата:   ${s.startTime.format(dateFmt)}\n")
        println("Что сделать с этой сессией?")
        println("  [1] Продолжить (вернуться в неё)")
        println("  [2] Завершить и сохранить отчёт")
        println("  [3] Выключить программу (данные сохранятся)\n")
      }
      _ <- askAndHandleChoice(s, session, config, engine)
    } yield ()

  private def askAndHandleChoice(s: Session, session: SessionManager, config: AppConfig, engine: RuleEngine): IO[Unit] =
    IO.effect {
      print("Ваш выбор (1, 2 или 3): ")
      scala.io.StdIn.readLine()
    }.flatMap { input =>
      val trimmed = if input == null then "3" else input.trim
      trimmed match {
        case "1" => session.resumeSession(s).flatMap(_ => IO.effect(println("\nСессия восстановлена.\n")))
        case "2" => session.resumeSession(s).flatMap { _ =>
          session.endSession().flatMap { finished =>
            ReportGenerator.generate(finished, config, engine).flatMap { md =>
              IO.effect {
                val outDir = os.Path(config.reportDirectory, os.pwd)
                os.makeDir.all(outDir)
                val safeName = finished.name.replaceAll("[^a-zA-Zа-яА-Я0-9_-]", "-").toLowerCase
                val file = outDir / s"$safeName.md"
                os.write.over(file, md)
                println("\nСессия завершена.")
                println(s"Отчёт сохранён: ${file.relativeTo(os.pwd)}\n")
                System.exit(0)
              }
            }
          }
        }
        case "3" => IO.effect { println("До свидания!"); System.exit(0) }
        case _   => IO.effect(println("Неверный выбор. Введите 1, 2 или 3.")).flatMap(_ => askAndHandleChoice(s, session, config, engine))
      }
    }

  private def formatError(err: AppError): String = err match
    case DirectoryNotFound(p) => s"Ошибка: Каталог не найден - $p"
    case SessionAlreadyActive => "Ошибка: Сессия уже активна. Завершите её командой ends."
    case SessionNotActive => "Ошибка: Нет активной сессии."
    case UnknownCommand(c) => s"Ошибка: Неизвестная команда - $c"
    case InvalidArguments(c, m) => s"Ошибка аргументов для '$c': $m"
    case ExecutionFailed(m) => s"Ошибка выполнения: $m"
    case ParseError(m) => s"Ошибка разбора: $m"