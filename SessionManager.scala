package lab2

import java.time.LocalDateTime
import upickle.default.*

class SessionManager(config: AppConfig, initialCwd: String):

  private var currentSession: Option[Session] = None
  private var standaloneCwd: String = initialCwd
  private var currentStepIndex: Int = -1
  private var skipNext: Boolean = false
  private var commandCounter: Int = 0

  def cwd: String = currentSession.map(_.currentDirectory).getOrElse(standaloneCwd)
  def isActive: Boolean = currentSession.exists(_.status == "active")
  
  def setSkipFlag(): IO[Unit] = IO.effect { skipNext = true }

  private def sessionFilePath: String =
    val dir = os.Path(config.sessionDirectory, os.pwd)
    os.makeDir.all(dir)
    (dir / "current-session.json").toString

  def saveSession(): IO[Unit] = IO.effect {
    currentSession.foreach { s =>
      os.write.over(os.Path(sessionFilePath), write(s))
    }
  }

  def clearSessionFile(): IO[Unit] = IO.effect {
    val p = os.Path(sessionFilePath)
    if os.exists(p) then os.remove(p)
  }

  def loadSessionFromDisk(): IO[Option[Session]] = IO.effect {
    val p = os.Path(sessionFilePath)
    if !os.exists(p) then None
    else Some(read[Session](os.read(p)))
  }

  def resumeSession(s: Session): IO[Unit] = IO.effect {
    currentSession = Some(s)
    currentStepIndex = s.steps.size - 1
    commandCounter = s.steps.flatMap(_.commands).size
  }

  def startSession(name: String): IO[Unit] =
    if isActive then IO.fail(SessionAlreadyActive)
    else IO.effect {
      val session = Session(
        name = if name.trim.isEmpty then "Без названия" else name.trim,
        startTime = LocalDateTime.now(),
        endTime = None,
        rootDirectory = cwd,
        currentDirectory = cwd,
        shell = config.shell,
        profile = config.defaultProfile
      )
      currentSession = Some(session)
      currentStepIndex = -1
      commandCounter = 0
    }.flatMap(_ => Logger.info("Начата сессия")).flatMap(_ => saveSession())

  def setRoot(path: String): IO[Unit] =
    currentSession match
      case None => IO.fail(SessionNotActive)
      case Some(s) =>
        IO.effect {
            val resolved = resolvePath(path)
            val p = os.Path(resolved)
            if !os.exists(p) || !os.isDir(p) then throw new java.io.FileNotFoundException(path)
            currentSession = Some(s.copy(rootDirectory = resolved))
          }.handleErrorWith(_ => IO.fail(DirectoryNotFound(path)))
          .flatMap(_ => saveSession())

  def newStep(title: String): IO[Unit] =
    currentSession match
      case None => IO.fail(SessionNotActive)
      case Some(s) =>
        IO.effect {
          val idx = s.steps.size
          val actualTitle = if title.trim.isEmpty then s"Шаг ${idx + 1}" else title.trim
          currentSession = Some(s.copy(steps = s.steps :+ Step(idx, actualTitle)))
          currentStepIndex = idx
        }.flatMap(_ => saveSession())

  def addNote(text: String): IO[Unit] =
    currentSession match
      case None => IO.fail(SessionNotActive)
      case Some(s) =>
        IO.effect {
          if currentStepIndex < 0 then {
            val idx = s.steps.size
            currentSession = Some(s.copy(steps = s.steps :+ Step(idx, "Шаг 1")))
            currentStepIndex = idx
          }
          currentSession.foreach { s2 =>
            val step = s2.steps(currentStepIndex)
            currentSession = Some(s2.copy(steps = s2.steps.updated(currentStepIndex, step.copy(notes = step.notes :+ text))))
          }
        }.flatMap(_ => saveSession())

  def recordCommand(
                     text: String, commandName: String, args: List[String],
                     cwdBefore: String, cwdAfter: String,
                     startTime: LocalDateTime, endTime: LocalDateTime,
                     exitCode: Int, stdout: String, stderr: String
                   ): IO[Unit] =
    currentSession match
      case None => IO.pure(())
      case Some(s) =>
        IO.effect {
          if skipNext then {
            commandCounter += 1
            skipNext = false
          } else {
            val rec = CommandRecord(
              id = commandCounter, text = text, commandName = commandName,
              arguments = args, cwdBefore = cwdBefore, cwdAfter = cwdAfter,
              startTime = startTime, endTime = endTime,
              exitCode = exitCode, stdout = stdout, stderr = stderr,
              stepIndex = if currentStepIndex < 0 then 0 else currentStepIndex,
              included = true
            )
            val steps =
              if s.steps.isEmpty then List(Step(0, "Шаг 1", Nil, List(rec)))
              else {
                val idx = currentStepIndex.max(0)
                val step = s.steps(idx)
                s.steps.updated(idx, step.copy(commands = step.commands :+ rec))
              }
            currentSession = Some(s.copy(steps = steps))
            commandCounter += 1
          }
        }.flatMap(_ => saveSession())

  def changeDirectory(path: String): IO[String] =
    IO.effect {
        val actualPath = if path.trim == "up" then ".." else path.trim
        val resolved = resolvePath(actualPath)
        val p = os.Path(resolved)

        if !os.exists(p) || !os.isDir(p) then throw new java.io.FileNotFoundException(path)

        currentSession match
          case Some(s) => currentSession = Some(s.copy(currentDirectory = resolved))
          case None    => standaloneCwd = resolved

        resolved
      }.handleErrorWith(_ => IO.fail(DirectoryNotFound(path)))
      .flatMap(res => saveSession().map(_ => res))

  def endSession(): IO[Session] =
    currentSession match
      case None => IO.fail(SessionNotActive)
      case Some(s) =>
        IO.effect {
          val finished = s.copy(endTime = Some(LocalDateTime.now()), status = "finished")
          currentSession = Some(finished)
          finished
        }.flatMap(finished => Logger.info("Сессия завершена").flatMap(_ => clearSessionFile()).map(_ => finished))

  def getSession: Option[Session] = currentSession
  def getCurrentStepIndex: Int = currentStepIndex

  private def resolvePath(path: String): String =
    val trimmed = path.trim
    val base = if trimmed.startsWith("~") then sys.env.getOrElse("HOME", "/home") else cwd
    val expanded = if trimmed.startsWith("~") then trimmed.replaceFirst("^~", base) else trimmed
    os.Path(expanded, os.Path(base)).toString