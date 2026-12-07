package lab2

import java.time.LocalDateTime

object CommandExecutor:

  def execute(rawCommand: String, session: SessionManager, config: AppConfig): IO[CommandResult] =
    val cwdBefore = session.cwd
    val startTime = LocalDateTime.now()
    
    IO.effect {
      val proc = os.proc(config.shell, "/c", rawCommand).call(
        cwd = os.Path(cwdBefore),
        check = false,
        stdout = os.Pipe,
        stderr = os.Pipe,
        mergeErrIntoOut = false
      )

      val endTime = LocalDateTime.now()
      val isWindows = System.getProperty("os.name").toLowerCase.contains("win")
      val charset = if (isWindows) java.nio.charset.Charset.forName("CP866") else java.nio.charset.StandardCharsets.UTF_8

      val stdout = new String(proc.out.bytes, charset)
      val stderr = new String(proc.err.bytes, charset)

      (proc.exitCode, stdout, stderr, endTime)
    }.flatMap { case (exitCode, stdout, stderr, endTime) =>
      session.recordCommand(
        text = rawCommand,
        commandName = rawCommand.split(" ").headOption.getOrElse(""),
        args = rawCommand.split(" ").drop(1).toList,
        cwdBefore = cwdBefore, cwdAfter = session.cwd,
        startTime = startTime, endTime = endTime,
        exitCode = exitCode, stdout = stdout, stderr = stderr
      ).map(_ => ExecResult(stdout, stderr, exitCode))
    }