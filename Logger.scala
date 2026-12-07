package lab2

import java.io.{FileWriter, PrintWriter}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

object Logger:

  private val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")
  private var writer: Option[PrintWriter] = None

  def init(logFile: String): IO[Unit] = IO.effect {
    val f = new java.io.File(logFile)
    Option(f.getParentFile).foreach(_.mkdirs())
    writer = Some(new PrintWriter(new FileWriter(f, true)))
    log("INFO", "Приложение запущено")
  }

  def info(msg: String): IO[Unit]  = IO.effect(log("INFO", msg))
  def warn(msg: String): IO[Unit]  = IO.effect(log("WARN", msg))
  def error(msg: String): IO[Unit] = IO.effect(log("ERROR", msg))
  
  private def log(level: String, msg: String): Unit =
    val ts = LocalDateTime.now().format(formatter)
    val line = s"[$ts] $level $msg"
    writer.foreach { w =>
      w.println(line)
      w.flush()
    }

  def close(): IO[Unit] = IO.effect {
    writer.foreach { w =>
      log("INFO", "Приложение завершено.")
      w.close()
    }
    writer = None
  }