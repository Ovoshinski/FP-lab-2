package lab2

class RuleEngine(config: AppConfig):
  private val allRules: List[RuleConfig] = config.rules

  def selectRule(rec: CommandRecord): IO[Option[RuleConfig]] =
    val candidates = allRules.filter(r => matches(r, rec))
    if candidates.isEmpty then IO.pure(None)
    else {
      val sorted = candidates.sortBy(r => (-r.priority, -specificity(r)))
      val winner = sorted.head
      val conflicts = sorted.filter(_.priority == winner.priority)

      val logWarning = if conflicts.size > 1 then Logger.warn(s"Конфликт правил для '${rec.commandName}': ${conflicts.map(_.id).mkString(", ")}") else IO.pure(())

      logWarning.flatMap(_ => Logger.info(s"Применено правило ${winner.id} для команды id=${rec.id}"))
        .map(_ => Some(winner))
    }

  private def matches(r: RuleConfig, rec: CommandRecord): Boolean =
    if !r.enabled then false
    else if r.command != "*" && r.command != rec.commandName then false
    else
      r.arguments match
        case None => true
        case Some(cond) =>
          val args = rec.arguments
          val allOk  = cond.containsAll.isEmpty  || cond.containsAll.forall(args.contains)
          val anyOk  = cond.containsAny.isEmpty  || cond.containsAny.exists(args.contains)
          val noneOk = cond.containsNone.isEmpty || cond.containsNone.forall(a => !args.contains(a))
          allOk && anyOk && noneOk

  private def specificity(r: RuleConfig): Int =
    r.arguments match
      case None    => 0
      case Some(c) => c.containsAll.size + c.containsAny.size + c.containsNone.size

  def fillTemplate(template: String, rec: CommandRecord, session: Session): String =
    val relativeDir = makeRelative(session.currentDirectory, session.rootDirectory)
    val values = Map(
      "command" -> rec.text, "commandName" -> rec.commandName, "arguments" -> rec.arguments.mkString(" "),
      "argument1" -> rec.arguments.headOption.getOrElse(""), "argument2" -> rec.arguments.drop(1).headOption.getOrElse(""),
      "currentDirectory" -> rec.cwdBefore, "relativeDirectory" -> relativeDir,
      "exitCode" -> rec.exitCode.toString, "duration" -> java.time.Duration.between(rec.startTime, rec.endTime).toMillis.toString,
      "stepTitle" -> session.steps.lift(rec.stepIndex).map(_.title).getOrElse("")
    )
    values.foldLeft(template) { case (acc, (key, value)) => acc.replace(s"{$key}", value) }

  private def makeRelative(path: String, root: String): String =
    if path.startsWith(root) then {
      val rel = path.substring(root.length).stripPrefix("/")
      if rel.isEmpty then "." else rel
    } else path