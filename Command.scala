sealed trait Command

//файл всех команд пользователя в программе
// команда без логики выполнения, она просто данные о том, что надо сделать
object Command:
  case object ShowPolicies extends Command // показать политики (все)
  case class ShowPolicy(name: String) extends Command // показать одну политику по имени
  case class ValidatePolicy(name: String) extends Command // проверить политику на валидность
  case class CreatePolicy(name: String, description: String) extends Command // создать пустую политику
  case class DeletePolicy(name: String) extends Command // удалить политику
  case class ComposePolicy(name: String, description: String, includes: Seq[String]) extends Command // создать составную политику
  case class ChangePolicyDescription(name: String, description: String) extends Command // сменить описание политики
  case class ChangePolicyIncludes(name: String, includes: Seq[String]) extends Command // сменить внутрянку составной политики

  case class AddBuiltinRule(policy: String, rule: Rule) extends Command // добавить готовое правило в политику
  case class SetRulePriority(policy: String, ruleId: String, priority: Int) extends Command // поставить правилу приоритет
  case class ToggleRule(policy: String, ruleId: String) extends Command // вкл/выкл правило
  case class SetRuleReplacement(policy: String, ruleId: String, replacement: Replacement) extends Command // сменить способ замены правила
  case class SetRuleDescription(policy: String, ruleId: String, description: String) extends Command // сменить описание правила
  case class DeleteRule(policy: String, ruleId: String) extends Command // удалить правило

  case class Preview(policy: String, source: String) extends Command // показать что будет заменено без создания файла
  case class Anonymize(policy: String, source: String) extends Command // анонимизировать файл и сохранить результат в файл
  case object ShowLastReport extends Command // показать последний отчет
  case object ReloadConfig extends Command // сделать обновление конфига
  case object SaveConfig extends Command // сохранить конфиг

object CommandParser:
  def intOr(raw: String, default: Int): Int =
    raw.trim.toIntOption.getOrElse(default)

  def splitList(raw: String, separator: Char): Seq[String] =
    raw.split(separator).map(_.trim).filter(_.nonEmpty).toSeq

  def splitIncludes(raw: String): Seq[String] =
    splitList(raw, ',')

  def maskChar(raw: String): Char =
    raw.trim.headOption.getOrElse('*')
