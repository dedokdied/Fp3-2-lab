sealed trait RuleProblem // проблемы у одного правила

object RuleProblem:
  case object EmptyRuleId extends RuleProblem // пустое ид правила
  case class UnknownBuiltinKind(kind: String) extends RuleProblem // неищзвестный встроенный тип поиска
  case class InvalidRegex(pattern: String) extends RuleProblem // неправильное регулярное выражение
  case object EmptyExactValue extends RuleProblem // искать нечего
  case object EmptyDictionary extends RuleProblem // пустой список слов
  case class NegativeMaskBounds(start: Int, end: Int) extends RuleProblem // у маски отрицательнеы границы
  case class MissingPseudonymPlaceholder(template: String) extends RuleProblem // в шаблоне нет псевдонима
  case object EmptyListReplacement extends RuleProblem // пустой список значений

sealed trait AppError

// ошибки всего приложения
object AppError:

  case object EmptyPolicyName extends AppError // попытка создать политику с пустым именем
  case class PolicyNotFound(name: String) extends AppError // политика не найдена
  case class PolicyAlreadyExists(name: String) extends AppError // политика с таким именем уже есть
  case class MissingIncludedPolicy(policy: String, include: String) extends AppError // политику включает в себя несуществуюущую
  case class CyclicPolicyInclude(name: String) extends AppError // политики включают друг дурга

  case class RuleNotFound(policy: String, ruleId: String) extends AppError // правило не найдено в политике
  case class RuleAlreadyExists(policy: String, ruleId: String) extends AppError // правило ужу есть
  case class DuplicateRuleId(policy: String, ruleId: String) extends AppError // в политике есть дубликат правило по ид
  case class InvalidRule(policy: String, ruleId: String, problem: RuleProblem) extends AppError // правило некорректно

  case class ConfigReadFailed(path: String, reason: String) extends AppError // не удалось прочитать конфиг
  case class ConfigWriteFailed(path: String, reason: String) extends AppError // не удалось записть конфиг
  case class ConfigMalformed(block: String, reason: String) extends AppError // файл прочитан, структура битая

  case class InvalidPath(path: String, reason: String) extends AppError // путь инвалид
  case class SourceNotFound(path: String) extends AppError // исхолного каталога не сущесвует
  case class OutputInsideSource(source: String, output: String) extends AppError // выходной каталог внутри исходного
  case class FileReadFailed(path: String, reason: String) extends AppError // не удалось прочитать файл
  case class FileWriteFailed(path: String, reason: String) extends AppError // не удалось записать файл

object ErrorReason:
  def fromThrowable(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
