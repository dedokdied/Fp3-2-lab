sealed trait Matcher // типы поиска

case class BuiltinMatcher(kind: String) extends Matcher // поиск по встроенному типу
case class RegexMatcher(pattern: String) extends Matcher // поиск по регулярному выражению
case class ExactMatcher(value: String) extends Matcher // поиск одной точной строки
case class DictionaryMatcher(values: Seq[String]) extends Matcher // поиск слова из списка

sealed trait Replacement // типы замены

case class ConstantReplacement(value: String) extends Replacement // замена на константу
case object DeleteReplacement extends Replacement // удалить найденное
case class MaskReplacement(visibleStart: Int, visibleEnd: Int, maskChar: Char) extends Replacement // замена на маску
case class PseudonymReplacement(template: String) extends Replacement // замена на псевдоним, если значения одинаковые, то у них замена одинаковая
case class ListReplacement(values: Seq[String]) extends Replacement // замена значениями из смписка по кругу

case class Rule( // правило
    id: String, // идшник
    description: String, // опсиание
    matcher: Matcher, // тип поиска
    replacement: Replacement, // тип замены
    priority: Int, // приоритет
    enabled: Boolean // вкл/выкл
)

case class Policy( // политика
    name: String, // название
    description: String, // описание
    includes: Seq[String], // вложенные политики в политику
    rules: Seq[Rule] // собственные правила политики
)

case class AppSettings( // настройки приложения
    logFile: String, // путь к файлу логов
    reportDirectory: String, // каталог для отчетов
    outputDirectory: String, // каталог для анонимизированных данных
    defaultPolicy: String, // политика по умолчанию, если не выбрали
    overwriteExistingFiles: Boolean, // перезаписывали ли существующие файлы
    supportedExtensions: Seq[String] // какие расширения файлов код сможет обработать
)

case class Config(settings: AppSettings, policies: Seq[Policy]): // конфиг
  def findPolicy(name: String): Option[Policy] =
    policies.find(_.name == name) // найти политику

  def withPolicy(policy: Policy): Config = // вернуть конфиг с добавленной / измененной политикой
    if policies.exists(_.name == policy.name) then
      copy(policies = policies.map(p => if p.name == policy.name then policy else p))
    else
      copy(policies = policies :+ policy)

  def withoutPolicy(name: String): Config = // вернуть конфиг без указанной политики
    copy(policies = policies.filterNot(_.name == name))

sealed trait Warning // предупреждения

object Warning:
  case class RuleOverridden(ruleId: String) extends Warning // правило было переопределено более поздним

case class ExpandedPolicy( // раскрытие политики
    name: String,
    rules: Seq[Rule], // список правил
    warnings: Seq[Warning] // предупреждения политики
)

case class FoundMatch( // совпадения до замены
    ruleId: String, // какое правило нашло совпадение
    priority: Int, // какой у него приоритет
    start: Int, //первый символ совпадения в тексте
    end: Int, // последний
    original: String, // найденный текст
    replacement: Replacement // чем предлагается его заменить
)

case class AppliedMatch( // примененное совпадение
    ruleId: String, // какое правило сработало
    start: Int, // откуда началось
    end: Int, // где кончилось
    original: String, // текст совпадения до
    replacementText: String // текст после замены
)

sealed trait ConflictKind // конфликт правил на одно место

object ConflictKind:
  case object OverlapResolved extends ConflictKind // победитель есть
  case object AmbiguousOverlap extends ConflictKind // победителя нет

case class Conflict(
    kind: ConflictKind, // вид конфликта
    start: Int,
    end: Int,
    ruleIds: Seq[String] // какие правила претендуют
)

case class ProcessResult( // результат обработки текста
    outputText: String, // итоговый текст после всех замен
    applied: Seq[AppliedMatch], // список замен
    conflicts: Seq[Conflict], // список конфликтов
    countsByRule: Map[String, Int] // сколько раз правила сработали
)

case class FileResult( // результат обработки одного файла
    relativePath: String, // путь файла
    sourcePath: String, // полный путь к файлу
    outputPath: String, // полный путь к анонимизированному тексту
    replaced: Int, // сколько замен
    conflicts: Int, // сколько конфликтов
    error: Option[AppError], // ошибки по файлу
    skipped: Boolean, // был ли файл пропущен
    preview: Option[ProcessResult] // результат обработки для отчета, надо сохранять или преждпросмотр
)

case class OperationReport( // итоговый отчет обо всей операции
    policyName: String, // политика
    startedAt: String,// время начала
    finishedAt: String, // время конца
    source: String, //что обработали, файл или каталог
    output: String, // куда писали результат
    filesFound: Int, // сколько файлов нашли всего в каталоге
    filesProcessed: Int, //сколько обработали
    filesSkipped: Int, // сколько скипнули
    filesFailed: Int, // сколько упало с ошибкой
    replacedTotal: Int, // сколько всего замен
    conflictsTotal: Int, // сколько всего конфликтов
    fileResults: Seq[FileResult] // детали по каждому файлу
)
