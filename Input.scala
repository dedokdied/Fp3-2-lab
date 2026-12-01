enum RuleSelection: // выбор правила из списк
  case Selected(ruleId: String) // конкретное правило
  case Invalid // ввели не число или номер вне диапазона
  case Cancelled // пустой ввод

object Input:
  def collect(ui: Ui, fields: Seq[Field]): IO[Option[Answers]] = {
    // fields - список вопросов
    // спрашиваем их по очереди, ответы кладем в Answerd (словарь, ответы могут быть пустыми и не пустыми)
    fields.foldLeft(IO.pure(Some(Map.empty[String, String]): Option[Answers])) { // по сути в option мы оборачиваем map с ключ, значение
      // идем по списку слева направо, аккумуляторно (собира воедино)
      // Стартовое значение в Some с пустым словарем
      (answersIO, field) => // один шаг , answer - накопленное, field - текущий вопрос
      answersIO.flatMap { //
        case None =>
          IO.pure(Option.empty[Answers])
//        case Some(answers) =>
//          ui.readLine(field.prompt).map(_.map(value => answers + (field.key -> value)))
        case Some(answers) =>
          ui.readLine(field.prompt).map {
            case Some(value) => Some(answers + (field.key -> value)) // добавляем новую пару
            case None => None // защита
          }
          // задаем текущий вопрос, в ответ получить IO string
          // .map когда прийдет ответ преобразуем его
          // добавляем новую пару в словарь
      }
    }
  }
// Seq[IO[Option[Answer]]]
// в словаре лежат ключ и значение, например политика, а ввод пользователя: имя политики

def askPolicyName(ui: Ui): IO[Option[String]] = // спросить имя политики
    ui.readLine("Имя политики для изменения: ")

  def selectRule(ui: Ui, policy: Policy): IO[RuleSelection] = // показать список правил + спросить номер
    policy.rules.zipWithIndex.foldLeft(IO.pure(())) { (action, pair) => // печатаем цепочкой
      val (rule, index) = pair // пара
      action.flatMap(_ => ui.println(Render.ruleChoice(index, rule))) // накопленное + печать следующей строки
    }.flatMap { _ =>
      ui.readLine("Номер правила: ").map {  // читаем строку номера правила
        case None =>
          RuleSelection.Cancelled
        case Some(raw) =>
          raw.toIntOption match // строку в инт
            case None =>
              RuleSelection.Invalid
            case Some(number) =>
              val index = number - 1
              if index < 0 || index >= policy.rules.size then RuleSelection.Invalid // вне диапазона
              else RuleSelection.Selected(policy.rules(index).id) // вернуть id
      }
    }

  def askRuleIdForDeletion(ui: Ui, policy: Policy): IO[Option[String]] = // спросить id для удаления
    policy.rules.foldLeft(IO.pure(())) { (action, rule) => // печать id цепочкой
      action.flatMap(_ => ui.println(s"- ${rule.id}"))
    }.flatMap { _ => // спросить id
      ui.readLine("ID правила для удаления: ")
    }

  def readReplacement(ui: Ui): IO[Option[Replacement]] = // спросить тип замены
    ui.readLine("Тип замены (constant/delete/mask/pseudonym/list): ") // спрашиваем тип
      .map(_.map(_.toLowerCase)) // нижний регистр
      .flatMap { // дальше
        case None =>
          IO.pure(Option.empty[Replacement]) // отмена

        case Some("constant") => // константа
          ui.readLine("Строка замены: ").map(_.map(value => ConstantReplacement(value): Replacement)) // спросить строку

        case Some("delete") => // удалить совпажедение
          IO.pure(Some(DeleteReplacement): Option[Replacement])

        case Some("mask") =>
          collect( // спрашиваем 3 поля
            ui,
            Seq(
              Field("start", "Сколько символов оставить в начале [2]: "),
              Field("end", "Сколько символов оставить в конце [2]: "),
              Field("mask", "Символ маски [*]: ")
            )
          ).map(_.map { answers => // ответы
            MaskReplacement(
              CommandParser.intOr(answers("start"), 2),
              CommandParser.intOr(answers("end"), 2),
              CommandParser.maskChar(answers("mask"))
            ): Replacement
          })
          // ну короче храним ключ-значение вопрос и ответ по сути
        // ключ - ответ (start - 2)

        case Some("pseudonym") => // псевдоним
          ui.readLine("Шаблон с {number}: ").map(_.map(value => PseudonymReplacement(value): Replacement))

        case Some("list") =>
          ui.readLine("Значения через |: ").map { raw =>
            raw.map(value => ListReplacement(CommandParser.splitList(value, '|')): Replacement)
          }

        case Some(_) => // неизвестный тип
          IO.pure(Some(ConstantReplacement("[REDACTED]")): Option[Replacement])
      }

  def addBuiltinRule(ui: Ui): IO[Option[Command]] = // добавление правила
    collect( // спрашиваем 3 поля одним опросником
      ui,
      Seq(
        Field("policy", "Политика, в которую добавить правило: "),
        Field("ruleId", "ID правила: "),
        Field("kind", "Встроенный тип (email/phone/ipv4/url/password/token): ")
      )
    ).flatMap {
      case None =>
        IO.pure(Option.empty[Command])

      case Some(answers) => // все три ввели
        readReplacement(ui).flatMap { // спросить замену отдельным диалогом
          case None => // проверка на пустое
            IO.pure(Option.empty[Command])

          case Some(replacement) => // замена получена
            ui.readLine("Приоритет [100]: ").map(_.map { priorityText => // читаем приоритет
              Command.AddBuiltinRule(
                answers("policy"), // куда добавляем правило, в какую политику
                Rule( // создание обьекта правила из ответов, которые дал пользователь
                  id = answers("ruleId"),
                  description = s"Правило ${answers("ruleId")}",
                  matcher = BuiltinMatcher(answers("kind")),
                  replacement = replacement,
                  priority = CommandParser.intOr(priorityText, 100),
                  enabled = true
                )
              )
            })
        }
    }
