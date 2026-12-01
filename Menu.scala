sealed trait Screen

object Screen: // экраны приложения
  case object Main extends Screen // главное меню
  case class PolicyEditor(policy: String) extends Screen // редактор политики
  case class RuleEditor(policy: String, ruleId: String) extends Screen // редактор правила

sealed trait MenuAction

object MenuAction: // что делает пункт меню, т.е. действия
  case class Run(command: Command) extends MenuAction // выполнить готовую команду
  case class Ask(fields: Seq[Field], build: Answers => Command) extends MenuAction //спросить что-то и собрать из ответов команду
  case class Flow(flow: MenuFlow) extends MenuAction // запустить диалог с доступом к состоянию

enum MenuFlow: // сложные сценарии
  case EditPolicy // изменить политику
  case SelectRule(policy: String) // выбрать правило и открыть редактор
  case DeleteRule(policy: String) // удалить правило
  case AddBuiltinRule // собрать встроенное правило
  case SetReplacement(policy: String, ruleId: String) // установить замену в правиле

case class Field(key: String, prompt: String)

type Answers = Map[String, String] // ответы пользователя

case class MenuItem(label: String, action: MenuAction) // пункт меню, подпись и действие

object Menu: //
  def title(screen: Screen): String = // заголовок экрана
    screen match
      case Screen.Main =>
        "Менеджер политик анонимизации" // заголовок главного меню
      case Screen.PolicyEditor(policy) =>
        s"Изменение политики $policy"
      case Screen.RuleEditor(policy, ruleId) =>
        s"Правило $ruleId (политика $policy)"

  def items(screen: Screen): Seq[MenuItem] =
    screen match
      case Screen.Main => // главное меню
        Seq(
          MenuItem(
            "Показать все политики",
            MenuAction.Run(Command.ShowPolicies)
          ),
          MenuItem(
            "Показать правила политики",
            MenuAction.Ask(
              Seq(Field("policy", "Имя политики: ")),
              answers => Command.ShowPolicy(answers("policy"))
            )
          ),
          MenuItem(
            "Проверить политику",
            MenuAction.Ask(
              Seq(Field("policy", "Имя политики: ")),
              answers => Command.ValidatePolicy(answers("policy"))
            )
          ),
          MenuItem(
            "Создать пустую политику",
            MenuAction.Ask(
              Seq(
                Field("name", "Имя новой политики: "),
                Field("description", "Описание: ")
              ),
              answers => Command.CreatePolicy(answers("name"), answers("description"))
            )
          ),
          MenuItem("Изменить политику", MenuAction.Flow(MenuFlow.EditPolicy)),
          MenuItem("Добавить встроенное правило", MenuAction.Flow(MenuFlow.AddBuiltinRule)),
          MenuItem(
            "Составить политику",
            MenuAction.Ask(
              Seq(
                Field("name", "Имя составной политики: "),
                Field("description", "Описание: "),
                Field("includes", "Включаемые политики через запятую: ")
              ),
              answers =>
                Command.ComposePolicy(
                  answers("name"),
                  answers("description"),
                  CommandParser.splitIncludes(answers("includes"))
                )
            )
          ),
          MenuItem(
            "Удалить политику",
            MenuAction.Ask(
              Seq(Field("policy", "Имя политики для удаления: ")),
              answers => Command.DeletePolicy(answers("policy"))
            )
          ),
          MenuItem(
            "Предпросмотр обработки",
            MenuAction.Ask(
              Seq(
                Field("policy", "Политика: "),
                Field("source", "Файл или каталог: ")
              ),
              answers => Command.Preview(answers("policy"), answers("source"))
            )
          ),
          MenuItem(
            "Анонимизировать файл/каталог",
            MenuAction.Ask(
              Seq(
                Field("policy", "Политика: "),
                Field("source", "Файл или каталог: ")
              ),
              answers => Command.Anonymize(answers("policy"), answers("source"))
            )
          ),
          MenuItem(
            "Показать последний отчёт",
            MenuAction.Run(Command.ShowLastReport)
          ),
          MenuItem(
            "Перезагрузить конфигурацию",
            MenuAction.Run(Command.ReloadConfig)
          ),
          MenuItem(
            "Сохранить конфигурацию",
            MenuAction.Run(Command.SaveConfig)
          )
        )

      case Screen.PolicyEditor(policy) => // редактор политики
        Seq(
          MenuItem(
            "Изменить описание",
            MenuAction.Ask(
              Seq(Field("description", "Новое описание: ")),
              answers => Command.ChangePolicyDescription(policy, answers("description"))
            )
          ),
          MenuItem(
            "Задать список includes",
            MenuAction.Ask(
              Seq(Field("includes", "Новые includes через запятую (пусто = очистить): ")),
              answers =>
                Command.ChangePolicyIncludes(
                  policy,
                  CommandParser.splitIncludes(answers("includes"))
                )
            )
          ),
          MenuItem(
            "Изменить правило",
            MenuAction.Flow(MenuFlow.SelectRule(policy))
          ),
          MenuItem(
            "Удалить правило",
            MenuAction.Flow(MenuFlow.DeleteRule(policy))
          )
        )

      case Screen.RuleEditor(policy, ruleId) => // редактор правила
        Seq(
          MenuItem(
            "Изменить приоритет",
            MenuAction.Ask(
              Seq(Field("priority", "Новый приоритет: ")),
              answers =>
                Command.SetRulePriority(
                  policy,
                  ruleId,
                  CommandParser.intOr(answers("priority"), 100)
                )
            )
          ),
          MenuItem(
            "Включить/выключить",
            MenuAction.Run(Command.ToggleRule(policy, ruleId))
          ),
          MenuItem(
            "Изменить замену",
            MenuAction.Flow(MenuFlow.SetReplacement(policy, ruleId))
          ),
          MenuItem(
            "Изменить описание правила",
            MenuAction.Ask(
              Seq(Field("description", "Новое описание правила: ")),
              answers => Command.SetRuleDescription(policy, ruleId, answers("description"))
            )
          )
        )

  def item(screen: Screen, number: Int): Option[MenuItem] = // номер пункта это пункт меню
    items(screen).lift(number - 1)

  def zeroLabel(screen: Screen): String = // значене пункта 0 в зависимости от экрана
    screen match
      case Screen.Main => "Выход"
      case _ => "Назад"
