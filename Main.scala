case class AppState(config: Config, lastReport: Option[OperationReport]) // все состояния программы: конфиг + последний отчет

class ConsoleApp(ui: Ui) extends MenuHandler: // класс, умеющий выполнять команды и сценарии
  private val configPath = ConfigLoader.DefaultPath // путь к дефолтному конфигу

  private var state: AppState = AppState(ConfigLoader.defaultConfig, None) // текущее состояние, репорта не было

  def initialize: IO[Unit] = { // загрузи конфиг при старте
    ConfigLoader.loadOrDefault(configPath).flatMap { // загрузить или создать дефолтный
      case Right(config) => // Если все ок и файл загрузился / создался новый конфиг
        IO.delay { state = AppState(config, None) } // положить его в состояние

      case Left(error) => // если файл битый
        ui.println(Render.error(error)).flatMap { _ => // напечатать ошибку
          ui.println("Будет использована конфигурация по умолчанию.").flatMap { _ => // напечатать предупреждение
            IO.delay { state = AppState(ConfigLoader.defaultConfig, None) } // положить в состояние стандартный конфиг
          }
        }
    }
  }

def execute(command: Command): IO[Unit] = // выполнить команду меню
    command match //
      case Command.ShowPolicies => // команда: показать политики
        printLines(Render.policyList(state.config.policies)) // печатаем каждую строку

      case Command.ShowPolicy(name) => // показать одну политику по именеи
        PolicyService.find(state.config, name) match // поиск политики в конфиге
          case Left(error) => printError(error) // такой политики нет
          case Right(policy) => printLines(Render.policy(policy)) // политика есть - печатаем

      case Command.ValidatePolicy(name) => //проверить политику
        val errors = Engine.validatePolicy(name, state.config) //  собираем все ошибки
        if errors.isEmpty then ui.println("Политика корректна") // если ошибки не найдены, то
        else
          errors.foldLeft(IO.pure(())) { (action, error) =>  // склеиваем печать каждой политики
            action.flatMap(_ => ui.println("- " + Render.error(error))) // делаем накопление + печатаем
          }

      case Command.CreatePolicy(name, description) => // создать политику
        applyConfig(PolicyService.create(state.config, name, description)) {   // если создалось, то все ок
          ui.println(s"Политика '$name' создана").flatMap { _ =>
            log(s"Создана политика: $name")
          }
        }

      case Command.DeletePolicy(name) => // удалить политику
        applyConfig(PolicyService.delete(state.config, name)) { // пробуем удалить
          ui.println(s"Политика '$name' удалена").flatMap { _ =>
            log(s"Удалена политика: $name")
          }
        }

      case Command.ComposePolicy(name, description, includes) => // создать составную политику
        applyConfig(PolicyService.compose(state.config, name, description, includes)) { // собираем, если все ок то
          ui.println(s"Политика '$name' создана").flatMap { _ =>
            printPolicyWarnings(name, "Предупреждения/ошибки:").flatMap { _ => // предупреждения
              log(s"Составлена политика: $name")
            }
          }
        }

      case Command.ChangePolicyDescription(name, description) => // изменить описание политики
        applyConfig(PolicyService.setDescription(state.config, name, description)) {
          ui.println("Описание обновлено").flatMap { _ =>
            log(s"Политика $name изменена: описание")
          }
        }

      case Command.ChangePolicyIncludes(name, includes) => // поменять список вложенных политик
        applyConfig(PolicyService.setIncludes(state.config, name, includes)) {
          val errors = Engine.validatePolicy(name, state.config)
          val message =
            if errors.nonEmpty then printPolicyWarnings(name, "Предупреждения после изменения:") // если есть ошибки, то
            else ui.println("Includes обновлены")
          message.flatMap { _ =>
            log(s"Политика $name изменена: includes")
          }
        }

      case Command.AddBuiltinRule(policyName, rule) => // добавить встроенное правило
        applyConfig(PolicyService.addRule(state.config, policyName, rule)) {
          ui.println(s"Правило '${rule.id}' добавлено в политику '$policyName'").flatMap { _ =>
            log(s"Добавлено правило ${rule.id} в политику $policyName")
          }
        }

      case Command.SetRulePriority(policyName, ruleId, priority) => // поменять приоритетность политики
        applyConfig(
          PolicyService.updateRule(state.config, policyName, ruleId)(_.copy(priority = priority)) // копируем т.к. у нас правило val
        ) {
          ui.println(s"Правило $ruleId: приоритет теперь $priority").flatMap { _ =>
            log(s"Политика $policyName изменена: правило $ruleId")
          }
        }

      case Command.ToggleRule(policyName, ruleId) => // включить или выключить правило
        PolicyService.toggleRule(state.config, policyName, ruleId) match
          case Left(error) =>
            printError(error)
          case Right((config, enabled)) =>
            commitConfig(config) {
              ui.println(s"Правило $ruleId: активно = $enabled").flatMap { _ =>
                log(s"Политика $policyName изменена: правило $ruleId")
              }
            }

      case Command.SetRuleReplacement(policyName, ruleId, replacement) => // сменить замену у правила
        applyConfig(
          PolicyService.updateRule(state.config, policyName, ruleId)(_.copy(replacement = replacement))
        ) {
          ui.println(s"Правило $ruleId: замена изменена").flatMap { _ =>
            log(s"Политика $policyName изменена: правило $ruleId")
          }
        }

      case Command.SetRuleDescription(policyName, ruleId, description) => //  сменить описание правила
        applyConfig(
          PolicyService.updateRule(state.config, policyName, ruleId)(_.copy(description = description))
        ) {
          ui.println(s"Правило $ruleId: описание изменено").flatMap { _ =>
            log(s"Политика $policyName изменена: правило $ruleId")
          }
        }

      case Command.DeleteRule(policyName, ruleId) => // удалить правило
        applyConfig(PolicyService.deleteRule(state.config, policyName, ruleId)) {
          ui.println(s"Правило $ruleId удалено").flatMap { _ =>
            log(s"Политика $policyName изменена: правило $ruleId удалено")
          }
        }

      case Command.Preview(policy, source) => // предпросмотр обработки анонимизатора
        runAnonymize(policy, source, writeFiles = false) // мы делаем анонимизацию, но не записываем результат в файл

      case Command.Anonymize(policy, source) => // анонимизация
        runAnonymize(policy, source, writeFiles = true) // запись с файлом

      case Command.ShowLastReport => // посмотреть последний репорт
        showReport()

      case Command.ReloadConfig => // перечитать конфиг с диска
// если кратко, то нужно для пользователя, внутрь конфига короче можно вписать что-то от руки (правило и политики + шаблоны замены и их можно получить в программе
// с помощью обновления конфига
        reloadConfig()

      case Command.SaveConfig => // сохранить конфиг
        saveConfig().flatMap {
          case Left(error) => printError(error)
          case Right(_) => ui.println("Конфигурация сохранена")
        }

  def flow(flow: MenuFlow): IO[Step] = { // выполнить сценарий меню
    // возвращает следующий шаг навигации в меню
    flow match
  }
case MenuFlow.EditPolicy => // изменить политику
        editPolicy()

      case MenuFlow.SelectRule(policy) => // выбрать правило
        selectRule(policy)

      case MenuFlow.DeleteRule(policy) => // удалить правило
        deleteRule(policy)

      case MenuFlow.AddBuiltinRule => // добавить встроенное правило
        addBuiltinRule()

      case MenuFlow.SetReplacement(policy, ruleId) => // задать правилу замену
        setReplacement(policy, ruleId)

  private def editPolicy(): IO[Step] = // редактирование политики
    Input.askPolicyName(ui).flatMap { // спросить имя политики
      case None =>
        IO.pure(Step.Quit) // если ввода нет, то выйти из меню
      case Some(name) =>
        PolicyService.find(state.config, name) match // найти политику
          case Left(error) =>
            printError(error).map(_ => Step.Stay) // если ошибка, то остаемся в меню
          case Right(policy) =>
            IO.pure(Step.Push(Screen.PolicyEditor(policy.name)))
    }

  private def selectRule(policyName: String): IO[Step] = // выбрать правило для редактирования
    PolicyService.find(state.config, policyName) match
      case Left(error) =>
        printError(error).map(_ => Step.Stay)

      case Right(policy) =>
        if policy.rules.isEmpty then
          ui.println("В политике нет правил").map(_ => Step.Stay)
        else
          Input.selectRule(ui, policy).flatMap { // показать список, спросить номер
            case RuleSelection.Selected(ruleId) =>
              IO.pure(Step.Push(Screen.RuleEditor(policyName, ruleId))) // экран редактора правил
            case RuleSelection.Invalid => // ввод неверен
              ui.println("Неверный номер").map(_ => Step.Stay)
            case RuleSelection.Cancelled => // если ввода нет
              IO.pure(Step.Quit)
          }

  private def deleteRule(policyName: String): IO[Step] = // удалить правило
    PolicyService.find(state.config, policyName) match // найти политику
      case Left(error) =>
        printError(error).map(_ => Step.Stay) // политики нет или друга ошибка

      case Right(policy) =>
        if policy.rules.isEmpty then
          ui.println("В политике нет правил").map(_ => Step.Stay)
        else
          Input.askRuleIdForDeletion(ui, policy).flatMap { // спросить id
            case None =>
              IO.pure(Step.Quit) // если пусть, то выход
            case Some(ruleId) =>
              execute(Command.DeleteRule(policyName, ruleId)).map(_ => Step.Stay) // если есть, то удаляем
          }

  private def addBuiltinRule(): IO[Step] = // добавление правила
    Input.addBuiltinRule(ui).flatMap { // диалог в инпуте
      case Some(command) =>
        execute(command).map(_ => Step.Stay) //
      case None =>
        IO.pure(Step.Quit)
    }

  private def setReplacement(policyName: String, ruleId: String): IO[Step] = // установить сценарий замены
    Input.readReplacement(ui).flatMap { // читаем тип замены и тд
      case Some(replacement) =>
        execute(Command.SetRuleReplacement(policyName, ruleId, replacement)).map(_ => Step.Stay)
      case None =>
        IO.pure(Step.Quit)
    }

  private def commitConfig(config: Config)(onSuccess: IO[Unit]): IO[Unit] = // полождить новый конфиг в состояние и сохранить его
    IO.delay { state = state.copy(config = config) }.flatMap { _ =>
      saveConfig().flatMap {
        case Left(error) =>
          printError(error)
        case Right(_) =>
          onSuccess
      }
    }

  private def applyConfig(result: Either[AppError, Config])(onSuccess: IO[Unit]): IO[Unit] = // применить конфиг
    result match
      case Left(error) =>
        printError(error)
      case Right(config) =>
        commitConfig(config)(onSuccess)

  private def printPolicyWarnings(name: String, title: String): IO[Unit] = // вывод предупреждений политики
    val errors = Engine.validatePolicy(name, state.config)
    if errors.isEmpty then IO.pure(()) // если нету предупреждений, то пусто
    else
      ui.println(title).flatMap { _ =>
        errors.foldLeft(IO.pure(())) { (action, error) =>
          action.flatMap(_ => ui.println("- " + Render.error(error)))
        }
      }

  private def runAnonymize(policy: String, source: String, writeFiles: Boolean): IO[Unit] = // запускаем анонимизацию
    Engine.anonymize(policy, source, state.config, writeFiles).flatMap {
      case Left(error) =>
        printError(error).flatMap { _ =>
          log(s"Ошибка команды: ${Render.error(error)}")
        }

      case Right(report) =>
        val remember = IO.delay { state = state.copy(lastReport = Some(report)) } //

        val details = // что показываем дополнительно
          if !writeFiles then // предпросмотр
            report.fileResults.headOption match
              case Some(result) => printLines(Render.filePreview(result))
              case None => IO.pure(())
          else // реальная анонимизация (не предпросмотр)
            report.fileResults
              .filter(result => result.error.nonEmpty || result.skipped) // ошибки и пропуски
              .foldLeft(IO.pure(())) { (action, result) => // цепочка печати
                action.flatMap(_ =>
                  ui.println(s"Файл ${result.relativePath}: ${Render.fileStatus(result)}")
                )
              }

        remember.flatMap { _ => // запомнить
          printLines(Render.report(report)).flatMap { _ => // печатаем краткую инфу отчета
            details // печатаем детали
          }
        }
    }

  private def showReport(): IO[Unit] = // посмотреть сохраненный отчет
    state.lastReport match
      case None =>
        ui.println("Отчётов ещё нет")

      case Some(report) =>
        printLines(Render.report(report)).flatMap { _ =>
          report.fileResults
            .filter(_.error.nonEmpty)
            .foldLeft(IO.pure(())) { (action, result) =>
              val printFileError: IO[Unit] = result.error match
                case Some(error) =>
                  ui.println(s"Ошибка файла: ${result.relativePath}: ${Render.error(error)}")
                case None =>
                  IO.pure(())
              action.flatMap(_ => printFileError)
            }
            .flatMap { _ =>
              report.fileResults
                .filter(_.skipped) // скипнутые файлы
                .foldLeft(IO.pure(())) { (action, result) =>
                  action.flatMap(_ => ui.println(s"Файл пропущен: ${result.relativePath}"))
                }
            }
        }

  private def reloadConfig(): IO[Unit] = // перечитать конфиг с диска
    ConfigLoader.load(configPath).flatMap {
      case Right(config) =>
        IO.delay { state = state.copy(config = config) }.flatMap { _ =>
          ui.println("Конфигурация перезагружена").flatMap { _ =>
            log("Конфигурация перезагружена")
          }
        }

      case Left(error) =>
        printError(error).flatMap { _ =>
          ui.println("Продолжаю использовать последнюю корректную версию.")
        }
    }

  private def saveConfig(): IO[Either[AppError, Unit]] = // сохранить конфиг
    ConfigLoader.save(configPath, state.config).flatMap {
      case Right(_) =>
        log("Конфигурация сохранена").map(_ => Right(()): Either[AppError, Unit]) // лог + вернуть right
      case Left(error) =>
        IO.pure(Left(error): Either[AppError, Unit]) // ошибка
    }

  private def log(message: String): IO[Unit] = // запись события в лог файл
    Logger.log(state.config.settings.logFile, message)

  private def printError(error: AppError): IO[Unit] = // вывол ошибки
    ui.println(Render.error(error))

  private def printLines(lines: Seq[String]): IO[Unit] = // напечатать список строк
    lines.foldLeft(IO.pure(())) { (action, line) => // склеиваем печать строк в одну цепочку
      action.flatMap(_ => ui.println(line))
    }

@main
def run(): Unit = // вход
  val ui = ConsoleUi
  val app = new ConsoleApp(ui)
  val program =
    app.initialize.flatMap { _ =>
      new MenuRuntime(ui, app).start(Screen.Main)
    }
  program.run() // запуск всего в программе
