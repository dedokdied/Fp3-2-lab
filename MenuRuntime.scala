sealed trait Step
// файл - двигатель меню, показывает экран, читает номер пункта и выполняет действие

object Step:
  case object Stay extends Step // остаться на текущ ем экране
  case class Push(screen: Screen) extends Step // открыть новый экран
  case object Quit extends Step // закрыть текущий уровень экранов

trait MenuHandler: // обработчик команд
  def execute(command: Command): IO[Unit] // выполнить команду и вернуть описание действия
  def flow(flow: MenuFlow): IO[Step] // выполнить сценарий и вернуть шаг

class MenuRuntime(ui: Ui, handler: MenuHandler): // обходчик меню
  def start(root: Screen): IO[Unit] = // запустить меню с начального экрана
    loop(List(root)) // стек экранов начинаем с коренного

  private def loop(stack: List[Screen]): IO[Unit] = // главный цикл меню, стек - список открытых экранов
    stack match
      case Nil => // если стек пустой, то
        IO.pure(()) // программа завершается, так работает выход на степ-1, тогда программа за неимением экрана просто кончается

      case screen :: _ => // текущий экран
        show(screen).flatMap { _ => // показать меню, потом
          ui.readLine("> ").flatMap { // прочитать ввод
            case None =>
              IO.pure(()) // завнершаем работу

            case Some(raw) => // ввод есть
              raw.toIntOption match // превращаем в число
                case None => // если не число
                  ui.println("Неизвестный пункт. Введите число из меню.")
                    .flatMap(_ => loop(stack)) // тот же экран

                case Some(0) =>
                  if stack.size == 1 then IO.pure(()) // выход на главном экране
                  else loop(stack.tail) // снять текущий экран

                case Some(choice) => // если все ок, номер пункта выбран
                  Menu.item(screen, choice) match // достаем пункт из меню
                    case None =>
                      ui.println("Неизвестный пункт. Введите число из меню.")
                        .flatMap(_ => loop(stack)) // повторить

                    case Some(item) => // пункт нашли
                      handle(item.action).flatMap { // выполняем
                        case Step.Stay => // остаемся
                          loop(stack)
                        case Step.Push(next) => // идем дальше
                          loop(next :: stack)
                        case Step.Quit => // выходим
                          IO.pure(())
                      }
          }
        }

  private def show(screen: Screen): IO[Unit] = // показать экран
    ui.println("").flatMap { _ => // отступ
      ui.println(s"=== ${Menu.title(screen)} ===").flatMap { _ => // заголовок
        Menu.items(screen).zipWithIndex.foldLeft(IO.pure(())) { (action, pair) => // нумеруем пункты меню
          val (item, index) = pair // пункт + его индекс
          action.flatMap(_ => ui.println(s"${index + 1}) ${item.label}")) // накапливаем и печатаем этот пункт
        }.flatMap { _ => // когда все распечатали
          ui.println(s"0) ${Menu.zeroLabel(screen)}") // печатаем пункт 0
        }
      }
    }

  private def handle(action: MenuAction): IO[Step] = // выполнить действие выбранного пункта
    action match
      case MenuAction.Run(command) => // действие на входе
        handler.execute(command).map(_ => Step.Stay) // выполнить команду

      case MenuAction.Ask(fields, build) => // собираем данные у пользователя
        Input.collect(ui, fields).flatMap { // опрашиваем
          case None =>
            IO.pure(Step.Quit)
          case Some(answers) =>
            handler.execute(build(answers)).map(_ => Step.Stay) // построить команду из ответов, выполнить и остаться
        }

      case MenuAction.Flow(flow) => // многошаговый сценарий, например изменить политику, там много шагов
        handler.flow(flow) // обработчик сам вернет что нужно в многошаговом сценарии
