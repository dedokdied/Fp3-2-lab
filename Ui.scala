import scala.io.StdIn

trait Ui: // интерфейс без реализации
  def println(text: String): IO[Unit] // написать
  def readLine(prompt: String): IO[Option[String]] // прочитать

object ConsoleUi extends Ui: // реализация
  def println(text: String): IO[Unit] =
    IO.delay(Predef.println(text)) // просто заворачиваем вывод в IO

  def readLine(prompt: String): IO[Option[String]] =
    IO.delay {
      Predef.print(prompt) // вывод "приглашения" для ввода
      Option(StdIn.readLine()).map(_.trim) // ввод
      // убираем проблемы по краям
    }
