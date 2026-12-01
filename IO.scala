class IO[A](val run: () => A): // IO - описание действия run - запуск

  def map[B](f: A => B): IO[B] = { // преобразовать результат
    new IO(() => f(run()))
  }

  def flatMap[B](f: A => IO[B]): IO[B] = // выполнить текущее и еще одно действие
    new IO(() => f(run()).run())

object IO:
  def pure[A](value: A): IO[A] = new IO(() => value) // завернуть готовое значение в IO

  def delay[A](value: => A): IO[A] = new IO(() => value) // написать инсрукцию для отложенного действия, которое позже мы можем запустить
