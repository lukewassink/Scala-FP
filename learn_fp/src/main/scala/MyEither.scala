sealed trait MyEither[+A, +B] {
  def map[C](f: B => C): MyEither[A, C]

  def flatMap[A1 >: A, C](f: B => MyEither[A1, C]): MyEither[A1, C]

  def orElse[B1 >: B](default: B1): MyEither[A, B1]

  def getOrElse[B1 >: B](default: B1): B1
}

case class MyLeft[+A, +B](private val value: A) extends MyEither[A, B] {
  def map[C](f: B => C): MyEither[A, C] = MyLeft[A, C](value)

  def flatMap[A1 >: A, C](f: B => MyEither[A1, C]): MyEither[A1, C] =
    MyLeft[A1, C](value)

  def orElse[B1 >: B](default: B1): MyEither[A, B1] = MyRight[A, B1](default)

  def getOrElse[B1 >: B](default: B1): B1 = default
}

case class MyRight[+A, +B](private val value: B) extends MyEither[A, B] {
  def map[C](f: B => C): MyEither[A, C] = MyRight[A, C](f(value))

  def flatMap[A1 >: A, C](f: B => MyEither[A1, C]): MyEither[A1, C] = f(value)

  def orElse[B1 >: B](default: B1): MyEither[A, B1] = this

  def getOrElse[B1 >: B](default: B1): B1 = value
}
