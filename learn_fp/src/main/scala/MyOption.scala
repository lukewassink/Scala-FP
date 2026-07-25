sealed trait MyOption[+T] {
  def map[S](f: T => S): MyOption[S]

  def flatMap[S](f: T => MyOption[S]): MyOption[S]

  def filter(f: T => Boolean): MyOption[T]

  def get: T

  def getOrElse[S >: T](default: S): S
}

case class MySome[T](private val value: T) extends MyOption[T] {
  def map[S](f: T => S): MyOption[S] = MySome(f(value))

  def flatMap[S](f: T => MyOption[S]): MyOption[S] = f(value)

  def filter(f: T => Boolean): MyOption[T] =
    if f(value) then this else MyNone

  def get: T = value

  def getOrElse[S >: T](default: S): S = value
}

case object MyNone extends MyOption[Nothing] {
  def map[S](f: Nothing => S): MyOption[S] = MyNone

  def flatMap[S](f: Nothing => MyOption[S]): MyOption[S] = MyNone

  def filter(f: Nothing => Boolean): MyOption[Nothing] = MyNone

  def get: Nothing =
    throw new NoSuchElementException("None does not have a value to get")

  def getOrElse[S](default: S): S = default
}