// Numbers - pure type data with no fields or methods
sealed trait Peano

case object Zero extends Peano

case class Suc(prev: Peano) extends Peano

// Implement operations using a type class
trait CanAdd[T]:
  def sum(a: T, b: T): T

given CanAdd[Peano]:
  def sum(a: Peano, b: Peano): Peano =
    a match {
      case Zero => b
      case Suc(c) => sum(c, Suc(b))
    }

def add[T](a: T, b: T)(using adder: CanAdd[T]): T = adder.sum(a, b)

extension (p: Peano)
  infix def +(other: Peano): Peano = add(p, other)

trait CanMultiply[T]:
  def multiply(a: T, b: T): T

given CanMultiply[Peano]:
  def multiply(a: Peano, b: Peano): Peano =
    a match {
      case Zero => Zero
      case Suc(c) => b + multiply(c, b)
    }


def multiply(a: Peano, b: Peano)(using multiplier: CanMultiply[Peano]): Peano =
  multiplier.multiply(a, b)

extension (p: Peano)
  infix def *(other: Peano): Peano = multiply(p, other)