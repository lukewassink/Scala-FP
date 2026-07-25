package type_peano

sealed trait Peano
class Zero extends Peano
class Suc[T <: Peano] extends Peano

type Add[A <: Peano, B <: Peano] <: Peano = A match
  case Zero => B
  case Suc[x] => Suc[Add[x, B]]

type One = Suc[Zero]
type Two = Suc[One]
type Three = Suc[Two]
type Four = Suc[Three]
type Five = Suc[Four]

type TwoPlusThree = Add[Two, Three]

def areEqual[A, B](using x: A =:= B): Boolean = true

val twoPlusThreeEqualFive = areEqual[TwoPlusThree, Five]
