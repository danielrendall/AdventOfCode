package uk.co.danielrendall.adventofcode.model

case class Loc(x: Int, y: Int) {

  def apply(move: Move): Loc = move match {
    case Move.NoMove => this
    case Move.Up(distance) => up(distance)
    case Move.UpLeft(distance) => upLeft(distance)
    case Move.Left(distance) => left(distance)
    case Move.DownLeft(distance) => downLeft(distance)
    case Move.Down(distance) => down(distance)
    case Move.DownRight(distance) => downRight(distance)
    case Move.Right(distance) => right(distance)
    case Move.UpRight(distance) => upRight(distance)
  }

  def up: Loc = up(1)

  def up(dist: Int): Loc = copy(y = y - dist)

  def down: Loc = down(1)

  def down(dist: Int): Loc = copy(y = y + dist)

  def left: Loc = left(1)

  def left(dist: Int): Loc = copy(x = x - dist)

  def right: Loc = right(1)

  def right(dist: Int): Loc = copy(x = x + dist)

  def upLeft: Loc = upLeft(1)

  def upLeft(dist: Int): Loc = Loc(x - dist, y - dist)

  def upRight: Loc = upRight(1)

  def upRight(dist: Int): Loc = Loc(x + dist, y - dist)

  def downLeft: Loc = downLeft(1)

  def downLeft(dist: Int): Loc = Loc(x - dist, y + dist)

  def downRight: Loc = downRight(1)

  def downRight(dist: Int): Loc = Loc(x + dist, y + dist)

  def gridAdjacent: Seq[Loc] = Seq(up, right, down, left)

  def allAdjacent: Seq[Loc] = Seq(up, upRight, right, downRight, down, downLeft, left, upLeft)

  def get[T](array2D: Array2D[T]): T = array2D.array(y)(x)

  def uptoManhattanDistance(d: Int): Seq[Loc] = (for {
    dx <- 0 to d
    dy <- 0 to d
    if dx + dy <= d
  } yield Seq(right(dx).up(dy), left(dx).up(dy), right(dx).down(dy), left(dx).down(dy))).flatten.distinct

  def atManhattanDistance(d: Int): Seq[Loc] = (for {
    dx <- 0 to d
    dy = d - dx
  } yield Seq(right(dx).up(dy), left(dx).up(dy), right(dx).down(dy), left(dx).down(dy))).flatten.distinct

  def manhattanDistance(other: Loc): Int = Math.abs(other.x - x) + Math.abs(other.y - y)
}

object Loc {

  implicit val ordering: Ordering[Loc] = Ordering.by[Loc, (Int, Int)](l => (l.y, l.x))
}
