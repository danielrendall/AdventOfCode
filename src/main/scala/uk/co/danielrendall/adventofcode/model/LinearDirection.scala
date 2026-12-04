package uk.co.danielrendall.adventofcode.model

sealed abstract class LinearDirection(val op: Loc => Loc,
                                      val sym: Char,
                                      _right: => LinearDirection) {
  final lazy val right: LinearDirection = _right
  final lazy val back: LinearDirection = right.right
  final lazy val left: LinearDirection = back.right

  final lazy val opposite: LinearDirection = back

  def apply(loc: Loc): Loc = op(loc)

  final lazy val move: Move = this match
    case LinearDirection.Up => Move.up
    case LinearDirection.Right => Move.right
    case LinearDirection.Down => Move.down
    case LinearDirection.Left => Move.left
}

object LinearDirection {

  def apply(sym: Char): LinearDirection = map(sym)

  case object Up extends LinearDirection(_.up, '^',  Right)

  case object Right extends LinearDirection(_.right, '>', Down)

  case object Down extends LinearDirection(_.down, 'v', Left)

  case object Left extends LinearDirection(_.left, '<', Up)

  lazy val all: Seq[LinearDirection] = Seq(Up, Right, Down, Left)

  lazy val map: Map[Char, LinearDirection] = all.map(d => d.sym -> d).toMap
}
