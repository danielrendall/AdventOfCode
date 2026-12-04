package uk.co.danielrendall.adventofcode.model

case class LocDir(loc: Loc, dir: LinearDirection) {
  def next: LocDir = copy(loc = dir(loc))

  def left: LocDir = copy(dir = dir.left)

  def right: LocDir = copy(dir = dir.right)

  def back: LocDir = copy(dir = dir.back)
}

