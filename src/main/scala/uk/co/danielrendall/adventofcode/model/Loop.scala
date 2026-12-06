package uk.co.danielrendall.adventofcode.model

import scala.reflect.ClassTag

final class Loop[T](underlying: Array[T]) { outer =>

  def newCursor: Cursor = new Cursor(0)

  final class Cursor(private val idx: Int) {
    def value: T = underlying(idx)
    def prev: Cursor = new Cursor(if (idx == 0) underlying.length - 1 else idx - 1)
    def next: Cursor = new Cursor(if (idx == underlying.length - 1) 0 else idx + 1)

    private def myOuter: Loop[T] = outer

    override def equals(other: Any): Boolean = other match {
      case that: Cursor =>
        idx == that.idx && myOuter == that.myOuter
      case _ => false
    }

    override def hashCode(): Int = {
      val state = Seq(idx, myOuter)
      state.map(_.hashCode()).foldLeft(0)((a, b) => 31 * a + b)
    }
  }

}

object Loop {

  def apply[T: ClassTag](iterable: Iterable[T]): Loop[T] = new Loop(iterable.toArray)

}