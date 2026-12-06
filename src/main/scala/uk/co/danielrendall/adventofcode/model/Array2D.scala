package uk.co.danielrendall.adventofcode.model

import scala.reflect.ClassTag
import uk.co.danielrendall.adventofcode.utils.ArrayUtils

// Width and Height don't include the border
case class Array2D[T](array: Array[Array[T]], width: Int, height: Int)
                     (implicit classTag: ClassTag[T]) {

  private lazy val borderLine: Array[T] = array.head
  lazy val borderValue: T = borderLine.head

  def locs: Seq[Loc] = for {
    y <- 1 to height
    x <- 1 to width
  } yield Loc(x, y)

  def locsLazy: LazyList[Loc] = for {
    y <- LazyList.from(1).takeWhile(_ <= height)
    x <- LazyList.from(1).takeWhile(_ <= width)
  } yield Loc(x, y)

  def locsAndValues: Seq[(Loc, T)] = for {
    y <- 1 to height
    x <- 1 to width
  } yield (Loc(x, y), array(y)(x))

  def map(fn: Loc => T): Array2D[T] = {
    val middle = (for {
      y <- 1 to height
    } yield {
      (borderValue +: (for {
        x <- 1 to width
      } yield fn(Loc(x, y))) :+ borderValue).toArray[T]
    }).toArray[Array[T]]
    val newArray: Array[Array[T]] = borderLine +: middle :+ borderLine
    Array2D(newArray, width, height)
  }

  def mapValues[U](fn: T => U)
                  (implicit ctU: ClassTag[U]): Array2D[U] = {
    val newBorder = fn(borderValue)
    val newBorderLine = borderLine.map(fn)
    val middle = (for {
      y <- 1 to height
    } yield {
      (newBorder +: (for {
        x <- 1 to width
      } yield fn(get(Loc(x, y)))) :+ newBorder).toArray[U]
    }).toArray[Array[U]]
    val newArray: Array[Array[U]] = newBorderLine +: middle :+ newBorderLine
    Array2D(newArray, width, height)
  }

  def map[W](fn: Loc => W,
             borderValue: W)
            (implicit classTag: ClassTag[W]): Array2D[W] = {
    val firstAndLast = Array.fill[W](width + 2)(borderValue)
    val middle = (for {
      y <- 1 to height
    } yield {
      (borderValue +: (for {
        x <- 1 to width
      } yield fn(Loc(x, y))) :+ borderValue).toArray[W]
    }).toArray[Array[W]]
    val newArray: Array[Array[W]] = firstAndLast +: middle :+ firstAndLast
    Array2D(newArray, width, height)
  }

  def max(implicit ordering: Ordering[T]): T = locs.map(get).max

  def min(implicit ordering: Ordering[T]): T = locs.map(get).min

  override def toString: String = toString(",")

  def toString(sep: String): String =
    (1 to height).map(array.apply).map { row =>
      (1 to width).map(row.apply).mkString(sep)
    }.mkString("\n")

  def update(loc: Loc, fn: T => T): Array2D[T] = {
    val updated: Array[Array[T]] = array.zipWithIndex.map { case (row, rowIndex) =>
      if (rowIndex != loc.y) row
      else row.zipWithIndex.map { case (cell, columnIndex) =>
        if (columnIndex != loc.x) cell
        else fn(cell)
      }
    }
    copy(array = updated)
  }

  // Beware - mutates the arrays - need to make sure they aren't the same object!
  def updateMut(loc: Loc, fn: T => T): Array2D[T] = {
    val cur = array(loc.y)(loc.x)
    array(loc.y)(loc.x) = fn(cur)
    this
  }

  // Mutates the array!
  def set(loc: Loc, t: T): Unit = {
    array(loc.y)(loc.x) = t
  }

  def expand: Array2D[T] = {
    val newWidth = width + 2
    val newHeight = height + 2
    Array2D.fill(newWidth, newHeight)(borderValue).map { loc =>
      get(loc.upLeft)
    }
  }

  def rowIteratorLR: LazyList[LazyList[Loc]] = {
    for (y <- numList(1, height)) yield {
      for (x <- numList(1, width)) yield Loc(x, y)
    }
  }

  def rowIteratorRL: LazyList[LazyList[Loc]] = {
    for (y <- numList(1, height)) yield {
      for (x <- numList(1, width)) yield Loc(width - x + 1, y)
    }
  }

  def columnIteratorTD: LazyList[LazyList[Loc]] = {
    for (x <- numList(1, width)) yield {
      for (y <- numList(1, height)) yield Loc(x, y)
    }
  }

  def columnIteratorDT: LazyList[LazyList[Loc]] = {
    for (x <- numList(1, width)) yield {
      for (y <- numList(1, height)) yield Loc(x, height - y + 1)
    }
  }


  def zip[U](other: Array2D[U]): Array2D[(T, U)] = {
    assert(width == other.width && height == other.height)
    val newArray = Array2D.fill(width, height)((borderValue, other.borderValue))
    locs.foreach(loc => newArray.set(loc, (get(loc), other.get(loc))))
    newArray
  }

  def insertRow(idx: Int, value: T): Array2D[T] = {
    val newHeight = height + 1
    Array2D.fill(width, newHeight)(borderValue).map { loc =>
      if (loc.y <= idx)
        get(loc)
      else
        get(loc.up)
    }
  }

  def insertCol(idx: Int, value: T): Array2D[T] = {
    val newWidth = width + 1
    Array2D.fill(newWidth, height)(borderValue).map { loc =>
      if (loc.x <= idx)
        get(loc)
      else
        get(loc.left)
    }
  }

  /**
   * Return a shallow copy of this array
   *
   * @return
   */
  def duplicate: Array2D[T] = ArrayUtils.buildEmptyArray(height, width, l => get(l), borderValue)

  /**
   * Return a new array, rotated 90 degrees clockwise
   */
  def rot90Clockwise: Array2D[T] = ArrayUtils.buildEmptyArray(height, width, l => get(Loc(l.y, height + 1 - l.x)), borderValue)

  /**
   * Return a new array, rotated 90 degrees anticlockwise
   */
  def rot90AntiClockwise: Array2D[T] = ArrayUtils.buildEmptyArray(height, width, l => get(Loc( width + 1 - l.y, l.x)), borderValue)

  /**
   * Return a new array, flipped about a horizontal axis
   */
  def flipHorizontal: Array2D[T] = ArrayUtils.buildEmptyArray(width, height, l => get(Loc(l.x, height + 1 - l.y)), borderValue)

  /**
   * Return a new array, flipped about a vertical axis
   */
  def flipVertical: Array2D[T] = ArrayUtils.buildEmptyArray(width, height, l => get(Loc(width + 1 - l.x, l.y)), borderValue)


  private def numList(start: Int, inclusiveEnd: Int): LazyList[Int] =
    (start to inclusiveEnd).to(LazyList)

  def get(loc: Loc): T = array(loc.y)(loc.x)

  def count(pred: T => Boolean): Int = locs.count(l => pred(get(l)))

  def withNewBorder(newBorder: T): Array2D[T] = map(loc => get(loc), newBorder)

  // Returned true if loc is in the non-bordered part of this array
  def contains(loc: Loc): Boolean = loc.x >= 1 && loc.x <= width && loc.y >= 1 && loc.y <= height

  def containsAll(locs: Loc*): Boolean = locs.forall(contains)

  def containsAll(locs: Iterable[Loc]): Boolean = locs.forall(contains)

  def findLocs(pred: T => Boolean): Seq[Loc] = locs.filter(l => pred(get(l)))

  def findLocsLazy(pred: T => Boolean): LazyList[Loc] = locsLazy.filter(l => pred(get(l)))
}

object Array2D {

  def fill[T](width: Int, height: Int)
             (init: T)
             (implicit ct: ClassTag[T]): Array2D[T] = {
    val emptyRow = List.fill[T](width + 2)(init)
    Array2D(LazyList.continually(emptyRow.toArray).take(height + 1).toArray, width, height)
  }


  // TODO - implement me
  implicit def Array2DIsNumeric[T: Numeric](implicit classTag: ClassTag[T]): Numeric[Array2D[T]] = new Numeric[Array2D[T]] {
    val numericForT: Numeric[T] = implicitly[Numeric[T]]

    override def plus(x: Array2D[T], y: Array2D[T]): Array2D[T] = x.zip(y).mapValues((x, y) => numericForT.plus(x, y))

    override def minus(x: Array2D[T], y: Array2D[T]): Array2D[T] = x.zip(y).mapValues((x, y) => numericForT.minus(x, y))

    override def times(x: Array2D[T], y: Array2D[T]): Array2D[T] = x.zip(y).mapValues((x, y) => numericForT.times(x, y))

    override def negate(x: Array2D[T]): Array2D[T] = x.mapValues(x => numericForT.negate(x))

    override def fromInt(x: Int): Array2D[T] = ???

    override def parseString(str: String): Option[Array2D[T]] = ???

    override def toInt(x: Array2D[T]): Int = ???

    override def toLong(x: Array2D[T]): Long = ???

    override def toFloat(x: Array2D[T]): Float = ???

    override def toDouble(x: Array2D[T]): Double = ???

    override def compare(x: Array2D[T], y: Array2D[T]): Int = ???
  }

}
