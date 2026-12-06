package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import scala.collection.SortedSet
import uk.co.danielrendall.adventofcode.model.{LinearDirection, Loc, Loop}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.OrderingUtils.minMax
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day9 {

  private val testData: LazyList[String] =
    """7,1
      |11,1
      |11,7
      |9,7
      |9,5
      |2,5
      |2,3
      |7,3""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day9.txt").lines

  private val NumbersRegex = "^(\\d+),(\\d+)$".r

  @main def d9p1(): Unit = {
    def solve(list: LazyList[String]) = {
      val pairs: List[Point] = list.collect {
        case NumbersRegex(x, y) => Point(x.toLong, y.toLong)
      }.toList
      solvePart1(pairs)
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d9p2(): Unit = {
    def solve(list: LazyList[String]) = {
      val pairs: List[Point] = list.collect {
        case NumbersRegex(x, y) => Point(x.toLong, y.toLong)
      }.toList

      solvePart2(pairs)
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def solvePart1(pairs: List[Point]): Long = {
    @tailrec
    def outerRecurse(outerRemaining: List[Point], outerBestSoFar: Long): Long = {
      outerRemaining match {
        case outerHead :: outerRest =>
          @tailrec
          def innerRecurse(innerRemaining: List[Point], innerBestSoFar: Long): Long = {
            innerRemaining match {
              case innerHead :: innerRest =>
                val (xMin, xMax) = minMax(outerHead.x, innerHead.x)
                val (yMin, yMax) = minMax(outerHead.y, innerHead.y)
                val size = (xMax + 1 - xMin) * (yMax + 1 - yMin)
                innerRecurse(innerRest, Math.max(size, innerBestSoFar))
              case _ =>
                innerBestSoFar
            }
          }

          val size = innerRecurse(outerRest, outerBestSoFar)
          outerRecurse(outerRest, Math.max(size, outerBestSoFar))
        case _ =>
          outerBestSoFar
      }
    }

    outerRecurse(pairs, 0L)

  }

  private def solvePart2(pairs: List[Point]) = {
    val (xRankToXList, xToXRankList) = pairs.map(_.x).to(SortedSet).toList.zipWithIndex.map((x, rank) => ((rank + 1) -> x, x -> (rank + 1))).unzip
    val (yRankToYList, yToYRankList) = pairs.map(_.y).to(SortedSet).toList.zipWithIndex.map((y, rank) => ((rank + 1) -> y, y -> (rank + 1))).unzip
    val xRankToX: Map[Int, Long] = xRankToXList.toMap
    val xToXRank: Map[Long, Int] = xToXRankList.toMap
    val yRankToY: Map[Int, Long] = yRankToYList.toMap
    val yToYRank: Map[Long, Int] = yToYRankList.toMap
    val array = ArrayUtils.buildEmptyArray(xRankToX.keySet.max, yRankToY.keySet.max, _ => ' ', ' ')

    val loop: Loop[Point] = Loop(pairs)

    def link(x1: Int, y1: Int, x2: Int, y2: Int): Unit = {
      if (x1 == x2) {
        val (minY, maxY) = minMax(y1, y2)
        (minY to maxY).foreach(y => array.set(Loc(x1, y), '#'))
      } else if (y1 == y2) {
        val (minX, maxX) = minMax(x1, x2)
        (minX to maxX).foreach(x => array.set(Loc(x, y1), '#'))
      } else throw new IllegalStateException("Expect some kind of linkage")
    }

    val initialCursor: loop.Cursor = loop.newCursor


    @tailrec
    def outlineRegion(cursor: loop.Cursor): Unit = {
      val head = cursor.value
      val xRank = xToXRank(head.x)
      val yRank = yToYRank(head.y)

      val dirToLast = cursor.value.dirTo(cursor.prev.value)
      val dirToNext = cursor.value.dirTo(cursor.next.value)
      val symbol = (dirToLast, dirToNext) match {
        case (LinearDirection.Up, LinearDirection.Left) | (LinearDirection.Left, LinearDirection.Up) => '┘'
        case (LinearDirection.Up, LinearDirection.Right) | (LinearDirection.Right, LinearDirection.Up) => '└'
        case (LinearDirection.Down, LinearDirection.Left) | (LinearDirection.Left, LinearDirection.Down) => '┐'
        case (LinearDirection.Down, LinearDirection.Right) | (LinearDirection.Right, LinearDirection.Down) => '┌'
        case _ => throw new IllegalArgumentException(s"Illegal combination: $dirToLast, $dirToNext")
      }
      array.set(Loc(xRank, yRank), symbol)
      dirToLast match {
        case LinearDirection.Up =>
          (yToYRank(cursor.value.y) - 1 until(yToYRank(cursor.prev.value.y), -1)).foreach(y => array.set(Loc(xRank, y), '|'))
        case LinearDirection.Right =>
          (xToXRank(cursor.value.x) + 1 until xToXRank(cursor.prev.value.x)).foreach(x => array.set(Loc(x, yRank), '-'))
        case LinearDirection.Down =>
          (yToYRank(cursor.value.y) + 1 until yToYRank(cursor.prev.value.y)).foreach(y => array.set(Loc(xRank, y), '|'))
        case LinearDirection.Left =>
          (xToXRank(cursor.value.x) - 1 until(xToXRank(cursor.prev.value.x), -1)).foreach(x => array.set(Loc(x, yRank), '-'))
      }

      val next = cursor.next
      if (next != initialCursor) outlineRegion(next)
    }

    def populateInterior(): Unit = {
      array.rowIteratorLR.foreach(_.foreach { loc =>
        if (array.get(loc) == ' ') {
          @tailrec
          def getLinesCrossed(curLoc: Loc, crossed: Int): Int = {
            if (curLoc.x > array.width) crossed else {
              array.get(curLoc) match {
                case ' ' | '-' | '└' | '┘' => getLinesCrossed(curLoc.right, crossed)
                case '|' | '┌' | '┐' => getLinesCrossed(curLoc.right, crossed + 1)
                case x => throw new IllegalArgumentException(s"Bad char: $x")
              }
            }
          }
          if (getLinesCrossed(loc, 0) % 2 == 1) {
            array.set(loc, '#')
          }
        } else {
          array.set(loc, '#') // border things are inside
        }
      })
    }

    @tailrec
    def outerRecurse(outerRemaining: List[Point], outerBestSoFar: Long): Long = {
      outerRemaining match {
        case outerHead :: outerRest =>
          @tailrec
          def innerRecurse(innerRemaining: List[Point], innerBestSoFar: Long): Long = {
            innerRemaining match {
              case innerHead :: innerRest =>
                val (xMin, xMax) = minMax(outerHead.x, innerHead.x)
                val (yMin, yMax) = minMax(outerHead.y, innerHead.y)
                val xMinRank = xToXRank(xMin)
                val xMaxRank = xToXRank(xMax)
                val yMinRank = yToYRank(yMin)
                val yMaxRank = yToYRank(yMax)
                val allLocs: LazyList[Loc] = for {
                  x <- LazyList.from(xMinRank).takeWhile(_ <= xMaxRank)
                  y <- LazyList.from(yMinRank).takeWhile(_ <= yMaxRank)
                } yield Loc(x, y)
                if (allLocs.forall(l => array.get(l) == '#')) {
                  val size = (xMax + 1 - xMin) * (yMax + 1 - yMin)
                  innerRecurse(innerRest, Math.max(size, innerBestSoFar))
                } else innerRecurse(innerRest, innerBestSoFar)
              case _ =>
                innerBestSoFar
            }
          }

          val size = innerRecurse(outerRest, outerBestSoFar)
          outerRecurse(outerRest, Math.max(size, outerBestSoFar))
        case _ =>
          outerBestSoFar
      }
    }

    outerRecurse(pairs, 0L)

    outlineRegion(initialCursor)
    populateInterior()
    outerRecurse(pairs, 0L)

  }

  private case class Point(x: Long, y: Long) {
    def dirTo(other: Point): LinearDirection =
      if (x == other.x) {
        if (y == other.y) {
          throw new IllegalArgumentException(s"Point $other isn't in a line with $this")
        } else {
          if (y < other.y) LinearDirection.Down else LinearDirection.Up
        }
      } else if (y == other.y) {
        if (x < other.x) LinearDirection.Right else LinearDirection.Left
      } else throw new IllegalArgumentException(s"Point $other isn't in a line with $this")

    override def toString: String = s"($x,$y)"
  }

}

