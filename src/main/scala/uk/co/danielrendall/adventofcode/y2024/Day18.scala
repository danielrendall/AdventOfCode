package uk.co.danielrendall.adventofcode.y2024

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.model.{Array2D, LinearDirection, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day18 {

  private val testData: LazyList[String] =
    """5,4
      |4,2
      |4,5
      |3,0
      |2,1
      |6,3
      |2,4
      |1,5
      |0,6
      |3,3
      |2,6
      |5,1
      |1,2
      |5,5
      |2,5
      |6,5
      |1,4
      |0,4
      |6,4
      |1,1
      |6,1
      |1,0
      |0,5
      |1,6
      |2,0""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day18.txt").lines

  @tailrec
  private def findShortestPath(grid: Array2D[Char],
                               locs: List[List[Loc]],
                               metSoFar: Set[Loc],
                               target: Loc): Int = {
    locs match
      case nextPath :: rest =>
        val head = nextPath.head
        if (metSoFar.contains(head)) {
          findShortestPath(grid, rest, metSoFar, target)
        } else if (grid.get(head) == '#') {
          findShortestPath(grid, rest, metSoFar, target)
        } else if (head == target) {
          nextPath.length
        } else {
          val toTry = LinearDirection.all.map(d => d(head)).map(l => l :: nextPath)
          findShortestPath(grid, rest ++ toTry, metSoFar + head, target)
        }
      case Nil =>
        -1
  }

  private def hasSolution(grid: Array2D[Char],
                          start: Loc,
                          end: Loc): Boolean =
    findShortestPath(grid, List(List(start)), Set.empty, end) != -1

  private def binarySearch(pairs: Seq[Pair],
                           width: Int,
                           height: Int,
                           minBound: Int,
                           maxBound: Int): Int = {
    val middle = (minBound + maxBound) / 2
    if (middle == minBound) middle else {
      val grid = ArrayUtils.buildEmptyArray(width, height, _ => ' ', '#')
      pairs.take(middle).foreach(p => grid.set(p.loc, '#'))
      val start = Loc(1, 1)
      val end = Loc(width, height)
      if (hasSolution(grid, start, end)) {
        binarySearch(pairs, width, height, middle, maxBound)
      } else {
        binarySearch(pairs, width, height, minBound, middle)
      }
    }
  }

  @main def d18p1(): Unit = {
    def solve(list: LazyList[String], width: Int, height: Int, take: Int) =
      val pairs: Seq[Pair] = list.map(Pair.apply)
      val grid = ArrayUtils.buildEmptyArray(width, height, _ => ' ', '#')
      pairs.take(take).foreach(p => grid.set(p.loc, '#'))
      val start = Loc(1, 1)
      val end = Loc(width, height)
      findShortestPath(grid, List(List(start)), Set.empty, end) - 1


    println("Test: " + solve(testData, 7, 7, 12))
    println("Actual: " + solve(numbers, 71, 71, 1024))
  }

  @main def d18p2(): Unit = {
    def solve(list: LazyList[String], width: Int, height: Int) =
      val pairs = list.map(Pair.apply).toList
      val succeeds = binarySearch(pairs, width, height, 0, pairs.length)
      pairs.slice(succeeds, succeeds + 1)

    println("Test: " + solve(testData, 7, 7))
    println("Actual: " + solve(numbers, 71, 71))
  }

  private case class Pair(x: Int, y: Int) {
    def loc: Loc = Loc(x + 1, y + 1)
  }

  private val regex = "^([0-9]+),([0-9]+)$".r

  private object Pair {

    def apply(s: String): Pair = s match
      case regex(x, y) => Pair(x.toInt, y.toInt)

  }
}

