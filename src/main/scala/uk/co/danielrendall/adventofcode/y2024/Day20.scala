package uk.co.danielrendall.adventofcode.y2024

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.model.{Array2D, LinearDirection, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day20 {

  private val testData: LazyList[String] =
    """###############
      |#...#...#.....#
      |#.#.#.#.#.###.#
      |#S#...#.#.#...#
      |#######.#.#.###
      |#######.#.#...#
      |#######.#.###.#
      |###..E#...#...#
      |###.#######.###
      |#...###...#...#
      |#.#####.#.###.#
      |#.#...#.#.#...#
      |#.#.#.#.#.#.###
      |#...#...#...###
      |###############""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day20.txt").lines

  @tailrec
  private def findPath(cur: Loc,
                       lastLoc: Option[Loc],
                       end: Loc,
                       accum: List[Loc])
                      (implicit grid: Array2D[Char]): List[Loc] =
    if (cur == end) (end :: accum).reverse.tail
    else {
      LinearDirection.all.map(_(cur)).find { next =>
        lazy val char = grid.get(next)
        !lastLoc.contains(next) && char != '#'
      } match
        case Some(next) =>
          findPath(next, Some(cur), end, cur :: accum)
        case None =>
          throw new IllegalStateException("No path")
    }


  private def findCheats(start: Loc,
                         end: Loc,
                         maxPath: Int)
                        (implicit grid: Array2D[Char]): Set[LocAndDistanceAndValue] = {
    val path = findPath(start, None, end, List(start))
    val timeGrid = ArrayUtils.buildEmptyArray[Int](grid.width, grid.height, _ => -1, -2)
    path.zipWithIndex.foreach { case (loc, idx) => timeGrid.set(loc, idx) }

    // Spend a lot of time thinking that cheats had to involve moving solely on the '#' region, turns out that it's much
    // simpler than that

    def findCheatsFrom(start: Loc): Set[LocAndDistanceAndValue] = {
      val timeAtStart = timeGrid.get(start)
      start.uptoManhattanDistance(maxPath).filter(l => grid.contains(l) && (grid.get(l) != '#')).map { possible =>
        val timeSaving = timeGrid.get(possible) - timeAtStart
        LocAndDistanceAndValue(possible, start.manhattanDistance(possible), timeSaving)
      }.filter(_.overallSaving > 0).toSet
    }

    path.flatMap(loc => findCheatsFrom(loc)).toSet
  }

  @main def d20p1(): Unit = {
    def solve(list: LazyList[String], minSaving: Int) =
      implicit val grid: Array2D[Char] = ArrayUtils.buildBorderedArray(list, identity, '#')
      val start = grid.findLocs(_ == 'S').head
      val end = grid.findLocs(_ == 'E').head
      val savings = findCheats(start, end, 2)
      //      savings.groupBy(_.overallSaving).toList.sortBy(_._1).foreach { case (saving, paths) =>
      //        println("Found " + paths.size + " with saving " + saving)
      //      }
      savings.count(_.overallSaving >= minSaving)

    println("Test: " + solve(testData, 0))
    println("Actual: " + solve(numbers, 100))
  }

  // 285
  @main def d20p2(): Unit = {
    def solve(list: LazyList[String], minSaving: Int) =
      implicit val grid: Array2D[Char] = ArrayUtils.buildBorderedArray(list, identity, '#')
      val start = grid.findLocs(_ == 'S').head
      val end = grid.findLocs(_ == 'E').head
      val savings = findCheats(start, end, 20)
      //      savings.groupBy(_.overallSaving).toList.sortBy(_._1).foreach { case (saving, list) =>
      //        println("There are " + list.size + " cheats that save " + saving)
      //      }
      savings.count(_.overallSaving >= minSaving)

    println("Test: " + solve(testData, 50))
    println("Actual: " + solve(numbers, 100))
  }

  private case class Path(listFromStart: List[Loc])
                         (implicit grid: Array2D[Char]) {

    def end: Loc =
      listFromStart.head

    def possibles: Seq[Path] =
      LinearDirection.all.map(_(end))
        .filter(grid.contains)
        .map(newEnd => Path(newEnd :: listFromStart))

    def getChar: Char = grid.get(end)

    def length: Int = listFromStart.size
  }

  private case class LocAndDistanceAndValue(loc: Loc, distance: Int, saving: Int) {
    def overallSaving: Int = saving - distance
  }

}

