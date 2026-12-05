package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import scala.collection.{SortedMap, SortedSet}
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day7 {

  private val testData: LazyList[String] =
    """.......S.......
      |...............
      |.......^.......
      |...............
      |......^.^......
      |...............
      |.....^.^.^.....
      |...............
      |....^.^...^....
      |...............
      |...^.^...^.^...
      |...............
      |..^...^.....^..
      |...............
      |.^.^.^.^.^...^.
      |...............""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day7.txt").lines

  @main def d7p1(): Unit = {
    def solve(list: LazyList[String]) =
      solvePart1(list)

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d7p2(): Unit = {
    def solve(list: LazyList[String]) =
      solvePart2(list)

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def solvePart1(array: LazyList[String]): Int = {
    val filtered = array.filterNot(_.forall(_ == '.'))
    val start = filtered.head.indexOf('S')
    assert(start > -1)
    val splitters: List[SortedSet[Int]] = filtered.drop(1).map(_.indexesWhere(_ == '^').to(SortedSet)).toList

    @tailrec
    def recurse(remainingSplitterRows: List[SortedSet[Int]],
                currentBeams: SortedSet[Int],
                splitsSoFar: Int): Int =
      remainingSplitterRows match {
        case splitters :: next =>
          val untouchedBeams = currentBeams.diff(splitters)
          val splitBeams = currentBeams.intersect(splitters)
          val newBeams = splitBeams.flatMap(b => SortedSet(b-1, b+1))
          recurse(next, untouchedBeams.union(newBeams), splitsSoFar + splitBeams.size)
        case _ => splitsSoFar
      }

    recurse(splitters, SortedSet(start), 0)
  }

  private def solvePart2(array: LazyList[String]): Long = {
    val filtered = array.filterNot(_.forall(_ == '.'))
    val start = filtered.head.indexOf('S')
    assert(start > -1)
    val splitters: List[SortedSet[Int]] = filtered.drop(1).map(_.indexesWhere(_ == '^').to(SortedSet)).toList

    @tailrec
    def recurse(remainingSplitterRows: List[SortedSet[Int]],
                currentBeams: SortedMap[Int, Long]): Long =
      remainingSplitterRows match {
        case splitters :: next =>
          val (splitBeams: SortedMap[Int, Long], untouchedBeams: SortedMap[Int, Long]) = currentBeams.partition(b => splitters.contains(b._1))
          val newMap = splitBeams.foldLeft(untouchedBeams) { case (currentMap, (idx , count)) =>
            val newLeft = currentMap.getOrElse(idx - 1, 0L) + count
            val newRight = currentMap.getOrElse(idx + 1, 0L) + count
            currentMap.concat(Seq((idx - 1) -> newLeft, (idx + 1) -> newRight))
          }
          recurse(next, newMap)
        case _ =>
          currentBeams.values.sum
      }

    recurse(splitters, SortedMap(start -> 1))
  }

}

