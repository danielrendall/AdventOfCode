package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day4 {

  private val testData: LazyList[String] =
    """..@@.@@@@.
      |@@@.@.@.@@
      |@@@@@.@.@@
      |@.@@@@..@.
      |@@.@@@@.@@
      |.@@@@@@@.@
      |.@.@.@.@@@
      |@.@@@.@@@@
      |.@@@@@@@@.
      |@.@.@@@.@.""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day4.txt").lines

  @main def d4p1(): Unit = {
    def solve(list: LazyList[String]) = {
      val grid = ArrayUtils.buildBorderedArray(list, identity, '.')
      grid.locsLazy.filter(loc => grid.get(loc) == '@').count { loc =>
        loc.allAdjacent.count(adj => grid.get(adj) == '@') < 4
      }
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d4p2(): Unit = {
    def solve(list: LazyList[String]) = {
      val grid = ArrayUtils.buildBorderedArray(list, identity, '.')

      @tailrec
      def removeLocs(count: Int): Int = {
        val removable = grid.locsLazy.filter(loc => grid.get(loc) == '@').filter { loc =>
          loc.allAdjacent.count(adj => grid.get(adj) == '@') < 4
        }
        if (removable.isEmpty) count else {
          removable.foreach(loc => grid.set(loc, '.'))
          removeLocs(count + removable.length)
        }
      }

      removeLocs(0)
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}

