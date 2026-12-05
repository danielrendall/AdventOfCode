package uk.co.danielrendall.adventofcode.y2025

import uk.co.danielrendall.adventofcode.utils.LazyListUtils.groupSeparatedBy
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day6 {

  // Training space is significant
  private val testData: LazyList[String] =
    LazyList(
      "123 328  51 64 ",
      " 45 64  387 23 ",
      "  6 98  215 314",
      "*   +   *   +  "
    )

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day6.txt").lines

  private def linesReadVertically(source: LazyList[String]): LazyList[String] = {
    val array: Array[Array[Char]] = source.map(_.toCharArray).toArray
    assert(array.length > 0)
    val headLength = array.head.length
    assert(array.forall(a => a.length == headLength))
    LazyList.unfold(headLength - 1) { colIndex =>
      if (colIndex > -1) {
       Some((array.map(_(colIndex)).mkString.trim, colIndex - 1))
      } else None
    }
  }

  @main def d6p1(): Unit = {
    def solve(list: LazyList[String]) = {
      val normalised: Array[Array[String]] = list.map(_.split("\\s+")).toArray
      val height = normalised.length
      val width = normalised.head.length

      (0 until width).map { col =>
        val longs = (0 until (height - 1)).map { row =>
          normalised(row)(col).toLong
        }
        if (normalised(height - 1)(col) == "+") longs.sum else longs.product
      }.sum
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d6p2(): Unit = {
    def solve(list: LazyList[String]) = {
      linesReadVertically(list)
        .groupSeparatedBy("")
        .map { group =>
          // last thing in the group should have the + or * symbol at the end
          val simpleNumbers = group.dropRight(1)
          val last = group.last
          val longs = (simpleNumbers :+ last.dropRight(1).trim).map(_.toLong)
          if (last.endsWith("+")) longs.sum else longs.product
        }.sum
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}

