package uk.co.danielrendall.adventofcode.y2025

import scala.util.matching.Regex
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day1 {

  private val testData: LazyList[String] =
    """L68
      |L30
      |R48
      |L5
      |R60
      |L55
      |L1
      |L99
      |R14
      |L82""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day1.txt").lines

  private val DialRegex: Regex = "^([RL])([0-9]+)$".r

  @main def d1p1(): Unit = {
    def solve(list: LazyList[String]): Int = {
      list.collect {
        case DialRegex(dir, num) => (dir, num.toInt)
      }.foldLeft((50, 0))((state, next) => {
        val initialPosition = state._1
        val delta = if (next._1 == "R") next._2 else -next._2
        val (finalPosition, inc) = p1FindNext(initialPosition, delta)
        (finalPosition, state._2 + inc)
      })._2
    }
  }

  private def p1FindNext(cur: Int, delta: Int): (Int, Int) = {
    val updatedPosition = cur + delta
    val finalPosition = if (updatedPosition < 0) then (updatedPosition + 100) else updatedPosition % 100
    (finalPosition, if (finalPosition == 0) 1 else 0)
  }

  @main def d1p2(): Unit = {

    def solve(list: LazyList[String]): Int = {
      list.collect {
        case DialRegex(dir, num) => (dir, num.toInt)
      }.foldLeft((50, 0))((state, next) => {
        val initialPosition = state._1
        val delta = if (next._1 == "R") next._2 else -next._2
        val (finalPosition, inc) = p2FindNext(initialPosition, delta)
        (finalPosition, state._2 + inc)
      })._2
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def p2FindNext(cur: Int, delta: Int): (Int, Int) = {
    val updatedPosition = cur + delta
    if (updatedPosition > 0) {
      val finalPosition = updatedPosition % 100
      val timesLooped = (updatedPosition - finalPosition) / 100
      (finalPosition, timesLooped)
    } else if (updatedPosition == 0) {
      (0, 1)
    } else {
      val (finalNegativePosition, c) = (updatedPosition % 100, Math.abs(updatedPosition / 100))
      val timesLooped = (updatedPosition - finalNegativePosition) / -100 + (if (cur > 0) 1 else 0)
      (if (finalNegativePosition < 0) finalNegativePosition + 100 else 0, timesLooped)
    }
  }
}

