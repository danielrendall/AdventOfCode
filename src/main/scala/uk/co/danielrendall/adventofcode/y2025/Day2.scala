package uk.co.danielrendall.adventofcode.y2025

import scala.collection.{SortedSet, mutable}
import scala.util.matching.Regex
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day2 {

  private val testData: LazyList[String] =
    """11-22,95-115,998-1012,1188511880-1188511890,222220-222224,
      |1698522-1698528,446443-446449,38593856-38593862,565653-565659,
      |824824821-824824827,2121212118-2121212124""".stripMargin.splitAndTrimToList.flatMap(_.split(','))

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day2.txt").lines.flatMap(_.split(','))

  private val RangeRegex: Regex = "^([0-9]+)-([0-9]+)$".r

  @main def d2p1(): Unit = {
    def solve(list: LazyList[String]): BigInt = list.toList.collect {
      case RangeRegex(start, end) =>
        p1CountInvalid(start, end)
    }.sum

    println(solve(testData))
    println(solve(numbers))
  }

  @main def d2p2(): Unit = {
    def solve(list: LazyList[String]): BigInt = list.toList.collect {
      case RangeRegex(start, end) =>
        p2CountInvalid(start, end)
    }.sum

    println(solve(testData))
    println(solve(numbers))
  }

  private def p1CountInvalid(start: String, end: String): BigInt = {
    val s = BigInt(start)
    val e = BigInt(end)
    (s to e).filter { bi =>
      val numString = bi.toString
      val l = numString.length
      if (l % 2 == 0) {
        numString.substring(0, l / 2) == numString.substring(l / 2, l)
      } else false
    }.sum
  }

  private def p2CountInvalid(start: String, end: String): BigInt = {
    val divisorLookup: mutable.Map[Int, SortedSet[Int]] = mutable.HashMap[Int, SortedSet[Int]]()

    def getDivisors(i: Int): SortedSet[Int] =
      divisorLookup.getOrElseUpdate(i, {
        (1 to i / 2).filter(d => i % d == 0).to(SortedSet)
      })

    val s = BigInt(start)
    val e = BigInt(end)
    (s to e).filter { bi =>
      val numString = bi.toString
      val l = numString.length
      val divisorCount = getDivisors(l)
      divisorCount.exists { d =>
        val n = l / d
        val init = numString.substring(0, d)
        (1 until n).forall(g => {
          numString.substring(g * d, (g + 1) * d) == init
        })
      }
    }.sum
  }
}

