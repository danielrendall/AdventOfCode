package uk.co.danielrendall.adventofcode.y2024

import scala.collection.mutable
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day19 {

  private val testData: LazyList[String] =
    """r, wr, b, g, bwu, rb, gb, br
      |
      |brwrr
      |bggr
      |gbbr
      |rrbgbr
      |ubwu
      |bwurrg
      |brgr
      |bbrgwb""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day19.txt").lines

  private def solvePart1(design: String, availableTowels: List[String]): Boolean = {
    def possible(currentTowel: String): Boolean = {
      (currentTowel.isBlank) || (availableTowels.exists { design =>
        currentTowel.startsWith(design) && possible(currentTowel.substring(design.length))
      })
    }

    possible(design)
  }

  private def solvePart2(design: String, allTowels: List[String], unusedsolutionsCache: mutable.Map[(String, String), BigInt]): BigInt = {
    val solutionsCache = new mutable.HashMap[(String, String), BigInt]()

    def solve(target: String, towels: List[String], indexOfFrom: Int, accum: BigInt): BigInt = {
      towels match
        case towel :: remainingTowels =>
          target.indexOf(towel, indexOfFrom) match
            case -1 =>
              // This towel does not appear, so solve the current thing with the remaining towels
              solve(target, remainingTowels, -1, accum)
            case x =>
              // We can place this towel at x, so now we have to fill 0...x with towels, and (x + towel.length) with towels
              val firstBit = target.substring(0, x)
              assert(x + towel.length <= target.length)
              val lastBit = target.substring(x + towel.length, target.length)
              // We know that this towel doesn't exist in first bit, but it might appear in lastbit
              val countForFirstBit = if (firstBit.nonEmpty) {
                remainingTowels.headOption match {
                  case Some(firstRemaining) =>
                    solutionsCache.getOrElseUpdate((firstBit, firstRemaining), solve(firstBit, remainingTowels, -1, BigInt(0)))
                  case None =>
                    BigInt(0)
                }
              } else BigInt(1)
              val countForLastBit = if (lastBit.nonEmpty) {
                // We have at least got towel...
                solutionsCache.getOrElseUpdate((lastBit, towel), solve(lastBit, towels, -1, BigInt(0)))
              } else BigInt(1)
              solve(target, towels, x + 1, accum + (countForFirstBit * countForLastBit))
        case _ =>
          accum
    }

    solve(design, allTowels, -1, 0L)
  }

  private def getTowels(line: String): List[String] = line.split(',').map(_.trim).groupBy(_.length).toList.sortBy(_._1).reverse.flatMap { case (l, arr) => arr.toList.sorted }

  @main def d19p1(): Unit = {
    def solve(list: LazyList[String]) =
      val towels = getTowels(list.head)
      val designs = list.drop(2).toList
      designs.count(d => solvePart1(d, towels))

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d19p2(): Unit = {
    def solve(list: LazyList[String]) =
      val towels = getTowels(list.head)
      val designs = list.drop(2).toList
      val solutionsCache = new mutable.HashMap[(String, String), BigInt]()
      designs.map(d => solvePart2(d, towels, solutionsCache)).sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}

