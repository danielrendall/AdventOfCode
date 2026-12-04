package uk.co.danielrendall.adventofcode.y2026

import scala.annotation.tailrec
import scala.collection.SortedSet
import scala.collection.immutable.{AbstractSeq, LinearSeq}
import uk.co.danielrendall.adventofcode.utils.NumberUtils.{congruences, primes}
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day4 {

  val testData1: LazyList[String] =
    """rgbrgbrgbr
      |?rv
      |o??v???y
      |??bg?v??
      |??b?????
      |???""".stripMargin.splitAndTrimToList

  val testData2: LazyList[String] =
    """rro??
      |?g
      |?g???
      |??r?????
      |??g?
      |??
      |yy?v?o
      |???v
      |b?g??
      |?y??v?or
      |????r?o
      |??
      |?????
      |?r??v?r""".stripMargin.splitAndTrimToList

  val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2026/day4.txt").lines

  @main def d4p1(): Unit = {
    def solve(list: LazyList[String]) =
      list.map { string =>
        getPossibleRepeatLengths1(string).min
      }.sum

    println("Test: " + solve(testData1))
    println("Actual: " + solve(numbers))
  }

  @main def d4p2(): Unit = {
    def solve(list: LazyList[String]) = {
      val bigCode = list.mkString.trim
      getPossibleRepeatLengths2(bigCode).min
    }

    println("Test: " + solve(testData2))
    println("Actual: " + solve(numbers))
  }

  def getPossibleRepeatLengths1(s: String): SortedSet[Int] = {
    val indexesWithChars = s.indexesWhere(_ != '?')
    indexesWithChars.map { idx =>
      val thisChar = s.charAt(idx)
      (1 to s.length).filter { possibleMod =>
        congruences(idx, possibleMod)
          .takeWhile(_ < s.length)
          .forall { i =>
            val testChar = s.charAt(i)
            testChar == '?' || testChar == thisChar
          }
      }.to(SortedSet)
    }.fold((1 to s.length).to(SortedSet))(_ intersect _)
  }

  def getPossibleRepeatLengths2(s: String): SortedSet[Int] = {
    @tailrec
    def recurseAndTrim(remainingIndexes: List[Int],
                       indexesToSkip: SortedSet[Int],
                       possibleRepeatLengths: SortedSet[Int]): SortedSet[Int] =
      remainingIndexes match {
        case idx :: rest =>
          if (indexesToSkip.contains(idx)) {
            recurseAndTrim(rest, indexesToSkip, possibleRepeatLengths)
          } else {
            val thisChar = s.charAt(idx)

            @tailrec
            def testPossibleModulus(possibleMod: Int,
                                    innerIndexesToSkip: SortedSet[Int],
                                    innerPossibleRepeatLengths: SortedSet[Int]): (SortedSet[Int], SortedSet[Int]) = {
              if (possibleMod < s.length) {
                if (possibleRepeatLengths.contains(possibleMod)) {
                  val allCongruentIndexes = congruences(idx, possibleMod)
                    .takeWhile(_ < s.length)
                  if (allCongruentIndexes.forall { i =>
                    val testChar = s.charAt(i)
                    testChar == thisChar || s.charAt(i) == '?'
                  }) {
                    val congruencesWhichMatchChar = allCongruentIndexes.filter(i => s.charAt(i) == thisChar).toSet
                    testPossibleModulus(possibleMod + 1, innerIndexesToSkip.union(congruencesWhichMatchChar), innerPossibleRepeatLengths.union(SortedSet(possibleMod)))
                  } else {
                    testPossibleModulus(possibleMod + 1, innerIndexesToSkip, innerPossibleRepeatLengths)
                  }
                } else {
                  testPossibleModulus(possibleMod + 1, innerIndexesToSkip, innerPossibleRepeatLengths)
                }
              } else (innerIndexesToSkip, innerPossibleRepeatLengths)
            }

            val (newIndexesToSkip, newPossibleRepeatLengths) = testPossibleModulus(1, SortedSet.empty, SortedSet.empty)

            recurseAndTrim(rest, indexesToSkip union newIndexesToSkip, possibleRepeatLengths intersect newPossibleRepeatLengths)
          }
        case _ => possibleRepeatLengths
      }
    recurseAndTrim(s.indexesWhere(_ != '?').toList, SortedSet.empty, (1 until s.length).to(SortedSet))
  }
}

