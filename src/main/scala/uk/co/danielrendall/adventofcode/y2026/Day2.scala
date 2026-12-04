package uk.co.danielrendall.adventofcode.y2026

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*

object Day2 {

  private val numbers: String = this.getClass.getResourceAsStream("/2026/day2.txt").lines.head.trim

  @main def d2p1(): Unit = {
    def solve(list: String): Int = prepare(list).foldLeft(0) { case (curPos, next) =>
      val posMod6 = curPos % 6
      if (next > posMod6) curPos + (next - posMod6)
      else curPos + (next + 6 - posMod6)
    }

    println("Test1: " + solve("roygbv"))
    println("Test2: " + solve("vbgyor"))
    println("Test3: " + solve("vvvvvv"))
    println("Actual: " + solve(numbers))
  }

  @main def d2p2(): Unit = {
    def solve(list: String) = {
      val grouped = list.groupBy(identity).map { case (l, s) => l -> s.length }
      val base = grouped.values.sum * 6

      @tailrec
      def calcOffset(remainingChars: String, offset: Int): Int = {
        if (remainingChars.isEmpty) offset else {
          val (notFound, found) = remainingChars.span(c => !grouped.contains(c))
          if (found.isEmpty) {
            offset + 1 + notFound.length
          } else {
            calcOffset(found.tail, offset + 1 + notFound.length)
          }
        }
      }

      val offset = calcOffset("rvbgyo", -1)
      base - offset
    }

    println("Test1: " + solve("vrvbvg"))
    println("Test2: " + solve("groovyyoyo"))
    println("Test3: " + solve("roygbvroygbvroygbv"))
    println("Actual: " + solve(numbers))
  }

  private def prepare(string: String): Seq[Int] = string.map {
    case 'r' => 0
    case 'o' => 1
    case 'y' => 2
    case 'g' => 3
    case 'b' => 4
    case 'v' => 5
    case x => throw new IllegalArgumentException(s"Bad char: $x")
  }
}

