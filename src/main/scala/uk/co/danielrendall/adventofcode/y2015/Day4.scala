package uk.co.danielrendall.adventofcode.y2015

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day4 {

  private val testData: LazyList[String] =
    """abcdef""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2015/day4.txt").lines

  private val digest: MessageDigest = MessageDigest.getInstance("MD5")

  private def md5(str: String): Array[Byte] =
    digest.reset()
    digest.digest(str.getBytes(StandardCharsets.UTF_8))

  @main def d4p1(): Unit = {
    def solve(list: LazyList[String]) =
      LazyList.from(1).find { i =>
        val bytes = md5(list.head + i)
        bytes(0) == 0 && bytes(1) == 0 && (bytes(2) >= 0 && bytes(2) < 16)
      }.get

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d4p2(): Unit = {
    def solve(list: LazyList[String]) =
      LazyList.from(1).find { i =>
        val bytes = md5(list.head + i)
        bytes(0) == 0 && bytes(1) == 0 && bytes(2) == 0
      }.get

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}


