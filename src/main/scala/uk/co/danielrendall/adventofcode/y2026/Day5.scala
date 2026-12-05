package uk.co.danielrendall.adventofcode.y2026

import scala.annotation.tailrec
import scala.collection.SortedSet
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day5 {

  val testData: Seq[String] ="[9] [*9] [/2] [1->9] [oct] [bksp]".split("\\s").toSeq

  val numbers: Seq[String] = this.getClass.getResourceAsStream("/2026/day5.txt").lines.head.split("\\s").toSeq

  @main def d5p1(): Unit = {
    def solve(list: Seq[String]) = {
      val commands = list.map(Command.parse)
      val allStrings = solvePart1(commands)
      val allNumbers = allStrings.map(BigInt.apply)
      allNumbers.sum
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d5p2(): Unit = {
    def solve(list: Seq[String]) = {
      val commands = list.map(Command.parse)
      val allStrings = solvePart2(commands)
      val allNumbers = allStrings.map(BigInt.apply)
      allNumbers.sum
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def solvePart1(commands: Seq[Command]): SortedSet[String] = {

    @tailrec
    def testButtonPresses(numbersToTest: SortedSet[String],
                          allCreatedNumbers: SortedSet[String],
                          remainingPresses: Int): SortedSet[String] = {
      if (remainingPresses == 0) {
        allCreatedNumbers
      } else {
        val newNumbers = numbersToTest.flatMap { n => commands.map(_.perform(n)) }.diff(allCreatedNumbers)
        testButtonPresses(newNumbers, allCreatedNumbers union newNumbers, remainingPresses - 1)
      }
    }
    testButtonPresses(SortedSet("0"), SortedSet("0"), 3)
  }

  private def solvePart2(commands: Seq[Command]): SortedSet[String] = {

    @tailrec
    def testButtonPresses(numbersToTest: SortedSet[String],
                          allCreatedNumbers: SortedSet[String]): SortedSet[String] = {
      if (numbersToTest.isEmpty) {
        allCreatedNumbers
      } else {
        val newNumbers = numbersToTest.flatMap { n => commands.map(_.performRestricted(n)) }.diff(allCreatedNumbers)
        testButtonPresses(newNumbers, allCreatedNumbers union newNumbers)
      }
    }
    testButtonPresses(SortedSet("0"), SortedSet("0"))
  }

  private sealed trait Command {
    def perform(number: String): String

    final def performRestricted(number: String): String = {
      val test = perform(number)
      if (test.length <= 4) test else number
    }
  }
  private object Command {

    def parse(string: String): Command = string.drop(1).dropRight(1) match {
      case "oct" => Octal
      case "bksp" => Backspace
      case x if x.length == 1 && x.head.isDigit => Append(x.head)
      case x if x.length == 2 && x(1).isDigit =>
        if (x.head == '*') Multiply(x.drop(1).toInt)
        else if (x.head == '/') Divide(x.drop(1).toInt)
        else throw new IllegalArgumentException(s"Bad string '$x'")
      case x if x.length == 4 && x(0).isDigit && x(1) == '-' && x(2) == '>' && x(3).isDigit =>
        Replace(x(0), x(3))
      case x => throw new IllegalArgumentException(s"Bad string '$x'")
    }

    case class Append(digit: Char) extends Command {
      def perform(number: String): String = if (number == "0") s"$digit" else number.appended(digit)
    }

    case class Multiply(digit: Int) extends Command {
      private val asBigInt = BigInt(digit)
      def perform(number: String): String = (BigInt(number) * asBigInt).toString()
    }

    case class Divide(digit: Int) extends Command {
      private val asBigInt = BigInt(digit)
      def perform(number: String): String = (BigInt(number) / asBigInt).toString()
    }

    case class Replace(from: Char, to: Char) extends Command {
      def perform(number: String): String = number.replace(from, to)
    }

    case object Octal extends Command {
      def perform(number: String): String = BigInt(number).toString(8)
    }

    case object Backspace extends Command {
      def perform(number: String): String = if (number.length <= 1) "0" else number.dropRight(1)
    }
  }
}

