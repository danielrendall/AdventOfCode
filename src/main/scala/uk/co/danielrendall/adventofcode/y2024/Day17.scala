package uk.co.danielrendall.adventofcode.y2024

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day17 {

  private val testData: LazyList[String] =
    """Register A: 729
      |Register B: 0
      |Register C: 0
      |
      |Program: 0,1,5,4,3,0""".stripMargin.splitAndTrimToList

  private val testData1: LazyList[String] =
    s"""Register A: ${(66 << 24) + (33 << 16) + (16 << 8) + 136}
       |Register B: 0
       |Register C: 0
       |
       |Program: 2,4,1,2,7,5,4,5,0,3,1,7,5,5,3,0""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day17.txt").lines

  @tailrec
  private def findTarget(computer: Computer, targets: List[Int], numberToMatch: Int, startingValue: BigInt): BigInt =
    if (numberToMatch <= targets.size) {
      val shiftedStart = startingValue << 3
      (0 until 8).find(i =>
        val state = State.empty.copy(a = shiftedStart + i)
        val result = runComputer(computer, state)
        result.reverse.take(numberToMatch) == targets.take(numberToMatch)
      ) match
        case Some(value) =>
          findTarget(computer, targets, numberToMatch + 1, shiftedStart + value)
        case None =>
          throw new IllegalStateException("Didn't match")
    } else startingValue


  private def runComputer(computer: Computer, initialState: State): List[Int] =
    LazyList.unfold(initialState)(s => computer.run(s)).toList.flatten.map(_.toInt)

  @main def d17p1(): Unit = {
    def solve(list: LazyList[String]) =
      val (computer, state) = build(list)
      LazyList.unfold(state)(s => computer.run(s)).toList.flatten.mkString(",")

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d17p2(): Unit = {
    def solve(list: LazyList[String]) =
      val (computer, state) = build(list)
      val num = findTarget(computer, computer.program.reverse.toList, 1, BigInt(0))
      val newState = State.empty.copy(a = num)
      val target = computer.program.mkString(",")
      val result = runComputer(computer, newState).mkString(",")
      if (target != result) {
        throw new Exception("failed")
      }
      num

    println("Actual: " + solve(numbers))
  }

  private case class State(a: BigInt, b: BigInt, c: BigInt, ip: Int)

  private object State {

    val empty: State = State(0, 0, 0, 0)

  }

  private case class Computer(program: Array[Int]) {

    def run(state: State): Option[(Option[BigInt], State)] = {

      if (state.ip >= program.length) None else Some({
        val opcode = program(state.ip)
        val literalOperand = program(state.ip + 1)
        lazy val comboOperand =
          if (literalOperand < 4) BigInt(literalOperand)
          else if (literalOperand == 4) state.a
          else if (literalOperand == 5) state.b
          else if (literalOperand == 6) state.c
          else throw new Exception("Invalid operand: " + literalOperand)

        lazy val divResult: BigInt = {
          val num = state.a
          val denom = (BigInt(2).pow(comboOperand.toInt))
          num / denom
        }

        opcode match {
          case 0 =>
            (None, state.copy(a = divResult, ip = state.ip + 2))
          case 1 =>
            (None, state.copy(b = state.b ^ literalOperand, ip = state.ip + 2))
          case 2 =>
            (None, state.copy(b = comboOperand % 8, ip = state.ip + 2))
          case 3 =>
            if (state.a == BigInt(0)) {
              (None, state.copy(ip = state.ip + 2))
            } else {
              (None, state.copy(ip = literalOperand))
            }
          case 4 =>
            (None, state.copy(b = state.b ^ state.c, ip = state.ip + 2))
          case 5 =>
            (Some(comboOperand % 8), state.copy(ip = state.ip + 2))
          case 6 =>
            (None, state.copy(b = divResult, ip = state.ip + 2))
          case 7 =>
            (None, state.copy(c = divResult, ip = state.ip + 2))
          case _ => throw new Exception("Invalid opcode: " + opcode)
        }
      })
    }
  }

  private def build(list: Seq[String]): (Computer, State) = {
    assert(list.length == 5)

    val ra = BigInt(list(0).substring(12))
    val rb = BigInt(list(1).substring(12))
    val rc = BigInt(list(2).substring(12))
    val instructions = list(4).substring(9).split(',').map(_.toInt).toArray
    (Computer(instructions), State(ra, rb, rc, 0))
  }

}
