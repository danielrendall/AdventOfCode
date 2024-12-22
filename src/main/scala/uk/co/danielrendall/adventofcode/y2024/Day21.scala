package uk.co.danielrendall.adventofcode.y2024

import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.ArrayUtils.{Array2D, LinearDirection, Loc}
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

import scala.annotation.tailrec

object Day21 {

  val testData: LazyList[String] =
    """029A
      |980A
      |179A
      |456A
      |379A""".stripMargin.splitAndTrimToList

  val numericKeypadData: LazyList[String] =
    """789
      |456
      |123
      |-0A""".stripMargin.splitAndTrimToList

  val arrowKeypadData: LazyList[String] =
    """-^A
      |<v>""".stripMargin.splitAndTrimToList

  val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day21.txt").lines

  def buildConnections(array: Array2D[Char]): Map[(Char, Char), List[MoveSeq]] = {
    val possibleChars: List[Loc] = array.locs.filterNot(l => array.get(l) == '-').toList

    def findPaths(from: Loc,
                  to: Loc): List[MoveSeq] = {
      assert(from != to)
      val maxPath = from.manhattanDistance(to)

      @tailrec
      def tryPath(toTry: List[List[(Loc, LinearDirection)]],
                  accum: List[MoveSeq]): List[MoveSeq] = {
        toTry match
          case thisPath :: rest =>
            if (thisPath.length <= maxPath) {
              val thisLoc = thisPath.head._1
              if (thisLoc == to) {
                tryPath(rest, MoveSeq(thisPath.map(_._2).reverse) :: accum)
              } else {
                if (array.get(thisLoc) == '-') {
                  // ignore
                  tryPath(rest, accum)
                } else {
                  val next = LinearDirection.all.map(d => (d(thisLoc), d)).filterNot { case (l, d) => !array.contains(l) || thisPath.contains(l) }
                    .map(nextLoc => nextLoc :: thisPath)
                  tryPath(rest ++ next, accum)
                }
              }
            } else {
              tryPath(rest, accum)
            }
          case Nil =>
            accum
      }

      val starts = LinearDirection.all.map(d => (d(from), d)).filter { case (l, d) => array.contains(l) }.map(d => List(d)).toList
      val allPaths = tryPath(starts, List.empty)
      allPaths.headOption match {
        case Some(aPath) =>
          val symsUsed = aPath.toString.distinct.toSeq
          symsUsed.size match {
            case 1 =>
              // It's a straight line, there's only one sensible path
              allPaths
            case 2 =>
              // There's an L involved, so it's either all one symbol and then all the other, or we have to work around
              // a missing square in which case we'll choose one of the alternatives thats XXXYX
              def findPath(s1: Char, s2: Char): List[MoveSeq] = {
                // The ^ is a special character, of course...
                val sym1 = if (s1 == '^') then "\\^" else "" + s1
                val sym2 = if (s2 == '^') then "\\^" else "" + s2
                val regex1 = s"^$sym1+$sym2+$$".r
                allPaths.find(s => regex1.matches(s.toString)) match {
                  case Some(path1) =>
                    List(path1)
                  case _ =>
                    // No path is simple, so we'll do the next best thing
                    val regex1a = s"^$sym1+$sym2+$sym1$$".r
                    allPaths.find(s => regex1a.matches(s.toString)) match {
                      case Some(path1a) =>
                        List(path1a)
                      case _ =>
                        // This is possible e.g. for the 1 -> 0 path
                        // throw new IllegalStateException(s"No viable path matching $sym1+$sym2+$sym1 from ${array.get(from)} to ${array.get(to)} in ${allPaths.mkString(", ")}")
                        List.empty
                    }
                }
              }

              findPath(symsUsed(0), symsUsed(1)) ++ findPath(symsUsed(1), symsUsed(0))
            case x =>
              throw new IllegalStateException(s"Found $x symbols in path from ${array.get(from)} to ${array.get(to)}")
          }
        case _ =>
          throw new IllegalStateException(s"No path from ${array.get(from)} to ${array.get(to)}")
      }
    }

    (for {
      start <- possibleChars
      end <- possibleChars.filterNot(_ == start)
    } yield {
      (array.get(start), array.get(end)) -> findPaths(start, end)
    }).toMap
  }

  def solveWithConnections(string: String,
                           availableMoves: Map[(Char, Char), List[MoveSeq]]): String = {

    @tailrec
    def solve(remaining: List[Char], currentChar: Char, moves: List[MoveSeq]): String =
      remaining match
        case head :: rest =>
          if (currentChar != head) {
            val possibleMoves = availableMoves((currentChar, head))
            solve(rest, head, possibleMoves.minBy(_.changes) :: moves)
          } else {
            solve(rest, head, MoveSeq.empty :: moves)
          }
        case _ =>
          moves.reverse.mkString("", "A", "A")

    solve(string.toList, 'A', List.empty)
  }

  @main def d21p1(): Unit = {
    def solve(list: LazyList[String]) =
      val data = list.toList
      val level1Connections = buildConnections(ArrayUtils.buildBorderedArray(numericKeypadData, identity, '-'))
      val levelNConnections = buildConnections(ArrayUtils.buildBorderedArray(arrowKeypadData, identity, '-'))
      //      data.take(1).map(s => solveWithConnections(s, level1Connections))
      data.map { s =>
        val number = s.dropWhile(_ == '0').takeWhile(_.isDigit).mkString.toInt
        val seq = solveWithConnections(solveWithConnections(solveWithConnections(s, level1Connections), levelNConnections), levelNConnections)
//        println("Number = " + number)
//        println("Seq length = " + seq.length)
        number * seq.length
      }.sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d21p2(): Unit = {
    def solve(list: LazyList[String]) = ""

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  case class MoveSeq(moves: List[LinearDirection]) {
    lazy val changes: Int = {
      @tailrec
      def compute(remaining: List[LinearDirection], last: LinearDirection, count: Int): Int =
        remaining match
          case head :: rest =>
            if (head == last) compute(rest, last, count) else compute(rest, head, count + 1)
          case _ => count

      moves.headOption match
        case Some(value) => compute(moves.tail, value, 0)
        case None => 0
    }

    override def toString: String = moves.map(_.sym).mkString
  }

  object MoveSeq {
    val empty: MoveSeq = MoveSeq(List.empty)
  }
}

