package uk.co.danielrendall.adventofcode.y2024

import scala.annotation.tailrec
import scala.util.Try
import uk.co.danielrendall.adventofcode.model.{Array2D, LinearDirection, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day21 {

  private val testData: LazyList[String] =
    """029A
      |980A
      |179A
      |456A
      |379A""".stripMargin.splitAndTrimToList

  private val numericKeypadData: LazyList[String] =
    """789
      |456
      |123
      |-0A""".stripMargin.splitAndTrimToList

  private val arrowKeypadData: LazyList[String] =
    """-^A
      |<v>""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day21.txt").lines

  private def buildConnections(array: Array2D[Char]): Map[(Char, Char), MoveSeq] = {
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
      val paths = findPaths(start, end).groupBy(_.changes).toList.minBy(_._1)._2
      (array.get(start), array.get(end)) -> paths.head
    }).toMap
  }

  private def solveWithConnections(string: String,
                                   availableMoves: Map[(Char, Char), MoveSeq]): String = {
    @tailrec
    def solve(remaining: List[Char], currentChar: Char, moves: List[MoveSeq]): String =
      remaining match
        case head :: rest =>
          if (currentChar != head) {
            val bestMove = availableMoves((currentChar, head))
            solve(rest, head, bestMove :: moves)
          } else {
            solve(rest, head, MoveSeq.empty :: moves)
          }
        case _ =>
          moves.reverse.mkString("", "A", "A")

    solve(string.toList, 'A', List.empty)
  }

  private def stringify(map: Map[(Char, Char), BigInt]) = map.toList.sortBy(_._1).mkString(", ")

  private def getPairCounts(string: String): Map[(Char, Char), BigInt] =
    ("A" + string).zip(string).groupBy(identity).map { case ((c1, c2), occs) => (c1, c2) -> BigInt(occs.size) }

  private def iterate(string: String,
                      connections: Map[(Char, Char), MoveSeq],
                      iterationCount: Int): Map[(Char, Char), BigInt] = {

    @tailrec
    def process(connMap: Map[(Char, Char), BigInt],
                remaining: Int): Map[(Char, Char), BigInt] = {
      if (remaining == 0) {
        connMap
      } else {
        process((connMap.foldLeft(Map.empty[(Char, Char), BigInt]) { case (accum, ((c1, c2), count)) =>
          connections.get((c1, c2)) match
            case Some(moves) =>
              val bestMove = moves.toString + "A"
              val updates: Map[(Char, Char), BigInt] = getPairCounts(bestMove)
              updates.foldLeft(accum) { case (acc, update) =>
                acc.updated(update._1, acc.get(update._1).map(_ + update._2 * count).getOrElse(update._2 * count))
              }
            case None =>
              assert(c1 == c2, s"Expected $c1 to equal $c2")
              accum.updated(('A', 'A'), accum.get(('A', 'A')).map(_ + count).getOrElse(count))
        }), remaining - 1)
      }
    }

    process(getPairCounts(string), iterationCount)
  }

  @tailrec
  private def processSequence(arrowGrid: Array2D[Char],
                              moves: List[Char],
                              cur: Loc,
                              output: List[Char]): String =
    moves match
      case head :: rest =>
        head match
          case '<' =>
            processSequence(arrowGrid, rest, cur.left, output)
          case '^' =>
            processSequence(arrowGrid, rest, cur.up, output)
          case '>' =>
            processSequence(arrowGrid, rest, cur.right, output)
          case 'v' =>
            processSequence(arrowGrid, rest, cur.down, output)
          case 'A' =>
            processSequence(arrowGrid, rest, cur, arrowGrid.get(cur) :: output)

      case _ => output.reverse.mkString

  private def seqWithReverse(s: String, asWritten: Boolean): MoveSeq = MoveSeq(if (asWritten) s else s.reverse)

  private def getAllPossibleNumericMappings: Seq[Map[(Char, Char), MoveSeq]] = {
    val fixedMap: Map[(Char, Char), MoveSeq] = Map(
      ('7', '8') -> ">",
      ('7', '9') -> ">>",
      ('7', '4') -> "v",
      ('7', '1') -> "vv",
      ('7', '0') -> ">vvv",
      ('7', 'A') -> ">>vvv",

      ('8', '7') -> "<",
      ('8', '9') -> ">",
      ('8', '5') -> "v",
      ('8', '2') -> "vv",
      ('8', '0') -> "vvv",

      ('9', '7') -> "<<<",
      ('9', '8') -> "<<",
      ('9', '6') -> "v",
      ('9', '3') -> "vv",
      ('9', 'A') -> "vvv",

      ('4', '7') -> "^",
      ('4', '5') -> ">",
      ('4', '6') -> ">>",
      ('4', '1') -> "v",
      ('4', '0') -> ">vv",
      ('4', 'A') -> ">>vv",

      ('5', '8') -> "^",
      ('5', '4') -> "<",
      ('5', '6') -> ">",
      ('5', '2') -> "v",
      ('5', '0') -> "vv",

      ('6', '9') -> "^",
      ('6', '4') -> "<<",
      ('6', '5') -> "<",
      ('6', '3') -> "v",
      ('6', 'A') -> "vv",

      ('1', '7') -> "^^",
      ('1', '4') -> "^",
      ('1', '2') -> ">",
      ('1', '3') -> ">>",
      ('1', '0') -> ">v",
      ('1', 'A') -> ">>v",

      ('2', '8') -> "^^",
      ('2', '5') -> "^",
      ('2', '1') -> "<",
      ('2', '3') -> ">",
      ('2', '0') -> "v",

      ('3', '9') -> "^^",
      ('3', '6') -> "^",
      ('3', '1') -> "<<",
      ('3', '2') -> "<",
      ('3', 'A') -> "v",

      ('0', '7') -> "^^^<",
      ('0', '8') -> "^^^",
      ('0', '4') -> "^^<",
      ('0', '5') -> "^^",
      ('0', '1') -> "^<",
      ('0', '2') -> "^",
      ('0', 'A') -> ">",

      ('A', '7') -> "^^^<<",
      ('A', '9') -> "^^^",
      ('A', '4') -> "^^<<",
      ('A', '6') -> "^^",
      ('A', '1') -> "^<<",
      ('A', '3') -> "^",
      ('A', '0') -> "<",
    ).view.mapValues(MoveSeq.apply).toMap
    for {
      dBeforeL <- Seq(true, false)
      dBeforeR <- Seq(true, false)
      uBeforeL <- Seq(true, false)
      uBeforeR <- Seq(true, false)
      dl = seqWithReverse("v<", dBeforeL)
      dll = seqWithReverse("v<<", dBeforeL)
      ddl = seqWithReverse("vv<", dBeforeL)
      ddll = seqWithReverse("vv<<", dBeforeL)
      dr = seqWithReverse("v>", dBeforeR)
      drr = seqWithReverse("v>>", dBeforeR)
      ddr = seqWithReverse("vv>", dBeforeR)
      ddrr = seqWithReverse("vv>>", dBeforeR)
      ul = seqWithReverse("^<", uBeforeL)
      ull = seqWithReverse("^<<", uBeforeL)
      uul = seqWithReverse("^^<", uBeforeL)
      uull = seqWithReverse("^^<<", uBeforeL)
      ur = seqWithReverse("^>", uBeforeR)
      urr = seqWithReverse("^>>", uBeforeR)
      uur = seqWithReverse("^^>", uBeforeR)
      uurr = seqWithReverse("^^>>", uBeforeR)
      _8A = seqWithReverse("vvv>", dBeforeR)
      _90 = seqWithReverse("vvv<", uBeforeL)
      _09 = seqWithReverse("^^^>", uBeforeR)
      _A8 = seqWithReverse("^^^<", uBeforeL)
    } yield
      fixedMap
        .updated(('7', '5'), dr)
        .updated(('7', '6'), drr)
        .updated(('7', '2'), ddr)
        .updated(('7', '3'), ddrr)

        .updated(('8', '4'), dl)
        .updated(('8', '6'), dr)
        .updated(('8', '1'), ddl)
        .updated(('8', '3'), ddr)
        .updated(('8', 'A'), _8A)

        .updated(('9', '4'), dll)
        .updated(('9', '5'), dl)
        .updated(('9', '1'), ddll)
        .updated(('9', '2'), ddl)
        .updated(('9', '0'), _90)

        .updated(('4', '8'), ur)
        .updated(('4', '9'), urr)
        .updated(('4', '2'), dr)
        .updated(('4', '3'), drr)

        .updated(('5', '7'), ul)
        .updated(('5', '9'), ur)
        .updated(('5', '1'), dl)
        .updated(('5', '3'), dr)
        .updated(('5', 'A'), dr)

        .updated(('6', '7'), ull)
        .updated(('6', '8'), ul)
        .updated(('6', '1'), dll)
        .updated(('6', '2'), dl)
        .updated(('6', '0'), ddl)

        .updated(('1', '8'), uur)
        .updated(('1', '9'), uurr)
        .updated(('1', '5'), ur)
        .updated(('1', '6'), urr)

        .updated(('2', '7'), uul)
        .updated(('2', '9'), uur)
        .updated(('2', '4'), ul)
        .updated(('2', '6'), ur)
        .updated(('2', 'A'), dr)

        .updated(('3', '7'), uull)
        .updated(('3', '8'), uul)
        .updated(('3', '4'), ull)
        .updated(('3', '5'), ul)
        .updated(('3', '0'), dl)

        .updated(('0', '9'), _09)
        .updated(('0', '6'), uur)
        .updated(('0', '3'), ur)

        .updated(('A', '8'), _A8)
        .updated(('A', '5'), uul)
        .updated(('A', '2'), ul)
  }

  private def getAllPossibleArrowMappings: Seq[Map[(Char, Char), MoveSeq]] = {
    val fixedMap: Map[(Char, Char), MoveSeq] = Map(
      ('A', '^') -> "<",
      ('A', '>') -> "v",
      ('^', 'A') -> ">",
      ('^', 'v') -> "v",
      ('^', '<') -> "v<",
      ('>', 'A') -> "^",
      ('>', 'v') -> "<",
      ('>', '<') -> "<<",
      ('v', '<') -> "<",
      ('v', '^') -> "^",
      ('v', '>') -> ">",
      ('<', 'v') -> ">",
      ('<', '^') -> ">^",
      ('<', '>') -> ">>"
    ).view.mapValues(MoveSeq.apply).toMap
    for {
      dBeforeL <- Seq(true, false)
      dBeforeR <- Seq(true, false)
      uBeforeL <- Seq(true, false)
      uBeforeR <- Seq(true, false)
      dl = seqWithReverse("v<", dBeforeL)
      dr = seqWithReverse("v>", dBeforeR)
      ul = seqWithReverse("^<", uBeforeL)
      ur = seqWithReverse("^>", uBeforeR)
      `A<` <- Seq("v<<", "<v<").map(MoveSeq.apply)
      `<A` <- Seq(">>^", ">^>").map(MoveSeq.apply)
    } yield
      fixedMap
        .updated(('A', 'v'), dl)
        .updated(('A', '<'), `A<`)
        .updated(('^', '>'), dr)
        .updated(('>', '^'), ul)
        .updated(('v', 'A'), ur)
        .updated(('<', 'A'), `<A`)
  }

  @main def d21p1(): Unit = {
    def solve(list: LazyList[String]) =
      val data = list.toList
      val numConnections = buildConnections(ArrayUtils.buildBorderedArray(numericKeypadData, identity, '-'))
      val arrowConnections = buildConnections(ArrayUtils.buildBorderedArray(arrowKeypadData, identity, '-'))
      data.map { s =>
        val number = s.dropWhile(_ == '0').takeWhile(_.isDigit).mkString.toInt
        val seq = solveWithConnections(solveWithConnections(solveWithConnections(s, numConnections), arrowConnections), arrowConnections)
        number * seq.length
      }.sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }


  @main def d21p2(): Unit = {
    def solve(list: LazyList[String], iterateCount: Int) =
      val data = list.toList
      val numGrid = ArrayUtils.buildBorderedArray(numericKeypadData, identity, '-')
      val arrowGrid = ArrayUtils.buildBorderedArray(arrowKeypadData, identity, '-')
      val results = for {
        numMapping <- getAllPossibleNumericMappings
        arrowMapping <- getAllPossibleArrowMappings
      } yield {
        data.map { s =>
          val number = Try(s.dropWhile(_ == '0').takeWhile(_.isDigit).mkString.toInt).toOption.getOrElse(1)
          val initialSequence = solveWithConnections(s, numMapping)

          var seq = initialSequence
          (0 until iterateCount).foreach { i =>
            val old = seq
            seq = solveWithConnections(seq, arrowMapping)
            if (seq.contains("<>") || seq.contains("><") || seq.contains("^v") || seq.contains("v^")) {
              throw new IllegalStateException("Bad seq: " + seq)
            }
            val applied = processSequence(arrowGrid, seq.toList, Loc(3, 1), List.empty)
            if (applied != old) {
              println("Sequence = " + seq)
              println("Expected = " + old)
              println("Actual =   " + applied)
              throw new IllegalStateException("Fail")
            }
          }
          val iterated = iterate(initialSequence, arrowMapping, iterateCount)
          val sumOfBits = iterated.values.sum
          assert(sumOfBits == seq.length)
          //          (numMapping, arrowMapping) -> seq.length
          number * seq.length
        }.sum
      }
      results.min


    println("Test: " + solve(testData, 2))

    //    // 25 gives 294667840961390 is too high apparently
    //    // 24 gives
    //        println("Actual: " + solve(numbers, 24))
  }

  private case class MoveSeq(moves: List[LinearDirection]) {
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

  private object MoveSeq {

    def apply(s: String): MoveSeq = MoveSeq(s.map(LinearDirection.apply).toList)

    val empty: MoveSeq = MoveSeq(List.empty)
  }
}

