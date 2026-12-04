package uk.co.danielrendall.adventofcode.y2024

import scala.annotation.targetName
import scala.collection.SortedSet
import uk.co.danielrendall.adventofcode.model.LinearDirection.*
import uk.co.danielrendall.adventofcode.model.{Array2D, LinearDirection, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day15 {

  private val testData: LazyList[String] =
    """##########
      |#..O..O.O#
      |#......O.#
      |#.OO..O.O#
      |#..O@..O.#
      |#O#..O...#
      |#O..O..O.#
      |#.OO.O.OO#
      |#....O...#
      |##########
      |
      |<vv>^<v^>v>^vv^v>v<>v^v<v<^vv<<<^><<><>>v<vvv<>^v^>^<<<><<v<<<v^vv^v>^
      |vvv<<^>^v^^><<>>><>^<<><^vv^^<>vvv<>><^^v>^>vv<>v<<<<v<^v>^<^^>>>^<v<v
      |><>vv>v^v^<>><>>>><^^>vv>v<^^^>>v^v^<^^>v^^>v^<^v>v<>>v^v^<v>v^^<^^vv<
      |<<v<^>>^^^^>>>v^<>vvv^><v<<<>^^^vv^<vvv>^>v<^^^^v<>^>vvvv><>>v^<<^^^^^
      |^><^><>>><>^^<<^^v>>><^<v>^<vv>>v>>>^v><>^v><<<<v>>v<v<v>vvv>^<><<>^><
      |^>><>^v<><^vvv<^^<><v<<<<<><^v<<<><<<^^<v<^^^><^>>^<v^><<<^>>^v<v^v<v^
      |>^>>^v>vv>^<<^v<>><<><<v<<v><>v<^vv<<<>^^v^>^^>>><<^v>>v^v><^^>>^<>vv^
      |<><^^>^^^<><vvvvv^v<v<<>^v<v>v<<^><<><<><<<^^<<<^<<>><<><^^^>^^<>^>v<>
      |^^>vv<^v^v<vv>^<><v<^v>^^^>>>^^vvv^>vvv<>>>^<^>>>>>^<<^v>^vvv<>^<><<v>
      |v^^>>><<^^<>>^v^<v^vv<>v^<<>^<^v^v><^<<<><<^<v><v<>vv>>v><v^<vv<>v^<<^""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day15.txt").lines

  private def findNextDotInLine(grid: Array2D[Char],
                                cur: Loc,
                                dir: LinearDirection): Option[Loc] = {
    val next = dir(cur)
    grid.get(next) match
      case '#' => None
      case '.' => Some(next)
      case 'O' | '[' | ']' => findNextDotInLine(grid, next, dir)
  }

  private def applyMovesPart1(remaining: List[LinearDirection],
                              grid: Array2D[Char],
                              pos: Loc): Array2D[Char] =
    remaining match
      case head :: rest =>
        val dest = head(pos)
        grid.get(dest) match
          case '.' =>
            applyMovesPart1(rest, grid, dest)
          case '#' =>
            // Doesn't move...
            applyMovesPart1(rest, grid, pos)
          case 'O' =>
            findNextDotInLine(grid, dest, head) match
              case Some(nextDot) =>
                grid.set(nextDot, 'O')
                grid.set(dest, '.')
                applyMovesPart1(rest, grid, dest)
              case None =>
                // Can't move
                applyMovesPart1(rest, grid, pos)
      case _ =>
        grid

  private def applyMovesPart2(remaining: List[LinearDirection],
                              grid: Array2D[Char],
                              pos: Loc): Array2D[Char] =
    remaining match
      case head :: rest =>
        val dest = head(pos)
        grid.get(dest) match
          case '.' =>
            applyMovesPart2(rest, grid, dest)
          case '#' =>
            // Doesn't move...
            applyMovesPart2(rest, grid, pos)
          case ch =>
            head match
              case Left =>
                assert(ch == ']', s"Expected a ] but was '${ch}''")
                findNextDotInLine(grid, dest, Left) match
                  case Some(nextDot) =>
                    (nextDot.x until dest.x).foreach { x =>
                      grid.set(Loc(x, pos.y), grid.get(Loc(x + 1, pos.y)))
                    }
                    grid.set(dest, '.')
                    applyMovesPart2(rest, grid, dest)
                  case None =>
                    // Can't move
                    applyMovesPart2(rest, grid, pos)
              case Right =>
                assert(ch == '[', s"Expected a [ but was '${ch}'")
                findNextDotInLine(grid, dest, Right) match
                  case Some(nextDot) =>
                    (nextDot.x until(dest.x, -1)).foreach { x =>
                      grid.set(Loc(x, pos.y), grid.get(Loc(x - 1, pos.y)))
                    }
                    grid.set(dest, '.')
                    applyMovesPart2(rest, grid, dest)
                  case None =>
                    // Can't move
                    applyMovesPart2(rest, grid, pos)
              case Up =>
                tryMove(grid, dest, Up) match
                  case Some(newGrid) => applyMovesPart2(rest, newGrid, dest)
                  case None => applyMovesPart2(rest, grid, pos)
              case Down =>
                tryMove(grid, dest, Down) match
                  case Some(newGrid) => applyMovesPart2(rest, newGrid, dest)
                  case None => applyMovesPart2(rest, grid, pos)
      // Can't move
      case _ =>
        grid

  private def tryMove(grid: Array2D[Char], dest: Loc, dir: LinearDirection): Option[Array2D[Char]] =
    val row = Seq(Box.at(grid, dest))
    tryMove(grid, row, dir)


  private def tryMove(grid: Array2D[Char], row: Seq[Box], dir: LinearDirection): Option[Array2D[Char]] =
    row.map(_.moveability(grid, dir)).reduce(_ + _) match
      case CanMove =>
        Some(row.foldLeft(grid) { case (g, box) => box.move(g, dir) })
      case Contingent(boxes) =>
        tryMove(grid, boxes.toSeq, dir).map { newGrid =>
          row.foldLeft(newGrid) { case (g, box) => box.move(g, dir) }
        }
      case Blocked =>
        None

  @main def d15p1(): Unit = {
    def solve(list: LazyList[String]) =
      val gridLines = list.takeWhile(_.nonEmpty).toList
      val grid = ArrayUtils.buildBorderedArray(gridLines, identity, ' ')
      val moves: Seq[LinearDirection] = list.drop(gridLines.size + 1).flatMap(s => s.map(move)).toList
      val start = grid.findLocs(_ == '@').head
      // Turn start into an empty location
      grid.set(start, '.')
      val finalGrid = applyMovesPart1(moves.toList, grid, start)
      finalGrid.findLocs(_ == 'O').map(loc => 100 * (loc.y - 1) + loc.x - 1).sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d15p2(): Unit = {
    def solve(list: LazyList[String]) =
      val gridLines = list.takeWhile(_.nonEmpty).toList
      val initialGrid = ArrayUtils.buildBorderedArray(gridLines, identity, ' ')
      val moves: Seq[LinearDirection] = list.drop(gridLines.size + 1).flatMap(s => s.map(move)).toList
      val expandedGrid = ArrayUtils.buildEmptyArray(initialGrid.width * 2, initialGrid.height, (l: Loc) => {
        // Took a surprisingly long time to fix various off-by-one errors...
        val isOdd = ((l.x - 1) % 2) + 1 == 1
        val halfX = ((l.x - 1) / 2) + 1
        initialGrid.get(Loc(halfX, l.y)) match
          case 'O' =>
            if (isOdd) '[' else ']'
          case '@' =>
            if (isOdd) '@' else '.'
          case x => x
      }, ' ')

      val start = expandedGrid.findLocs(_ == '@').head
      // Turn start into an empty location
      expandedGrid.set(start, '.')
      val finalGrid = applyMovesPart2(moves.toList, expandedGrid, start)
      println(finalGrid.toString(""))
      finalGrid.findLocs(_ == '[').map(loc => 100 * (loc.y - 1) + loc.x - 1).sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def move(char: Char): LinearDirection = char match
    case '^' => Up
    case '>' => Right
    case 'v' => Down
    case '<' => Left

  // Loc is the left side of the box
  private case class Box(loc: Loc) {

    def moveability(grid: Array2D[Char], dir: LinearDirection): Moveability =
      assert(dir == Up || dir == Down)
      Box.getMoveability(grid, dir(loc)) + Box.getMoveability(grid, dir(loc.right))

    def move(grid: Array2D[Char], dir: LinearDirection): Array2D[Char] =
      assert(dir == Up || dir == Down)
      grid.set(dir(loc), '[')
      grid.set(dir(loc.right), ']')
      grid.set(loc, '.')
      grid.set(loc.right, '.')
      grid
  }

  private object Box {

    implicit val boxOrdering: Ordering[Box] = Ordering.by[Box, Int](_.loc.x)

    def at(grid: Array2D[Char], loc: Loc) =
      grid.get(loc) match
        case '[' => Box(loc)
        case ']' => Box(loc.left)

    // Can a box move into the given loc?
    def getMoveability(grid: Array2D[Char], loc: Loc): Moveability =
      grid.get(loc) match
        case '[' => Contingent(SortedSet(Box(loc)))
        case ']' => Contingent(SortedSet(Box(loc.left)))
        case '#' => Blocked
        case '.' => CanMove

  }

  private sealed trait Moveability {
    @targetName("plus")
    def +(other: Moveability): Moveability
  }

  private case object CanMove extends Moveability {
    @targetName("plus")
    override def +(other: Moveability): Moveability = other
  }

  private case class Contingent(boxes: SortedSet[Box]) extends Moveability {
    @targetName("plus")
    override def +(other: Moveability): Moveability = other match
      case CanMove => this
      case Contingent(otherBoxes) => Contingent(boxes ++ otherBoxes)
      case Blocked => Blocked
  }

  private case object Blocked extends Moveability {
    @targetName("plus")
    override def +(other: Moveability): Moveability = this
  }

}
