package uk.co.danielrendall.adventofcode.y2024

import uk.co.danielrendall.adventofcode.model.{Array2D, LinearDirection, Loc, LocDir}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day16 {

  private val testData0: LazyList[String] =
    """######
      |#S..##
      |#.#.##
      |#...E#
      |######""".stripMargin.splitAndTrimToList

  private val testData1: LazyList[String] =
    """###############
      |#.......#....E#
      |#.#.###.#.###.#
      |#.....#.#...#.#
      |#.###.#####.#.#
      |#.#.#.......#.#
      |#.#.#####.###.#
      |#...........#.#
      |###.#.#####.#.#
      |#...#.....#.#.#
      |#.#.#.###.#.#.#
      |#.....#...#.#.#
      |#.###.#.#.#.#.#
      |#S..#.....#...#
      |###############""".stripMargin.splitAndTrimToList

  private val testData2: LazyList[String] =
    """#################
      |#...#...#...#..E#
      |#.#.#.#.#.#.#.#.#
      |#.#.#.#...#...#.#
      |#.#.#.#.###.#.#.#
      |#...#.#.#.....#.#
      |#.#.#.#.#.#####.#
      |#.#...#.#.#.....#
      |#.#.#####.#.###.#
      |#.#.#.......#...#
      |#.#.###.#####.###
      |#.#.#...#.....#.#
      |#.#.#.#####.###.#
      |#.#.#.........#.#
      |#.#.#.#########.#
      |#S#.............#
      |#################""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day16.txt").lines

  private def findBestPaths(maze: Array2D[Char]): (Map[LocDir, Int], Map[LocDir, Set[List[LocDirScore]]]) = {

    def search(pathsToExplore: Vector[List[LocDirScore]],
               bestScoreForLocDir: Map[LocDir, Int],
               bestPathsToLocDir: Map[LocDir, Set[List[LocDirScore]]]): (Map[LocDir, Int], Map[LocDir, Set[List[LocDirScore]]]) = {
      if (pathsToExplore.nonEmpty) {
        val thisPath = pathsToExplore.head
        val lds = thisPath.head
        val possibles = lds.nextPossibles.filterNot(p => maze.get(p.locDir.loc) == '#')
        if (possibles.nonEmpty) {

          val (newPathsToExplore: Vector[List[LocDirScore]],
          newBestScoreForLoc: Map[LocDir, Int],
          newBestPathsToLoc: Map[LocDir, Set[List[LocDirScore]]]) =

            possibles.foldLeft((pathsToExplore.tail, bestScoreForLocDir, bestPathsToLocDir)) {
              case ((remaining, bestScores, bestPaths), possible) =>
                val scoreForPossible = possible.score
                val pathToPossible = possible :: thisPath

                bestScores.get(possible.locDir) match
                  case Some(value) =>
                    if (scoreForPossible <= value) {

                      def shouldEliminateList(list: List[LocDirScore]): Boolean = list match
                        case head :: rest =>
                          if (head.locDir == possible.locDir && head.score > value) {
                            true
                          } else if (head.score < value) {
                            false
                          } else shouldEliminateList(rest)
                        case _ =>
                          false

                      // this is better - TODO - do we need to take orientation into consideration? Possibly not, since
                      // turning adds far more points than any reasonable path length
                      val newRemaining = remaining.filterNot(shouldEliminateList).appended(pathToPossible)
                      val newBestScores = bestScores.updated(possible.locDir, scoreForPossible)
                      val newBestPaths = bestPaths.updated(possible.locDir, {
                        // Since we have a best score to this location, we must have at least one best path
                        bestPaths(possible.locDir).filterNot(_.head.score > possible.score).incl(pathToPossible)
                      })

                      (newRemaining,
                        newBestScores,
                        newBestPaths)
                    } else {
                      // existing is better
                      (remaining, bestScores, bestPaths)
                    }
                  case None =>
                    // Not visited
                    (remaining.appended(possible :: thisPath),
                      bestScores.updated(possible.locDir, scoreForPossible),
                      bestPaths.updated(possible.locDir, Set(pathToPossible)))
            }
          search(newPathsToExplore, newBestScoreForLoc, newBestPathsToLoc)
        } else {
          // dead end
          search(pathsToExplore.tail, bestScoreForLocDir, bestPathsToLocDir)
        }
      } else {
        (bestScoreForLocDir, bestPathsToLocDir)
      }
    }

    val start = maze.findLocs(_ == 'S').head

    val initialState = LocDir(start, LinearDirection.Right)
    val initialPath = List(LocDirScore(initialState, 0))
    search(Vector(initialPath), Map(initialState -> 0), Map(initialState -> Set(initialPath)))
  }


  @main def dxp1(): Unit = {
    def solve(list: LazyList[String]) =
      val maze = ArrayUtils.buildBorderedArray(list, identity, ' ')
      val end = maze.findLocs(_ == 'E').head
      findBestPaths(maze)._1.filter { case (ld, s) => ld.loc == end }.values.min

    println("Test0: " + solve(testData0))
    println("Test1: " + solve(testData1))
    println("Test2: " + solve(testData2))
    println("Actual: " + solve(numbers))
  }

  @main def dxp2(): Unit = {
    def solve(list: LazyList[String]) =
      val maze = ArrayUtils.buildBorderedArray(list, identity, ' ')
      val end = maze.findLocs(_ == 'E').head
      val paths: Iterable[List[LocDirScore]] = findBestPaths(maze)._2.filter { case (ld, s) => ld.loc == end }.values.flatten
      val minScore = paths.map(_.head.score).min
      val goodPaths = paths.filter(_.head.score == minScore)

      goodPaths.foreach(_.foreach(lds => maze.set(lds.locDir.loc, 'O')))
      goodPaths.flatten.map(_.locDir.loc).toSet.size

    println("Test0: " + solve(testData0))
    println("Test1: " + solve(testData1))
    println("Test2: " + solve(testData2))
    println("Actual: " + solve(numbers))
  }

  private case class LocDirScore(locDir: LocDir,
                                 score: Int) {

    def nextPossibles: Seq[LocDirScore] = Seq(
      LocDirScore(locDir.next, score + 1),
      LocDirScore(locDir.left.next, score + 1001),
      LocDirScore(locDir.right.next, score + 1001)
    )

  }

}
