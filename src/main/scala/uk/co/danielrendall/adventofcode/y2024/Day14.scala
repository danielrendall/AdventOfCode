package uk.co.danielrendall.adventofcode.y2024

import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, StandardOpenOption}
import uk.co.danielrendall.adventofcode.model.Loc
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day14 {

  private val testData: LazyList[String] =
    """p=0,4 v=3,-3
      |p=6,3 v=-1,-3
      |p=10,3 v=-1,2
      |p=2,0 v=2,-1
      |p=0,0 v=1,3
      |p=3,0 v=-2,-2
      |p=7,6 v=-1,-3
      |p=3,0 v=-1,-2
      |p=9,3 v=2,3
      |p=7,3 v=-1,2
      |p=2,4 v=2,-3
      |p=9,5 v=-3,-3
      |""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2024/day14.txt").lines

  @main def d14p1(): Unit = {
    def solve(list: LazyList[String], width: Int, height: Int) =
      val robots = list.map(Robot.apply).toList
      val halfWidthX = (width - 1) / 2
      val halfHeightY = (height - 1) / 2
      val positions = robots.map(_.after(100, width, height).pos)
      val q1 = positions.count(pos => pos.x < halfWidthX && pos.y < halfHeightY)
      val q2 = positions.count(pos => pos.x > halfWidthX && pos.y < halfHeightY)
      val q3 = positions.count(pos => pos.x < halfWidthX && pos.y > halfHeightY)
      val q4 = positions.count(pos => pos.x > halfWidthX && pos.y > halfHeightY)
      (q1 * q2 * q3 * q4)

    println("Test: " + solve(testData, 11, 7))
    println("Actual: " + solve(numbers, 101, 103))
  }

  @main def d14p2(): Unit = {
    def solve(list: LazyList[String], width: Int, height: Int) =
      val robots = list.map(Robot.apply).toList

      // Generate files for inspection; the robots form into a horizontalish line at count 76 + 103t and a verticalish
      // line at 2 + 101t
      //      def recurse(currentRobots: Seq[Robot], time: Int): Unit =
      //        if (time < 1000) {
      //          val grid = ArrayUtils.buildEmptyArray(width, height, _ => ' ', ' ')
      //          currentRobots.foreach(r => grid.set(r.pos, '#'))
      //          val outFile = new File("/home/daniel/Ramdisk/" + time + ".txt")
      //          Files.write(outFile.toPath, grid.toString("").getBytes(StandardCharsets.UTF_8), StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING)
      //          recurse(currentRobots.map(_.after(1, width, height)), time + 1)
      //        }
      //

      // 76 + 103x = 2 + 101y
      // 103x - 101y = -74
      // 103x = 101y - 74
      // x = (101y - 74) / 103
      //      def findX(y: Int): (Int, Int) =
      //        val thing = (101 * y - 74)
      //        if (thing % 103 == 0) {
      //          val x = thing / 103
      //          (x, y)
      //        } else findX(y+1)
      //
      //      val (x, y) = findX(0)
      //      val tx = 76 + 103 * x
      //      val ty = 2 + 101 * y
      //      assert(tx == ty)
      //
      //      val grid = ArrayUtils.buildEmptyArray(width, height, _ => ' ', ' ')
      //      val newRobots = robots.map(_.after(tx, width, height))
      //      newRobots.foreach(r => grid.set(r.pos, '#'))
      //      println(grid.toString(""))
      val numberOfRobots = robots.size

      def findAnswerWithUniquePositions(current: Seq[Robot], time: Int): Int =
        if ((current.map(_.pos).distinct).size == numberOfRobots) time
        else findAnswerWithUniquePositions(current.map(_.after(1, width, height)), time + 1)

      findAnswerWithUniquePositions(robots, 0)

    println("Test: " + solve(testData, 11, 7))
    println("Actual: " + solve(numbers, 101, 103))
  }

  private case class Robot(px: Int, py: Int, vx: Int, vy: Int) {

    def pos = Loc(px, py)

    def after(moves: Int, width: Int, height: Int) = {
      val newX = positiveMod(px + vx * moves, width)
      val newY = positiveMod(py + vy * moves, height)
      Robot(newX, newY, vx, vy)
    }

  }

  private def positiveMod(num: Int, mod: Int) = {
    val result = num % mod
    if (result >= 0) result else result + mod
  }

  private object Robot {

    private val regex = "p=(-?[0-9]+),(-?[0-9]+) v=(-?[0-9]+),(-?[0-9]+)".r

    def apply(s: String): Robot = s match
      case regex(px, py, vx, vy) => Robot(px.toInt, py.toInt, vx.toInt, vy.toInt)

  }
}
