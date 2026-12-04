package uk.co.danielrendall.adventofcode.y2026

import uk.co.danielrendall.adventofcode.model.{Array2D, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day3 {

  private val testData1: Seq[TestData] = Seq(
    TestData(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin,
      1
    ),
    TestData(
      """.#..#
        |.....
        |.....
        |.#..#
        |.....""".stripMargin,
      1
    ),
    TestData(
      """.....
        |.....
        |.##..
        |.##..
        |.....""".stripMargin,
      1
    ),
    TestData(
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin,
      1
    ),
    TestData(
      """#..#
        |.##.
        |.##.
        |#..#""".stripMargin,
      2
    ),
    TestData(
      """#...#
        |.....
        |..#.#
        |.....
        |#.#.#""".stripMargin,
      2
    ),
    TestData(
      """#...#..
        |.......
        |..#...#
        |.......
        |#...#..
        |.......
        |..#...#""".stripMargin,
      2
    ),
    TestData(
      """.##..
        |.##.#
        |.....
        |#.##.
        |..##.""".stripMargin,
      2
    ),
    TestData(
      """#.#.#
        |.....
        |#.#.#
        |.....
        |#.#.#""".stripMargin,
      5
    ),
    TestData(
      """#####
        |#####
        |#####
        |#####
        |#####""".stripMargin,
      30
    )
  )

  private val testData2: Seq[TestData] = Seq(
    TestData(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin,
      1
    ),
    TestData(
      """.#...
        |....#
        |.....
        |#....
        |...#.""".stripMargin,
      1
    ),
    TestData(
      """..#..
        |.....
        |#...#
        |.....
        |..#..""".stripMargin,
      1
    ),
    TestData(
      """....#..
        |.......
        |#......
        |.......
        |......#
        |.......
        |..#....""".stripMargin,
      1
    ),
    TestData(
      """#..#..#
        |.......
        |.......
        |#..#..#
        |.......
        |.......
        |#..#..#""".stripMargin,
      6
    ),
    TestData(
      """..#....
        |....#..
        |.#....#
        |...#...
        |#....#.
        |..#....
        |....#..""".stripMargin,
      6
    ),
    TestData(
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin,
      5
    ),
    TestData(
      """#######
        |#######
        |#######
        |#######
        |#######
        |#######
        |#######""".stripMargin,
      196
    )
  )

  private val data: Array2D[Char] = ArrayUtils.buildBorderedArray(
    this.getClass.getResourceAsStream("/2026/day3.txt").lines.toList,
    identity,
    '.')

  @main def d3p1(): Unit = {
    def solve(data: Array2D[Char]) = {
      val counts = data.rowIteratorLR.flatMap { rows =>
        rows.flatMap { loc =>
          if (loc.get(data) == '#') {
            val maxXOffset = data.width - loc.x
            for {
              offset <- 1 to maxXOffset
              if (loc.y + offset) <= data.height
              topRight = loc.right(offset)
              bottomLeft = loc.down(offset)
              bottomRight = topRight.down(offset)
              if data.containsAll(topRight, bottomLeft, bottomRight)
              if data.get(topRight) == '#'
              if data.get(bottomLeft) == '#'
              if data.get(bottomRight) == '#'
            } yield 1
          } else {
            List.empty
          }
        }
      }
      counts.sum
    }

    testData1.foreach { data =>
      println(solve(data.grid) == data.expected)
    }

    println("Actual: " + solve(data))
  }

  @main def d3p2(): Unit = {
    def solve(data: Array2D[Char]) = {
      val counts = data.rowIteratorLR.flatMap { rows =>
        rows.flatMap { loc =>
          if (loc.get(data) == '#') {
            val maxXOffset = data.width - loc.x
            val maxYOffset = data.height - loc.y
            for {
              xOffset <- 1 to maxXOffset
              yOffset <- 0 to maxYOffset
              if (loc.y + xOffset) <= data.height
              topRight = loc.right(xOffset).down(yOffset)
              bottomLeft = loc.down(xOffset).left(yOffset)
              bottomRight = topRight.down(xOffset).left(yOffset)
              if data.containsAll(topRight, bottomLeft, bottomRight)
              if data.get(topRight) == '#'
              if data.get(bottomLeft) == '#'
              if data.get(bottomRight) == '#'
            } yield 1
          } else {
            List.empty
          }
        }
      }
      counts.sum
    }

    testData2.foreach { data =>
      println(solve(data.grid) == data.expected)
      //      val count = solve(data.grid)
      //      println(s"Expected ${data.expected} got $count")
    }
    println("Actual: " + solve(data))
  }

  private case class TestData(grid: Array2D[Char],
                              expected: Int)

  private object TestData {

    def apply(string: String, expected: Int): TestData = TestData(
      ArrayUtils.buildBorderedArray(string.splitAndTrimToList, identity, '.'),
      expected
    )
  }
}

