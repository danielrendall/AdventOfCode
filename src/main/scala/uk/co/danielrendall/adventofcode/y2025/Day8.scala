package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import scala.collection.SortedSet
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*
import uk.co.danielrendall.adventofcode.utils.TimingUtils.timed

object Day8 {

  private val testData: LazyList[String] =
    """162,817,812
      |57,618,57
      |906,360,560
      |592,479,940
      |352,342,300
      |466,668,158
      |542,29,236
      |431,825,988
      |739,650,466
      |52,470,668
      |216,146,977
      |819,987,18
      |117,168,530
      |805,96,715
      |346,949,466
      |970,615,88
      |941,993,340
      |862,61,35
      |984,92,344
      |425,690,689""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day8.txt").lines

  private val NumbersRegex = "^(\\d+),(\\d+),(\\d+)$".r

  @main def d8p1(): Unit = {
    def solve(list: LazyList[String], numberToJoin: Int) = {
      val points = toPoints(list)
      val links: SortedSet[Link] = toLinks(points)
      val largestCircuits = findLargestCircuits(links, points.length, numberToJoin)
      largestCircuits._1.take(3).map(_.size.toLong).product
    }

    println("Test: " + solve(testData, 10))
    println("Actual: " + solve(numbers, 1000))
  }

  @main def d8p2(): Unit = {
    def solve(list: LazyList[String]) = {
      val points = toPoints(list)
      val links: SortedSet[Link] = toLinks(points)
      val largestCircuits = findLargestCircuits(links, points.length, links.size)
      largestCircuits._2.p1.x * largestCircuits._2.p2.x
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def toPoints(list: LazyList[String]): List[Point] = list.collect {
    case NumbersRegex(x, y, z) => Point(x.toLong, y.toLong, z.toLong)
  }.toList

  private def toLinks(points: List[Point]): SortedSet[Link] = {
    @tailrec
    def recurse(remainingPoints: List[Point], accum: SortedSet[Link]): SortedSet[Link] = {
      remainingPoints match {
        case head :: next =>
          val newLinks = next.map(p => Link(head, p)).to(SortedSet)
          recurse(next, accum union newLinks)
        case _ =>
          accum
      }
    }

    recurse(points, SortedSet.empty[Link])
  }

  private def findLargestCircuits(links: SortedSet[Link],
                                  totalNumberOfPoints: Int,
                                  numberOfLinksToUse: Int): (Seq[Set[Point]], Link) = {

    @tailrec
    def recurse(remainingLinks: List[Link],
                idToCircuit: Map[Int, Set[Point]],
                pointToCircuitId: Map[String, Int],
                currentId: Int,
                lastLink: Link): (List[Set[Point]], Link) = {
      if (idToCircuit.size == 1 && idToCircuit.head._2.size == totalNumberOfPoints) {
        (idToCircuit.values.toList.sortBy(_.size)(using Ordering.Int.reverse), lastLink)
      } else {
        remainingLinks match {
          case head :: next =>
            (pointToCircuitId.get(head.p1.id), pointToCircuitId.get(head.p2.id)) match {
              case (Some(circuitId1), Some(circuitId2)) =>
                // Both in circuits, create new that's union of both, remove original
                val circuit1Points = idToCircuit(circuitId1)
                val circuit2Points = idToCircuit(circuitId2)
                val newCircuit = circuit1Points union circuit2Points
                recurse(next,
                  idToCircuit.removedAll(Seq(circuitId1, circuitId2)).concat(Seq(currentId -> newCircuit)),
                  pointToCircuitId.concat(newCircuit.map(p => p.id -> currentId)),
                  currentId + 1,
                  head)

              case (Some(circuitId1), None) =>
                // Add p2 to circuit 1
                recurse(next,
                  idToCircuit.concat(Seq(circuitId1 -> idToCircuit(circuitId1).union(Set(head.p2)))),
                  pointToCircuitId.concat(Seq(head.p2.id -> circuitId1)),
                  currentId,
                  head)

              case (None, Some(circuitId2)) =>
                // Add p1 to circuit 2
                recurse(next,
                  idToCircuit.concat(Seq(circuitId2 -> idToCircuit(circuitId2).union(Set(head.p1)))),
                  pointToCircuitId.concat(Seq(head.p1.id -> circuitId2)),
                  currentId,
                  head)

              case (None, None) =>
                // Create a new circut
                val newCircuit = Set(head.p1, head.p2)
                recurse(next,
                  idToCircuit.concat(Seq(currentId -> newCircuit)),
                  pointToCircuitId.concat(Seq(head.p1.id -> currentId, head.p2.id -> currentId)),
                  currentId + 1,
                  head)

            }
          case _ =>
            (idToCircuit.values.toList.sortBy(_.size)(using Ordering.Int.reverse), lastLink)
        }
      }
    }

    recurse(links.take(numberOfLinksToUse).toList, Map.empty, Map.empty, 1, null)
  }

  private case class Point(x: Long, y: Long, z: Long) {
    def squaredDistanceTo(other: Point): Long =
      (x - other.x) * (x - other.x) +
      (y - other.y) * (y - other.y) +
      (z - other.z) * (z - other.z)

    lazy val id: String = s"$x,$y,$z"

    override def toString = s"($id)"
  }

  private case class Link(p1: Point, p2: Point) {
    lazy val squaredLength: Long = p1.squaredDistanceTo(p2)

    override lazy val toString = s"$p1 - $p2"
  }

  private object Link {
    implicit val ordering: Ordering[Link] = Ordering.by[Link, (Long, String)](p => (p.squaredLength, p.toString))
  }

}

