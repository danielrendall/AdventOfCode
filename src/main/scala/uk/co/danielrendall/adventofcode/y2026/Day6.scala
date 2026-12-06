package uk.co.danielrendall.adventofcode.y2026

import scala.annotation.tailrec
import scala.collection.{SortedMap, SortedSet, mutable}
import uk.co.danielrendall.adventofcode.model.{Array2D, Loc}
import uk.co.danielrendall.adventofcode.utils.ArrayUtils
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day6 {

  private val testData: LazyList[String] =
    """7-8
      |6-9,8
      |1-4,6
      |5-7,6,2
      |9-2,4
      |3-1
      |8-3""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2026/day6.txt").lines

  private val NumberRegex = "^(\\d+)-(\\d+(?:,\\d+)*)$".r

  @main def d6p1(): Unit = {
    def solve(list: LazyList[String]) = {
      val connectionMap = buildConnectionMap(list)
      val corners: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 2)
      val edges: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 3)
      val middles: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 4)
      val array = buildGrid(
        corners.map { case (id, connections) => Light.Corner(id, connections) }.to(SortedSet),
        edges.map { case (id, connections) => Light.Edge(id, connections) }.to(SortedSet),
        middles.map { case (id, connections) => Light.Middle(id, connections) }.to(SortedSet)
      )
      array.get(Loc((array.width + 1) / 2, (array.height + 1) / 2)).id
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d6p2(): Unit = {
    def solve(list: LazyList[String], loc1: Loc, loc2: Loc, loc3: Loc, targetNumber: Int): Option[Loc] = {
      val connectionMap = buildConnectionMap(list)
      val corners: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 2)
      val edges: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 3)
      val middles: SortedMap[Int, Set[Int]] = connectionMap.filter(_._2.size == 4)
      val array = buildGrid(
        corners.map { case (id, connections) => Light.Corner(id, connections) }.to(SortedSet),
        edges.map { case (id, connections) => Light.Edge(id, connections) }.to(SortedSet),
        middles.map { case (id, connections) => Light.Middle(id, connections) }.to(SortedSet)
      )
      println(array.toString(" "))

      @tailrec
      def alignLocationsAndFindTarget(transforms: List[Array2D[Light] => Array2D[Light]],
                                      array: Array2D[Light]): Option[Loc] = {
        transforms match {
          case head :: next =>
            val newArray = head.apply(array)
            val locationOf1 = newArray.findLocs(_.id == 1).head
            val offsetX = loc1.x - locationOf1.x
            val offsetY = loc1.y - locationOf1.y
            val expectedLocationOf2 = newArray.findLocs(_.id == 2).head.right(offsetX).down(offsetY)
            if (expectedLocationOf2 == loc2) {
              val expectedLocationOf3 = newArray.findLocs(_.id == 3).head.right(offsetX).down(offsetY)
              if (expectedLocationOf3 == loc3) {
                Some(newArray.findLocs(_.id == targetNumber).head.right(offsetX).down(offsetY))
              } else alignLocationsAndFindTarget(next, newArray)
            } else alignLocationsAndFindTarget(next, newArray)

          case _ =>
            None // Haven't found it
        }
      }

      val transforms: List[Array2D[Light] => Array2D[Light]] = List(
        _.duplicate,
        _.rot90Clockwise,
        _.rot90Clockwise,
        _.rot90Clockwise,
        _.flipHorizontal,
        _.rot90Clockwise,
        _.rot90Clockwise,
        _.rot90Clockwise,
      )
      alignLocationsAndFindTarget(transforms, array)
    }

    println("Test: " + solve(testData, Loc(11, 20), Loc(10, 22), Loc(12, 20), 7))
    println("Actual: " + solve(numbers, Loc(47, 30), Loc(29, 59), Loc(56, 35), 2026))
  }

  private def buildConnectionMap(list: LazyList[String]): SortedMap[Int, Set[Int]] = {
    val map: mutable.Map[Int, Set[Int]] = new mutable.HashMap[Int, Set[Int]]
    list.foreach {
      case NumberRegex(numberString, connectionsString) =>
        val number = numberString.toInt
        val connections = connectionsString.split(',').map(_.toInt)
        map.updateWith(number) {
          case Some(value) =>
            Some(value.union(Set(connections *)))
          case None =>
            Some(Set(connections *))
        }
        connections.foreach { connection =>
          map.updateWith(connection) {
            case Some(value) =>
              Some(value.union(Set(number)))
            case None =>
              Some(Set(number))
          }
        }
    }
    map.to(mutable.SortedMap)
  }

  private def buildGrid(cornerPieces: SortedSet[Light.Corner],
                        edgePieces: SortedSet[Light.Edge],
                        middlePieces: SortedSet[Light.Middle]) = {

    @tailrec
    def buildEdge(remainingEdgePieces: SortedSet[Light.Edge],
                  edge: List[Light]): (List[Light], SortedSet[Light.Edge]) = {
      remainingEdgePieces.find(_.connections.contains(edge.head.id)) match {
        case Some(edgePiece) =>
          val (matchedConnections, unmatchedConnections) = edgePiece.connections.partition(_ == edge.head.id)
          assert(matchedConnections.size == 1, "Expected new edge piece to have connection in common with last added piece")
          buildEdge(remainingEdgePieces.filterNot(_.id == edgePiece.id), edgePiece :: edge)
        case None =>
          (edge.reverse, remainingEdgePieces)
      }

    }

    @tailrec
    def buildOutline(remainingCorners: SortedSet[Light.Corner],
                     connectionsToMatch: Set[Int],
                     edgePieces: SortedSet[Light.Edge],
                     completedEdges: List[List[Light]]): Array2D[Light] = {
      remainingCorners.find(_.connections.intersect(connectionsToMatch).nonEmpty) match {
        case Some(cornerPiece) =>
          val (completedEdge, remainingEdgePieces) = buildEdge(edgePieces, List(cornerPiece))
          buildOutline(remainingCorners.filterNot(_.id == cornerPiece.id), Set(completedEdge.last.id), remainingEdgePieces, completedEdge :: completedEdges)
        case None =>
          assert(remainingCorners.isEmpty, "Shouldn't have been any more corners")
          assert(edgePieces.isEmpty, "Shouldn't have been any more edge pieces")
          assert(completedEdges.length == 4, "Should have 4 edges")
          assert(completedEdges(0).length == completedEdges(2).length, s"Expected ${completedEdges(0).length} to equal ${completedEdges(2).length}")
          assert(completedEdges(1).length == completedEdges(3).length, s"Expected ${completedEdges(1).length} to equal ${completedEdges(3).length}")
          val width = completedEdges(0).length + 1
          val height = completedEdges(1).length + 1
          println(s"Size = $width x $height")
          val array = ArrayUtils.buildEmptyArray[Light](width, height, _ => Light.Empty, Light.Empty)

          // They're in reverse order...
          completedEdges(3).zipWithIndex.foreach { case (light, idx) => array.set(Loc(idx + 1, 1), light) }
          completedEdges(2).zipWithIndex.foreach { case (light, idx) => array.set(Loc(width, idx + 1), light) }
          completedEdges(1).zipWithIndex.foreach { case (light, idx) => array.set(Loc(width - idx, height), light) }
          completedEdges(0).zipWithIndex.foreach { case (light, idx) => array.set(Loc(1, height - idx), light) }

          array
      }
    }

    def fillInMiddleBits(remaining: List[Loc],
                         middlePieces: SortedSet[Light.Middle],
                         array: Array2D[Light]): Unit = {
      remaining match {
        case head :: next =>
          val expectedIds = (array.get(head.left).connections intersect array.get(head.up).connections)
          val middlePiece = middlePieces.filter(m => expectedIds.contains(m.id)).head
          array.set(head, middlePiece)
          fillInMiddleBits(next, middlePieces.filterNot(_.id == middlePiece.id), array)
        case _ =>
        // Do nothing
      }
    }

    val array = buildOutline(cornerPieces, cornerPieces.head._2, edgePieces, List.empty)

    val list = (for {
      y <- 2 until array.height
      x <- 2 until array.width
    } yield Loc(x, y)).toList


    try {
      fillInMiddleBits(list, middlePieces, array)

    } catch {
      case e: NoSuchElementException =>
        println("Failed: " + e.getMessage)
    }

    array

  }

  private sealed trait Light {
    def id: Int

    def connections: Set[Int]

    override def toString: String = "%4d".format(id)
  }

  private object Light {

    case object Empty extends Light {
      override val id = -1
      override val connections: Set[Int] = Set.empty
    }

    case class Corner(override val id: Int,
                      override val connections: Set[Int]) extends Light

    object Corner {
      implicit val ord: Ordering[Corner] = Ordering.by(_.id)
    }

    case class Edge(override val id: Int,
                    override val connections: Set[Int]) extends Light

    object Edge {
      implicit val ord: Ordering[Edge] = Ordering.by(_.id)
    }

    case class Middle(override val id: Int,
                      override val connections: Set[Int]) extends Light

    object Middle {
      implicit val ord: Ordering[Middle] = Ordering.by(_.id)
    }

  }
}

