package uk.co.danielrendall.adventofcode.y2026

import java.io.FileWriter
import java.nio.charset.StandardCharsets
import java.util.regex.Pattern
import scala.annotation.tailrec
import scala.collection.immutable.{SortedMap, SortedSet}
import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.math.Ordered.orderingToOrdered
import uk.co.danielrendall.adventofcode.model.Loc
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day7 {

  private val testData: LazyList[String] =
    """A is at 10606,13707
      |B is +17,-161 from A
      |C is -91,+60 from D
      |E is at 10379,13888
      |G is +0,-0 from H
      |SHOVEL is between F and C
      |F is at 9960,13817
      |D is between E and B""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2026/day7.txt").lines

  private val IsAt = "^([A-Z]+) is at (\\d+),(\\d+)$".r
  private val Relative = "^([A-Z]+) is ([+-]\\d+),([+-]\\d+) from ([A-Z]+)$".r
  private val Between = "^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$".r

  @main def d7p1(): Unit = {
    def solve(list: LazyList[String]) = solveForString(list, "SHOVEL")

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d7p2(): Unit = {
    def solve(list: LazyList[String]) = solveForString(list, "X")
    //    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def solveForString(list: LazyList[String], target: String) = {

    // Raw data, as read from the supplied file
    val moves = getInitialMoves(list)

    // Map of ID of location to set of "facts" about that location. There are four kinds of fact:
    // * Fact.IsAt (we know where it is)
    // * Fact.IsRelative (it is relative to another point)
    // * Fact.IsBetween (it is between two points)
    // * Fact.IsProjection (it is at the end of a "between" i.e. if we knew the other point and the middle we'd know where it is).
    val idToFacts: SortedMap[String, SortedSet[Fact]] = moves.flatMap(_.facts).groupBy(_._1).view.mapValues(_.map(_._2).to(SortedSet)).to(SortedMap)

    val initialLog = new ListBuffer[String]
    writeFactsToLog(initialLog, idToFacts)
    writeFile("initial.txt", initialLog.toList)

    // Minimise the facts by identifying duplicate identifiers. If A is between B and C, and D is between B and C, we can conclude
    // that A and D are the same point. We keep the lowest identifier (in alphabetical order) and re-write all the facts that
    // refer to the duplicates. So any fact that involved identifier "D" will now use identifier "A"
    val nameMapping = new mutable.HashMap[String, String]()
    val minimised: SortedMap[String, SortedSet[Fact]] = minimiseFacts(idToFacts, nameMapping)

    val minimisedLog = new ListBuffer[String]
    writeFactsToLog(minimisedLog, minimised)
    writeFile("minimised.txt", minimisedLog.toList)

    // If A is relative to B and B is relative to C, we can work out that A is relative to C. Therefore we can find more relations
    // between points even if none of them can be resolved to an actual location.
    val closed: SortedMap[String, SortedSet[Fact]] = computeTransitiveClosure(minimised)

    val closedLog = new ListBuffer[String]
    writeFactsToLog(closedLog, closed)
    writeFile("transitiveclosure.txt", closedLog.toList)

    // SANITY CHECK - are all relative moves accounted for? We expect that if A is relative to B, then B is relative to A with the
    // opposite move, and this must be true for all A and B.
    val relativeList: Seq[(String, Move, String)] = closed.toList.flatMap { case (s, facts) =>
      facts.toList.collect {
        case r: Fact.IsRelative => (s, r.move, r.relativeTo)
      }
    }
    val allRelativeSet: Set[(String, Move, String)] = relativeList.filter { case (a, b, c) => a > c}.toSet
    assert(relativeList.filter { case (a, b, c) => a < c}.forall { case (first, move, second) => allRelativeSet.contains((second, move.invert, first))} )

    // All the "between" facts
    val allBetweens = closed.toList.flatMap  { case (s, facts) =>
      facts.toList.collect {
        case b: Fact.IsBetween => b
      }
    }

    // All the "projection" facts
    val allProjections = closed.toList.flatMap  { case (s, facts) =>
      facts.toList.collect {
        case p: Fact.IsProjection => p
      }
    }

    val relativeOnlyMap: SortedMap[String, List[Fact.IsRelative]] = closed.map { case (s, facts) =>
      s -> facts.toList.collect {
        case r: Fact.IsRelative => r
      }
    }

    // Are there any "between" facts where in addition to knowing 'C is between A and B' we also know how B is relative to A
    // (seems not)
    allBetweens.find { b =>
      relativeOnlyMap.exists { case (id, relatives) =>
        val relativeTo = relatives.map(_.relativeTo)
        relativeTo.contains(b.p1) && relativeTo.contains(b.p2)
      }
    } match {
      case Some(value) =>
        println(s"FOUND a between: $value")
      case None =>
        println("No between")
    }

    // Are the any "projection" facts where we know the relative offset of the end and the midpoint?
    // (seems not)
    allProjections.find { p =>
      relativeOnlyMap.exists { case (id, relatives) =>
        val relativeTo = relatives.map(_.relativeTo)
        relativeTo.contains(p.end) && relativeTo.contains(p.mid)
      }
    } match {
      case Some(value) =>
        println(s"Found a projection: $value")
      case None =>
        println("Not a projection")
    }

    // Work out as many locations as we can, keeping a log of the things we've deduced, and also reporting the facts that we
    // couldn't do anything with.
    val deductionsLog = new ListBuffer[String]
    val unusedFactsLog = new ListBuffer[String]
    val locations: SortedMap[String, Loc] = identifyLocations(closed, SortedMap.empty, deductionsLog, unusedFactsLog)
    writeFile("deductions.txt", deductionsLog.toList)
    writeFile("unusedfacts.txt", unusedFactsLog.toList)
    println(s"Got ${locations.size}")
    println(locations.keySet.mkString(", "))
    val mapped = nameMapping.getOrElse(target, target)
    println(s"Looking for $target -> $mapped")
    locations.get(mapped)
  }

  private def getInitialMoves(list: LazyList[String]): List[Calculation] =
    list.collect {
      case IsAt(name, x, y) => Calculation.Absolute(name, Loc(x.toInt, y.toInt))
      case Relative(name, x, y, other) => Calculation.Relative(name, Move(x.toInt, y.toInt), other)
      case Between(name, p1, p2) => Calculation.Between(name, p1, p2)
      case x => throw new IllegalArgumentException(s"Unrecognised string '$x'")
    }.toList

  @tailrec
  private def minimiseFacts(idToFacts: SortedMap[String, SortedSet[Fact]],
                            nameMapping: mutable.Map[String, String]): SortedMap[String, SortedSet[Fact]] = {
    val invertMap: SortedMap[Fact, List[String]] =
      idToFacts.toList.flatMap { case (id, facts) => facts.toList.map(f => f -> id) }.groupBy(_._1).view.mapValues(_.map(_._2)).to(SortedMap)
    val setsOfDuplicateIds: List[SortedSet[String]] = invertMap.filter(_._2.length > 1).map(_._2.to(SortedSet)).toList
    if (setsOfDuplicateIds.nonEmpty) {

      writeFile("unconsolidated.txt", setsOfDuplicateIds.map(_.mkString(", ")).sorted)

      @tailrec
      def consolidate(sets: List[SortedSet[String]],
                      currentSetOpt: Option[SortedSet[String]],
                      consolidated: List[SortedSet[String]]): List[SortedSet[String]] =
        currentSetOpt match {
          case Some(currentSet) =>
            val (matching, nonMatching) = sets.partition(_.intersect(currentSet).nonEmpty)
            if (matching.nonEmpty) {
              val newCurrentSet = matching.fold(currentSet)(_ union _)
              consolidate(nonMatching, Some(newCurrentSet), consolidated)
            } else {
              consolidate(sets, None, currentSet :: consolidated)
            }
          case None =>
            sets match {
              case head :: next =>
                consolidate(next, Some(head), consolidated)
              case _ =>
                consolidated
            }
        }

      val consolidatedSets: List[SortedSet[String]] = consolidate(setsOfDuplicateIds, None, List.empty)
      writeFile("consolidated.txt", consolidatedSets.map(_.mkString(", ")).sorted)
      val newMap: SortedMap[String, SortedSet[Fact]] = updateFactsWithNewIds(idToFacts, consolidatedSets, nameMapping)
      minimiseFacts(newMap, nameMapping)
    } else {
      // No more consolidation...
      idToFacts
    }
  }

  @tailrec
  private def computeTransitiveClosure(idToFacts: SortedMap[String, SortedSet[Fact]]): SortedMap[String, SortedSet[Fact]] = {
    val newMap = idToFacts.map { case (id, facts) =>
      val relativeFacts = facts.collect {
        case r: Fact.IsRelative => r
      }
      val newRelativeFacts: Set[Fact] = relativeFacts.flatMap { relative =>
        idToFacts.getOrElse(relative.relativeTo, SortedSet.empty[Fact]).collect {
          case r: Fact.IsRelative if r.relativeTo != id => r.copy(move = relative.move + r.move)
        }
      }.diff(relativeFacts).toSet
      id -> (facts union newRelativeFacts)
    }
    if (newMap == idToFacts) newMap else computeTransitiveClosure(newMap)
  }

  private def updateFactsWithNewIds(idToFacts: SortedMap[String, SortedSet[Fact]],
                                    duplicateIdSets: List[SortedSet[String]],
                                    nameMapping: mutable.Map[String, String]): SortedMap[String, SortedSet[Fact]] =
    duplicateIdSets.foldLeft(idToFacts) { case (map, set) => updateFactsWithNewIds(map, set, nameMapping) }

  private def updateFactsWithNewIds(idToFacts: SortedMap[String, SortedSet[Fact]],
                                    duplicateIds: SortedSet[String],
                                    nameMapping: mutable.Map[String, String]): SortedMap[String, SortedSet[Fact]] = {
    val definitiveId = duplicateIds.min
    duplicateIds.drop(1).foldLeft(idToFacts) { case (map, oldId) => renameFactsWithNewIds(map, definitiveId, oldId, nameMapping) }
  }

  private def renameFactsWithNewIds(idToFacts: SortedMap[String, SortedSet[Fact]],
                                    definitiveId: String,
                                    oldId: String,
                                    nameMapping: mutable.Map[String, String]): SortedMap[String, SortedSet[Fact]] = {
    nameMapping.put(oldId, definitiveId).foreach { replaced =>
      throw new Exception(s"didn't expect to remap $oldId twice")
    }
    val oldIdFacts = idToFacts(oldId)
    idToFacts.flatMap { case (id, facts) =>
      if (id == oldId) Seq.empty
      else if (id == definitiveId) Seq(id -> renameFactsWithNewIds(oldIdFacts union facts, definitiveId, oldId))
      else Seq(id -> renameFactsWithNewIds(facts, definitiveId, oldId))
    }
  }

  private def renameFactsWithNewIds(facts: SortedSet[Fact],
                                    definitiveId: String,
                                    oldId: String): SortedSet[Fact] =
    facts.map(_.renameWithNewId(definitiveId, oldId))

  // We have a collection of known locations (ID -> Loc), we tail-recursively call this until we're not adding any
  // new locations, whereupon we return
  @tailrec
  private def identifyLocations(idToFacts: SortedMap[String, SortedSet[Fact]],
                                locations: SortedMap[String, Loc],
                                deductionLog: mutable.ListBuffer[String],
                                unusedFactsLog: mutable.ListBuffer[String]): SortedMap[String, Loc] = {


    // For all of the IDs that we still need to find, go through all of the facts about them to see if there are any
    // where we know all the required locations. For an IsAt fact, this is trivially true so we find them first. For
    // an IsRelative fact, if we know the point it's relative to, then we can solve it. And so on.
    val newLocations: SortedMap[String, Loc] = idToFacts.foldLeft(locations) { case (theseLocations, (id, facts)) =>
      facts.find(f => f.allRequiredIds.forall(theseLocations.contains)) match {
        case Some(fact) =>
          val loc = fact match {
            case Fact.IsAt(loc) =>
              deductionLog += s"$id is at $loc"
              loc
            case Fact.IsRelative(relativeTo, move) =>
              val relativePoint = theseLocations(relativeTo)
              val loc = relativePoint.right(move.offsetX).down(move.offsetY)
              deductionLog += s"$id is $move to $relativeTo at $relativePoint = $loc"
              loc
            case b@Fact.IsBetween(points) =>
              val loc1 = theseLocations(b.p1)
              val loc2 = theseLocations(b.p2)
              val loc = Loc((loc1.x + loc2.x) / 2, (loc1.y + loc2.y) / 2)
              deductionLog += s"$id is between ${b.p1} at $loc1 and ${b.p2} at $loc2 = $loc"
              loc
            case Fact.IsProjection(end, mid) =>
              val endPos = theseLocations(end)
              val midPos = theseLocations(mid)
              val loc = Loc(2 * midPos.x - endPos.x, 2 * midPos.y - endPos.y)
              deductionLog += s"$id is projection from $end at $endPos through midpoint $mid at $midPos"
              loc
          }
          theseLocations.concat(Seq(id -> loc))
        case None =>

          // If we can't match any facts completely, are there any facts where we know one of the two locations involved (these
          // can only be IsBetween and IsProject facts). If so, do we know the path between the other locations?
          // E.g. if we're trying to find the location of point 'C' which we know is between 'A' and 'B', we know point 'A' and
          // we also know the relative path from 'B' to 'C', then we would be able to work out the 'A' to 'C' path because it
          // will be the reverse (as C is the midpoint). This logic is not yet implemented, because there don't seem to be any
          // cases where we _do_ know the relative path - at the moment I'm logging if such a thing exists and it doesn't.

          // A map of ID to the "IsRelative" facts for it i.e. all the points we know we can reach from it
          lazy val idToRelativeFacts: SortedMap[String, SortedSet[Fact.IsRelative]] = idToFacts.flatMap { case (id, facts) =>
            val relativeFacts = facts.collect { case r: Fact.IsRelative => r }
            if (relativeFacts.nonEmpty) Seq(id -> relativeFacts) else Seq.empty
          }

          def findRelativePath(from: String,
                               to: String): Option[Move] = idToRelativeFacts.get(from).flatMap(_.find(_.relativeTo == to).map(_.move.invert))

          facts.find(f => f.allRequiredIds.size == 2 && f.allRequiredIds.exists(theseLocations.contains)) match {
            case Some(fact) =>
              fact match {
                case b@Fact.IsBetween(points) =>
                  if (theseLocations.contains(b.p1)) {
                    findRelativePath(id, b.p2) match {
                      case Some(move) =>
                        deductionLog += s"Path from $id to ${b.p2} is $move"
                        theseLocations
                      case None =>
                        deductionLog += s"No path from $id to ${b.p2}"
                        theseLocations
                    }
                  } else if (theseLocations.contains(b.p2)) {
                    findRelativePath(id, b.p1) match {
                      case Some(move) =>
                        deductionLog += s"Path from $id to ${b.p1} is $move"
                        theseLocations
                      case None =>
                        deductionLog += s"No path from $id to ${b.p1}"
                        theseLocations
                    }
                  } else throw new IllegalStateException(s"Shouldn't have matched $fact")
                case Fact.IsProjection(end, mid) =>
                  if (theseLocations.contains(end)) {
                    findRelativePath(id, mid) match {
                      case Some(move) =>
                        deductionLog += s"Path from $id to $mid is $move"
                        theseLocations
                      case None =>
                        deductionLog += s"No path from $id to $mid"
                        theseLocations
                    }
                  } else if (theseLocations.contains(mid)) {
                    findRelativePath(id, end) match {
                      case Some(move) =>
                        deductionLog += s"Path from $id to $end is $move"
                        theseLocations
                      case None =>
                        deductionLog += s"No path from $id to $end"
                        theseLocations
                    }
                  } else throw new IllegalStateException(s"Shouldn't have matched $fact")
                case _ => throw new IllegalStateException(s"Shouldn't have matched $fact")
              }
            case None =>
              theseLocations
          }
      }
    }
    if (newLocations != locations) {
      deductionLog += s"Added ${newLocations.size - locations.size} locations"
      identifyLocations(idToFacts.filterNot { case (id, facts) => newLocations.contains(id) }, newLocations, deductionLog, unusedFactsLog)
    } else {
      writeFactsToLog(unusedFactsLog, idToFacts, newLocations.keySet)
      newLocations
    }
  }


  private sealed trait Calculation {
    def name: String

    def facts: Seq[(String, Fact)]
  }

  private object Calculation {

    case class Absolute(name: String, loc: Loc) extends Calculation {
      override def toString: String = s"$name is at ${loc.x},${loc.y}"

      override def facts: Seq[(String, Fact)] = Seq(name -> Fact.IsAt(loc))
    }

    case class Relative(name: String, move: Move, relativeTo: String) extends Calculation {
      override def toString: String = s"$name is $move from $relativeTo"

      override def facts: Seq[(String, Fact)] = Seq(
        name -> Fact.IsRelative(relativeTo, move),
        relativeTo -> Fact.IsRelative(name, move.invert),
      )
    }


    case class Between(name: String, point1: String, point2: String) extends Calculation {
      override def toString: String = s"$name is between $point1 and $point2"

      override def facts: Seq[(String, Fact)] = Seq(
        name -> Fact.IsBetween(Set(point1, point2)),
        point1 -> Fact.IsProjection(point2, name),
        point2 -> Fact.IsProjection(point1, name)
      )
    }

  }

  private sealed trait Fact {
    def renameWithNewId(definitiveId: String, oldId: String): Fact

    def allRequiredIds: Set[String]
  }

  private object Fact {

    implicit val ordering: Ordering[Fact] = (a: Fact, b: Fact) =>
      a match {
        case IsAt(locA) => b match {
          case IsAt(locB) =>
            locA compare locB
          case _ => -1
        }
        case IsRelative(relativeToA, moveA) => b match {
          case IsAt(loc) => 1
          case IsRelative(relativeToB, moveB) =>
            (relativeToA, moveA.offsetX, moveA.offsetY) compare(relativeToB, moveB.offsetX, moveB.offsetY)
          case _ => -1
        }
        case xb@IsBetween(pointsA) => b match {
          case IsAt(loc) => 1
          case IsRelative(relativeTo, move) => 1
          case yb@IsBetween(pointsB) =>
            (xb.p1, xb.p2) compare(yb.p1, yb.p2)
          case _ => -1
        }
        case IsProjection(endA, midA) => b match {
          case IsAt(loc) => 1
          case IsRelative(relativeTo, move) => 1
          case IsBetween(points) => 1
          case IsProjection(endB, midB) =>
            (endA, midA) compare(endB, midB)
        }
      }

    case class IsAt(loc: Loc) extends Fact {
      override def renameWithNewId(definitiveId: String, oldId: String): Fact = this

      override val allRequiredIds: Set[String] = Set.empty
    }

    case class IsRelative(relativeTo: String, move: Move) extends Fact {
      override def renameWithNewId(definitiveId: String, oldId: String): Fact =
        if (relativeTo == oldId) copy(relativeTo = definitiveId) else this

      override val allRequiredIds: Set[String] = Set(relativeTo)
    }

    case class IsBetween(points: Set[String]) extends Fact {
      assert(points.size == 2)

      def p1: String = points.min

      def p2: String = points.max

      override def renameWithNewId(definitiveId: String, oldId: String): Fact = {
        if (p1 == oldId) IsBetween(Set(definitiveId, p2))
        else if (p2 == oldId) IsBetween(Set(definitiveId, p1))
        else this
      }

      override def allRequiredIds: Set[String] = points
    }

    case class IsProjection(end: String, mid: String) extends Fact {
      override def renameWithNewId(definitiveId: String, oldId: String): Fact = {
        if (end == oldId) copy(end = definitiveId)
        else if (mid == oldId) copy(mid = definitiveId)
        else this
      }

      override val allRequiredIds: Set[String] = Set(end, mid)
    }

  }

  case class Move(offsetX: Int, offsetY: Int) {
    private def signise(n: Int): String = if (n > 0) s"+$n" else n.toString

    def invert = Move(-offsetX, -offsetY)

    override def toString: String = s"${signise(offsetX)},${signise(offsetY)}"

    def +(other: Move): Move = Move(offsetX + other.offsetX, offsetY + other.offsetY)
  }

  private def writeFactsToLog(log: ListBuffer[String],
                              factMap: SortedMap[String, SortedSet[Fact]]): Unit = writeFactsToLog(log, factMap, SortedSet.empty[String])

  private def writeFactsToLog(log: ListBuffer[String],
                              factMap: SortedMap[String, SortedSet[Fact]],
                              knownLocations: SortedSet[String]): Unit = {
    val regex = Pattern.compile("\\b(:" + knownLocations.mkString("|") + ")\\b")

    factMap.foreach { case (id, facts) =>
      val allIds = facts.toList.flatMap(_.allRequiredIds.toList).sorted
      log += s"$id (${allIds.mkString(", ")})"
      facts.foreach(f => log += s"  ${regex.matcher(f.toString).replaceAll((mr) => mr.group().toLowerCase)}")
      log += ""
    }
  }

  private def writeFile(filename: String, contents: Iterable[String]): Unit = writeFile(filename, contents.mkString("\n"))

  private def writeFile(filename: String, contents: String): Unit = {
    val fw = new FileWriter(filename, StandardCharsets.UTF_8)
    fw.write(contents)
    fw.close()
  }
}

