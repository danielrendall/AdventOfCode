package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.model.Span
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day5 {

  private val testData: LazyList[String] =
    """3-5
      |10-14
      |16-20
      |12-18
      |
      |1
      |5
      |8
      |11
      |17
      |32""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day5.txt").lines

  private val SpanRegex = "^([0-9]+)-([0-9]+)$".r

  private def parseToRangesAndIngredients(data: Seq[String]): (List[Span[Long]], Seq[Long]) = {
    val ranges = data.takeWhile(s => !s.isBlank)
      .map {
        case SpanRegex(start, end) => Span(start.toLong, end.toLong)
      }.toList

    val ingredients = data.drop(ranges.length + 1).map(_.toLong).toList
    (ranges, ingredients)
  }

  private def mergeRanges(ranges: List[Span[Long]]) = {
    val ordered = ranges.sortBy(r => (r.start, r.length))(using Ordering.Tuple2(using Ordering.Long, Ordering.Long.reverse))

    @tailrec
    def merge(currentOpt: Option[Span[Long]],
              remaining: List[Span[Long]],
              accum: List[Span[Long]]): List[Span[Long]] = currentOpt match {
      case Some(current) =>
        remaining match {
          case head :: next =>
            current.merge(head) match {
              case newMerged@Some(value) =>
                merge(newMerged, next, accum)
              case None =>
                merge(Some(head), next, current :: accum)
            }
          case _ =>
            merge(None, remaining, current :: accum)
        }
      case None =>
        remaining match {
          case head :: next =>
            merge(Some(head), next, accum)
          case _ =>
            accum.reverse
        }
    }

    merge(None, ordered, List.empty)
  }

  @main def d5p1(): Unit = {
    def solve(list: LazyList[String]) =  {
      val (ranges, ingredients) = parseToRangesAndIngredients(list)
      ingredients.count(i => ranges.exists(r => r.contains(i)))
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d5p2(): Unit = {
    def solve(list: LazyList[String]): Long = {
      val (ranges, _) = parseToRangesAndIngredients(list)
      val merged = mergeRanges(ranges)
      merged.map(_.length).sum
    }

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}

