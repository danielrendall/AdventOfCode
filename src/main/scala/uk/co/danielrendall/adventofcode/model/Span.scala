package uk.co.danielrendall.adventofcode.model

import scala.math.Numeric.Implicits.infixNumericOps
import scala.math.Ordering.Implicits.infixOrderingOps

case class Span[T](start: T, end: T)
                  (implicit num: Numeric[T],
                   ord: Ordering[T]) {

  def contains(t: T): Boolean = t >= start && t <= end
  
  def otherStartsInsideOrJustAfter(other: Span[T]): Boolean =
    other.start >= start && other.start <= end + num.one

  def otherEndsInsideOrJustBefore(other: Span[T]): Boolean =
    other.end >= start - num.one && other.end <= end

  def otherIsCompletelyIncluded(other: Span[T]): Boolean =
    other.start >= start && other.end <= end

  def length: T = end - start + num.one

  def merge(other: Span[T]): Option[Span[T]] = {
    if (otherStartsInsideOrJustAfter(other)) {
      Some(Span(start, ord.max(end, other.end)))
    } else if (otherEndsInsideOrJustBefore(other)) {
      Some(Span(other.start, ord.max(other.end, end)))
    } else if (otherIsCompletelyIncluded(other)) {
      Some(this)
    } else if (other.otherIsCompletelyIncluded(this)) {
      Some(other)
    } else None

  }

}
