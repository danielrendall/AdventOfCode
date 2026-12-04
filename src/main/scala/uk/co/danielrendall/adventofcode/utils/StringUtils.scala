package uk.co.danielrendall.adventofcode.utils

object StringUtils {

  extension (string: String)
    def splitAndTrimToList: LazyList[String] = splitToList.map(_.trim)
    def splitToList: LazyList[String] = string.split('\n').to(LazyList)
    def indexesWhere(pred: Char => Boolean): LazyList[Int] =
      LazyList.unfold(-1) { lastIdx =>
        val next = string.indexWhere(pred, lastIdx + 1)
        if (next != -1) {
          Some((next, next))
        } else None
      }

}
