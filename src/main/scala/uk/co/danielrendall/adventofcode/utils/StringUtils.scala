package uk.co.danielrendall.adventofcode.utils

import scala.annotation.tailrec

object StringUtils {

  extension (string: String)
    def splitAndTrimToList: LazyList[String] = splitToList.map(_.trim)
    def splitToList: LazyList[String] = string.split('\n').to(LazyList)
    def indexesWhere(pred: Char => Boolean): Seq[Int] = {
      @tailrec
      def recurse(found: List[Int], startAt: Int): Seq[Int] = {
        val nextIndex = string.indexWhere(pred, startAt)
        if (nextIndex == -1) found.reverse else recurse(nextIndex :: found, nextIndex + 1)
      }
      recurse(List.empty, 0)
    }

}
