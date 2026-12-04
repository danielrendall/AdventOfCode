package uk.co.danielrendall.adventofcode.utils

import scala.reflect.ClassTag
import uk.co.danielrendall.adventofcode.model.*

object ArrayUtils {

  def buildBorderedArray[T](seq: Seq[String],
                            charToT: Char => T,
                            borderValue: T)
                           (implicit ct: ClassTag[T]): Array2D[T] =
    // Add a border
    val width = seq.head.length
    val firstAndLast = Array.fill[T](width + 2)(borderValue)
    val middle = seq.map(_.toCharArray.map(charToT)).map(a => borderValue +: a :+ borderValue)
    val array = firstAndLast +: middle.toArray :+ firstAndLast
    val height = array.length - 2
    Array2D(array, width, height)

  def buildEmptyArray[T](width: Int,
                         height: Int,
                         initialValue: Loc => T,
                         borderValue: T)
                        (implicit ct: ClassTag[T]): Array2D[T] =
    // Add a border
    val firstAndLast = Array.fill[T](width + 2)(borderValue)
    val middle: Array[Array[T]] =
      (0 until height)
        .map(y => (0 until width)
          .map(x => initialValue(Loc(x + 1, y + 1))).toArray).map(a => borderValue +: a :+ borderValue).toArray
    val array = firstAndLast +: middle :+ firstAndLast
    Array2D(array, width, height)




}
