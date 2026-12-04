package uk.co.danielrendall.adventofcode.model

import scala.annotation.tailrec
import scala.collection.SortedMap
import uk.co.danielrendall.adventofcode.utils.NumberUtils.primeFactors

case class PrimeFactorSet(counts: SortedMap[Int, Int]) {
  def asBigInt: BigInt = {
    @tailrec
    def mult(factors: List[(Int, Int)], accum: BigInt): BigInt = {
      factors match
        case head :: rest =>
          val newAccum = accum * head._1
          if (head._2 == 1) {
            mult(rest, newAccum)
          } else {
            mult(head._1 -> (head._2 - 1) :: rest, newAccum)
          }

        case Nil =>
          accum
    }

    mult(counts.toList, BigInt(1))
  }

  def lcm(other: PrimeFactorSet): PrimeFactorSet = {
    val allPrimeFactors = counts.keySet ++ other.counts.keySet
    val map: SortedMap[Int, Int] = allPrimeFactors.map { pf =>
      pf -> Math.max(counts.getOrElse(pf, 0), other.counts.getOrElse(pf, 0))
    }.to(SortedMap)
    PrimeFactorSet(map)
  }
}

object PrimeFactorSet {

  def apply(int: Int): PrimeFactorSet = {
    PrimeFactorSet(primeFactors(int).groupBy(identity).view.mapValues(_.size).to(SortedMap))
  }

}
