package uk.co.danielrendall.adventofcode.utils

import org.specs2.mutable.Specification
import uk.co.danielrendall.adventofcode.utils.NumberUtils.congruences

class NumberUtilsSpec extends Specification {

  "congruences" should {
    "return a list of integers mod 1" in {
      congruences(5, 1).take(5).toList must be_==(List(0, 1, 2, 3, 4))
    }
    "return a list of even numbers from an even number mod 2" in {
      congruences(6, 2).take(5).toList must be_==(List(0, 2, 4, 6, 8))
    }
    "return a list of odd numbers from an odd number mod 2" in {
      congruences(5, 2).take(5).toList must be_==(List(1, 3, 5, 7, 9))
    }
    "return a list of numbers from 0 mod 5" in {
      congruences(0, 5).take(5).toList must be_==(List(0, 5, 10, 15, 20))
    }
    "return a list of numbers from 1 mod 5" in {
      congruences(1, 5).take(5).toList must be_==(List(1, 6, 11, 16, 21))
    }
    "return a list of numbers from 2 mod 5" in {
      congruences(2, 5).take(5).toList must be_==(List(2, 7, 12, 17, 22))
    }
    "return a list of numbers from 3 mod 5" in {
      congruences(3, 5).take(5).toList must be_==(List(3, 8, 13, 18, 23))
    }
    "return a list of numbers from 4 mod 5" in {
      congruences(4, 5).take(5).toList must be_==(List(4, 9, 14, 19, 24))
    }
    "return a list of numbers from 5 mod 5" in {
      congruences(5, 5).take(5).toList must be_==(List(0, 5, 10, 15, 20))
    }
  }

}
