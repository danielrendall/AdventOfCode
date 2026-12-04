package uk.co.danielrendall.adventofcode.utils

import org.specs2.mutable.Specification
import uk.co.danielrendall.adventofcode.utils.StringUtils.indexesWhere

class StringUtilsSpec extends Specification {

  "indexesWhere" should {
    "Return an empty list if nothing matches" in {
      "abc".indexesWhere(_.isDigit) must be_==(List.empty)
    }

    "Return 0 if the first thing matches" in {
      "0bc".indexesWhere(_.isDigit) must be_==(List(0))
    }

    "Return (length - 1) if the last thing matches" in {
      "ab0".indexesWhere(_.isDigit) must be_==(List(2))
    }

    "Return 0 and (length - 1) if the last thing matches" in {
      "0b0".indexesWhere(_.isDigit) must be_==(List(0, 2))
    }

    "Return all indexes if everything matches" in {
      "000".indexesWhere(_.isDigit) must be_==(List(0, 1, 2))
    }
  }

}
