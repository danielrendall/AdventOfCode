package uk.co.danielrendall.adventofcode.model

import org.specs2.mutable.Specification

class SpanSpec extends Specification {

  private val span1to10 = Span(1, 10)
  private val span11to20 = Span(11, 20)
  private val span5to15 = Span(5, 15)
  private val span30to40 = Span(30, 40)


  "SpanSpec" should {
    "contains" should {
      // @formatter:off
      eg { span1to10.contains(0) must beFalse }
      eg { span1to10.contains(1) must beTrue }
      eg { span1to10.contains(5) must beTrue }
      eg { span1to10.contains(10) must beTrue }
      eg { span1to10.contains(11) must beFalse }
      // @formatter:on
    }

    "otherStartsInsideOrJustAfter" should {
      // @formatter:off
      eg { span1to10.otherStartsInsideOrJustAfter(span1to10) must beTrue }
      eg { span1to10.otherStartsInsideOrJustAfter(span5to15) must beTrue }
      eg { span1to10.otherStartsInsideOrJustAfter(span11to20) must beTrue }
      eg { span1to10.otherStartsInsideOrJustAfter(span30to40) must beFalse }
      eg { span11to20.otherStartsInsideOrJustAfter(span1to10) must beFalse }
      eg { span11to20.otherStartsInsideOrJustAfter(span5to15) must beFalse }
      // @formatter:on
    }

    "otherEndsInsideOrJustBefore" should {
      // @formatter:off
      eg { span11to20.otherEndsInsideOrJustBefore(span1to10) must beTrue }
      eg { span11to20.otherEndsInsideOrJustBefore(span5to15) must beTrue }
      eg { span11to20.otherEndsInsideOrJustBefore(span11to20) must beTrue }
      eg { span30to40.otherEndsInsideOrJustBefore(span11to20) must beFalse }
      eg { span1to10.otherEndsInsideOrJustBefore(span5to15) must beFalse }
      eg { span1to10.otherEndsInsideOrJustBefore(span11to20) must beFalse }
      // @formatter:on
    }

    "otherIsCompletelyIncluded" should {
      // @formatter:off
      eg { span11to20.otherIsCompletelyIncluded(span1to10) must beFalse }
      eg { span11to20.otherIsCompletelyIncluded(span5to15) must beFalse }
      eg { span30to40.otherIsCompletelyIncluded(span11to20) must beFalse }
      eg { span1to10.otherIsCompletelyIncluded(span5to15) must beFalse }
      eg { span1to10.otherIsCompletelyIncluded(span11to20) must beFalse }
      eg { span11to20.otherIsCompletelyIncluded(span11to20) must beTrue }
      eg { span11to20.otherIsCompletelyIncluded(Span(11, 15)) must beTrue }
      eg { span11to20.otherIsCompletelyIncluded(Span(15, 20)) must beTrue }
      eg { span11to20.otherIsCompletelyIncluded(Span(12, 19)) must beTrue }
      // @formatter:on
    }

    "merge" should {
      // @formatter:off
      eg { span1to10.merge(span1to10) must beSome(span1to10) }
      eg { span1to10.merge(span5to15) must beSome(Span(1, 15)) }
      eg { span1to10.merge(span11to20) must beSome(Span(1, 20)) }
      eg { span1to10.merge(span30to40) must beNone }
      eg { span30to40.merge(span1to10) must beNone }
      eg { span5to15.merge(span1to10) must beSome(Span(1, 15)) }
      eg { span11to20.merge(span1to10) must beSome(Span(1, 20)) }
      // @formatter:on
    }
  }
}
