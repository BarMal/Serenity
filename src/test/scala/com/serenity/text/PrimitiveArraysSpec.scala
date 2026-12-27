package com.serenity.text

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PrimitiveArraysSpec extends AnyFlatSpec with Matchers:

  "PrimitiveArrays.floats" should "hold f at every index, as IArray.tabulate does" in {
    PrimitiveArrays.floats(5)(index => index * 1.5f).toSeq shouldBe IArray.tabulate(5)(index => index * 1.5f).toSeq
    PrimitiveArrays.floats(0)(_ => 1.0f).length shouldBe 0
  }

  "PrimitiveArrays.exists" should "find a stop the predicate holds for, and none in an array without one" in {
    val stops = IArray(1.0f, 2.5f, 4.0f)
    PrimitiveArrays.exists(stops)(_ > 3.0f) shouldBe true
    PrimitiveArrays.exists(stops)(_ > 4.0f) shouldBe false
    PrimitiveArrays.exists(IArray.empty[Float])(_ => true) shouldBe false
  }

  "PrimitiveArrays.indexWhere" should "give the first stop the predicate holds for, or -1, as IArray.indexWhere does" in {
    val stops = IArray(1.0f, 5.0f, 2.0f, 6.0f)
    PrimitiveArrays.indexWhere(stops)(_ > 4.0f) shouldBe stops.indexWhere(_ > 4.0f)
    PrimitiveArrays.indexWhere(stops)(_ > 9.0f) shouldBe -1
  }

  "PrimitiveArrays.sameFloats" should "compare element by element with ==, as sameElements does" in {
    PrimitiveArrays.sameFloats(IArray(1.0f, 2.0f), IArray(1.0f, 2.0f)) shouldBe true
    PrimitiveArrays.sameFloats(IArray(1.0f, 2.0f), IArray(1.0f, 2.5f)) shouldBe false
    PrimitiveArrays.sameFloats(IArray(1.0f), IArray(1.0f, 2.0f)) shouldBe false
    // == on floats, as sameElements compares: zero is zero whatever its sign, and NaN equals nothing.
    PrimitiveArrays.sameFloats(IArray(0.0f), IArray(-0.0f)) shouldBe IArray(0.0f).sameElements(IArray(-0.0f))
    PrimitiveArrays.sameFloats(IArray(Float.NaN), IArray(Float.NaN)) shouldBe
      IArray(Float.NaN).sameElements(IArray(Float.NaN))
  }

  "PrimitiveArrays.sameInts" should "compare element by element" in {
    PrimitiveArrays.sameInts(IArray(1, 2, 3), IArray(1, 2, 3)) shouldBe true
    PrimitiveArrays.sameInts(IArray(1, 2, 3), IArray(1, 2, 4)) shouldBe false
    PrimitiveArrays.sameInts(IArray(1, 2), IArray(1, 2, 3)) shouldBe false
  }
