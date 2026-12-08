package com.github.unthingable.jam.surface

import org.specs2.mutable.SpecificationWithJUnit

class NIColorUtilTest extends SpecificationWithJUnit:
  "RGB to HSB conversion" should {
    "match Java's quantized conversion across the RGB space" in {
      val samples = (0 to 255 by 5).toVector :+ 255
      val expected = new Array[Float](3)
      for
        r <- samples
        g <- samples
        b <- samples
      do
        java.awt.Color.RGBtoHSB(r, g, b, expected)
        val actual = NIColorUtil.rgbToHsb(r, g, b)
        val hue = Math.round(expected(0) * 15) + 1
        val saturation = Math.round(expected(1) * 15)
        val brightness = Math.round(expected(2) * 15)
        assert(actual.hue() == hue && actual.sat() == saturation && actual.bright() == brightness,
          s"RGB ($r,$g,$b) produced $actual, expected ($hue,$saturation,$brightness)")
      ok
    }
  }
