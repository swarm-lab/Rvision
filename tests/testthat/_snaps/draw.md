# drawRectangle warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawRotatedRectangle warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawCircle warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawEllipse warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawLine warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawArrow warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawPolyline warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# fillPoly warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# fillConvexPoly warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# setTo warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# drawText warns for lost colors, the default included

    Code
      draw(img, color = "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

# fillPoly() rejects a color with more than 4 values

    Code
      fillPoly(img, poly, color = c("red", "blue"))
    Condition
      Error:
      ! A color vector cannot have more than 4 numerical values.

# inpaint() names the valid values of target

    Code
      inpaint(img, mask, target = "x")
    Condition
      Error in `inpaint()`:
      ! 'target' must be an Image object, "self" or "new".

# getTextSize() stops on input that it cannot measure

    Code
      getTextSize(NA_character_)
    Condition
      Error in `getTextSize()`:
      ! 'text' must be a single character string.
    Code
      getTextSize(c("a", "b"))
    Condition
      Error in `getTextSize()`:
      ! 'text' must be a single character string.
    Code
      getTextSize("a", font_face = "arial")
    Condition
      Error in `getTextSize()`:
      ! 'font_face' must be one of: simplex, plain, duplex, complex, triplex, complex_small, script_simplex, script_complex
    Code
      getTextSize("a", font_face = c("plain", "simplex"))
    Condition
      Error in `getTextSize()`:
      ! 'font_face' must be one of: simplex, plain, duplex, complex, triplex, complex_small, script_simplex, script_complex
    Code
      getTextSize("a", font_scale = 0)
    Condition
      Error in `getTextSize()`:
      ! 'font_scale' must be a positive number.
    Code
      getTextSize("a", font_scale = NA_real_)
    Condition
      Error in `getTextSize()`:
      ! 'font_scale' must be a positive number.
    Code
      getTextSize("a", font_scale = Inf)
    Condition
      Error in `getTextSize()`:
      ! 'font_scale' must be a positive number.
    Code
      getTextSize("a", font_scale = c(1, 2))
    Condition
      Error in `getTextSize()`:
      ! 'font_scale' must be a positive number.
    Code
      getTextSize("a", font_scale = TRUE)
    Condition
      Error in `getTextSize()`:
      ! 'font_scale' must be a positive number.
    Code
      getTextSize("a", italic = NA)
    Condition
      Error in `getTextSize()`:
      ! 'italic' must be TRUE or FALSE.
    Code
      getTextSize("a", thickness = 0)
    Condition
      Error in `getTextSize()`:
      ! 'thickness' must be a positive whole number.
    Code
      getTextSize("a", thickness = 1.9)
    Condition
      Error in `getTextSize()`:
      ! 'thickness' must be a positive whole number.

