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

