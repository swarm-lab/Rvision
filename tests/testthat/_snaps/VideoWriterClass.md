# writeFrame() names the Image object it needs

    Code
      writeFrame(w, "x")
    Condition
      Error in `writeFrame()`:
      ! 'frame' must be an Image object.

# getProp() and setProp() on a video writer check their arguments

    Code
      getProp(w, 1)
    Condition
      Error in `getProp.Rcpp_VideoWriter()`:
      ! 'property' must be one character string that is not NA.

---

    Code
      setProp(w, "IS_COLOR", "a")
    Condition
      Error in `setProp.Rcpp_VideoWriter()`:
      ! 'value' must be one number that is not NA.

# a restored video writer does not reach C++

    Code
      dim(w2)
    Condition
      Error in `dim.Rcpp_VideoWriter()`:
      ! 'x' must be a VideoWriter object that was not restored from a file.

# dim.Rcpp_VideoWriter() names the invalid argument

    Code
      dim.Rcpp_VideoWriter(1)
    Condition
      Error in `dim.Rcpp_VideoWriter()`:
      ! 'x' must be a VideoWriter object that was not restored from a file.

# videoWriter() names the invalid argument

    Code
      videoWriter(1, "avc1", 10, 10, 10)
    Condition
      Error in `videoWriter()`:
      ! 'outputFile' must be one string that is not NA.

---

    Code
      videoWriter("a.mp4", "ab", 10, 10, 10)
    Condition
      Error in `videoWriter()`:
      ! 'fourcc' must be a string of 4 ASCII characters or one whole number.

---

    Code
      videoWriter("a.mp4", "avc1", "a", 10, 10)
    Condition
      Error in `videoWriter()`:
      ! 'fps' must be one finite number above 0, or 0 when 'api' is "IMAGES".

---

    Code
      videoWriter("a.mp4", "avc1", 10, "a", 10)
    Condition
      Error in `videoWriter()`:
      ! 'height' must be one whole number, at least 1.

---

    Code
      videoWriter("a.mp4", "avc1", 10, 10, "a")
    Condition
      Error in `videoWriter()`:
      ! 'width' must be one whole number, at least 1.

---

    Code
      videoWriter("a.mp4", "avc1", 10, 10, 10, isColor = "a")
    Condition
      Error in `videoWriter()`:
      ! 'isColor' must be TRUE or FALSE.

---

    Code
      videoWriter("a.mp4", "avc1", 10, 10, 10, api = 1)
    Condition
      Error in `videoWriter()`:
      ! 'api' must be one string that is not NA.

# fourcc(), invertFourcc() and videoWriter() reject bad codes

    Code
      fourcc("é264")
    Condition
      Error in `fourcc()`:
      ! 'x' must be a string of 4 ASCII characters.

---

    Code
      videoWriter("a.mp4", "é264", 10, 10, 10)
    Condition
      Error in `videoWriter()`:
      ! 'fourcc' must be a string of 4 ASCII characters or one whole number.

---

    Code
      invertFourcc(c(1, 2))
    Condition
      Error in `invertFourcc()`:
      ! 'x' must be one whole number.

# videoWriter() accepts fps = 0 only for an image sequence

    Code
      videoWriter("a.mp4", "avc1", 0, 10, 10)
    Condition
      Error in `videoWriter()`:
      ! 'fps' must be one finite number above 0, or 0 when 'api' is "IMAGES".

