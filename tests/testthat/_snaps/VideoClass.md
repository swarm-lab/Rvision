# readFrame() and readNext() on a video name the valid values of target

    Code
      readFrame(v, 1, target = "x")
    Condition
      Error in `readFrame.Rcpp_Video()`:
      ! 'target' must be an Image object or "new".

---

    Code
      readNext(v, target = "x")
    Condition
      Error in `readNext.Rcpp_Video()`:
      ! 'target' must be an Image object or "new".

# readFrame(), getProp() and setProp() on a video check their arguments

    Code
      readFrame(v, "a")
    Condition
      Error in `readFrame.Rcpp_Video()`:
      ! 'pos' must be one whole number between 1 and 2147483647.

---

    Code
      readFrame(v, 0)
    Condition
      Error in `readFrame.Rcpp_Video()`:
      ! 'pos' must be one whole number between 1 and 2147483647.

---

    Code
      readFrame(v, 1.5)
    Condition
      Error in `readFrame.Rcpp_Video()`:
      ! 'pos' must be one whole number between 1 and 2147483647.

---

    Code
      getProp(v, 1)
    Condition
      Error in `getProp.Rcpp_Video()`:
      ! 'property' must be one character string that is not NA.

---

    Code
      setProp(v, "POS_FRAMES", "a")
    Condition
      Error in `setProp.Rcpp_Video()`:
      ! 'value' must be one number that is not NA.

# video() names the invalid argument

    Code
      video(1)
    Condition
      Error in `video()`:
      ! 'filename' must be one string that is not NA.

---

    Code
      video("a.mp4", api = 1)
    Condition
      Error in `video()`:
      ! 'api' must be one string that is not NA.

# dim.Rcpp_Video() names the invalid argument

    Code
      dim.Rcpp_Video(1)
    Condition
      Error in `dim.Rcpp_Video()`:
      ! 'x' must be a Video object that was not restored from a file.

# video() and getProp() reject an unknown name

    Code
      video(path, api = "FOO")
    Condition
      Error:
      ! 'api' must be a known API name.

---

    Code
      getProp(v, "FOO")
    Condition
      Error:
      ! 'property' must be a known property name.

