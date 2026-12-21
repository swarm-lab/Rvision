# [[<- on a VideoStack names the index that is out of range

    Code
      `[[<-.VideoStack`(s, 3, v)
    Condition
      Error in `[[<-.VideoStack`:
      ! 'i' must not be greater than length(x) + 1.

# readFrame() and readNext() on a VideoStack name the valid values of target

    Code
      readFrame(s, 1, target = "x")
    Condition
      Error in `readFrame.VideoStack()`:
      ! 'target' must be an Image object or "new".

---

    Code
      readNext(s, target = "x")
    Condition
      Error in `readNext.VideoStack()`:
      ! 'target' must be an Image object or "new".

# readFrame() on a VideoStack checks pos

    Code
      readFrame(s, "a")
    Condition
      Error in `readFrame.VideoStack()`:
      ! 'pos' must be one whole number between 1 and 2147483647.

---

    Code
      readFrame(s, 0)
    Condition
      Error in `readFrame.VideoStack()`:
      ! 'pos' must be one whole number between 1 and 2147483647.

# [<- on a VideoStack names the index that is out of range

    Code
      `[<-.VideoStack`(s, 3, v)
    Condition
      Error in `[<-.VideoStack`:
      ! 'i' must not be greater than length(x) + 1.

# videoStack() and the assignment methods name videos of different dimensions

    Code
      videoStack(path, tmp)
    Condition
      Error in `videoStack()`:
      ! All videos should have the same dimensions.

---

    Code
      `[[<-.VideoStack`(s, 2, v)
    Condition
      Error in `[[<-.VideoStack`:
      ! All videos should have the same dimensions.

---

    Code
      `[<-.VideoStack`(s, 2, v)
    Condition
      Error in `[<-.VideoStack`:
      ! All videos should have the same dimensions.

# videoStack() and the assignment methods name videos of different widths

    Code
      videoStack(wide, narrow)
    Condition
      Error in `videoStack()`:
      ! All videos should have the same dimensions.

---

    Code
      `[[<-.VideoStack`(s, 2, v)
    Condition
      Error in `[[<-.VideoStack`:
      ! All videos should have the same dimensions.

---

    Code
      `[<-.VideoStack`(s, 2, v)
    Condition
      Error in `[<-.VideoStack`:
      ! All videos should have the same dimensions.

