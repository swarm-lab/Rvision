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

# [<- on a VideoStack names the index that is out of range

    Code
      `[<-.VideoStack`(s, 3, v)
    Condition
      Error in `[<-.VideoStack`:
      ! 'i' must not be greater than length(x) + 1.

