# createHanningWindow() rejects fractional new window sizes

    Code
      createHanningWindow(c(3.5, 4.5))
    Condition
      Error in `createHanningWindow()`:
      ! 'win_size' must contain two finite whole numbers between 2 and 2147483647.

# createHanningWindow() and phaseCorrelate() name the fix for an image on the GPU

    Code
      createHanningWindow(c(8, 8), target = img)
    Condition
      Error in `createHanningWindow()`:
      ! 'target' is on the GPU. Call $fromGPU() on 'target' first.

---

    Code
      phaseCorrelate(img, cpu)
    Condition
      Error in `phaseCorrelate()`:
      ! 'image1' and 'image2' must be on the CPU. Call $fromGPU() on them first.

# createHanningWindow() names the valid values of target

    Code
      createHanningWindow(c(8, 8), target = "x")
    Condition
      Error in `createHanningWindow()`:
      ! 'target' must be an Image object or "new".

