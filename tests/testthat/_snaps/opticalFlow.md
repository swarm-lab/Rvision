# farneback() names the valid values of target

    Code
      farneback(img, img, target = "x")
    Condition
      Error in `farneback()`:
      ! 'target' must be an Image object or "new".

# plotOF() rejects an image on the GPU

    Code
      plotOF(of)
    Condition
      Error in `plotOF()`:
      ! 'of' must not be on the GPU.

