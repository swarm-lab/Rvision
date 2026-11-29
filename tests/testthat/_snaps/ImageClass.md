# readMulti() reports a file that is not an image

    Code
      readMulti(file)
    Condition
      Error in `readMulti()`:
      ! Could not read 'x' as a multi-page image. Check that the file is a valid multi-page image such as a TIFF.

# writeMulti() rejects images on the GPU

    Code
      writeMulti(file, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'img_list' contains an image on the GPU. Call $fromGPU() on each image before writing.

# readHIS() reports a file that does not exist

    Code
      readHIS(file)
    Condition
      Error in `readHIS()`:
      ! 'x' must be the path to an existing file.

