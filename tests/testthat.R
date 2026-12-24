# This file is part of the standard setup for testthat.
# It is recommended that you do not modify it.
#
# Where should you do additional test configuration?
# Learn more about the roles of various files in:
# * https://r-pkgs.org/testing-design.html#sec-tests-files-overview
# * https://testthat.r-lib.org/articles/special-files.html

library(testthat)
# Set before Rvision loads OpenCV. Else OpenCV leaves a kernel cache in the
# temp directory, and R CMD check reports it.
Sys.setenv(OPENCV_OPENCL_CACHE_ENABLE = "0")
library(Rvision)

test_check("Rvision")
