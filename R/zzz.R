#' @useDynLib Rvision, .registration = TRUE
#' @import Rcpp
#' @import methods
#' @import pbapply
#' @import ROpenCVLite
#' @importFrom graphics arrows par plot rasterImage points symbols
#' @importFrom stats median.default
#' @importFrom grDevices col2rgb

# Intent: TRUE if x is exactly one string that is not NA. It never stops.
isString <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x)
}

# Intent: TRUE only if x is exactly one finite, whole number that fits in an R
# integer. It never stops. It is FALSE for TRUE, strings, NA and integer64. The
# caller checks the range.
isWhole <- function(x) {
  # C++ reads the bits of an integer64 as a double
  !inherits(x, "integer64") &&
    is.numeric(x) &&
    length(x) == 1 &&
    is.finite(x) &&
    x == round(x) &&
    abs(x) <= .Machine$integer.max
}

# OpenCV treats a very small input as a scalar, and sizes the result from the
# other one
largerImage <- function(e1, e2) {
  if (prod(dim(e2)) > prod(dim(e1))) e2 else e1
}


# Depth that can store every value of both depths, or NULL if neither can.
commonDepth <- function(d1, d2) {
  holds <- list(
    "8U" = "8U",
    "8S" = "8S",
    "16U" = c("8U", "16U"),
    "16S" = c("8U", "8S", "16S"),
    "32S" = c("8U", "8S", "16U", "16S", "32S"),
    "32F" = c("8U", "8S", "16U", "16S", "32F"),
    "64F" = c("8U", "8S", "16U", "16S", "32S", "32F", "64F")
  )

  if (d2 %in% holds[[d1]]) {
    d1
  } else if (d1 %in% holds[[d2]]) {
    d2
  }
}


# Copy a 1-channel image to 'n' channels.
expandChannels <- function(x, n) {
  if (nchan(x) == n) x else mergeChannels(rep(list(x), n))
}


# Channel count of the result for 2 images, or stop.
pairChannels <- function(e1, e2, call) {
  n <- max(nchan(e1), nchan(e2))
  if (
    nrow(e1) != nrow(e2) ||
      ncol(e1) != ncol(e2) ||
      !all(c(nchan(e1), nchan(e2)) %in% c(1, n))
  ) {
    msg <- paste(
      "'e1' and 'e2' must have the same rows and columns,",
      "and the same number of channels unless one has 1 channel."
    )
    stop(simpleError(msg, call))
  }
  n
}


# Compare 2 images of any depths. The result is 8U.
comparePair <- function(e1, e2, comparison, target) {
  call <- sys.call(-1)
  n <- pairChannels(e1, e2, call)

  if (isImage(target)) {
    checkTarget(target, nrow(e1), ncol(e1), n, "8U", call)
    out <- target
  } else if (identical(target, "self")) {
    if (nchan(e1) != n) {
      msg <- "'target' must not be \"self\" when 'e1' has fewer channels than 'e2'."
      stop(simpleError(msg, call))
    }
    out <- e1
  } else if (identical(target, "new")) {
    out <- zeros(nrow(e1), ncol(e1), n, "8U")
    if (onGPU(e1)) {
      toGPU(out)
    }
  } else {
    msg <- "'target' must be an Image object, \"self\" or \"new\"."
    stop(simpleError(msg, call))
  }

  if (bitdepth(e1) != bitdepth(e2)) {
    depth <- commonDepth(bitdepth(e1), bitdepth(e2))
    if (is.null(depth)) {
      depth <- "64F"
    }
    if (bitdepth(e1) != depth) {
      e1 <- changeBitDepth(e1, depth)
    }
    if (bitdepth(e2) != depth) {
      e2 <- changeBitDepth(e2, depth)
    }
  }

  `_compare`(expandChannels(e1, n), expandChannels(e2, n), comparison, out)
  if (identical(target, "new")) out else invisible()
}


# Apply the C++ function 'f' to 2 images. Errors show the caller's call.
pairOp <- function(f, e1, e2, target) {
  call <- sys.call(-1)
  fail <- function(msg) stop(simpleError(msg, call))

  n <- pairChannels(e1, e2, call)

  if (isImage(target)) {
    checkTarget(target, nrow(e1), ncol(e1), n, bitdepth(target), call)
    out <- target
  } else if (identical(target, "self")) {
    if (nchan(e1) != n) {
      fail(
        "'target' must not be \"self\" when 'e1' has fewer channels than 'e2'."
      )
    }
    out <- e1
  } else if (identical(target, "new")) {
    depth <- commonDepth(bitdepth(e1), bitdepth(e2))
    if (is.null(depth)) {
      fail(sprintf(
        paste(
          "'target' must be supplied, because neither bit depth (%s, %s) can",
          "store all values of the other. You can also convert an input with",
          "changeBitDepth()."
        ),
        bitdepth(e1),
        bitdepth(e2)
      ))
    }
    out <- zeros(nrow(e1), ncol(e1), n, depth)
    if (onGPU(e1)) {
      toGPU(out)
    }
  } else {
    fail("'target' must be an Image object, \"self\" or \"new\".")
  }

  f(expandChannels(e1, n), expandChannels(e2, n), out)
  if (identical(target, "new")) out else invisible()
}


# cv::absdiff() has no output depth, so convert to a depth that holds the inputs
# and 'out'.
absdiffPair <- function(e1, e2, out) {
  depth <- commonDepth(bitdepth(e1), bitdepth(e2))
  if (!is.null(depth)) {
    depth <- commonDepth(depth, bitdepth(out))
  }
  if (is.null(depth)) {
    depth <- "64F"
  }

  if (bitdepth(e1) != depth) {
    e1 <- changeBitDepth(e1, depth)
  }
  if (bitdepth(e2) != depth) {
    e2 <- changeBitDepth(e2, depth)
  }

  if (bitdepth(out) == depth) {
    `_absdiff`(e1, e2, out)
  } else {
    tmp <- zeros(nrow(out), ncol(out), nchan(out), depth)
    if (onGPU(out)) {
      toGPU(tmp)
    }
    `_absdiff`(e1, e2, tmp)
    changeBitDepth(tmp, bitdepth(out), target = out)
  }
}


# Apply the C++ function 'f' to an image and a number. 'arg' names the number.
numberOp <- function(
  f,
  image,
  value,
  arg,
  target,
  depth = bitdepth(target)
) {
  call <- sys.call(-1)
  n <- nchan(image)

  if (!length(value) %in% c(1, n) || anyNA(value)) {
    msg <- sprintf(
      "'%s' must have length %s, without NA or NaN.",
      arg,
      paste(unique(c(1, n)), collapse = " or ")
    )
    stop(simpleError(msg, call))
  }

  if (isImage(target)) {
    checkTarget(target, nrow(image), ncol(image), n, depth, call)
    out <- target
  } else if (identical(target, "self")) {
    out <- image
  } else if (identical(target, "new")) {
    out <- cloneImage(image)
  } else {
    stop(simpleError(
      "'target' must be an Image object, \"self\" or \"new\".",
      call
    ))
  }

  f(image, rep(value, length.out = n), out)
  if (identical(target, "new")) out else invisible()
}


# Intent: return an image read from a file, or stop, naming 'arg', if Rvision
# does not handle its depth. It relies on _depth() stopping for that depth.
checkFileDepth <- function(image, arg) {
  force(image) # a load error must not reach the handler
  tryCatch(`_depth`(image), error = function(e) {
    stop(
      "'",
      arg,
      "' must be a file with depth 8U, 8S, 16U, 16S, 32S, 32F or 64F.",
      call. = FALSE
    )
  })
  image
}


# Intent: stop if the Image 'target' does not have exactly this number of rows,
# columns and channels, and this bit depth. The error names the function that
# called the check. The caller makes sure that 'target' is an Image.
checkTarget <- function(
  target,
  nrow,
  ncol,
  nchan,
  bitdepth,
  call = sys.call(-1)
) {
  if (
    !identical(as.double(dim(target)), as.double(c(nrow, ncol, nchan))) ||
      bitdepth(target) != bitdepth
  ) {
    message <- paste0(
      "'target' must be an Image object with ",
      nrow,
      " rows, ",
      ncol,
      " columns, ",
      nchan,
      " channel(s) and bit depth ",
      bitdepth,
      "."
    )
    # report the function that called the check
    stop(simpleError(message, call = call))
  }
}

# Intent: stop if an image of this size needs more bytes than the memory limit
# of R, and never allow more than 2^53. It allocates nothing. OpenCV does not
# check the byte count, which can wrap around and crash R.
checkImageSize <- function(nrow, ncol, nchan, bitdepth, args) {
  bytes <- as.double(nrow) *
    ncol *
    nchan *
    as.integer(sub("\\D+$", "", bitdepth)) /
    8

  if (bytes > min(mem.maxVSize() * 2^20, 2^53)) {
    msg <- paste(
      args,
      "set an image size above the memory limit, see mem.maxVSize()."
    )
    stop(simpleError(msg, sys.call(-1)))
  }
}

### Load package module ###
Rcpp::loadModule("class_Image", TRUE)
Rcpp::loadModule("class_Capture", TRUE)
Rcpp::loadModule("class_VideoWriter", TRUE)
Rcpp::loadModule("methods_Arithmetic", TRUE)
Rcpp::loadModule("methods_Statistics", TRUE)
Rcpp::loadModule("methods_Comparisons", TRUE)
Rcpp::loadModule("methods_Logical", TRUE)
Rcpp::loadModule("methods_OpticalFlow", TRUE)
Rcpp::loadModule("methods_Blob", TRUE)
Rcpp::loadModule("methods_Morphology", TRUE)
Rcpp::loadModule("methods_Filters", TRUE)
Rcpp::loadModule("methods_Display", TRUE)
Rcpp::loadModule("methods_Draw", TRUE)
Rcpp::loadModule("methods_Geometry", TRUE)
Rcpp::loadModule("methods_Shape", TRUE)
Rcpp::loadModule("methods_Transform", TRUE)
Rcpp::loadModule("methods_Feature", TRUE)
Rcpp::loadModule("methods_Autothresh", TRUE)
Rcpp::loadModule("methods_Ximgproc", TRUE)
Rcpp::loadModule("methods_Calib3d", TRUE)
Rcpp::loadModule("methods_Motion", TRUE)


### Define generic arithmetic methods ###
methods::evalqOnLoad({
  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      pairOp(`_plus`, e1, e2, target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_plus`, e1, e2, target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      numberOp(`_plusScalar`, e1, e2, "e2", target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(`_plusScalar`, e1, e2, "e2", target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      numberOp(`_plusScalar`, e2, e1, "e1", target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(`_plusScalar`, e2, e1, "e1", target)
    }
  )

  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_plus`, e1, e2, "new")
    }
  )

  setMethod(
    "add",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(`_plusScalar`, e1, e2, "e2", "new")
    }
  )

  setMethod(
    "add",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(`_plusScalar`, e2, e1, "e1", "new")
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      pairOp(`_minus`, e1, e2, target)
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_minus`, e1, e2, target)
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        target
      )
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        target
      )
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        target
      )
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        target
      )
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_minus`, e1, e2, "new")
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        "new"
      )
    }
  )

  setMethod(
    "subtract",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        function(x, value, out) {
          `_minusScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        "new"
      )
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      pairOp(`_multiply`, e1, e2, target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_multiply`, e1, e2, target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      numberOp(`_multiplyScalar`, e1, e2, "e2", target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(`_multiplyScalar`, e1, e2, "e2", target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      numberOp(`_multiplyScalar`, e2, e1, "e1", target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(`_multiplyScalar`, e2, e1, "e1", target)
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_multiply`, e1, e2, "new")
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(`_multiplyScalar`, e1, e2, "e2", "new")
    }
  )

  setMethod(
    "multiply",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(`_multiplyScalar`, e2, e1, "e1", "new")
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      pairOp(`_divide`, e1, e2, target)
    }
  )

  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_divide`, e1, e2, target)
    }
  )

  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        target
      )
    }
  )

  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        target
      )
    }
  )

  setMethod(
    "divide",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        target
      )
    }
  )

  setMethod(
    "divide",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        target
      )
    }
  )

  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(`_divide`, e1, e2, "new")
    }
  )

  setMethod(
    "divide",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, TRUE, out)
        },
        e1,
        e2,
        "e2",
        "new"
      )
    }
  )

  setMethod(
    "divide",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        function(x, value, out) {
          `_divideScalar`(x, value, FALSE, out)
        },
        e2,
        e1,
        "e1",
        "new"
      )
    }
  )
})

methods::evalqOnLoad({
  #' @aliases Arith,Rcpp_Image,Rcpp_Image-method
  #' @aliases Arith,Rcpp_Image,numeric-method
  #' @aliases Arith,numeric,Rcpp_Image-method

  setMethod(
    "+",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      add(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "+",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      add(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "+",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      add(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "-",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      subtract(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "-",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      subtract(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "-",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      subtract(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "*",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      multiply(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "*",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      multiply(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "*",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      multiply(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "/",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      divide(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "/",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      divide(e1, e2, "new")
    },
    where = .GlobalEnv
  )

  setMethod(
    "/",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      divide(e1, e2, "new")
    },
    where = .GlobalEnv
  )
})

methods::evalqOnLoad({
  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      pairOp(absdiffPair, e1, e2, target)
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(absdiffPair, e1, e2, target)
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      numberOp(
        `_absdiffScalar`,
        e1,
        e2,
        "e2",
        target,
        bitdepth(e1)
      )
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        `_absdiffScalar`,
        e1,
        e2,
        "e2",
        target,
        bitdepth(e1)
      )
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      numberOp(
        `_absdiffScalar`,
        e2,
        e1,
        "e1",
        target,
        bitdepth(e2)
      )
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        `_absdiffScalar`,
        e2,
        e1,
        "e1",
        target,
        bitdepth(e2)
      )
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      pairOp(absdiffPair, e1, e2, "new")
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      numberOp(
        `_absdiffScalar`,
        e1,
        e2,
        "e2",
        "new",
        bitdepth(e1)
      )
    }
  )

  setMethod(
    "absdiff",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      numberOp(
        `_absdiffScalar`,
        e2,
        e1,
        "e1",
        "new",
        bitdepth(e2)
      )
    }
  )
})


### Define generic math methods ###
#' @title Exponential Generic for Image objects
#'
#' @description Overloaded \code{\link[base]{exp}} to handle \code{\link{Image}}
#'  objects.
#'
#' @param x A 32- or 64-bit (32F or 64F) \code{\link{Image}} object.
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{x} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. \code{target} must have the same dimensions,
#'    number of channels and bit depth as \code{x}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{x} in place. If \code{target} is an \code{\link{Image}} object, the
#'  function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{log}}, \code{\link{pow}}, \code{\link{sqrt}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' changeBitDepth(balloon, "32F", 1 / 255, "self")
#' exp(balloon)
#'
#' @name exp
#'
#' @export
setGeneric(
  "exp",
  function(x, target = "new") standardGeneric("exp"),
  useAsDefault = function(x, target) base::exp(x),
  group = "Math"
)

methods::evalqOnLoad({
  #' @name exp
  #' @rdname exp
  setMethod("exp", "Rcpp_Image", function(x, target = "new") {
    if (!isImage(x)) {
      stop("x must be an Image object.")
    }

    if (bitdepth(x) != "32F" & bitdepth(x) != "64F") {
      stop("x must be a 32F or 64F image object.")
    }

    if (isImage(target)) {
      checkTarget(target, nrow(x), ncol(x), nchan(x), bitdepth(x))

      `_exp`(x, target)
    } else if (target == "self") {
      `_exp`(x, x)
    } else if (target == "new") {
      out <- cloneImage(x)
      `_exp`(x, out)
      out
    } else {
      stop("'target' must be an Image object, \"self\" or \"new\".")
    }
  })

  setMethod("exp", "array", function(x) {
    base::exp(x)
  })
})


#' @title Logarithm Generic for Image objects
#'
#' @description Overloaded \code{\link[base]{log}} to handle \code{\link{Image}}
#'  objects.
#'
#' @param x A 32- or 64-bit (32F or 64F) \code{\link{Image}} object.
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{x} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. \code{target} must have the same dimensions,
#'    number of channels and bit depth as \code{x}, or an error is thrown.}
#'  }
#'
#' @param ... If \code{x} is not an \code{\link{Image}} object, passed to
#'  \code{\link[base]{log}}, where a second argument is the base. An
#'  \code{\link{Image}} object accepts no further argument.
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{x} in place. If \code{target} is an \code{\link{Image}} object, the
#'  function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{exp}}, \code{\link{pow}}, \code{\link{sqrt}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' changeBitDepth(balloon, "32F", 1 , "self")
#' log(balloon)
#'
#' @name log
#'
#' @export
setGeneric(
  "log",
  function(x, target = "new", ...) standardGeneric("log"),
  # a positional second argument is the base, and arrives here as 'target'
  useAsDefault = function(x, target, ...) {
    if (missing(target)) base::log(x, ...) else base::log(x, target, ...)
  },
  group = "Math"
)

methods::evalqOnLoad({
  #' @name log
  #' @rdname log
  setMethod("log", "Rcpp_Image", function(x, target = "new", ...) {
    if (...length() > 0) {
      stop("'log()' on an Image object accepts only 'x' and 'target'.")
    }

    if (!isImage(x)) {
      stop("x must be an Image object.")
    }

    if (bitdepth(x) != "32F" & bitdepth(x) != "64F") {
      stop("x must be a 32F or 64F image object.")
    }

    if (isImage(target)) {
      checkTarget(target, nrow(x), ncol(x), nchan(x), bitdepth(x))

      `_log`(x, target)
    } else if (target == "self") {
      `_log`(x, x)
    } else if (target == "new") {
      out <- cloneImage(x)
      `_log`(x, out)
      out
    } else {
      stop("'target' must be an Image object, \"self\" or \"new\".")
    }
  })

  logOther <- function(x, target, ..., base) {
    # the generic fills in "new" when no second argument is given
    if (!missing(target) && !identical(target, "new")) {
      base::log(x, target, ...)
    } else if (missing(base)) {
      base::log(x, ...)
    } else {
      base::log(x, base, ...)
    }
  }
  setMethod("log", "array", logOther)
  # for a 'ts', which else reaches a method that drops the base
  setMethod("log", "structure", logOther)
})


#' @title Square Root Generic for Image objects
#'
#' @description Overloaded \code{\link[base]{sqrt}} to handle \code{\link{Image}}
#'  objects.
#'
#' @param x A 32- or 64-bit (32F or 64F) \code{\link{Image}} object.
#'
#' @param target The location where the results should be stored. It can take 3
#'  values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{"self":}{the results are stored back into \code{x} (faster but
#'    destructive).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. \code{target} must have the same dimensions,
#'    number of channels and bit depth as \code{x}, or an error is thrown.}
#'  }
#'
#' @return If \code{target="new"}, the function returns an \code{\link{Image}}
#'  object. If \code{target="self"}, the function returns nothing and modifies
#'  \code{x} in place. If \code{target} is an \code{\link{Image}} object, the
#'  function returns nothing and modifies that \code{\link{Image}} object in
#'  place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{exp}}, \code{\link{log}}, \code{\link{pow}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' changeBitDepth(balloon, "32F", 1 , "self")
#' sqrt(balloon)
#'
#' @name sqrt
#'
#' @export
setGeneric(
  "sqrt",
  function(x, target = "new") standardGeneric("sqrt"),
  useAsDefault = function(x, target) base::sqrt(x),
  group = "Math"
)

methods::evalqOnLoad({
  #' @name sqrt
  #' @rdname sqrt
  setMethod("sqrt", "Rcpp_Image", function(x, target = "new") {
    if (!isImage(x)) {
      stop("x must be an Image object.")
    }

    if (bitdepth(x) != "32F" & bitdepth(x) != "64F") {
      stop("x must be a 32F or 64F image object.")
    }

    if (isImage(target)) {
      checkTarget(target, nrow(x), ncol(x), nchan(x), bitdepth(x))

      `_sqrt`(x, target)
    } else if (target == "self") {
      `_sqrt`(x, x)
    } else if (target == "new") {
      out <- cloneImage(x)
      `_sqrt`(x, out)
      out
    } else {
      stop("'target' must be an Image object, \"self\" or \"new\".")
    }
  })

  setMethod("sqrt", "array", function(x) {
    base::sqrt(x)
  })
})


### Define generic statistics methods ###
#' @title Sum Generic for Image objects
#'
#' @description Overloaded \code{\link[base]{sum}} to handle \code{\link{Image}}
#'  objects and lists of \code{\link{Image}} objects.
#'
#' @param x An \code{\link{Image}} object or a list of \code{\link{Image}}
#'  objects.
#'
#' @param target The location where the results should be stored when passing a
#'  list of images to the function. It can take 2 values:
#'  \describe{
#'   \item{"new":}{a new \code{\link{Image}} object is created and the results
#'    are stored inside (the default).}
#'   \item{An \code{\link{Image}} object:}{the results are stored in another
#'    existing \code{\link{Image}} object. This is fast but will replace the
#'    content of \code{target}. It must have the rows, columns and
#'    channels of the images in the list. Its bit depth sets that of the
#'    result.}
#'  }
#'
#' @param ... Further arguments passed to summary methods. Unused if \code{x} is
#'  an image or a list of images.
#'
#' @return If \code{x} is an \code{\link{Image}} object, the function returns a
#'  numeric value (for single-channel images) or a vector of numeric values (for
#'  multi-channel images).
#'
#'  If \code{x} is a list of \code{\link{Image}} objects and \code{target="new"},
#'  the function returns an \code{\link{Image}} object. If \code{target} is an
#'  \code{\link{Image}} object, the function returns nothing and modifies that
#'  \code{\link{Image}} object in place.
#'
#' @author Simon Garnier, \email{garnier@@njit.edu}
#'
#' @seealso \code{\link{Image}}
#'
#' @examples
#' balloon <- image(system.file("sample_img/balloon1.png", package = "Rvision"))
#' sum(balloon)
#'
#' balloon_vid <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
#' img_list <- lapply(1:10, function(x) readNext(balloon_vid))
#' sum(img_list)
#'
#' @name sum
#'
#' @export
setGeneric(
  "sum",
  function(x, ..., target = "new") standardGeneric("sum"),
  useAsDefault = function(x, ..., target) base::sum(x, ...),
  group = "Summary"
)

methods::evalqOnLoad({
  #' @name sum
  #' @rdname sum
  setMethod("sum", "list", function(x, ..., target = "new") {
    test <- sapply(x, function(x) class(x) == "Rcpp_Image")
    if (all(test)) {
      for (img in x) {
        checkRestored(img, "x")
      }
      if (inherits(target, "Rcpp_Image")) {
        checkRestored(target, "target")
      }

      if (isImage(target)) {
        depth <- bitdepth(target)
        checkTarget(
          target,
          nrow(x[[1]]),
          ncol(x[[1]]),
          nchan(x[[1]]),
          depth
        )

        # not summed in 'target', which holds old values and can be one of 'x'
        out <- zeros(nrow(target), ncol(target), nchan(target), depth)
        lapply(x, `_plus`, image2 = out, target = out)
        gpu <- onGPU(target)
        cloneImage(out, target)
        if (gpu) {
          toGPU(target)
        }
      } else if (target == "new") {
        out <- zeros(
          nrow(x[[1]]),
          ncol(x[[1]]),
          nchan(x[[1]]),
          "32F"
        )
        lapply(x, `_plus`, image2 = out, target = out)
        out
      } else {
        stop("'target' must be an Image object or \"new\".")
      }
    } else {
      base::sum(x, ...)
    }
  })

  # To fix: sum(a, b) with 2 images returns the pixel sums of 'a' only, and
  # ignores 'b' and 'target' without a message.
  setMethod("sum", "Rcpp_Image", function(x, ...) {
    checkRestored(x, "x")
    sum <- `_sumPx`(x)
    names(sum) <- switch(
      nchan(x),
      "I",
      c("I1", "I2"),
      c("B", "G", "R"),
      c("B", "G", "R", "A"),
      NULL
    )
    sum
  })
})

methods::evalqOnLoad({
  # To fix: in the other operators with a number, an empty value or NA turns the
  # image black without a message, and rep() recycles or drops values. Use
  # numberOp() there too.
  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      big <- largerImage(e1, e2)
      checkTarget(target, nrow(big), ncol(big), nchan(big), bitdepth(e1))
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      `_bitMin`(e1, e2, target)
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      if (target == "self") {
        `_bitMin`(e1, e2, e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_bitMin`(e1, e2, out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      checkTarget(target, nrow(e1), ncol(e1), nchan(e1), bitdepth(e1))
      `_bitMinScalar`(e1, rep(e2, length.out = nchan(e1)), target)
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      if (target == "self") {
        `_bitMinScalar`(e1, rep(e2, length.out = nchan(e1)), e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_bitMinScalar`(e1, rep(e2, length.out = nchan(e1)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      checkTarget(target, nrow(e2), ncol(e2), nchan(e2), bitdepth(e2))
      `_bitMinScalar`(e2, rep(e1, length.out = nchan(e2)), target)
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      if (target == "self") {
        `_bitMinScalar`(e2, rep(e1, length.out = nchan(e2)), e2)
      } else if (target == "new") {
        out <- cloneImage(e2)
        `_bitMinScalar`(e2, rep(e1, length.out = nchan(e2)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      out <- cloneImage(e1)
      `_bitMin`(e1, e2, out)
      out
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      out <- cloneImage(e1)
      `_bitMinScalar`(e1, rep(e2, length.out = nchan(e1)), out)
      out
    }
  )

  setMethod(
    "bitMin",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      out <- cloneImage(e2)
      `_bitMinScalar`(e2, rep(e1, length.out = nchan(e2)), out)
      out
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      big <- largerImage(e1, e2)
      checkTarget(target, nrow(big), ncol(big), nchan(big), bitdepth(e1))
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      `_bitMax`(e1, e2, target)
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      if (target == "self") {
        `_bitMax`(e1, e2, e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_bitMax`(e1, e2, out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      checkTarget(target, nrow(e1), ncol(e1), nchan(e1), bitdepth(e1))
      `_bitMaxScalar`(e1, rep(e2, length.out = nchan(e1)), target)
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      if (target == "self") {
        `_bitMaxScalar`(e1, rep(e2, length.out = nchan(e1)), e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_bitMaxScalar`(e1, rep(e2, length.out = nchan(e1)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      checkTarget(target, nrow(e2), ncol(e2), nchan(e2), bitdepth(e2))
      `_bitMaxScalar`(e2, rep(e1, length.out = nchan(e2)), target)
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      if (target == "self") {
        `_bitMaxScalar`(e2, rep(e1, length.out = nchan(e2)), e2)
      } else if (target == "new") {
        out <- cloneImage(e2)
        `_bitMaxScalar`(e2, rep(e1, length.out = nchan(e2)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (any(dim(e1) != dim(e2)) | bitdepth(e1) != bitdepth(e2)) {
        stop(
          "'e1' and 'e2' must be Image objects with same dimensions, number of channels, and bit depth."
        )
      }

      out <- cloneImage(e1)
      `_bitMax`(e1, e2, out)
      out
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      out <- cloneImage(e1)
      `_bitMaxScalar`(e1, rep(e2, length.out = nchan(e1)), out)
      out
    }
  )

  setMethod(
    "bitMax",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      out <- cloneImage(e2)
      `_bitMaxScalar`(e2, rep(e1, length.out = nchan(e2)), out)
      out
    }
  )
})


### Define generic comparison methods ###
comparison <- function(str) {
  switch(
    str,
    "==" = 0L,
    ">" = 1L,
    ">=" = 2L,
    "<" = 3L,
    "<=" = 4L,
    "!=" = 5L,
    stop("Invalid comparison.")
  )
}

methods::evalqOnLoad({
  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      comparePair(e1, e2, comparison(comparison), target)
    }
  )

  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      comparePair(e1, e2, comparison(comparison), target)
    }
  )

  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      comparePair(e1, e2, comparison(comparison), "new")
    }
  )

  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      code <- comparison(comparison)
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e1,
        e2,
        "e2",
        target,
        "8U"
      )
    }
  )

  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      code <- comparison(comparison)
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e1,
        e2,
        "e2",
        target,
        "8U"
      )
    }
  )

  setMethod(
    "compare",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, comparison, target) {
      checkRestored(e1, "e1")
      code <- comparison(comparison)
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e1,
        e2,
        "e2",
        "new",
        "8U"
      )
    }
  )

  setMethod(
    "compare",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, comparison, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      # OpenCV takes the image first, so mirror the comparison
      code <- comparison(chartr("<>", "><", comparison))
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e2,
        e1,
        "e1",
        target,
        "8U"
      )
    }
  )

  setMethod(
    "compare",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, comparison, target) {
      checkRestored(e2, "e2")
      # OpenCV takes the image first, so mirror the comparison
      code <- comparison(chartr("<>", "><", comparison))
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e2,
        e1,
        "e1",
        target,
        "8U"
      )
    }
  )

  setMethod(
    "compare",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, comparison, target) {
      checkRestored(e2, "e2")
      # OpenCV takes the image first, so mirror the comparison
      code <- comparison(chartr("<>", "><", comparison))
      numberOp(
        function(x, value, out) `_compareScalar`(x, value, code, out),
        e2,
        e1,
        "e1",
        "new",
        "8U"
      )
    }
  )
})

methods::evalqOnLoad({
  #' @aliases Comparison,Rcpp_Image,Rcpp_Image-method
  #' @aliases Comparison,Rcpp_Image,numeric-method
  #' @aliases Comparison,numeric,Rcpp_Image-method
  setMethod(
    ">",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, ">")
    },
    where = .GlobalEnv
  )

  setMethod(
    ">",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, ">")
    },
    where = .GlobalEnv
  )

  setMethod(
    ">",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, ">")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "<")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, "<")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "<")
    },
    where = .GlobalEnv
  )

  setMethod(
    "==",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "==")
    },
    where = .GlobalEnv
  )

  setMethod(
    "==",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, "==")
    },
    where = .GlobalEnv
  )

  setMethod(
    "==",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "==")
    },
    where = .GlobalEnv
  )

  setMethod(
    "!=",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "!=")
    },
    where = .GlobalEnv
  )

  setMethod(
    "!=",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, "!=")
    },
    where = .GlobalEnv
  )

  setMethod(
    "!=",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "!=")
    },
    where = .GlobalEnv
  )

  setMethod(
    ">=",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, ">=")
    },
    where = .GlobalEnv
  )

  setMethod(
    ">=",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, ">=")
    },
    where = .GlobalEnv
  )

  setMethod(
    ">=",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, ">=")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<=",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "<=")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<=",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      compare(e1, e2, "<=")
    },
    where = .GlobalEnv
  )

  setMethod(
    "<=",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      compare(e1, e2, "<=")
    },
    where = .GlobalEnv
  )
})

### Define generic logical methods ###
methods::evalqOnLoad({
  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      big <- largerImage(e1, e2)
      checkTarget(target, nrow(big), ncol(big), nchan(big), bitdepth(e1))
      `_and`(e1, e2, target)
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (target == "self") {
        `_and`(e1, e2, e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_and`(e1, e2, out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      checkTarget(target, nrow(e1), ncol(e1), nchan(e1), bitdepth(e1))
      `_andScalar`(e1, rep(e2, length.out = nchan(e1)), target)
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      if (target == "self") {
        `_andScalar`(e1, rep(e2, length.out = nchan(e1)), e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_andScalar`(e1, rep(e2, length.out = nchan(e1)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      checkTarget(target, nrow(e2), ncol(e2), nchan(e2), bitdepth(e2))
      `_andScalar`(e2, rep(e1, length.out = nchan(e2)), target)
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      if (target == "self") {
        `_andScalar`(e2, rep(e1, length.out = nchan(e2)), e2)
      } else if (target == "new") {
        out <- cloneImage(e2)
        `_andScalar`(e2, rep(e1, length.out = nchan(e2)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      out <- cloneImage(e1)
      `_and`(e1, e2, out)
      out
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      out <- cloneImage(e1)
      `_andScalar`(e1, rep(e2, length.out = nchan(e1)), out)
      out
    }
  )

  setMethod(
    "bitAnd",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      out <- cloneImage(e2)
      `_andScalar`(e2, rep(e1, length.out = nchan(e2)), out)
      out
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      big <- largerImage(e1, e2)
      checkTarget(target, nrow(big), ncol(big), nchan(big), bitdepth(e1))
      `_or`(e1, e2, target)
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      if (target == "self") {
        `_or`(e1, e2, e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_or`(e1, e2, out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      checkTarget(target, nrow(e1), ncol(e1), nchan(e1), bitdepth(e1))
      `_orScalar`(e1, rep(e2, length.out = nchan(e1)), target)
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "character"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      if (target == "self") {
        `_orScalar`(e1, rep(e2, length.out = nchan(e1)), e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_orScalar`(e1, rep(e2, length.out = nchan(e1)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      checkRestored(target, "target")
      checkTarget(target, nrow(e2), ncol(e2), nchan(e2), bitdepth(e2))
      `_orScalar`(e2, rep(e1, length.out = nchan(e2)), target)
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "character"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      if (target == "self") {
        `_orScalar`(e2, rep(e1, length.out = nchan(e2)), e2)
      } else if (target == "new") {
        out <- cloneImage(e2)
        `_orScalar`(e2, rep(e1, length.out = nchan(e2)), out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      checkRestored(e2, "e2")
      out <- cloneImage(e1)
      `_or`(e1, e2, out)
      out
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "Rcpp_Image", e2 = "numeric", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e1, "e1")
      out <- cloneImage(e1)
      `_orScalar`(e1, rep(e2, length.out = nchan(e1)), out)
      out
    }
  )

  setMethod(
    "bitOr",
    signature(e1 = "numeric", e2 = "Rcpp_Image", target = "missing"),
    function(e1, e2, target) {
      checkRestored(e2, "e2")
      out <- cloneImage(e2)
      `_orScalar`(e2, rep(e1, length.out = nchan(e2)), out)
      out
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "bitNot",
    signature(e1 = "Rcpp_Image", target = "Rcpp_Image"),
    function(e1, target) {
      checkRestored(e1, "e1")
      checkRestored(target, "target")
      checkTarget(target, nrow(e1), ncol(e1), nchan(e1), bitdepth(e1))
      `_not`(e1, target)
    }
  )

  setMethod(
    "bitNot",
    signature(e1 = "Rcpp_Image", target = "character"),
    function(e1, target) {
      checkRestored(e1, "e1")
      if (target == "self") {
        `_not`(e1, e1)
      } else if (target == "new") {
        out <- cloneImage(e1)
        `_not`(e1, out)
        out
      } else {
        stop("'target' must be an Image object, \"self\" or \"new\".")
      }
    }
  )

  setMethod(
    "bitNot",
    signature(e1 = "Rcpp_Image", target = "missing"),
    function(e1, target) {
      checkRestored(e1, "e1")
      out <- cloneImage(e1)
      `_not`(e1, out)
      out
    }
  )
})

methods::evalqOnLoad({
  setMethod(
    "&",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      bitAnd(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "&",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      bitAnd(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "&",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      bitAnd(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "|",
    signature(e1 = "Rcpp_Image", e2 = "Rcpp_Image"),
    function(e1, e2) {
      bitOr(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "|",
    signature(e1 = "Rcpp_Image", e2 = "numeric"),
    function(e1, e2) {
      bitOr(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "|",
    signature(e1 = "numeric", e2 = "Rcpp_Image"),
    function(e1, e2) {
      bitOr(e1, e2)
    },
    where = .GlobalEnv
  )

  setMethod(
    "!",
    signature(x = "Rcpp_Image"),
    function(x) {
      bitNot(x)
    },
    where = .GlobalEnv
  )
})

### Define generic show methods ###
methods::evalqOnLoad({
  setMethod("show", "Rcpp_Image", function(object) {
    if (!isImage(object)) {
      stop("'object' must be an Image object.")
    }

    width <- ncol(object)
    height <- nrow(object)
    depth <- bitdepth(object)
    chan <- nchan(object)
    gpu <- onGPU(object)

    cat("Class: image. \n")
    cat("Dimensions: ", width, "x", height, ".\n", sep = "")
    cat("Type: ", chan, "-channel, ", depth, ".\n", sep = "")
    cat("GPU: ", gpu, ".\n", sep = "")
  })

  setMethod("show", "Rcpp_Video", function(object) {
    if (!isVideo(object)) {
      stop("This is not a Video object.")
    }

    width <- ncol(object)
    height <- nrow(object)
    codec <- codec(object)
    fps <- fps(object)
    nframes <- nframes(object)

    cat("Class: video file. \n")
    cat(
      "Dimensions: ",
      width,
      "x",
      height,
      ", ",
      nframes,
      " frames.\n",
      sep = ""
    )
    cat("Frame rate: ", fps, "fps.\n", sep = "")
    cat("Codec: ", codec, ".\n", sep = "")
  })

  setMethod("show", "Rcpp_Stream", function(object) {
    if (!isStream(object)) {
      stop("This is not a Stream object.")
    }

    width <- ncol(object)
    height <- nrow(object)

    cat("Class: video stream.\n")
    cat("Dimensions: ", width, "x", height, ".\n", sep = "")
  })

  setMethod("show", "Rcpp_VideoWriter", function(object) {
    if (!isVideoWriter(object)) {
      stop("This is not a VideoWriter object.")
    }

    width <- ncol(object)
    height <- nrow(object)
    codec <- codec(object)
    fps <- fps(object)
    api <- api(object)
    output <- writerOuput((object))

    cat("Class: video writer.\n")
    cat("Dimensions: ", width, "x", height, ".\n", sep = "")
    cat("Frame rate: ", fps, "fps.\n", sep = "")
    cat("Codec: ", codec, ".\n", sep = "")
    cat("API: ", api, ".\n", sep = "")
    cat("Output file: ", output, "\n", sep = "")
  })
})


### Cleanup function ###
.onUnload <- function(libpath) {
  library.dynam.unload("Rvision", libpath)
}
