# Rvision (development version)

## Breaking changes

* add(), subtract(), multiply(), divide(), absdiff(), addWeighted(), compare(), bitMin(), bitMax(), bitAnd(), bitOr() and their operators now require 2 images with the same rows and columns, and the same number of channels unless one has 1 channel, which applies to each channel of the other. Before, a very small image could act as a number.
* With an image and a number, these functions now require a number of length 1 or the number of channels, without NA or NaN. Before, a vector of another length was recycled or cut, and an empty value or NA could give a black image.
* With 2 images and target = "new", add(), subtract(), multiply(), divide(), absdiff(), addWeighted(), bitMin() and bitMax() now return the bit depth that can store every value of both inputs, and stop if neither input depth can. Before, the first image set the depth or the call failed. compare() accepts any 2 depths. bitAnd() and bitOr() require equal depths.
* compare() and the comparison operators with a number on the left, such as 100 > x, now compare in the order that you write. Before, they compared the image with the number, so >, <, >= and <= gave wrong results.
* calibrateCamera(): fixed_point now counts rows from 1, and its default is 2. Calls that use the default give the same result. Add 1 to a value of 1 or more that you passed before.
* calibrateCamera() now gives an error for input that it cannot use, such as points with NA or with the wrong number of columns, or a fixed_point that is not a whole number. Before, some of these inputs gave a wrong result without a message.
* getOptimalNewCameraMatrix() now gives an error for input that it cannot use, such as NA values, a size that is not a positive whole number, or an alpha outside 0 to 1. Before, it returned a result without a message. It now also accepts 4, 8, 12 or 14 distortion coefficients, as its help says.
* initUndistortRectifyMap() now gives an error for input that it cannot use, such as NA values, a size that is not a positive whole number, or a size above the memory limit. Before, it returned maps without a message, gave an unclear error or did not return.
* calibrateCamera(), getOptimalNewCameraMatrix(), initUndistortRectifyMap(), invertFourcc(), queue(), stream() and videoWriter() now give an error for an integer64 value, from the bit64 package, where they need a whole number. Before, some of them read it as 0 without a message. Use as.integer() on the value first.
* undistortPoints() has a new required argument, nrow, the height of the image. It now returns correct coordinates. Before, it did not convert between Rvision and OpenCV coordinates, so its results were wrong with distortion or an off-center camera. It also gives an error for input that it cannot use, and returns a matrix for 1 point.
* getTextSize() now stops with a clear error when text is NA, when font_scale or thickness is not a positive value, or when font_face or italic is not valid. Before, some of these returned a meaningless size.
* changeColorSpace() now gives a clear error for an unknown conversion or a NULL target. It also uses less time and memory with target = "new".
* changeBitDepth() now stops with a clear error for a bitdepth that is not one of the 7 names, for a scale that is not a finite number, and for a NULL target. Before, a number as bitdepth could silently pick another depth, and a scale of NA gave a black image. It also uses less time and memory with target = "new".
* subImage() now stops with a clear error for x, y, width or height that is not a single whole number, such as an integer64 value from the bit64 package. Before, some of these gave an empty image without a message. It also uses less time with target = "new".
* resize() and pyrDown() now return an image on the GPU for an image on the GPU. Before, they returned it on the CPU. Call fromGPU() before you read its pixels.
* resize() now stops with a clear error for an interpolation that is not one of its names, for an integer64 size or factor, and for a NULL target. Before, a number as interpolation could silently pick another method.
* The in-place operators %i+%, %i-%, %i*%, %i/%, %i^%, %i>%, %i<%, %i>=%, %i<=%, %i==%, %i!=%, %i&% and %i|% are removed. Use add(), subtract(), multiply(), divide(), compare(), bitAnd() or bitOr() with target = "self". %i^% had no method, so use pow(x, y, "self") for that operation.
* as.matrix() on an Image now returns a matrix, and stops for an image with more than 1 channel. Before, it returned a 3-dimensional array. Use as.array() for that.
* Assigning pixels with x[...] <- value now gives an error if the length of value does not divide the number of values to set, or if value has NA and the image has an integer depth. Before, it recycled or cut value, and wrote NA as 0.
* pget() and pset() now give an error for coordinates that are not numeric. Before, they read TRUE as 1.
* pset() now gives an error for NA in a color matrix when the image has an integer depth. Before, it wrote NA as 0.
* pset() now gives an error if the number of colors does not divide the number of points. Before, it dropped or unevenly recycled colors, and painted an empty color white.
* col2bgr() now gives an error if alpha is not TRUE or FALSE. Before, it accepted values such as 1, 0 or "TRUE".
* zeros() now gives an error if bitdepth is a factor. Before, it accepted it.
* calibrateCamera() on corners from findChessboardCorners() now returns different r_vecs and t_vecs, because the order of the corners changed (next item).
* Functions that draw or fill with a color now scale it to the bit depth of the image. Before, they wrote values from 0 to 255 on every bit depth, so on an image that is not 8U the same call now gives other values: "white" is 65535 on a 16U image and 1 on a 32F image, not 255. Use scale = FALSE for the old values.
* border() now stops with one clear error for a size that is not a whole number of 0 or more, such as an integer64 value from the bit64 package. Before, an integer64 value could add no border, and TRUE counted as 1.
* flip() now stops with a clear error for a type that is not a finite whole number, and for a NULL or NA target. Before, an integer64 value could flip the image around the wrong axis, and NA flipped it around both axes.
* rotate() now returns an image on the GPU for an image on the GPU. Before, it returned it on the CPU. Call fromGPU() before you read its pixels. It also stops for a rotation that is not one of its 3 names, and for a NULL or NA target. Before, a number picked a rotation by its position.
* warpAffine() and rotateScale(), which calls it, now return an image on the GPU for an image on the GPU. Call fromGPU() before you read its pixels. warpAffine() also stops with a clear error for an argument that it cannot use, such as a warp_matrix with NA or an integer64 output_size. Before, some of these gave a wrong image without an error.
* warpAffine() and rotateScale() no longer accept the interp_mode values "linear_exact", "nearest_exact" and "fill_outliers". The first two always failed. "fill_outliers" gave the same result as "nearest", so use "nearest".
* rotateScale() now applies scale as documented: 2 makes objects twice as large. Before, it made them half as large, so use 1 / scale to keep an old result. The turn stays clockwise. It also stops with a clear error for a center, angle or scale that it cannot use, and it no longer accepts inverse_map.
* cloneImage() now keeps the device of an existing target. Before, it moved target to the device of the source.
* findChessboardCorners() now returns the corners in the order of OpenCV, which is the reverse of the order before.
* image() now gives a 64F image for a numeric array with 3 dimensions, as for a matrix. Before, it gave 32F. changeColorSpace(), threshold(), autothreshold(), medianBlur(), bilateralFilter() and floodFill() do not accept 64F, so use image(x, bitdepth = "32F") for them.
* image() without arguments now gives an error. Before, it gave an empty image that no function accepted.
* image() now gives an error for NA or NaN data when the bit depth is an integer depth, which includes the default for integer data. Before, they became ordinary numbers. Use bitdepth = "32F" or "64F" to keep them as NaN.
* fillPoly(), fillConvexPoly() and drawPolyline() now round fractional coordinates to the nearest pixel. Before, they cut off the decimals.
* video(), stream(), videoStack() and videoWriter() no longer accept the APIs "VFW", "QT", "UNICAP", "OPENNI", "OPENNI_ASUS" and "GIGANETIX", which OpenCV removed.
* While a Video or Stream object is in a queue, readNext(), readFrame(), setProp(), release() and queue() now give an error for it. Before, a read at the same time as the queue could crash R. nframes() gives NA if the frames of the video were not counted before. Call release() on the Queue object to use the source again.
* Video, Stream and VideoWriter objects no longer have the methods $open(), $openStr() and $openInt(). Create a new object with video(), stream() or videoWriter() instead.
* Image objects no longer have the methods $pget(), $pset() and $write(). Use pget(), pset() and write.Image() instead.
* Video and Stream objects no longer have the methods $get(), $set() and $readNext(), and Video objects no longer have the method $readFrame(). Use getProp(), setProp(), readNext() and readFrame() instead.
* Queue objects no longer have the method $readNext(), and VideoWriter objects no longer have the methods $write(), $get() and $set(). Use readNext(), writeFrame(), getProp() and setProp() instead.
* Image objects no longer have the methods $toGPU() and $fromGPU(). Use the new functions toGPU() and fromGPU() instead.
* Image objects no longer have the methods $nrow(), $ncol() and $dim(). Use nrow(), ncol() and dim() instead. The functions nrow.Rcpp_Image() and ncol.Rcpp_Image() are no longer exported. nrow() and ncol() give the same result through dim().
* Queue objects no longer have the methods $nrow(), $ncol() and $dim(). Use nrow(), ncol() and dim() instead. The functions nrow.Rcpp_Queue() and ncol.Rcpp_Queue() are no longer exported. nrow() and ncol() give the same result through dim().
* dim() of a Queue object now returns 2 values, the number of rows and columns. Use length() to get the number of frames in the queue.
* dim() of an Image object now returns integers. Before, it returned doubles.
* Video and Stream objects no longer have the methods $nrow(), $ncol() and $dim(). Use nrow(), ncol() and dim() instead. The nrow and ncol functions for Video, Stream and VideoStack objects are no longer exported. nrow() and ncol() give the same result through dim().
* VideoWriter objects no longer have the methods $nrow(), $ncol() and $dim(). Use nrow(), ncol() and dim() instead. The functions nrow.Rcpp_VideoWriter() and ncol.Rcpp_VideoWriter() are no longer exported. nrow() and ncol() give the same result through dim().
* Queue objects no longer have the methods $full(), $empty(), $capacity(), $length(), $reset() and $frame(). Use full(), empty(), capacity(), length(), reset() and frame() instead.
* VideoWriter objects no longer have the methods $isOpened(), $release(), $codec(), $api(), $output() and $fps(). Use release(), codec(), api(), writerOuput() and fps() instead. isVideoWriter() tells if a writer is open.
* Video objects no longer have the methods $nframes(), $frame(), $fps() and $codec(). Use nframes(), frame(), fps() and codec() instead.
* Video and Stream objects no longer have the methods $isOpened() and $release(). Use release() instead. isVideo() and isStream() tell if an object is open.
* Image objects no longer have the methods $depth(), $nchan() and $toR(). Use bitdepth(), nchan() and as.array() instead.
* video(), stream(), queue() and videoWriter() now check their arguments and name the invalid one. Before, some wrong arguments stopped R.
* queue() now rejects a number for overflow, and invertFourcc() rejects a fraction. fourcc(), videoWriter() and plotOF() give a clear error for an invalid argument, and so do unknown property and API names. stream() no longer turns a string of class AsIs into NA.
* image() now gives an error for NA_character_ instead of reading a file named NA.
* image() and readMulti() now give an error for a file with an unsupported depth, such as 32-bit unsigned or 64-bit integer. Before, they gave an image that Rvision could not use.

* Image, Video, Stream, Queue and VideoWriter objects restored from a file now give an error instead of crashing R.
* mean(), cartToPolar(), polarToCart() and phaseCorrelate() now give an error for an invalid mask, window or output argument instead of ignoring it.
* border(), ones(), tile() and zeros() now give an error for an image above the limit of mem.maxVSize(). Before, a very large size could crash R.
* codec() and api() now give the correct values for a VideoWriter object made with a numeric fourcc.
* absdiff(), bitMin(), bitMax(), bitAnd() and bitOr() no longer fail with a number first and an Image 'target'.
* bitMin() and bitMax() now give an error for two images with different bit depths, instead of returning a result.
* getProp() and setProp() now accept "QUALITY" for a VideoWriter object.
* release() on a Queue object now stops its background thread. Before, the thread ran while another reference to the object existed.
* reset() can no longer change a Queue object while the queue thread uses it. Before, this timing had a risk of a crash.
* resize() now gives an error for an invalid height, width, fx or fy, and for an image above the limit of mem.maxVSize().
* rotate() no longer fails when 'target' is an Image object.
* randu() and randn() now give an error for values that are not finite numbers, for low >= high and for a negative sd.
* subImage() now gives an error when x or y is not a finite whole number. Before, it truncated a fraction.
* write.Image() and writeMulti() now give a warning when the file format cannot hold the bit depth of an image. The file is still written.
* write.Image() and writeMulti() now write .pam files that can be read back. A missing folder and a failed write now give a clear error.
* write.Image() now keeps an existing file when writing fails. Before, some failed writes deleted it.
* extractChannel() now gives an error for an integer64 channel. Before, it returned the first channel without a message.
* insertChannel() now gives an error for an integer64 channel. Before, it replaced the first channel without a message.
* concatenate() now accepts GPU images and keeps the result on the GPU. A bad 'direction' or 'target' gives an error that names the argument.
* write.Image() now writes through a symbolic link, keeps the permissions of a replaced file, warns when the format drops the 4th channel, and requires 'overwrite' to be TRUE or FALSE.
* frame() on a Queue with no unread frame now gives an error instead of crashing R.
* A failure on the Queue thread now stops the queue, and readNext() gives an R error after the queued frames. Before, such a failure could end the R session.
* Deleting a Queue object now stops its background thread, which could otherwise use freed memory.
* createHanningWindow, ones, warpAffine, warpPerspective and zeros now reject fractional sizes for new images. ones, warpAffine, warpPerspective and zeros also reject zero dimensions.

* Remove linearPolar and logPolar (removed from OpenCV 5). Use the new warpPolar function with mode = "linear" or mode = "log". The default center of the transformation is the exact center of the image, including for non-square images.
* Replace split and merge with splitChannels and mergeChannels. They no longer mask base::split and base::merge. mergeChannels accepts any list of single-channel images, such as the output of lapply() on the result of splitChannels.
* log: with Rvision loaded, a base given as the second argument, as in log(8, 2), is used again. It used to be ignored, and the natural logarithm was returned.
* mean and sum: for a list of images, the old values of target are no longer added to the result.
* mergeChannels: an empty list now gives an error that names 'x'. An Image 'target' with the wrong number of rows, columns or channels, or the wrong bit depth, now gives an error. It used to be resized without a message.
* Remove the color space label of an Image (the space field). Remove the colorspace function and the colorspace argument of image, ones, readMulti and zeros. A conversion no longer reads a label.
* Image objects no longer have the $GPU field. Use onGPU() to check the device, and toGPU() or fromGPU() to move an image.
* An Image on the GPU no longer keeps a copy of its pixels on the CPU. An operation that needs the CPU data now stops with an error that tells you to call fromGPU().
* changeColorSpace now takes the arguments image, from, to and target. The new argument from is required. It names the color space of image. The argument colorspace is now to. Remove the deprecated argument in_place. Use target = "self" instead.
* adaptiveThreshold, blur, boxFilter, changeBitDepth, filter2D, flip, gaussianBlur, inpaint, invert, laplacian, medianBlur, morph, scharr, sepFilter2D, setTo, sobel, sqrBoxFilter and threshold: remove the deprecated argument in_place. Use target = "self" instead of in_place = TRUE. Leave out the argument, or use target = "new", instead of in_place = FALSE.
* tile: an Image target is no longer converted to the color space of the input image.
* plot: an integer image that is not 8U is now scaled by the range of its bit depth (for example 0 to 65535 for 16U). It used to be stretched from its lowest to its highest pixel. Use the new argument range to choose another range.
* plot: an xlim or ylim that is reversed, does not overlap the image or is not 2 finite numbers now gives an error that names it.
* connectedComponents: the column top of the stats matrix is now the column bottom. It holds the y of the bottom row of the bounding box, counted from 1, as in subImage. The column top held the y of the top row. Code that reads the column top now gives an error.
* imhist: the default of nbins is now 256 (it was 257). The first column of the result now holds the lower boundary of each bin (0 to 255 for an 8U image). It used to hold nbins evenly spaced values from the lower to the upper end of range. These matched the bins only when nbins was equal to range[2] - range[1] + 1. An image that is not 8U, 16U or 32F now gives an error that names image.
* autothreshold and threshold: the histogram now has one bin of width 1 for each integer value of the pixel range. On a 32F image with non-integer pixel values, the threshold can differ from earlier versions (seen with method = "Triangle"). Results for 8U images are the same.
* image: an array with more than 4 channels now gives an error that names the argument. It used to build an image that most functions could not use, with unclear errors such as "Unknown image type". splitChannels() and extractChannel() worked on such an image. Split the array in R before you call image().
* border: on an image with 4 channels, the border is now opaque by default, and the color can have an alpha value, such as "transparent" or "#FF000080". It used to be always transparent, whatever the color.
* border, cloneImage, subImage and tile: a target of another size now gives an error. Before, the target was resized, or for subImage, width and height were ignored. extractChannel now also gives an error instead of resizing. cloneImage and tile also reject other channels or another bit depth.
* changeBitDepth and changeColorSpace: a target must now have the shape and bit depth of the result. It used to be resized.
* add, subtract, multiply, divide, absdiff, compare, bitAnd, bitOr, bitNot, bitMin and bitMax: a target of the wrong shape or bit depth now gives an error. It used to be resized. For add, subtract, multiply and divide, the bit depth of target still sets that of the result.
* The filtering functions of filters.R, such as blur, sobel, threshold, invert, pyrDown and pyrUp: a target of the wrong shape or bit depth now gives an error. Before, it was resized, or for pyrDown and pyrUp, a size close to the default was used as given. pyrUp now takes another size from output_size. sqrBoxFilter requires the bit depth of its result, 32F or 64F.
* CLAHE, distanceTransform, histEq, histmatch, LUT, reduce and rotate: a target of the wrong shape or bit depth now gives an error.
* morph, anisotropicDiffusion, edgePreservingFilter, niBlackThreshold and thinning: a target of the wrong shape or bit depth now gives an error.
* flip, not, inpaint, undistort, pow, sqrt, exp and log: a target of the wrong shape or bit depth now gives an error.
* resize, canny, inRange, farneback, connectedComponents and createHanningWindow: a target of the wrong shape or bit depth now gives an error. createHanningWindow also rejects a win_size or bitdepth that differs from the target.
* addWeighted, mean, sum, readFrame and readNext: a target of the wrong shape or bit depth now gives an error. The bit depth of target still sets that of the result for addWeighted and sum, and can be 32F or 64F for mean.
* warpAffine and warpPerspective, also through rotateScale: a target must now have the rows and columns of output_size, and the channels and bit depth of image. Before, a target of another size set the size of the result.

## New features

* calibrateCamera() now also returns rms, the reprojection error in pixels.
* Functions that draw or fill image colors now accept scale = TRUE to map R colors to the image's bit-depth range, including alpha. This is the default, and scale = FALSE keeps values from 0 to 255 on every bit depth. Numeric color matrices and [<- keep raw values. Colors now warn when a 1- or 2-channel image loses color information. A function's default color warns too, such as the default "red", which draws black on a 1-channel image.
* Add createHanningWindow and phaseCorrelate functions.
* image() has a new argument bitdepth, which sets the depth of an image created from a matrix or an array.
* changeColorSpace() now accepts 68 more conversions, among them conversions to packed YUV and to and from "Oklab". cc_table lists them.
* video(), stream(), videoStack() and videoWriter() now accept the APIs "ANDROID", "REALSENSE", "OPENNI2_ASTRA", "XINE", "UEYE" and "OBSENSOR".
* getProp() and setProp() of Video and Stream objects now accept the properties "PTS", "DTS_DELAY" and "IMAGE_SEQ_START".
* pyrUp: the new argument output_size gives an odd size, such as that of an image before pyrDown.
* Add warpPolar function. The argument output_size sets the size of the result, and a target must have that size.
* Add toGPU and fromGPU functions to move an Image between the CPU and the GPU.
* Add the argument range to plot. With the default "auto", plot prints the range that it uses. With range = c(low, high), the pixels outside the range are clipped.

## Minor improvements and fixes

* draw functions: a drawn color, including the default, is now opaque on a 4-channel image. It used to be written with an alpha of 0. In warpAffine, warpPerspective and remap, a border color that you give is now opaque too; the default border stays transparent.
* Require ROpenCVLite 5.10.1 or later.
* On Windows, Rvision no longer copies the OpenCV DLLs into its install folder. The installed package is about 400 Mb smaller.
* Installing Rvision from source no longer prints the message "'Rcpp:::CxxFlags' has not been needed since 2013".
* Rvision no longer depends on RcppArmadillo.
* Functions that take a single color, such as fillPoly, now give an error when you pass several colors, as in color = c("red", "blue"). They used to accept them and could fail with an unrelated OpenCV error.
* pset and [<- now give an error when color or value is not numeric or logical, as in pset(x, 1, 1, matrix("a")). They used to abort R.
* readFrame, getProp and setProp now give an error that names the argument when pos, property or value has the wrong type. readFrame with a character pos and setProp with a character value used to abort R.
* as.array, as.matrix and `[` on an Image: 64F and 32S images keep their full precision. They used to be converted to 32-bit floats.
* as.array, as.matrix and `[` on an Image: the conversion to an R array is about 30 times faster (116 ms to 3.5 ms for a 1000 x 1000 image with 3 channels, 8U).
* as.array, as.matrix and `[` on an Image: an image on the GPU now gives an error that names the function and says to call fromGPU() on the image. It used to give an error that did not say what to do.
* absdiff, adaptiveThreshold, add, addWeighted, anisotropicDiffusion, autothreshold, bilateralFilter, bitAnd, bitdepth, bitMax, bitMin, bitNot, bitOr, blur, border, boxFilter, canny, changeBitDepth, changeColorSpace, CLAHE, cloneImage, compare, concatenate, connectedComponents, countNonZero, createHanningWindow, distanceTransform, divide, edgePreservingFilter, exp, extractChannel, farneback, filter2D, flip, gaussianBlur, histEq, imhist, inpaint, inRange, insertChannel, invert, laplacian, log, LUT, matchTemplate, max, mean, medianBlur, mergeChannels, min, minMaxLoc, morph, multiply, nchan, niBlackThreshold, not, pget, plot, pow, pset, pyrDown, pyrUp, randn, randu, readFrame, readMulti, readNext, reduce, remap, resize, rotate, scharr, sepFilter2D, sobel, spatialGradient, splitChannels, sqrBoxFilter, sqrt, subImage, subtract, sum, thinning, threshold, tile, undistort, warpAffine, warpPerspective, warpPolar, write.Image, writeFrame, writeMulti, `[<-` on an Image and `[[<-` on a VideoStack: an error message now names the invalid argument and says what it must be.
* border, cloneImage, extractChannel, mergeChannels, subImage and tile: a target that is NULL, NA or a vector of several values now gives an error that names 'target'. It used to give an unclear error from R, such as "argument is of length zero".
* border, extractChannel, subImage and tile: with target = "new", an image on the GPU now gives a new image on the GPU. It used to give an image on the CPU.
* border, ones, subImage and zeros: an NA or negative size (and an NA coordinate in subImage) now gives an error that names the argument. It used to give an unclear error from OpenCV or R.
* border and subImage: fractional, non-finite and oversized border or subimage sizes now give an error. A subImage width or height of 0 also gives an error.
* border: a call with target = "self", or with the image itself as target, no longer aborts R when the image is on the GPU.
* border: border_color must now be a single color. A vector of colors, such as c("red", "blue"), gives an error. It used to be accepted without a message.
* border: border_type = "transparent" now gives an error that names the argument and lists the valid types. It used to give an error from OpenCV, and the documentation listed the type as valid.
* border: a border_type or a side that is not a single value now gives an error that names the argument.
* calibrateCamera: the image size is no longer swapped when it is passed to OpenCV. The camera matrix could be wrong, for example with the default fixed_point = 1.
* calibrateCamera: r_vecs and t_vecs now have one row for each view, in the order of img_points. They were in reverse order.
* CLAHE: a 16U image now works. It used to stop with the error "'image' is not an 8U or a 16U 'Image' object".
* CLAHE: with a GPU image and target = "new", the result now contains the equalized pixels and the input is not changed.
* computeECC, distanceTransform, findTransformECC, findTransformORB, mean, simpleBlobDetector and watershed: the checks on an input Image now use the number of channels, not the color space label. simpleBlobDetector treats a 4-channel image as BGRA.
* drawArrow: fix the drawing of arrows on an image that is on the CPU. The function used the GPU buffer of the image.
* drawText: the lowest row of a letter without a descender, such as A, is now row y (the highest row with bl_orig = FALSE), as the documentation says. The text used to be one row above y (one row below with bl_orig = FALSE).
* extractChannel, insertChannel, ones and zeros: channel and nchan must now be numbers. TRUE or a string now gives an error that names the argument.
* extractChannel, insertChannel, pget, pset, border and tile: errors on an argument now use the "'arg' must be ..." form.
* extractChannel, insertChannel and subImage: a channel, x, y, width or height that is not a single value now gives an error that names the argument. It used to give an unclear error from R, such as "the condition has length > 1" or "'length = 2' in coercion to 'logical(1)'".
* getOptimalNewCameraMatrix: the image size is no longer swapped when it is passed to OpenCV. The roi had the wrong width and height for an image that is not square.
* getOptimalNewCameraMatrix: the x and y of roi now name the bottom-left corner of the rectangle, counted from 1, as in subImage. They used to be the 0-based top-left corner that OpenCV returns.
* grabCut: the argument rect now names the bottom-left corner of the rectangle, as the documentation says. The rectangle used to start one row too high.
* histmatch: an image with 1 channel now works. It used to stop with the error "non-numeric matrix extent".
* image: creating an Image from a matrix or array no longer changes the matrix or array. A square matrix or array used to be transposed in your R session.
* image: a numeric argument that is not a matrix or an array with 3 dimensions, such as 1:6, now gives an error. image(1:6) used to abort R.
* image: an empty matrix or array, with a dimension of length 0, now gives an error that names the argument. It used to give an error from OpenCV.
* image: the error for a file that cannot be opened now names the argument and the path.
* insertChannel: an insert with other dimensions than image now gives an error that names 'insert' and 'image'. It used to give an assertion from OpenCV.
* mergeChannels: a list of images on the GPU now gives an image on the GPU. It used to give an error.
* mergeChannels: a list with more than 4 channels in total, or with images of different bit depths, now gives an error that names 'x'. It used to give an unclear error from OpenCV or R, or an image with 6 channels that as.array() could not read.
* nrow.VideoStack and ncol.VideoStack: nrow.VideoStack() now returns the number of rows. It used to return the number of columns. The function ncol.VideoStack() now exists. nrow(x) and ncol(x) on a VideoStack gave the right values before and are not changed.
* ones and zeros: an nchan that is not 1, 2, 3 or 4, or a bitdepth that is not one of the listed bit depths, now gives an error that names the argument. It used to give the error "Unknown image type." from C++.
* pget and pset: zero-length x and y no longer give 4 warnings from max() and min(). pget returns a matrix with no columns, and pset changes nothing.
* pget and pset: NA and fractional coordinates now give an error that names the argument. Fractional coordinates used to be truncated without a message.
* pget and pset: reading or writing 10,000 pixels of a 1000 x 1000 image is 4 to 9 times faster (1.0 to 2.6 ms before, 0.26 to 0.32 ms after, measured on 8U images with 1 or 3 channels and on 64F images with 3 or 4 channels).
* plot: the graphical margins are restored when drawing an Image fails.
* plot: a color image with one row or one column no longer loses its dimensions. A NaN pixel or a constant negative image no longer stops plot(). A float image with the same value in every pixel is drawn in black.
* plot: a 2-channel image is now drawn with channel 1 in blue and channel 2 in green. Channel 1 used to be drawn in red as well as in blue.
* plot: a fractional xlim or ylim no longer stretches or shifts the pixels.
* plot: an xlim or ylim whose view shows part of the image is now accepted. An integer64 range, xlim or ylim is now rejected. A large color image needs less memory.
* plot: range no longer applies to the alpha channel. The automatic range of a float image now comes from the color channels of the whole image, not from the alpha channel or the cropped pixels only.
* polarToCart: now returns the x and y coordinates. It used to run the reverse conversion and return wrong values.
* pset: pixel values are now rounded and saturated to the range of the bit depth of the image (they used to wrap around or be truncated). This also applies to `[<-` on an Image.
* pset: R converts a color given by name or hex string once for each distinct color, not once for each pixel. A call with 1,000 pixels and one color name is about 2 ms faster.
* readFrame and readNext: an error, such as reading past the last frame, no longer empties the target.
* readHIS, readMulti, write.Image and writeMulti: a path that is not one string now gives an error that names the argument.
* readHIS: the pixel data of a HIS file now starts where the header says (68 bytes plus ImageHeaderSize). It used to start at byte 98 whatever ImageHeaderSize said. With an image header of 32 bytes, this shifted every pixel by one and dropped the last pixel. A file that is shorter than its header states now gives an error.
* readMulti: a file that cannot be read as an image gives an error.
* readMulti: a page with 4 channels now keeps all 4 channels. The alpha channel used to be dropped, so the page had 3 channels.
* readMulti: a JPEG file with an EXIF orientation is no longer rotated, so the result is the same as image(). It used to be rotated. A TIFF file is still rotated by its orientation tag, because OpenCV applies it whatever the flags.
* rotateScale: the default center of the rotation is now the exact center of the image (it was off by 1 pixel in x and in y).
* show: the output for an Image no longer prints the color space label.
* tile: using the image itself as target now gives an error that names 'image' and 'target'. It used to give an assertion from OpenCV.
* tile: an NA for ny or nx now gives an error that names 'ny' and 'nx'. It used to give the error "missing value where TRUE/FALSE needed". The error for the other invalid values now reads "'ny' and 'nx' must be single, finite, positive whole numbers." The word "be" was missing.
* videoStack, `[[<-` on a VideoStack and `[<-` on a VideoStack: the error for videos of different dimensions now reads "All videos should have the same dimensions." The word "same" was missing.
* writeMulti: an image on the GPU gives an error. It used to write stale data and report success.
* `[<-` on an Image: a single index, as in `x[i] <- value`, now sets pixel `i`, counted down each column. It used to read `i` as a row and write the whole row, or give an error when `i` was above the number of rows.
* `[<-` on an Image: an image on the GPU now gives an error that tells you to call fromGPU(). It used to lose the write without a message.
* `[<-` on an Image: an NA or a matrix with more than one column as the single index now gives an error that names 'i'. It used to give an unclear error ("missing value where TRUE/FALSE needed" or "Not compatible with requested type").
* `[<-` on an Image: an NA in `i` or `j` now gives an error that names the arguments.
* `[<-` on a VideoStack: assigning a Video, a list of Videos or NULL now works. It used to stop with the error "object 'vid' not found" on every call.

---

# Rvision 0.8.0

**Full Changelog**: https://github.com/swarm-lab/Rvision/compare/v0.7.0...v0.8.0

## New features

* Add camera calibration functions and tutorial.
* Add mask to ECC and minMaxLoc functions.
* Add line detection with probabilistic Hough transform.
* Add goodFeaturesToTrack function (finds the most prominent corners in an image).
* Add pyramid resampling functions (up- and down-).
* Add ORB keypoint detection and matching. 
* Add approxPolyDP (Douglas-Peucker algorithm for approximating a polygon with another polygon with fewer vertices).
* Add affine transform matrix computation.
* Add string argument for streams (users can now pass the URL of a video stream or a GStreamer pipeline string). 
+ Add invertFourcc function to recover a codec's name from its fourcc code.
* Add function to perform 90-degree rotations of images.
* Add undistort function for individual coordinates.

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Many bug fixes here and there.
* Update capture and writer properties utilities. 

---

# Rvision 0.7.0

## New features

* Introduces video stacks.
* Adds frame setters for Video and VideoStack objects. 

## Minor improvements and fixes

* New logo. 
* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.

---

# Rvision 0.6.5

## New features

* New function for smoothing by anisotropic diffusion.
* New function for edge preserving smoothing. 
* New function for thresholding with Niblack and Niblack-derived method.
* New function for skeletonization by thinning. 

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.

---

# Rvision 0.6.4

## New features

* New function mimicking Matlab "improfile"" function for measuring pixel values along a line segment.
* New function for image concatenation.
* New function for reducing 2D images object to a 1D image (apply-like). 
* New function for tiling/repeating images. 
* Square root, logarithm, exponential, and power functions are now proper generics. 

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.

---

# Rvision 0.6.3

## New features

* Some Hu moment invariants were missing. 
* OpenCV DLLs are now copied from ROpenCVLite on installation on Windows. 
* New functions to compute square root, logarithm, exponential, and powers. 
* New function to compute Gabor kernels for image filtering. 
* New function to convert vector fields to polar coordinates and back. 

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.

---

# Rvision 0.6.2

## New features

* New arcLength function. 
* New Hu moment invariants function. 
* New grabCut function. 
* New matchShapes function. 

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.
* The function moments and convexityDefects have been changed to follow OpenCV usage. This will break older code.  

---

# Rvision 0.6.1

## New features

* Compatible with the new RTools 4.2 toolchain on Windows.
* Autothresholding.
* Hough circle detection.
* Can read HIS files.
* Extract/insert single channels from/into images.
* Write multi-images.
* Connected components returns statistics.

## Minor improvements and fixes

* The documentation has been fixed/improved in several places.
* Minor bug fixes here and there.

---

# Rvision 0.6.0

## New features

* We now have a changelog (yes, I know, finally).
* A large portion of the code base has been rewritten for improving performance
and facilitating code maintenance (hopefully). 
* In-place operations have been reworked to allow for saving results in target
images for more flexibility while maintaining performance.
* GPU support has been added wherever possible. Stupid-fast mode enabled on 
compatible hardware :-) 
* An experimental dynamic queuing system operating on a separate thread has been 
introduced to allow for reading frames in parallel with image processing on the 
main R thread.
* New, hopefully more useful vignettes have been added. 
* More OpenCV functions are now accessible through Rvision (e.g., histogram 
equalization).

## Minor improvements and fixes

* The documentation has been fixed/improved in several places. 
* Minor bug fixes here and there. 

---