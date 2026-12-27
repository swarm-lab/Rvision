// Copy an OpenCV matrix to an R matrix. The values widen to double.
template <typename T>
Rcpp::NumericMatrix cv2r(const cv::Mat_<T> &src) {
  Rcpp::NumericMatrix out(src.rows, src.cols);

  for (int i = 0; i < src.rows; i++) {
    for (int j = 0; j < src.cols; j++) {
      out(i, j) = src(i, j);
    }
  }

  return out;
}

// Copy an R matrix to an OpenCV matrix. The values convert to the type T.
template <typename T>
cv::Mat_<T> r2cv(const Rcpp::NumericMatrix &src) {
  cv::Mat_<T> out(src.nrow(), src.ncol());

  for (int i = 0; i < src.nrow(); i++) {
    for (int j = 0; j < src.ncol(); j++) {
      out(i, j) = src(i, j);
    }
  }

  return out;
}

// Intent: copy an nr x nc x ns R array to an ns-channel OpenCV image, converting
// values to T. Row 1 of the array becomes the bottom row of the image.
// For images only.
// The loops follow R's column-major order, which was the fastest or close to it.
template <typename T, int RTYPE>
cv::Mat r2cv3(const Rcpp::Vector<RTYPE> &src, int nr, int nc, int ns) {
  if (ns < 1 || ns > CV_CN_MAX)
    Rcpp::stop("The third dimension of the array must be between 1 and %d.", CV_CN_MAX);

  cv::Mat dst(nr, nc, CV_MAKETYPE(cv::DataType<T>::depth, ns));
  R_xlen_t idx = 0;

  for (int k = 0; k < ns; k++) {
    for (int j = 0; j < nc; j++) {
      for (int i = 0; i < nr; i++) {
        dst.ptr<T>(nr - 1 - i)[(R_xlen_t) j * ns + k] = src[idx++];
      }
    }
  }

  return dst;
}

// Copy an R array with 3 dimensions to an OpenCV matrix with one channel for each slice.
template <typename T, int RTYPE>
cv::Mat r2cv3(const Rcpp::Vector<RTYPE> &src) {
  if (!src.hasAttribute("dim"))
    Rcpp::stop("An array with 3 dimensions is required.");

  Rcpp::IntegerVector dim = src.attr("dim");

  if (dim.length() != 3)
    Rcpp::stop("An array with 3 dimensions is required.");

  return r2cv3<T, RTYPE>(src, dim[0], dim[1], dim[2]);
}

// Intent: copy a point list, an nr x nc x ns R array, to an ns-channel OpenCV
// matrix, converting values to T. The order of the points is kept.
template <typename T, int RTYPE>
cv::Mat r2points(const Rcpp::Vector<RTYPE> &src) {
  if (!src.hasAttribute("dim"))
    Rcpp::stop("An array with 3 dimensions is required.");

  Rcpp::IntegerVector dim = src.attr("dim");

  if (dim.length() != 3)
    Rcpp::stop("An array with 3 dimensions is required.");

  const int nr = dim[0], nc = dim[1], ns = dim[2];

  if (ns < 1 || ns > CV_CN_MAX)
    Rcpp::stop("The third dimension of the array must be between 1 and %d.", CV_CN_MAX);

  cv::Mat dst(nr, nc, CV_MAKETYPE(cv::DataType<T>::depth, ns));
  R_xlen_t idx = 0;

  for (int k = 0; k < ns; k++) {
    for (int j = 0; j < nc; j++) {
      for (int i = 0; i < nr; i++) {
        dst.ptr<T>(i)[(R_xlen_t) j * ns + k] = src[idx++];
      }
    }
  }

  return dst;
}

// Intent: copy a point list (or other vectors, such as camera poses) from an
// OpenCV matrix of type T to an R array with one slice for each channel. The
// order of the rows is kept.
template <typename T>
Rcpp::NumericVector points2r(const cv::Mat &src) {
  const int nr = src.rows, nc = src.cols, ns = src.channels();
  Rcpp::NumericVector out(Rcpp::Dimension(nr, nc, ns));
  R_xlen_t idx = 0;

  for (int k = 0; k < ns; k++) {
    for (int j = 0; j < nc; j++) {
      for (int i = 0; i < nr; i++) {
        out[idx++] = src.ptr<T>(i)[(R_xlen_t) j * ns + k];
      }
    }
  }

  return out;
}

// Copy an OpenCV matrix with several channels to an R array with one slice for each channel.
// The last row of the OpenCV matrix becomes row 1 of the R array.
template <typename T>
Rcpp::NumericVector cv2r3(const cv::Mat &src) {
  std::vector<cv::Mat> channels;
  cv::split(src, channels);

  int nr = src.rows, nc = src.cols, ns = src.channels();
  Rcpp::NumericVector out(Rcpp::Dimension(nr, nc, ns));

  for (int k = 0; k < ns; k++) {
    for (int i = 0; i < nr; i++) {
      for (int j = 0; j < nc; j++) {
        out[i + (R_xlen_t) nr * j + (R_xlen_t) nr * nc * k] = channels[k].at< T >(nr - 1 - i, j);
      }
    }
  }

  return out;
}
