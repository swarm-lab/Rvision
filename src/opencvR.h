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

// Copy an R array with 3 dimensions to an OpenCV matrix with one channel for each slice.
// Row 1 of the R array becomes the last row of the OpenCV matrix, as in arma2cv.
template <typename T, int RTYPE>
cv::Mat r2cv3(const Rcpp::Vector<RTYPE> &src) {
  Rcpp::IntegerVector dim = src.attr("dim");

  if (dim.length() != 3)
    Rcpp::stop("An array with 3 dimensions is required.");

  int nr = dim[0], nc = dim[1], ns = dim[2];
  std::vector<cv::Mat_<T>> channels(ns);

  for (int k = 0; k < ns; k++) {
    channels[k] = cv::Mat_<T>(nr, nc);

    for (int i = 0; i < nr; i++) {
      for (int j = 0; j < nc; j++) {
        channels[k](nr - 1 - i, j) = src[i + (R_xlen_t) nr * j + (R_xlen_t) nr * nc * k];
      }
    }
  }

  cv::Mat dst;
  cv::merge(channels, dst);
  return dst;
}
