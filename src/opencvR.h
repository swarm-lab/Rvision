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
