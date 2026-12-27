// Intent: copy a 1-channel OpenCV matrix (not an image or a point list) to an R
// matrix of doubles. Rows and columns are kept.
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

// Intent: copy a numeric R matrix (not an image or a point list) to a 1-channel
// OpenCV matrix, converting values to T. Rows and columns are kept.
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

// Intent: copy an n x 2 R matrix of points to a vector of P, such as cv::Point
// or cv::Point2f, in the same order. Integer points are rounded.
template <typename P>
std::vector<P> r2points(const Rcpp::NumericMatrix &src) {
  using T = typename P::value_type;
  std::vector<P> out(src.nrow());

  for (int i = 0; i < src.nrow(); i++)
    out[i] = P(cv::saturate_cast<T>(src(i, 0)), cv::saturate_cast<T>(src(i, 1)));

  return out;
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

// Fill an R array (column-major, with row 1 at the bottom of the image) from a
// cv::Mat in a single pass. Values are converted to double.
template <typename T, int NC>
void fillR(const cv::Mat &src, double *out) {
  const int nr = src.rows;
  const int nc = src.cols;
  const R_xlen_t plane = static_cast<R_xlen_t>(nr) * nc;

  for (int r = 0; r < nr; ++r) {
    const T *row = src.ptr<T>(r);
    double *dst = out + (nr - 1 - r);
    for (int c = 0; c < nc; ++c) {
      for (int k = 0; k < NC; ++k)
        dst[static_cast<R_xlen_t>(c) * nr + k * plane] =
          static_cast<double>(row[c * NC + k]);
    }
  }
}

template <typename T>
void fillRByChannels(const cv::Mat &src, double *out) {
  switch (src.channels()) {
  case 1:
    fillR<T, 1>(src, out);
    break;
  case 2:
    fillR<T, 2>(src, out);
    break;
  case 3:
    fillR<T, 3>(src, out);
    break;
  case 4:
    fillR<T, 4>(src, out);
    break;
  default:
    Rcpp::stop("Images with more than 4 channels are not supported yet.");
  }
}

// Intent: copy an image of 1 to 4 channels to an nr x nc x ns R array of
// doubles. The bottom row of the image becomes row 1 of the array.
// For images only.
// To improve: replace the depth switch with dispatchDepth (now in Image.h).
Rcpp::NumericVector cv2r3(const cv::Mat &src) {
  const int nr = src.rows;
  const int nc = src.cols;
  const int nch = src.channels();

  if (nch > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  Rcpp::NumericVector out(Rcpp::no_init(static_cast<R_xlen_t>(nr) * nc * nch));
  out.attr("dim") = Rcpp::IntegerVector::create(nr, nc, nch);
  double *ptr = out.begin();

  switch (src.depth()) {
  case CV_8U:
    fillRByChannels<uchar>(src, ptr);
    break;
  case CV_8S:
    fillRByChannels<schar>(src, ptr);
    break;
  case CV_16U:
    fillRByChannels<ushort>(src, ptr);
    break;
  case CV_16S:
    fillRByChannels<short>(src, ptr);
    break;
  case CV_32S:
    fillRByChannels<int>(src, ptr);
    break;
  case CV_32F:
    fillRByChannels<float>(src, ptr);
    break;
  case CV_64F:
    fillRByChannels<double>(src, ptr);
    break;
  default:
    Rcpp::stop("Invalid bit depth.");
  }

  return out;
}
