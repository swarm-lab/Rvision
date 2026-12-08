void _filter2D(Image& image, Rcpp::NumericMatrix kernel, Image& target) {
  cv::Point p = cv::Point(-1, -1);
  cv::Mat k(kernel.nrow(), kernel.ncol(), CV_32F);

  for(int i = 0; i < kernel.nrow(); i++) {
    for(int j = 0; j < kernel.ncol(); j++) {
      k.at<float>(i, j) = kernel(i, j);
    }
  }

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::filter2D(image.umat(), target.umat(), -1, k, p);

    return cv::filter2D(image.umat(), target.mat(), -1, k, p);
  }

  if (target.onGPU())
    return cv::filter2D(image.mat(), target.umat(), -1, k, p);

  cv::filter2D(image.mat(), target.mat(), -1, k, p);
}

void _sepFilter2D(Image& image, Rcpp::NumericVector kernel_x, Rcpp::NumericVector kernel_y,
                  Image& target) {
  cv::Mat k_x(kernel_x.length(), 1, CV_32F);
  cv::Mat k_y(kernel_y.length(), 1, CV_32F);

  for (int i = 0; i < kernel_x.length(); i++) {
    k_x.at<float>(i, 0) = kernel_x[i];
  }

  for (int i = 0; i < kernel_y.length(); i++) {
    k_y.at<float>(i, 0) = kernel_y[i];
  }

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::sepFilter2D(image.umat(), target.umat(), -1, k_x, k_y);

    return cv::sepFilter2D(image.umat(), target.mat(), -1, k_x, k_y);
  }

  if (target.onGPU())
    return cv::sepFilter2D(image.mat(), target.umat(), -1, k_x, k_y);

  cv::sepFilter2D(image.mat(), target.mat(), -1, k_x, k_y);
}

void _gaussianBlur(Image& image, int k_height, int k_width, double sigma_x,
                   double sigma_y, Image& target) {
  cv::Size s = cv::Size(2 * k_width + 1, 2 * k_height + 1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::GaussianBlur(image.umat(), target.umat(), s, sigma_x, sigma_y);

    return cv::GaussianBlur(image.umat(), target.mat(), s, sigma_x, sigma_y);
  }

  if (target.onGPU())
    return cv::GaussianBlur(image.mat(), target.umat(), s, sigma_x, sigma_y);

  cv::GaussianBlur(image.mat(), target.mat(), s, sigma_x, sigma_y);
}

void _boxFilter(Image& image, int k_height, int k_width, Image& target) {
  cv::Size s = cv::Size(2 * k_width + 1, 2 * k_height + 1);
  cv::Point p = cv::Point(-1, -1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::boxFilter(image.umat(), target.umat(), -1, s, p);

    return cv::boxFilter(image.umat(), target.mat(), -1, s, p);
  }

  if (target.onGPU())
    return cv::boxFilter(image.mat(), target.umat(), -1, s, p);

  cv::boxFilter(image.mat(), target.mat(), -1, s, p);
}

void _blur(Image& image, int k_height, int k_width, Image& target) {
  cv::Size s = cv::Size(2 * k_width + 1, 2 * k_height + 1);
  cv::Point p = cv::Point(-1, -1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::blur(image.umat(), target.umat(), s, p);

    return cv::blur(image.umat(), target.mat(), s, p);
  }

  if (target.onGPU())
    return cv::blur(image.mat(), target.umat(), s, p);

  cv::blur(image.mat(), target.mat(), s, p);
}

void _medianBlur(Image& image, int k_size, Image& target) {
  int s = 2 * k_size + 1;

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::medianBlur(image.umat(), target.umat(), s);

    return cv::medianBlur(image.umat(), target.mat(), s);
  }

  if (target.onGPU())
    return cv::medianBlur(image.mat(), target.umat(), s);

  cv::medianBlur(image.mat(), target.mat(), s);
}

void _sqrBoxFilter(Image& image, int k_height, int k_width, bool normalize,
                   Image& target) {
  cv::Size s = cv::Size(2 * k_width + 1, 2 * k_height + 1);
  cv::Point p = cv::Point(-1, -1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::sqrBoxFilter(image.umat(), target.umat(), -1, s, p, normalize);

    return cv::sqrBoxFilter(image.umat(), target.mat(), -1, s, p, normalize);
  }

  if (target.onGPU())
    return cv::sqrBoxFilter(image.mat(), target.umat(), -1, s, p, normalize);

  cv::sqrBoxFilter(image.mat(), target.mat(), -1, s, p, normalize);
}

void _scharr(Image& image, int dx, int dy, double scale, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::Scharr(image.umat(), target.umat(), -1, dx, dy, scale);

    return cv::Scharr(image.umat(), target.mat(), -1, dx, dy, scale);
  }

  if (target.onGPU())
    return cv::Scharr(image.mat(), target.umat(), -1, dx, dy, scale);

  cv::Scharr(image.mat(), target.mat(), -1, dx, dy, scale);
}

void _sobel(Image& image, int dx, int dy, int k_size, double scale, Image& target) {
  int s = 2 * k_size + 1;

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::Sobel(image.umat(), target.umat(), -1, dx, dy, s, scale);

    return cv::Sobel(image.umat(), target.mat(), -1, dx, dy, s, scale);
  }

  if (target.onGPU())
    return cv::Sobel(image.mat(), target.umat(), -1, dx, dy, s, scale);

  cv::Sobel(image.mat(), target.mat(), -1, dx, dy, s, scale);
}

void _laplacian(Image& image, int k_size, double scale, Image& target) {
  int s = 2 * k_size + 1;

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::Laplacian(image.umat(), target.umat(), -1, s, scale);

    return cv::Laplacian(image.umat(), target.mat(), -1, s, scale);
  }

  if (target.onGPU())
    return cv::Laplacian(image.mat(), target.umat(), -1, s, scale);

  cv::Laplacian(image.mat(), target.mat(), -1, s, scale);
}

void _bilateralFilter(Image& image, int d, double sigma_color, double sigma_space,
                      Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::bilateralFilter(image.umat(), target.umat(), d, sigma_color, sigma_space);

    return cv::bilateralFilter(image.umat(), target.mat(), d, sigma_color, sigma_space);
  }

  if (target.onGPU())
    return cv::bilateralFilter(image.mat(), target.umat(), d, sigma_color, sigma_space);

  cv::bilateralFilter(image.mat(), target.mat(), d, sigma_color, sigma_space);
}

void _adaptiveThreshold(Image& image, double max_value, int method,
                        int threshold_type, int block_size, double C, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::adaptiveThreshold(image.umat(), target.umat(), max_value, method,
                                   threshold_type, block_size, C);

    return cv::adaptiveThreshold(image.umat(), target.mat(), max_value, method,
                                 threshold_type, block_size, C);
  }

  if (target.onGPU())
    return cv::adaptiveThreshold(image.mat(), target.umat(), max_value, method,
                                 threshold_type, block_size, C);

  cv::adaptiveThreshold(image.mat(), target.mat(), max_value, method,
                        threshold_type, block_size, C);
}

double _threshold(Image& image, double thresh, double max_value, int threshold_type,
                  Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::threshold(image.umat(), target.umat(), thresh, max_value,
                           threshold_type);

    return cv::threshold(image.umat(), target.mat(), thresh, max_value,
                         threshold_type);
  }

  if (target.onGPU())
    return cv::threshold(image.mat(), target.umat(), thresh, max_value,
                         threshold_type);

  return cv::threshold(image.mat(), target.mat(), thresh, max_value,
                       threshold_type);
}

arma::Mat< float > _getGaborKernel(int width, int height, double sigma, double theta,
                                   double lambda, double gamma, double psi) {
  arma::Mat< float > out;
  cv::Mat_< float > k;
  k = cv::getGaborKernel(cv::Size(width, height), sigma, theta, lambda, gamma, psi, 6);
  cv2arma(k, out);
  return out;
}

arma::Mat< float > _getStructuringElement(int k_shape, int k_width, int k_height,
                                          double anchor_x, double anchor_y) {
  arma::Mat< float > out;
  cv::Mat_< float > k;
  k = cv::getStructuringElement(k_shape, cv::Size(2 * k_width + 1, 2 * k_height + 1),
                                cv::Point(anchor_x, anchor_y));
  cv2arma(k, out);
  return out;
}

// arma::Mat< float > _getGaussianKernel(int ksize, double sigma) {
//   arma::Mat< float > out;
//   cv::Mat_< float > k;
//   k = cv::getGaussianKernel(ksize, sigma, 6);
//   cv2arma(k, out);
//   return out;
// }

void _pyrDown(Image& image, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::pyrDown(image.umat(), target.umat(), cv::Size(target.umat().cols, target.umat().rows));

    return cv::pyrDown(image.umat(), target.mat(), cv::Size(target.mat().cols, target.mat().rows));
  }

  if (target.onGPU())
    cv::pyrDown(image.mat(), target.umat(), cv::Size(target.umat().cols, target.umat().rows));

  return cv::pyrDown(image.mat(), target.mat(), cv::Size(target.mat().cols, target.mat().rows));
}

void _pyrUp(Image& image, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::pyrUp(image.umat(), target.umat(), cv::Size(target.umat().cols, target.umat().rows));

    return cv::pyrUp(image.umat(), target.mat(), cv::Size(target.mat().cols, target.mat().rows));
  }

  if (target.onGPU())
    cv::pyrUp(image.mat(), target.umat(), cv::Size(target.umat().cols, target.umat().rows));

  return cv::pyrUp(image.mat(), target.mat(), cv::Size(target.mat().cols, target.mat().rows));
}