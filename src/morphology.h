void _morph(Image& image, int operation, int k_shape, int k_height, int k_width,
            int iterations, Image& target) {
  cv::Mat k = cv::getStructuringElement(k_shape, cv::Size(2 * k_width + 1, 2 * k_height + 1));
  cv::Point p = cv::Point(-1, -1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::morphologyEx(image.umat(), target.umat(), operation, k, p, iterations);

    return cv::morphologyEx(image.umat(), target.mat(), operation, k, p, iterations);
  }

  if (target.onGPU())
    return cv::morphologyEx(image.mat(), target.umat(), operation, k, p, iterations);

  cv::morphologyEx(image.mat(), target.mat(), operation, k, p, iterations);
}

// To fix: negative kernel values become 0, so "hitmiss" ignores them. Take a
// NumericMatrix and convert it with r2cv to a signed type.
void _morphCustom(Image& image, int operation, Rcpp::RawMatrix kernel,
                  int iterations, Image& target) {
  cv::Mat_<uchar> k(kernel.nrow(), kernel.ncol());

  for (int i = 0; i < kernel.nrow(); i++) {
    for (int j = 0; j < kernel.ncol(); j++) {
      k(i, j) = kernel(i, j);
    }
  }

  cv::Point p = cv::Point(-1, -1);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::morphologyEx(image.umat(), target.umat(), operation, k, p, iterations);

    return cv::morphologyEx(image.umat(), target.mat(), operation, k, p, iterations);
  }

  if (target.onGPU())
    return cv::morphologyEx(image.mat(), target.umat(), operation, k, p, iterations);

  cv::morphologyEx(image.mat(), target.mat(), operation, k, p, iterations);
}
