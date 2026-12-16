void _farneback(Image& image1, Image& image2, double pyr_scale, int levels,
                int winsize, int iterations, int poly_n, double poly_sigma,
                bool use_init, bool Gaussian, Image& target) {
  int flags = 0;

  if (use_init)
    flags += cv::OPTFLOW_USE_INITIAL_FLOW;

  if (Gaussian)
    flags += cv::OPTFLOW_FARNEBACK_GAUSSIAN;

  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU()) {
        cv::calcOpticalFlowFarneback(image1.umat(), image2.umat(), target.umat(), pyr_scale,
                                 levels, winsize, iterations, poly_n, poly_sigma, flags);
        return cv::multiply(target.umat(), cv::Scalar(1, -1), target.umat(), 1, target.umat().depth());
      }

      cv::calcOpticalFlowFarneback(image1.umat(), image2.umat(), target.mat(), pyr_scale,
                               levels, winsize, iterations, poly_n, poly_sigma, flags);
      return cv::multiply(target.mat(), cv::Scalar(1, -1), target.mat(), 1, target.mat().depth());
    }

    if (target.onGPU()) {
      cv::calcOpticalFlowFarneback(image1.umat(), image2.mat(), target.umat(), pyr_scale,
                               levels, winsize, iterations, poly_n, poly_sigma, flags);
      return cv::multiply(target.umat(), cv::Scalar(1, -1), target.umat(), 1, target.umat().depth());
    }

    cv::calcOpticalFlowFarneback(image1.umat(), image2.mat(), target.mat(), pyr_scale,
                             levels, winsize, iterations, poly_n, poly_sigma, flags);
    return cv::multiply(target.mat(), cv::Scalar(1, -1), target.mat(), 1, target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU()) {
      cv::calcOpticalFlowFarneback(image1.mat(), image2.umat(), target.umat(), pyr_scale,
                               levels, winsize, iterations, poly_n, poly_sigma, flags);
      return cv::multiply(target.umat(), cv::Scalar(1, -1), target.umat(), 1, target.umat().depth());
    }

    cv::calcOpticalFlowFarneback(image1.mat(), image2.umat(), target.mat(), pyr_scale,
                             levels, winsize, iterations, poly_n, poly_sigma, flags);
    return cv::multiply(target.mat(), cv::Scalar(1, -1), target.mat(), 1, target.mat().depth());
  }

  if (target.onGPU()) {
    cv::calcOpticalFlowFarneback(image1.mat(), image2.mat(), target.umat(), pyr_scale,
                             levels, winsize, iterations, poly_n, poly_sigma, flags);
    return cv::multiply(target.umat(), cv::Scalar(1, -1), target.umat(), 1, target.umat().depth());
  }

  cv::calcOpticalFlowFarneback(image1.mat(), image2.mat(), target.mat(), pyr_scale,
                           levels, winsize, iterations, poly_n, poly_sigma, flags);
  return cv::multiply(target.mat(), cv::Scalar(1, -1), target.mat(), 1, target.mat().depth());
}
