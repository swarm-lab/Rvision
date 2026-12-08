void _anisotropicDiffusion(Image& image, float alpha, float K, int niters,
                           Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::ximgproc::anisotropicDiffusion(image.umat(), target.umat(), alpha, K, niters);

    return cv::ximgproc::anisotropicDiffusion(image.umat(), target.mat(), alpha, K, niters);
  }

  if (target.onGPU())
    return cv::ximgproc::anisotropicDiffusion(image.mat(), target.umat(), alpha, K, niters);

  cv::ximgproc::anisotropicDiffusion(image.mat(), target.mat(), alpha, K, niters);
}

void _edgePreservingFilter(Image& image, int d, float threshold, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::ximgproc::edgePreservingFilter(image.umat(), target.umat(), d, threshold);

    return cv::ximgproc::edgePreservingFilter(image.umat(), target.mat(), d, threshold);
  }

  if (target.onGPU())
    return cv::ximgproc::edgePreservingFilter(image.mat(), target.umat(), d, threshold);

  cv::ximgproc::edgePreservingFilter(image.mat(), target.mat(), d, threshold);
}

void _niBlackThreshold(Image& image, double	maxValue, int type, int blockSize,
                       double k, int binarizationMethod, double r, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::ximgproc::niBlackThreshold(image.umat(), target.umat(), maxValue,
                                            type, blockSize, k, binarizationMethod, r);

    return cv::ximgproc::niBlackThreshold(image.umat(), target.mat(), maxValue,
                                          type, blockSize, k, binarizationMethod, r);
  }

  if (target.onGPU())
    return cv::ximgproc::niBlackThreshold(image.mat(), target.umat(), maxValue,
                                          type, blockSize, k, binarizationMethod, r);

  cv::ximgproc::niBlackThreshold(image.mat(), target.mat(), maxValue,
                                 type, blockSize, k, binarizationMethod, r);
}

void _thinning(Image& image, int thinningType, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::ximgproc::thinning(image.umat(), target.umat(), thinningType);

    return cv::ximgproc::thinning(image.umat(), target.mat(), thinningType);
  }

  if (target.onGPU())
    return cv::ximgproc::thinning(image.mat(), target.umat(), thinningType);

  cv::ximgproc::thinning(image.mat(), target.mat(), thinningType);
}