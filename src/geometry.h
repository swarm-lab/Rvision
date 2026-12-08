void _resize(Image& image, int height, int width, double fx, double fy,
              int interpolation, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::resize(image.umat(), target.umat(), cv::Size(width, height), fx, fy, interpolation);

    return cv::resize(image.umat(), target.mat(), cv::Size(width, height), fx, fy, interpolation);
  }

  if (target.onGPU())
    return cv::resize(image.mat(), target.umat(), cv::Size(width, height), fx, fy, interpolation);

  cv::resize(image.mat(), target.mat(), cv::Size(width, height), fx, fy, interpolation);
}

void _flip(Image& image, int flipCode, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::flip(image.umat(), target.umat(), flipCode);

    return cv::flip(image.umat(), target.mat(), flipCode);
  }

  if (target.onGPU())
    return cv::flip(image.mat(), target.umat(), flipCode);

  cv::flip(image.mat(), target.mat(), flipCode);
}