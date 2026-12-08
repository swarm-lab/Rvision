void _compare(Image& image1, Image& image2, int comp, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::compare(image1.umat(), image2.umat(), target.umat(), comp);

      return cv::compare(image1.umat(), image2.umat(), target.mat(), comp);
    }

    if (target.onGPU())
      return cv::compare(image1.umat(), image2.mat(), target.umat(), comp);

    return cv::compare(image1.umat(), image2.mat(), target.mat(), comp);
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::compare(image1.mat(), image2.umat(), target.umat(), comp);

    return cv::compare(image1.mat(), image2.umat(), target.mat(), comp);
  }

  if (target.onGPU())
    return cv::compare(image1.mat(), image2.mat(), target.umat(), comp);

  cv::compare(image1.mat(), image2.mat(), target.mat(), comp);
}

void _compareScalar(Image& image, Rcpp::NumericVector value, int comp, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::compare(image.umat(), col2Scalar(value), target.umat(), comp);

    return cv::compare(image.umat(), col2Scalar(value), target.mat(), comp);
  }

  if (target.onGPU())
    return cv::compare(image.mat(), col2Scalar(value), target.umat(), comp);

  cv::compare(image.mat(), col2Scalar(value), target.mat(), comp);
}

void _inRange(Image& image, Rcpp::NumericVector low, Rcpp::NumericVector up, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::inRange(image.umat(), col2Scalar(low), col2Scalar(up), target.umat());

    return cv::inRange(image.umat(), col2Scalar(low), col2Scalar(up), target.mat());
  }

  if (target.onGPU())
    return cv::inRange(image.mat(), col2Scalar(low), col2Scalar(up), target.umat());

  cv::inRange(image.mat(), col2Scalar(low), col2Scalar(up), target.mat());
}

void _matchTemplate(Image& image, Image& templ, int method, Image& mask, Image& target) {
  if (image.onGPU()) {
    if (templ.onGPU()) {
      if (mask.onGPU()) {
        if (target.onGPU())
          return cv::matchTemplate(image.umat(), templ.umat(), target.umat(), method, mask.umat());

        return cv::matchTemplate(image.umat(), templ.umat(), target.mat(), method, mask.umat());
      }

      if (target.onGPU())
        return cv::matchTemplate(image.umat(), templ.umat(), target.umat(), method, mask.mat());

      return cv::matchTemplate(image.umat(), templ.umat(), target.mat(), method, mask.mat());
    }

    if (mask.onGPU()) {
      if (target.onGPU())
        return cv::matchTemplate(image.umat(), templ.mat(), target.umat(), method, mask.umat());

      return cv::matchTemplate(image.umat(), templ.mat(), target.mat(), method, mask.umat());
    }

    if (target.onGPU())
      return cv::matchTemplate(image.umat(), templ.mat(), target.umat(), method, mask.mat());

    return cv::matchTemplate(image.umat(), templ.mat(), target.mat(), method, mask.mat());
  }

  if (templ.onGPU()) {
    if (mask.onGPU()) {
      if (target.onGPU())
        return cv::matchTemplate(image.mat(), templ.umat(), target.umat(), method, mask.umat());

      return cv::matchTemplate(image.mat(), templ.umat(), target.mat(), method, mask.umat());
    }

    if (target.onGPU())
      return cv::matchTemplate(image.mat(), templ.umat(), target.umat(), method, mask.mat());

    return cv::matchTemplate(image.mat(), templ.umat(), target.mat(), method, mask.mat());
  }

  if (mask.onGPU()) {
    if (target.onGPU())
      return cv::matchTemplate(image.mat(), templ.mat(), target.umat(), method, mask.umat());

    return cv::matchTemplate(image.mat(), templ.mat(), target.mat(), method, mask.umat());
  }

  if (target.onGPU())
    return cv::matchTemplate(image.mat(), templ.mat(), target.umat(), method, mask.mat());

  return cv::matchTemplate(image.mat(), templ.mat(), target.mat(), method, mask.mat());
}

void _matchTemplateNoMask(Image& image, Image& templ, int method, Image& target) {
  if (image.onGPU()) {
    if (templ.onGPU()) {
      if (target.onGPU())
        return cv::matchTemplate(image.umat(), templ.umat(), target.umat(), method, cv::noArray());

      return cv::matchTemplate(image.umat(), templ.umat(), target.mat(), method, cv::noArray());
    }

    if (target.onGPU())
      return cv::matchTemplate(image.umat(), templ.mat(), target.umat(), method, cv::noArray());

    return cv::matchTemplate(image.umat(), templ.mat(), target.mat(), method, cv::noArray());
  }

  if (templ.onGPU()) {
    if (target.onGPU())
      return cv::matchTemplate(image.mat(), templ.umat(), target.umat(), method, cv::noArray());

    return cv::matchTemplate(image.mat(), templ.umat(), target.mat(), method, cv::noArray());
  }

  if (target.onGPU())
    return cv::matchTemplate(image.mat(), templ.mat(), target.umat(), method, cv::noArray());

  cv::matchTemplate(image.mat(), templ.mat(), target.mat(), method, cv::noArray());
}
