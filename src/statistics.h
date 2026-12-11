Rcpp::NumericVector _sumPx(Image& image) {
  if (image.onGPU())
    return scalar2Col(cv::sum(image.umat()), image.umat().channels());

  return scalar2Col(cv::sum(image.mat()), image.mat().channels());
}

Rcpp::NumericVector _meanPx(Image& image, Image& mask) {
  if (image.onGPU()) {
    if (mask.onGPU())
      return scalar2Col(cv::mean(image.umat(), mask.umat()), image.umat().channels());

    return scalar2Col(cv::mean(image.umat(), mask.mat()), image.umat().channels());
  }

  if (mask.onGPU())
    return scalar2Col(cv::mean(image.mat(), mask.umat()), image.mat().channels());

  return scalar2Col(cv::mean(image.mat(), mask.mat()), image.mat().channels());
}

Rcpp::NumericVector _meanPxNOMASK(Image& image) {
  if (image.onGPU())
    return scalar2Col(cv::mean(image.umat(), cv::noArray()), image.umat().channels());

  return scalar2Col(cv::mean(image.mat(), cv::noArray()), image.mat().channels());
}

int _countNonZero(Image& image) {
  if (image.onGPU())
    return countNonZero(image.umat());

  return countNonZero(image.mat());
}

Rcpp::NumericMatrix _minMaxLoc(Image& image, Image& mask) {
  double minVal, maxVal;
  cv::Point minLoc, maxLoc;
  Rcpp::NumericMatrix out(2, 3);

  if (image.onGPU()) {
    if (mask.onGPU()) {
      cv::minMaxLoc(image.umat(), &minVal, &maxVal, &minLoc, &maxLoc, mask.umat());
    } else {
      cv::minMaxLoc(image.umat(), &minVal, &maxVal, &minLoc, &maxLoc, mask.mat());
    }
  } else {
    if (mask.onGPU()) {
      cv::minMaxLoc(image.mat(), &minVal, &maxVal, &minLoc, &maxLoc, mask.umat());
    } else {
      cv::minMaxLoc(image.mat(), &minVal, &maxVal, &minLoc, &maxLoc, mask.mat());
    }
  }

  out(0, 0) = minVal;
  out(1, 0) = maxVal;
  out(0, 1) = minLoc.x + 1;
  out(1, 1) = maxLoc.x + 1;
  out(0, 2) = -minLoc.y + image.nrow();
  out(1, 2) = -maxLoc.y + image.nrow();

  Rcpp::rownames(out) = Rcpp::CharacterVector::create("min", "max");
  Rcpp::colnames(out) = Rcpp::CharacterVector::create("val", "x", "y");

  return out;
}

double _min(Image& image) {
  double min;
  if (image.onGPU()) {
    cv::minMaxIdx(image.umat(), &min, NULL);
  } else {
    cv::minMaxIdx(image.mat(), &min, NULL);
  }

  return min;
}

double _max(Image& image) {
  double max;
  if (image.onGPU()) {
    cv::minMaxIdx(image.umat(), NULL, &max);
  } else {
    cv::minMaxIdx(image.mat(), NULL, &max);
  }

  return max;
}

void _bitMin(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::min(image1.umat(), image2.umat(), target.umat());

      Rcpp::stop("'target' should be in GPU memory when both 'e1' and 'e2' are.");
      // return cv::min(image1.umat(), image2.umat(), target.mat());
    }

    if (target.onGPU())
      return cv::min(image1.umat(), image2.mat(), target.umat());

    return cv::min(image1.umat(), image2.mat(), target.mat());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::min(image1.mat(), image2.umat(), target.umat());

    return cv::min(image1.mat(), image2.umat(), target.mat());
  }

  if (target.onGPU())
    Rcpp::stop("'target' should be in CPU memory when both 'e1' and 'e2' are.");
  //return cv::min(image1.mat(), image2.mat(), target.umat());

  cv::min(image1.mat(), image2.mat(), target.mat());
}

void _bitMinScalar(Image& image, Rcpp::NumericVector value, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::min(image.umat(), col2Scalar(value), target.umat());

    return cv::min(image.umat(), col2Scalar(value), target.mat());
  }

  if (target.onGPU())
    return cv::min(image.mat(), col2Scalar(value), target.umat());

  cv::min(image.mat(), col2Scalar(value), target.mat());
}

void _bitMax(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::max(image1.umat(), image2.umat(), target.umat());

      Rcpp::stop("'target' should be in GPU memory when both 'e1' and 'e2' are.");
      // return cv::max(image1.umat(), image2.umat(), target.mat());
    }

    if (target.onGPU())
      return cv::max(image1.umat(), image2.mat(), target.umat());

    return cv::max(image1.umat(), image2.mat(), target.mat());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::max(image1.mat(), image2.umat(), target.umat());

    return cv::max(image1.mat(), image2.umat(), target.mat());
  }

  if (target.onGPU())
    Rcpp::stop("'target' should be in CPU memory when both 'e1' and 'e2' are.");
  // return cv::max(image1.mat(), image2.mat(), target.umat());

  cv::max(image1.mat(), image2.mat(), target.mat());
}

void _bitMaxScalar(Image& image, Rcpp::NumericVector value, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::max(image.umat(), col2Scalar(value), target.umat());

    return cv::max(image.umat(), col2Scalar(value), target.mat());
  }

  if (target.onGPU())
    return cv::max(image.mat(), col2Scalar(value), target.umat());

  cv::max(image.mat(), col2Scalar(value), target.mat());
}

Rcpp::NumericMatrix _imhist(Image& image, int nbins, Rcpp::NumericVector range, Image& mask) {
  if (image.onGPU())
    Rcpp::stop("'imhist' does not work with images in GPU memory.");

  cv::Mat_< float > hist(nbins, image.nchan());
  float frange[] = {(float) range[0], (float) range[1]};
  const float* histRange = { frange };
  std::vector<cv::Mat> channels;
  cv::split(image.mat(), channels);

  for (int i = 0; i < image.nchan(); i++) {
    cv::calcHist(&channels[i], 1, 0, mask.mat(), hist.col(i), 1, &nbins, &histRange, true, false);
  }

  Rcpp::NumericMatrix out(nbins, image.nchan());

  for (int i = 0; i < nbins; i++) {
    for (int j = 0; j < image.nchan(); j++) {
      out(i, j) = hist(i, j);
    }
  }

  return out;
}
