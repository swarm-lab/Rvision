// To fix: the result is stored as float and loses precision. Use double.
Rcpp::NumericMatrix _findHomography(Rcpp::NumericVector from, Rcpp::NumericVector to,
                                    int method, double ransacReprojThreshold,
                                    const int maxIters, const double confidence) {
  cv::Mat_<cv::Vec2f> fromCV = r2points< float >(from);
  cv::Mat_<cv::Vec2f> toCV = r2points< float >(to);
  cv::Mat mask;
  cv::Mat_<float> warpMatrix;

  warpMatrix = cv::findHomography(fromCV, toCV, method, ransacReprojThreshold,
                                  mask, maxIters, confidence);
  return cv2r(warpMatrix);
}

double _computeECC(Image &image1, Image &image2, Image &mask) {
  if (image1.onGPU()) {
    if (image2.onGPU())
      return cv::computeECC(image1.umat(), image2.umat(), mask.mat());

    return cv::computeECC(image1.umat(), image2.mat(), mask.mat());
  }

  if (image2.onGPU())
    return cv::computeECC(image1.mat(), image2.umat(), mask.mat());

  return cv::computeECC(image1.mat(), image2.mat(), mask.mat());
}

Rcpp::NumericMatrix _findTransformECC(Image &image1, Image &image2,
                                      Rcpp::NumericMatrix warpMatrix, int warpMode,
                                      int count, double eps, Image &mask,
                                      int gaussFiltSize) {
  cv::Mat_<float> CVwarpMatrix = r2cv< float >(warpMatrix);

  if (gaussFiltSize > 0) {
    if (image1.onGPU()) {
      if (image2.onGPU()) {
        cv::findTransformECC(
            image1.umat(), image2.umat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat(), gaussFiltSize);
      } else {
        cv::findTransformECC(
            image1.umat(), image2.mat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat(), gaussFiltSize);
      }
    } else {
      if (image2.onGPU()) {
        cv::findTransformECC(
            image1.mat(), image2.umat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat(), gaussFiltSize);
      } else {
        cv::findTransformECC(
            image1.mat(), image2.mat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat(), gaussFiltSize);
      }
    }
  } else {
    if (image1.onGPU()) {
      if (image2.onGPU()) {
        cv::findTransformECC(
            image1.umat(), image2.umat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat());
      } else {
        cv::findTransformECC(
            image1.umat(), image2.mat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat());
      }
    } else {
      if (image2.onGPU()) {
        cv::findTransformECC(
            image1.mat(), image2.umat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat());
      } else {
        cv::findTransformECC(
            image1.mat(), image2.mat(), CVwarpMatrix, warpMode,
            cv::TermCriteria(cv::TermCriteria::COUNT + cv::TermCriteria::EPS,
                             count, eps),
            mask.mat());
      }
    }
  }

  return cv2r(CVwarpMatrix);
}

// To fix: the result is stored as float and loses precision. Use double.
Rcpp::NumericMatrix _findTransformORB(Image &image1, Image &image2, int warpMode,
                                      int maxFeatures, String descriptorMatcher,
                                      double matchFrac, int homographyMethod) {
  cv::Mat_<float> warpMatrix;

  std::vector<cv::KeyPoint> keypoints1, keypoints2;
  cv::Mat descriptors1, descriptors2;

  cv::Ptr<cv::Feature2D> orb = cv::ORB::create(maxFeatures);

  if (image1.onGPU()) {
    if (image2.onGPU()) {
      orb->detectAndCompute(image1.umat(), cv::Mat(), keypoints1, descriptors1);
      orb->detectAndCompute(image2.umat(), cv::Mat(), keypoints2, descriptors2);
    } else {
      orb->detectAndCompute(image1.umat(), cv::Mat(), keypoints1, descriptors1);
      orb->detectAndCompute(image2.mat(), cv::Mat(), keypoints2, descriptors2);
    }
  } else {
    if (image2.onGPU()) {
      orb->detectAndCompute(image1.mat(), cv::Mat(), keypoints1, descriptors1);
      orb->detectAndCompute(image2.umat(), cv::Mat(), keypoints2, descriptors2);
    } else {
      orb->detectAndCompute(image1.mat(), cv::Mat(), keypoints1, descriptors1);
      orb->detectAndCompute(image2.mat(), cv::Mat(), keypoints2, descriptors2);
    }
  }

  std::vector<cv::DMatch> matches;
  cv::Ptr<cv::DescriptorMatcher> matcher =
      cv::DescriptorMatcher::create(descriptorMatcher);
  matcher->match(descriptors1, descriptors2, matches, cv::Mat());

  std::sort(matches.begin(), matches.end());

  const int numGoodMatches = matches.size() * matchFrac;
  matches.erase(matches.begin() + numGoodMatches, matches.end());

  std::vector<cv::Point2f> points1, points2;

  for (size_t i = 0; i < matches.size(); i++) {
    points1.push_back(keypoints1[matches[i].queryIdx].pt);
    points2.push_back(keypoints2[matches[i].trainIdx].pt);
  }

  if (warpMode == 3)
    warpMatrix = cv::findHomography(points1, points2, homographyMethod);
  else
    warpMatrix =
        cv::estimateAffine2D(points1, points2, cv::noArray(), homographyMethod);

  return cv2r(warpMatrix);
}

// To fix: the result is stored as float and loses precision. Use double.
Rcpp::NumericMatrix _getRotationMatrix2D(Rcpp::NumericVector center, double angle,
                                         double scale) {
  cv::Mat_<float> warpMatrix =
      cv::getRotationMatrix2D(cv::Point2f(center(0), center(1)), angle, scale);
  return cv2r(warpMatrix);
}

void _rotate(Image &image, int rotateCode, Image &target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::rotate(image.umat(), target.umat(), rotateCode);

    return cv::rotate(image.umat(), target.mat(), rotateCode);
  }

  if (target.onGPU())
    return cv::rotate(image.mat(), target.umat(), rotateCode);

  cv::rotate(image.mat(), target.mat(), rotateCode);
}

void _warpAffine(Image &image, Rcpp::NumericMatrix m, int interpMode,
                 int borderType, Rcpp::NumericVector borderColor,
                 Image &target) {
  cv::Mat_<float> warpMatrix = r2cv< float >(m);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::warpAffine(image.umat(), target.umat(), warpMatrix,
                            target.umat().size(), interpMode, borderType,
                            col2Scalar(borderColor));

    return cv::warpAffine(image.umat(), target.mat(), warpMatrix,
                          target.mat().size(), interpMode, borderType,
                          col2Scalar(borderColor));
  }

  if (target.onGPU())
    return cv::warpAffine(image.mat(), target.umat(), warpMatrix,
                          target.umat().size(), interpMode, borderType,
                          col2Scalar(borderColor));

  cv::warpAffine(image.mat(), target.mat(), warpMatrix, target.mat().size(),
                 interpMode, borderType, col2Scalar(borderColor));
}

Rcpp::NumericMatrix _getPerspectiveTransform(Rcpp::NumericMatrix from,
                                             Rcpp::NumericMatrix to) {
  cv::Point2f from_p[] = {
      cv::Point2f(from(0, 0), from(0, 1)), cv::Point2f(from(1, 0), from(1, 1)),
      cv::Point2f(from(2, 0), from(2, 1)), cv::Point2f(from(3, 0), from(3, 1))};

  cv::Point2f to_p[] = {
      cv::Point2f(to(0, 0), to(0, 1)), cv::Point2f(to(1, 0), to(1, 1)),
      cv::Point2f(to(2, 0), to(2, 1)), cv::Point2f(to(3, 0), to(3, 1))};

  // To fix: the result is stored as float and loses precision. Use double.
  cv::Mat_<float> perspMatrix = cv::getPerspectiveTransform(from_p, to_p);
  return cv2r(perspMatrix);
}

Rcpp::NumericMatrix _getAffineTransform(Rcpp::NumericMatrix from,
                                        Rcpp::NumericMatrix to) {
  cv::Point2f from_p[] = {
      cv::Point2f(from(0, 0), from(0, 1)), cv::Point2f(from(1, 0), from(1, 1)),
      cv::Point2f(from(2, 0), from(2, 1)), cv::Point2f(from(3, 0), from(3, 1))};

  cv::Point2f to_p[] = {
      cv::Point2f(to(0, 0), to(0, 1)), cv::Point2f(to(1, 0), to(1, 1)),
      cv::Point2f(to(2, 0), to(2, 1)), cv::Point2f(to(3, 0), to(3, 1))};

  // To fix: the result is stored as float and loses precision. Use double.
  cv::Mat_<float> affineMatrix = cv::getAffineTransform(from_p, to_p);
  return cv2r(affineMatrix);
}

void _warpPerspective(Image &image, Rcpp::NumericMatrix m, int interpMode,
                      int borderType, Rcpp::NumericVector borderColor,
                      Image &target) {
  cv::Mat_<float> warpMatrix = r2cv< float >(m);

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::warpPerspective(image.umat(), target.umat(), warpMatrix,
                                 target.umat().size(), interpMode, borderType,
                                 col2Scalar(borderColor));

    return cv::warpPerspective(image.umat(), target.mat(), warpMatrix,
                               target.mat().size(), interpMode, borderType,
                               col2Scalar(borderColor));
  }

  if (target.onGPU())
    return cv::warpPerspective(image.mat(), target.umat(), warpMatrix,
                               target.umat().size(), interpMode, borderType,
                               col2Scalar(borderColor));

  cv::warpPerspective(image.mat(), target.mat(), warpMatrix,
                      target.mat().size(), interpMode, borderType,
                      col2Scalar(borderColor));
}

void _warpPolar(Image &image, Rcpp::NumericVector center, double maxRadius,
                int flags, Image &target) {
  cv::Point2f c(center(0) - 1, -center(1) + image.nrow());

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::warpPolar(image.umat(), target.umat(), target.umat().size(),
                           c, maxRadius, flags);

    return cv::warpPolar(image.umat(), target.mat(), target.mat().size(), c,
                         maxRadius, flags);
  }

  if (target.onGPU())
    return cv::warpPolar(image.mat(), target.umat(), target.umat().size(), c,
                         maxRadius, flags);

  cv::warpPolar(image.mat(), target.mat(), target.mat().size(), c, maxRadius,
                flags);
}

void _distanceTransform(Image &image, int distanceType, int maskSize,
                        Image &target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::distanceTransform(image.umat(), target.umat(), distanceType,
                                   maskSize, target.umat().type());

    return cv::distanceTransform(image.umat(), target.mat(), distanceType,
                                 maskSize, target.mat().type());
  }

  if (target.onGPU())
    return cv::distanceTransform(image.mat(), target.umat(), distanceType,
                                 maskSize, target.umat().type());

  cv::distanceTransform(image.mat(), target.mat(), distanceType, maskSize,
                        target.mat().type());
}

int _floodFill(Image &image, IntegerVector seedPoint, NumericVector newVal,
               NumericVector loDiff, NumericVector upDiff, int connectivity) {
  int area;

  if (image.onGPU()) {
    area = cv::floodFill(image.umat(), cv::Point(seedPoint(0), seedPoint(1)),
                         col2Scalar(newVal), 0, col2Scalar(loDiff),
                         col2Scalar(upDiff), connectivity);
  } else {
    area = cv::floodFill(image.mat(), cv::Point(seedPoint(0), seedPoint(1)),
                         col2Scalar(newVal), 0, col2Scalar(loDiff),
                         col2Scalar(upDiff), connectivity);
  }

  return area;
}

void _LUT(Image &image, Image &lut, Image &target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::LUT(image.umat(), lut.mat(), target.umat());

    return cv::LUT(image.umat(), lut.mat(), target.mat());
  }

  if (target.onGPU())
    return cv::LUT(image.mat(), lut.mat(), target.umat());

  cv::LUT(image.mat(), lut.mat(), target.mat());
}

void _histEqGRAY(Image &image, Image &target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::equalizeHist(image.umat(), target.umat());

    return cv::equalizeHist(image.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::equalizeHist(image.mat(), target.umat());

  cv::equalizeHist(image.mat(), target.mat());
}

void _histEqBGR(Image &image, Image &target) {
  if (image.onGPU()) {
    cv::UMat ycrcb;
    cv::cvtColor(image.umat(), ycrcb, cv::COLOR_BGR2YCrCb);
    std::vector<cv::UMat> channels;
    cv::split(ycrcb, channels);
    cv::equalizeHist(channels[0], channels[0]);
    cv::merge(channels, ycrcb);

    if (target.onGPU())
      return cv::cvtColor(ycrcb, target.umat(), cv::COLOR_YCrCb2BGR);

    return cv::cvtColor(ycrcb, target.mat(), cv::COLOR_YCrCb2BGR);
  }

  cv::Mat ycrcb;
  cv::cvtColor(image.mat(), ycrcb, cv::COLOR_BGR2YCrCb);
  std::vector<cv::Mat> channels;
  cv::split(ycrcb, channels);
  cv::equalizeHist(channels[0], channels[0]);
  cv::merge(channels, ycrcb);

  if (target.onGPU())
    return cv::cvtColor(ycrcb, target.umat(), cv::COLOR_YCrCb2BGR);

  cv::cvtColor(ycrcb, target.mat(), cv::COLOR_YCrCb2BGR);
}

void _grabCut(Image &image, Image &mask, Rcpp::NumericVector rect,
              Image &bgdModel, Image &fgdModel, int iterCount, int mode) {
  cv::Rect r;
  r.x = rect(0) - 1;
  r.y = -(rect(1) + rect(3)) + image.nrow() + 1;
  r.width = rect(2);
  r.height = rect(3);

  if (image.onGPU()) {
    if (!mask.onGPU() || !bgdModel.onGPU() || !fgdModel.onGPU())
      Rcpp::stop("'image' is on the GPU. 'mask', 'bgdModel', and 'fgdModel' "
                 "should be as well.");

    cv::grabCut(image.umat(), mask.umat(), r, bgdModel.umat(), fgdModel.umat(),
                iterCount, mode);
  } else {
    if (mask.onGPU() || bgdModel.onGPU() || fgdModel.onGPU())
      Rcpp::stop("'image' is on the CPU. 'mask', 'bgdModel', and 'fgdModel' "
                 "should be as well.");

    cv::grabCut(image.mat(), mask.mat(), r, bgdModel.mat(), fgdModel.mat(),
                iterCount, mode);
  }
}

void _vconcat(Image &image1, Image &image2, Image &target) {
  cv::vconcat(image1.mat(), image2.mat(), target.mat());
}

void _hconcat(Image &image1, Image &image2, Image &target) {
  cv::hconcat(image1.mat(), image2.mat(), target.mat());
}

void _reduce(Image &image, int dim, int rtype, Image &target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::reduce(image.umat(), target.umat(), dim, rtype,
                        target.umat().depth());

    return cv::reduce(image.umat(), target.mat(), dim, rtype,
                      target.mat().depth());
  }

  if (target.onGPU())
    return cv::reduce(image.mat(), target.umat(), dim, rtype,
                      target.umat().depth());

  cv::reduce(image.mat(), target.mat(), dim, rtype, target.mat().depth());
}

void _CLAHE(Image &image, double clipLimit, Rcpp::IntegerVector nTiles,
            Image &target) {
  cv::Ptr<cv::CLAHE> clahe = cv::createCLAHE();
  clahe->setClipLimit(clipLimit);
  clahe->setTilesGridSize(cv::Size(nTiles[0], nTiles[1]));

  if (image.onGPU()) {
    if (target.onGPU())
      return clahe->apply(image.umat(), target.umat());

    return clahe->apply(image.umat(), target.mat());
  }

  if (target.onGPU())
    return clahe->apply(image.mat(), target.umat());

  clahe->apply(image.mat(), target.mat());
}