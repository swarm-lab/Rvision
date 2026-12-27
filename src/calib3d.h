// To fix: cv2r3 reverses the order of the points. Point lists must keep it.
Rcpp::NumericVector _findChessboardCorners(Image &image, int pprow, int ppcol, int flags)
{
  cv::Mat_<cv::Vec2f> cornersCV;

  if (image.onGPU())
  {
    cv::findChessboardCorners(image.umat(), cv::Size(pprow, ppcol), cornersCV, flags);
  }
  else
  {
    cv::findChessboardCorners(image.mat(), cv::Size(pprow, ppcol), cornersCV, flags);
  }

  if (cornersCV.empty())
    return Rcpp::NumericVector(Rcpp::Dimension(0, 0, 0));

  for (int i = 0; i < cornersCV.rows; i++)
  {
    for (int j = 0; j < cornersCV.cols; j++)
    {
      cornersCV(i, j)[0] += 1;
      cornersCV(i, j)[1] = -cornersCV(i, j)[1] + image.nrow();
    }
  }

  return cv2r3< float >(cornersCV);
}

// To fix: r2cv3/cv2r3 reverse the order of the points. Point lists must keep it.
Rcpp::NumericVector _cornerSubPix(Image &image, Rcpp::NumericVector corners,
                                  Rcpp::NumericVector winSize, Rcpp::NumericVector zeroZone,
                                  int maxit, double eps)
{
  cv::TermCriteria termcrit(cv::TermCriteria::COUNT + cv::TermCriteria::EPS, maxit, eps);
  cv::Mat_<cv::Vec2f> cornersCV = r2cv3< float >(corners);

  if (image.onGPU())
  {
    cv::cornerSubPix(image.umat(), cornersCV, cv::Size(winSize(0), winSize(1)),
                     cv::Size(zeroZone(0), zeroZone(1)), termcrit);
  }
  else
  {
    cv::cornerSubPix(image.mat(), cornersCV, cv::Size(winSize(0), winSize(1)),
                     cv::Size(zeroZone(0), zeroZone(1)), termcrit);
  }

  return cv2r3< float >(cornersCV);
}

// When cv2r3 stops reversing point lists, remove the two cv::flip calls below.
// They cancel its reversal.
Rcpp::List _calibrateCameraRO(Rcpp::List refPoints, Rcpp::List imgPoints,
                              Rcpp::NumericVector imgSize, int iFixedPoint,
                              int flags, int maxit, double eps)
{
  cv::TermCriteria termcrit(cv::TermCriteria::COUNT + cv::TermCriteria::EPS, maxit, eps);
  cv::Mat_<double> cameraMatrix, distCoeffs;
  cv::Mat_<cv::Vec<float, 3>> newRefPoints;
  cv::Mat_<cv::Vec<double, 3>> rvecs, tvecs;
  std::vector<std::vector<cv::Point3f>> referencePoints(refPoints.length());
  std::vector<std::vector<cv::Point2f>> imagePoints(imgPoints.length());

  for (uint i = 0; i < refPoints.length(); i++)
  {
    Rcpp::NumericMatrix refTmp = Rcpp::as<Rcpp::NumericMatrix>(refPoints[i]);
    Rcpp::NumericMatrix imgTmp = Rcpp::as<Rcpp::NumericMatrix>(imgPoints[i]);

    for (int j = 0; j < refTmp.nrow(); j++)
    {
      referencePoints[i].push_back(cv::Point3f(refTmp(j, 0), refTmp(j, 1), refTmp(j, 2)));
      imagePoints[i].push_back(cv::Point2f(imgTmp(j, 0) - 1, -imgTmp(j, 1) + imgSize(0)));
    }
  }

  cv::calibrateCameraRO(referencePoints, imagePoints, cv::Size(imgSize(1), imgSize(0)),
                        iFixedPoint, cameraMatrix, distCoeffs, rvecs, tvecs, newRefPoints,
                        flags, termcrit);

  // cv2r3 puts the last row first. Flip first, so that row i is view i.
  cv::flip(rvecs, rvecs, 0);
  cv::flip(tvecs, tvecs, 0);

  Rcpp::NumericVector rvecsOut = cv2r3< double >(rvecs);
  rvecsOut.attr("dim") = Rcpp::Dimension(rvecs.rows, 3);
  Rcpp::NumericVector tvecsOut = cv2r3< double >(tvecs);
  tvecsOut.attr("dim") = Rcpp::Dimension(tvecs.rows, 3);

  if (newRefPoints.rows > 0)
  {
    Rcpp::NumericVector newRefPointsOut = cv2r3< float >(newRefPoints);
    newRefPointsOut.attr("dim") = Rcpp::Dimension(newRefPoints.cols, 3);

    return Rcpp::List::create(Rcpp::Named("camera_matrix") = cv2r(cameraMatrix),
                              Rcpp::Named("dist_coeffs") = cv2r(distCoeffs),
                              Rcpp::Named("r_vecs") = rvecsOut,
                              Rcpp::Named("t_vecs") = tvecsOut,
                              Rcpp::Named("new_ref_points") = newRefPointsOut);
  }
  else
  {
    return Rcpp::List::create(Rcpp::Named("camera_matrix") = cv2r(cameraMatrix),
                              Rcpp::Named("dist_coeffs") = cv2r(distCoeffs),
                              Rcpp::Named("r_vecs") = rvecsOut,
                              Rcpp::Named("t_vecs") = tvecsOut,
                              Rcpp::Named("new_ref_points") = R_NaN);
  }
}

Rcpp::List _getOptimalNewCameraMatrix(Rcpp::NumericMatrix cameraMatrix,
                                      Rcpp::NumericMatrix distCoeffs,
                                      Rcpp::NumericVector imgSize, double alpha,
                                      bool centerPrincipalPoint)
{
  cv::Mat_<double> cameraMatrixCV = r2cv< double >(cameraMatrix);
  cv::Mat_<double> distCoeffsCV = r2cv< double >(distCoeffs);
  cv::Mat_<double> newCameraMatrixCV;
  cv::Rect validPixROI;

  newCameraMatrixCV = cv::getOptimalNewCameraMatrix(cameraMatrixCV, distCoeffsCV,
                                                    cv::Size(imgSize(1), imgSize(0)),
                                                    alpha,
                                                    cv::Size(imgSize(1), imgSize(0)),
                                                    &validPixROI,
                                                    centerPrincipalPoint);

  return Rcpp::List::create(Rcpp::Named("new_camera_matrix") = cv2r(newCameraMatrixCV),
                            Rcpp::Named("roi") =
                                Rcpp::List::create(Rcpp::Named("x") = validPixROI.x + 1,
                                                   Rcpp::Named("y") = static_cast<int>(imgSize(0)) - validPixROI.y - validPixROI.height + 1,
                                                   Rcpp::Named("width") = validPixROI.width,
                                                   Rcpp::Named("height") = validPixROI.height));
}

void _undistort(Image &image, Rcpp::NumericMatrix cameraMatrix, Rcpp::NumericMatrix distCoeffs,
                Rcpp::NumericMatrix newCameraMatrix, Image &target)
{
  cv::Mat_<double> cameraMatrixCV = r2cv< double >(cameraMatrix);
  cv::Mat_<double> distCoeffsCV = r2cv< double >(distCoeffs);
  cv::Mat_<double> newCameraMatrixCV = r2cv< double >(newCameraMatrix);

  if (image.onGPU())
  {
    if (target.onGPU())
      return cv::undistort(image.umat(), target.umat(), cameraMatrixCV, distCoeffsCV, newCameraMatrixCV);

    return cv::undistort(image.umat(), target.mat(), cameraMatrixCV, distCoeffsCV, newCameraMatrixCV);
  }

  if (target.onGPU())
    return cv::undistort(image.mat(), target.umat(), cameraMatrixCV, distCoeffsCV, newCameraMatrixCV);

  cv::undistort(image.mat(), target.mat(), cameraMatrixCV, distCoeffsCV, newCameraMatrixCV);
}

// To fix: r2cv3/cv2r3 reverse the order of the points. Point lists must keep it.
Rcpp::NumericVector _undistortPoints(Rcpp::NumericVector points,
                                     Rcpp::NumericMatrix cameraMatrix,
                                     Rcpp::NumericMatrix distCoeffs,
                                     Rcpp::NumericMatrix newCameraMatrix)
{
  cv::Mat_<cv::Vec2f> pointsCV = r2cv3< float >(points);

  cv::Mat_<double> cameraMatrixCV = r2cv< double >(cameraMatrix);
  cv::Mat_<double> distCoeffsCV = r2cv< double >(distCoeffs);
  cv::Mat_<double> newCameraMatrixCV = r2cv< double >(newCameraMatrix);

  cv::undistortPoints(pointsCV, pointsCV, cameraMatrixCV, distCoeffsCV, cv::noArray(), newCameraMatrixCV);

  return cv2r3< float >(pointsCV);
}

Rcpp::List _initUndistortRectifyMap(Rcpp::NumericMatrix cameraMatrix,
                                    Rcpp::NumericMatrix distCoeffs,
                                    Rcpp::NumericMatrix R,
                                    Rcpp::NumericMatrix newCameraMatrix,
                                    int height, int width)
{
  cv::Mat_<double> cameraMatrixCV = r2cv< double >(cameraMatrix);
  cv::Mat_<double> distCoeffsCV = r2cv< double >(distCoeffs);
  cv::Mat_<double> RCV = r2cv< double >(R);
  cv::Mat_<double> newCameraMatrixCV = r2cv< double >(newCameraMatrix);

  cv::Mat map1, map2;

  cv::initUndistortRectifyMap(cameraMatrixCV, distCoeffsCV, RCV, newCameraMatrixCV,
                          cv::Size(width, height), 5, map1, map2);

  return Rcpp::List::create(
      Rcpp::Named("map1") = Image(map1),
      Rcpp::Named("map2") = Image(map2));
}

void _remap(Image &image, Image &map1, Image &map2, int interpolation,
            int borderMode, Rcpp::NumericVector borderColor, Image &target)
{
  if (image.onGPU())
  {
    if (target.onGPU())
      return cv::remap(image.umat(), target.umat(), map1.mat(), map2.mat(), interpolation, borderMode, col2Scalar(borderColor));

    return cv::remap(image.umat(), target.mat(), map1.mat(), map2.mat(), interpolation, borderMode, col2Scalar(borderColor));
  }

  if (target.onGPU())
    return cv::remap(image.mat(), target.umat(), map1.mat(), map2.mat(), interpolation, borderMode, col2Scalar(borderColor));

  cv::remap(image.mat(), target.mat(), map1.mat(), map2.mat(), interpolation, borderMode, col2Scalar(borderColor));
}