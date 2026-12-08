void _createHanningWindow(Rcpp::NumericVector winSize, int type, Image &target) {
    cv::createHanningWindow(target.mat(), cv::Size(winSize(0), winSize(1)), type);
}

Rcpp::NumericVector _phaseCorrelate(Image &image1, Image &image2) {
    double response; 
    cv::Point2d shift = cv::phaseCorrelate(image1.mat(), image2.mat(), cv::noArray(), &response);
    return(Rcpp::NumericVector::create(response, shift.x, shift.y));
}

Rcpp::NumericVector _phaseCorrelateWin(Image &image1, Image &image2, Image &window) {
    double response; 
    cv::Point2d shift = cv::phaseCorrelate(image1.mat(), image2.mat(), window.mat(), &response);
    return(Rcpp::NumericVector::create(response, shift.x, shift.y));
}