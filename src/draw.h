void _drawRectangles(Image& image, Rcpp::NumericVector pt1_x, Rcpp::NumericVector pt1_y,
                     Rcpp::NumericVector pt2_x, Rcpp::NumericVector pt2_y,
                     Rcpp::NumericMatrix color, Rcpp::IntegerVector thickness) {
  if (image.onGPU()) {
    for (int i = 0; i < pt1_x.size(); i++) {
      cv::rectangle(image.umat(), cv::Point(pt1_x(i), pt1_y(i)),
                    cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
                    thickness(i));
    }
    return;
  }

  for (int i = 0; i < pt1_x.size(); i++) {
    cv::rectangle(image.mat(), cv::Point(pt1_x(i), pt1_y(i)),
                  cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
                  thickness(i));
  }
}

void _drawRotatedRectangles(Image& image, Rcpp::NumericVector x, Rcpp::NumericVector y,
                            Rcpp::NumericVector axis1, Rcpp::NumericVector axis2,
                            Rcpp::NumericVector angle, Rcpp::NumericMatrix color,
                            Rcpp::IntegerVector thickness) {
  cv::RotatedRect rect;
  cv::Point2f vertices[4];
  cv::Point verticesFilled[4];

  if (image.onGPU()) {
    for (int i = 0; i < x.size(); i++) {
      rect = cv::RotatedRect(cv::Point2f(x(i), y(i)), cv::Size2f(axis1(i), axis2(i)), angle(i));
      rect.points(vertices);

      if (thickness(i) > 0) {
        for (int j = 0; j < 4; j++)
          cv::line(image.umat(), vertices[j], vertices[(j+1)%4], col2Scalar(color(_,i)), thickness(i));
      } else {
        for(int j = 0; j < 4; ++j){
          verticesFilled[j] = vertices[j];
        }

        cv::fillConvexPoly(image.umat(), verticesFilled, 4, col2Scalar(color(_,i)));
      }
    }
    return;
  }

  for (int i = 0; i < x.size(); i++) {
    rect = cv::RotatedRect(cv::Point2f(x(i), y(i)), cv::Size2f(axis1(i), axis2(i)), angle(i));
    rect.points(vertices);

    if (thickness(i) > 0) {
      for (int j = 0; j < 4; j++)
        cv::line(image.mat(), vertices[j], vertices[(j+1)%4], col2Scalar(color(_,i)), thickness(i));
    } else {
      for(int j = 0; j < 4; ++j){
        verticesFilled[j] = vertices[j];
      }

      cv::fillConvexPoly(image.mat(), verticesFilled, 4, col2Scalar(color(_,i)));
    }
  }
}

void _drawCircles(Image& image, Rcpp::NumericVector x, Rcpp::NumericVector y,
                  Rcpp::IntegerVector radius, Rcpp::NumericMatrix color,
                  Rcpp::IntegerVector thickness) {
  if (image.onGPU()) {
    for (int i = 0; i < x.size(); i++) {
      cv::circle(image.umat(), cv::Point(x(i), y(i)), radius(i),
                 col2Scalar(color(_,i)), thickness(i));
    }
    return;
  }

  for (int i = 0; i < x.size(); i++) {
    cv::circle(image.mat(), cv::Point(x(i), y(i)), radius(i),
               col2Scalar(color(_,i)), thickness(i));
  }
}

void _drawEllipses(Image& image, Rcpp::NumericVector x, Rcpp::NumericVector y,
                   Rcpp::NumericVector axis1, Rcpp::NumericVector axis2,
                   Rcpp::NumericVector angle, Rcpp::NumericVector start_angle,
                   Rcpp::NumericVector end_angle,
                   Rcpp::NumericMatrix color, Rcpp::IntegerVector thickness) {
  if (image.onGPU()) {
    for (int i = 0; i < x.size(); i++) {
      cv::ellipse(image.umat(), cv::Point(x(i), y(i)), cv::Size(axis1(i), axis2(i)),
                  angle(i), start_angle(i), end_angle(i), col2Scalar(color(_,i)),
                  thickness(i));
    }
    return;
  }

  for (int i = 0; i < x.size(); i++) {
    cv::ellipse(image.mat(), cv::Point(x(i), y(i)), cv::Size(axis1(i), axis2(i)),
                angle(i), start_angle(i), end_angle(i), col2Scalar(color(_,i)),
                thickness(i));
  }
}

void _drawLines(Image& image, Rcpp::NumericVector pt1_x, Rcpp::NumericVector pt1_y,
                Rcpp::NumericVector pt2_x, Rcpp::NumericVector pt2_y,
                Rcpp::NumericMatrix color, Rcpp::IntegerVector thickness) {
  if (image.onGPU()) {
    for (int i = 0; i < pt1_x.size(); i++) {
      cv::line(image.umat(), cv::Point(pt1_x(i), pt1_y(i)),
               cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
               thickness(i));
    }
    return;
  }

  for (int i = 0; i < pt1_x.size(); i++) {
    cv::line(image.mat(), cv::Point(pt1_x(i), pt1_y(i)),
             cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
             thickness(i));
  }
}

// To fix: convert the points with r2points instead of rmat2poly.
void _drawPolyLines(Image& image, Rcpp::List line, bool isClosed,
                    Rcpp::NumericVector color, int thickness) {
  std::vector< std::vector< cv::Point > > lines;

  for (int i = 0; i < line.length(); i++) {
    lines.push_back(rmat2poly(line[i]));
  }

  if (image.onGPU())
    return cv::polylines(image.umat(), lines, isClosed, col2Scalar(color), thickness);

  cv::polylines(image.mat(), lines, isClosed, col2Scalar(color), thickness);
}

void _drawArrows(Image& image, Rcpp::NumericVector pt1_x, Rcpp::NumericVector pt1_y,
                 Rcpp::NumericVector pt2_x, Rcpp::NumericVector pt2_y,
                 Rcpp::NumericVector tip_length, Rcpp::NumericMatrix color,
                 Rcpp::IntegerVector thickness) {
  if (image.onGPU()) {
    for (int i = 0; i < pt1_x.size(); i++) {
      cv::arrowedLine(image.umat(), cv::Point(pt1_x(i), pt1_y(i)),
                      cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
                      thickness(i), 8, 0, tip_length(i));
    }
    return;
  }

  for (int i = 0; i < pt1_x.size(); i++) {
    cv::arrowedLine(image.mat(), cv::Point(pt1_x(i), pt1_y(i)),
                    cv::Point(pt2_x(i), pt2_y(i)), col2Scalar(color(_,i)),
                    thickness(i), 8, 0, tip_length(i));
  }
}

void _drawTexts(Image& image, Rcpp::StringVector text, Rcpp::NumericVector x,
                Rcpp::NumericVector y, Rcpp::IntegerVector font_face,
                Rcpp::NumericVector font_scale, Rcpp::NumericMatrix color,
                Rcpp::IntegerVector thickness, Rcpp::LogicalVector bl_orig) {
  if (image.onGPU()) {
    for (int i = 0; i < x.size(); i++) {
      cv::putText(image.umat(), (std::string)text(i), cv::Point(x(i), y(i)),
                  font_face(i), font_scale(i), col2Scalar(color(_,i)),
                  thickness(i), 8, bl_orig(i));
    }
    return;
  }

  for (int i = 0; i < x.size(); i++) {
    cv::putText(image.mat(), (std::string)text(i), cv::Point(x(i), y(i)),
                font_face(i), font_scale(i), col2Scalar(color(_,i)),
                thickness(i), 8, bl_orig(i));
  }
}

Rcpp::NumericVector _getTextSize(std::string text, int font_face, double font_scale,
                                 int thickness) {
  cv::Size text_size = cv::getTextSize(text, font_face, font_scale, thickness, 0);
  return(Rcpp::NumericVector::create(text_size.height, text_size.width));
}

// To fix: convert the points with r2points instead of rmat2poly.
void _fillPoly(Image& image, Rcpp::List polygon, Rcpp::NumericVector color) {
  std::vector< std::vector<cv::Point> > polygons;

  for (int i = 0; i < polygon.length(); i++) {
    polygons.push_back(rmat2poly(polygon[i]));
  }

  if (image.onGPU())
    return cv::fillPoly(image.umat(), polygons, col2Scalar(color));

  cv::fillPoly(image.mat(), polygons, col2Scalar(color));
}

// To fix: convert the points with r2points instead of rmat2poly.
void _fillConvexPoly(Image& image, Rcpp::IntegerMatrix polygon, Rcpp::NumericVector color) {
  if (image.onGPU())
    return cv::fillConvexPoly(image.umat(), rmat2poly(polygon), col2Scalar(color));

  cv::fillConvexPoly(image.mat(), rmat2poly(polygon), col2Scalar(color));
}

void _inpaint(Image& image, Image& mask, double radius, int method, Image& target) {
  if (image.onGPU()) {
    if (mask.onGPU()) {
      if (target.onGPU())
        return cv::inpaint(image.umat(), mask.umat(), target.umat(), radius, method);

      return cv::inpaint(image.umat(), mask.umat(), target.mat(), radius, method);
    }

    if (target.onGPU())
      return cv::inpaint(image.umat(), mask.mat(), target.umat(), radius, method);

    return cv::inpaint(image.umat(), mask.mat(), target.mat(), radius, method);
  }

  if (mask.onGPU()) {
    if (target.onGPU())
      return cv::inpaint(image.mat(), mask.umat(), target.umat(), radius, method);

    return cv::inpaint(image.mat(), mask.umat(), target.mat(), radius, method);
  }

  if (target.onGPU())
    cv::inpaint(image.mat(), mask.mat(), target.umat(), radius, method);

  cv::inpaint(image.mat(), mask.mat(), target.mat(), radius, method);
}

void _setTo(Image& image, Image& mask, NumericVector color) {
  if (image.onGPU()) {
    if (mask.onGPU()) {
      image.umat().setTo(col2Scalar(color), mask.umat());
      return;
    }

    image.umat().setTo(col2Scalar(color), mask.mat());
    return;
  }

  if (mask.onGPU()) {
    image.mat().setTo(col2Scalar(color), mask.umat());
    return;
  }

  image.mat().setTo(col2Scalar(color), mask.mat());
}