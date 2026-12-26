void _plus(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::add(image1.umat(), image2.umat(), target.umat(), cv::noArray(), target.umat().depth());

      return cv::add(image1.umat(), image2.umat(), target.mat(), cv::noArray(), target.mat().depth());
    }

    if (target.onGPU())
      return cv::add(image1.umat(), image2.mat(), target.umat(), cv::noArray(), target.umat().depth());

    return cv::add(image1.umat(), image2.mat(), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::add(image1.mat(), image2.umat(), target.umat(), cv::noArray(), target.umat().depth());

    return cv::add(image1.mat(), image2.umat(), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (target.onGPU())
    return cv::add(image1.mat(), image2.mat(), target.umat(), cv::noArray(), target.umat().depth());

  cv::add(image1.mat(), image2.mat(), target.mat(), cv::noArray(), target.mat().depth());
}

void _plusScalar(Image& image, Rcpp::NumericVector value, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::add(image.umat(), col2Scalar(value), target.umat(), cv::noArray(), target.umat().depth());

    return cv::add(image.umat(), col2Scalar(value), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (target.onGPU())
    return cv::add(image.mat(), col2Scalar(value), target.umat(), cv::noArray(), target.umat().depth());

  cv::add(image.mat(), col2Scalar(value), target.mat(), cv::noArray(), target.mat().depth());
}

void _minus(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::subtract(image1.umat(), image2.umat(), target.umat(), cv::noArray(), target.umat().depth());

      return cv::subtract(image1.umat(), image2.umat(), target.mat(), cv::noArray(), target.mat().depth());
    }

    if (target.onGPU())
      return cv::subtract(image1.umat(), image2.mat(), target.umat(), cv::noArray(), target.umat().depth());

    return cv::subtract(image1.umat(), image2.mat(), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::subtract(image1.mat(), image2.umat(), target.umat(), cv::noArray(), target.umat().depth());

    return cv::subtract(image1.mat(), image2.umat(), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (target.onGPU())
    return cv::subtract(image1.mat(), image2.mat(), target.umat(), cv::noArray(), target.umat().depth());

  cv::subtract(image1.mat(), image2.mat(), target.mat(), cv::noArray(), target.mat().depth());
}

void _minusScalar(Image& image, Rcpp::NumericVector value, bool order, Image& target) {
  if (order) {
    if (image.onGPU()) {
      if (target.onGPU())
        return cv::subtract(image.umat(), col2Scalar(value), target.umat(), cv::noArray(), target.umat().depth());

      return cv::subtract(image.umat(), col2Scalar(value), target.mat(), cv::noArray(), target.mat().depth());
    }

    if (target.onGPU())
      return cv::subtract(image.mat(), col2Scalar(value), target.umat(), cv::noArray(), target.umat().depth());

    return cv::subtract(image.mat(), col2Scalar(value), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::subtract(col2Scalar(value), image.umat(), target.umat(), cv::noArray(), target.umat().depth());

    return cv::subtract(col2Scalar(value), image.umat(), target.mat(), cv::noArray(), target.mat().depth());
  }

  if (target.onGPU())
    return cv::subtract(col2Scalar(value), image.mat(), target.umat(), cv::noArray(), target.umat().depth());

  cv::subtract(col2Scalar(value), image.mat(), target.mat(), cv::noArray(), target.mat().depth());
}

void _multiply(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::multiply(image1.umat(), image2.umat(), target.umat(), 1, target.umat().depth());

      return cv::multiply(image1.umat(), image2.umat(), target.mat(), 1, target.mat().depth());
    }

    if (target.onGPU())
      return cv::multiply(image1.umat(), image2.mat(), target.umat(), 1, target.umat().depth());

    return cv::multiply(image1.umat(), image2.mat(), target.mat(), 1, target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::multiply(image1.mat(), image2.umat(), target.umat(), 1, target.umat().depth());

    return cv::multiply(image1.mat(), image2.umat(), target.mat(), 1, target.mat().depth());
  }

  if (target.onGPU())
    return cv::multiply(image1.mat(), image2.mat(), target.umat(), 1, target.umat().depth());

  cv::multiply(image1.mat(), image2.mat(), target.mat(), 1, target.mat().depth());
}

void _multiplyScalar(Image& image, Rcpp::NumericVector value, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::multiply(image.umat(), col2Scalar(value), target.umat(), 1, target.umat().depth());

    return cv::multiply(image.umat(), col2Scalar(value), target.mat(), 1, target.mat().depth());
  }

  if (target.onGPU())
    return cv::multiply(image.mat(), col2Scalar(value), target.umat(), 1, target.umat().depth());

  cv::multiply(image.mat(), col2Scalar(value), target.mat(), 1, target.mat().depth());
}

void _divide(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::divide(image1.umat(), image2.umat(), target.umat(), 1, target.umat().depth());

      return cv::divide(image1.umat(), image2.umat(), target.mat(), 1, target.mat().depth());
    }

    if (target.onGPU())
      return cv::divide(image1.umat(), image2.mat(), target.umat(), 1, target.umat().depth());

    return cv::divide(image1.umat(), image2.mat(), target.mat(), 1, target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::divide(image1.mat(), image2.umat(), target.umat(), 1, target.umat().depth());

    return cv::divide(image1.mat(), image2.umat(), target.mat(), 1, target.mat().depth());
  }

  if (target.onGPU())
    return cv::divide(image1.mat(), image2.mat(), target.umat(), 1, target.umat().depth());

  cv::divide(image1.mat(), image2.mat(), target.mat(), 1, target.mat().depth());
}

void _divideScalar(Image& image, Rcpp::NumericVector value, bool order, Image& target) {
  if (order) {
    if (image.onGPU()) {
      if (target.onGPU())
        return cv::divide(image.umat(), col2Scalar(value), target.umat(), 1, target.umat().depth());

      return cv::divide(image.umat(), col2Scalar(value), target.mat(), 1, target.mat().depth());
    }

    if (target.onGPU())
      return cv::divide(image.mat(), col2Scalar(value), target.umat(), 1, target.umat().depth());

    return cv::divide(image.mat(), col2Scalar(value), target.mat(), 1, target.mat().depth());
  }

  if (image.onGPU()) {
    if (target.onGPU())
      return cv::divide(col2Scalar(value), image.umat(), target.umat(), 1, target.umat().depth());

    return cv::divide(col2Scalar(value), image.umat(), target.mat(), 1, target.mat().depth());
  }

  if (target.onGPU())
    return cv::divide(col2Scalar(value), image.mat(), target.umat(), 1, target.umat().depth());

  cv::divide(col2Scalar(value), image.mat(), target.mat(), 1, target.mat().depth());
}

void _absdiff(Image& image1, Image& image2, Image& target) {
  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::absdiff(image1.umat(), image2.umat(), target.umat());

      return cv::absdiff(image1.umat(), image2.umat(), target.mat());
    }

    if (target.onGPU())
      return cv::absdiff(image1.umat(), image2.mat(), target.umat());

    return cv::absdiff(image1.umat(), image2.mat(), target.mat());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::absdiff(image1.mat(), image2.umat(), target.umat());

    return cv::absdiff(image1.mat(), image2.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::absdiff(image1.mat(), image2.mat(), target.umat());

  cv::absdiff(image1.mat(), image2.mat(), target.mat());
}

void _absdiffScalar(Image& image, Rcpp::NumericVector value, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::absdiff(image.umat(), col2Scalar(value), target.umat());

    return cv::absdiff(image.umat(), col2Scalar(value), target.mat());
  }

  if (target.onGPU())
    return cv::absdiff(image.mat(), col2Scalar(value), target.umat());

  cv::absdiff(image.mat(), col2Scalar(value), target.mat());
}

void _addWeighted(Image& image1, double alpha, Image& image2, double beta, Image& target) {
  alpha = alpha / (alpha + beta);
  beta = 1 - alpha;

  if (image1.onGPU()) {
    if (image2.onGPU()) {
      if (target.onGPU())
        return cv::addWeighted(image1.umat(), alpha, image2.umat(), beta, 0, target.umat(), target.umat().depth());

      return cv::addWeighted(image1.umat(), alpha, image2.umat(), beta, 0, target.mat(), target.mat().depth());
    }

    if (target.onGPU())
      return cv::addWeighted(image1.umat(), alpha, image2.mat(), beta, 0, target.umat(), target.umat().depth());

    return cv::addWeighted(image1.umat(), alpha, image2.mat(), beta, 0, target.mat(), target.mat().depth());
  }

  if (image2.onGPU()) {
    if (target.onGPU())
      return cv::addWeighted(image1.mat(), alpha, image2.umat(), beta, 0, target.umat(), target.umat().depth());

    return cv::addWeighted(image1.mat(), alpha, image2.umat(), beta, 0, target.mat(), target.mat().depth());
  }

  if (target.onGPU())
    return cv::addWeighted(image1.mat(), alpha, image2.mat(), beta, 0, target.umat(), target.umat().depth());

  cv::addWeighted(image1.mat(), alpha, image2.mat(), beta, 0, target.mat(), target.mat().depth());
}

void _cartToPolar(Image& x, Image& y, Image& magnitude, Image& angle, bool angleInDegrees) {
  if (x.onGPU()) {
    if (y.onGPU()) {
      if (magnitude.onGPU()) {
        if (angle.onGPU())
          return cv::cartToPolar(x.umat(), y.umat(), magnitude.umat(), angle.umat(), angleInDegrees);

        return cv::cartToPolar(x.umat(), y.umat(), magnitude.umat(), angle.mat(), angleInDegrees);
      }

      if (angle.onGPU())
        return cv::cartToPolar(x.umat(), y.umat(), magnitude.mat(), angle.umat(), angleInDegrees);

      return cv::cartToPolar(x.umat(), y.umat(), magnitude.mat(), angle.mat(), angleInDegrees);
    }

    if (magnitude.onGPU()) {
      if (angle.onGPU())
        return cv::cartToPolar(x.umat(), y.mat(), magnitude.umat(), angle.umat(), angleInDegrees);

      return cv::cartToPolar(x.umat(), y.mat(), magnitude.umat(), angle.mat(), angleInDegrees);
    }

    if (angle.onGPU())
      return cv::cartToPolar(x.umat(), y.mat(), magnitude.mat(), angle.umat(), angleInDegrees);

    return cv::cartToPolar(x.umat(), y.mat(), magnitude.mat(), angle.mat(), angleInDegrees);
  }

  if (y.onGPU()) {
    if (magnitude.onGPU()) {
      if (angle.onGPU())
        return cv::cartToPolar(x.mat(), y.umat(), magnitude.umat(), angle.umat(), angleInDegrees);

      return cv::cartToPolar(x.mat(), y.umat(), magnitude.umat(), angle.mat(), angleInDegrees);
    }

    if (angle.onGPU())
      return cv::cartToPolar(x.mat(), y.umat(), magnitude.mat(), angle.umat(), angleInDegrees);

    return cv::cartToPolar(x.mat(), y.umat(), magnitude.mat(), angle.mat(), angleInDegrees);
  }

  if (magnitude.onGPU()) {
    if (angle.onGPU())
      return cv::cartToPolar(x.mat(), y.mat(), magnitude.umat(), angle.umat(), angleInDegrees);

    return cv::cartToPolar(x.mat(), y.mat(), magnitude.umat(), angle.mat(), angleInDegrees);
  }

  if (angle.onGPU())
    return cv::cartToPolar(x.mat(), y.mat(), magnitude.mat(), angle.umat(), angleInDegrees);

  cv::cartToPolar(x.mat(), y.mat(), magnitude.mat(), angle.mat(), angleInDegrees);
}

void _polarToCart(Image& magnitude, Image& angle, Image& x, Image& y, bool angleInDegrees) {
  if (magnitude.onGPU()) {
    if (angle.onGPU()) {
      if (x.onGPU()) {
        if (y.onGPU())
          return cv::polarToCart(magnitude.umat(), angle.umat(), x.umat(), y.umat(), angleInDegrees);

        return cv::polarToCart(magnitude.umat(), angle.umat(), x.umat(), y.mat(), angleInDegrees);
      }

      if (y.onGPU())
        return cv::polarToCart(magnitude.umat(), angle.umat(), x.mat(), y.umat(), angleInDegrees);

      return cv::polarToCart(magnitude.umat(), angle.umat(), x.mat(), y.mat(), angleInDegrees);
    }

    if (x.onGPU()) {
      if (y.onGPU())
        return cv::polarToCart(magnitude.umat(), angle.mat(), x.umat(), y.umat(), angleInDegrees);

      return cv::polarToCart(magnitude.umat(), angle.mat(), x.umat(), y.mat(), angleInDegrees);
    }

    if (y.onGPU())
      return cv::polarToCart(magnitude.umat(), angle.mat(), x.mat(), y.umat(), angleInDegrees);

    return cv::polarToCart(magnitude.umat(), angle.mat(), x.mat(), y.mat(), angleInDegrees);
  }

  if (angle.onGPU()) {
    if (x.onGPU()) {
      if (y.onGPU())
        return cv::polarToCart(magnitude.mat(), angle.umat(), x.umat(), y.umat(), angleInDegrees);

      return cv::polarToCart(magnitude.mat(), angle.umat(), x.umat(), y.mat(), angleInDegrees);
    }

    if (y.onGPU())
      return cv::polarToCart(magnitude.mat(), angle.umat(), x.mat(), y.umat(), angleInDegrees);

    return cv::polarToCart(magnitude.mat(), angle.umat(), x.mat(), y.mat(), angleInDegrees);
  }

  if (x.onGPU()) {
    if (y.onGPU())
      return cv::polarToCart(magnitude.mat(), angle.mat(), x.umat(), y.umat(), angleInDegrees);

    return cv::polarToCart(magnitude.mat(), angle.mat(), x.umat(), y.mat(), angleInDegrees);
  }

  if (y.onGPU())
    return cv::polarToCart(magnitude.mat(), angle.mat(), x.mat(), y.umat(), angleInDegrees);

  cv::polarToCart(magnitude.mat(), angle.mat(), x.mat(), y.mat(), angleInDegrees);
}

void _sqrt(Image& image, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::sqrt(image.umat(), target.umat());

    return cv::sqrt(image.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::sqrt(image.mat(), target.umat());

  cv::sqrt(image.mat(), target.mat());
}

void _exp(Image& image, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::exp(image.umat(), target.umat());

    return cv::exp(image.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::exp(image.mat(), target.umat());

  cv::exp(image.mat(), target.mat());
}

void _log(Image& image, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::log(image.umat(), target.umat());

    return cv::log(image.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::log(image.mat(), target.umat());

  cv::log(image.mat(), target.mat());
}

void _pow(Image& image, double power, Image& target) {
  if (image.onGPU()) {
    if (target.onGPU())
      return cv::pow(image.umat(), power, target.umat());

    return cv::pow(image.umat(), power, target.mat());
  }

  if (target.onGPU())
    return cv::pow(image.mat(), power, target.umat());

  cv::pow(image.mat(), power, target.mat());
}