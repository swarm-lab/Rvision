void _and(Image &image1, Image &image2, Image &target)
{
  if (image1.onGPU())
  {
    if (image2.onGPU())
    {
      if (target.onGPU())
        return cv::bitwise_and(image1.umat(), image2.umat(), target.umat());

      return cv::bitwise_and(image1.umat(), image2.umat(), target.mat());
    }

    if (target.onGPU())
      return cv::bitwise_and(image1.umat(), image2.mat(), target.umat());

    return cv::bitwise_and(image1.umat(), image2.mat(), target.mat());
  }

  if (image2.onGPU())
  {
    if (target.onGPU())
      return cv::bitwise_and(image1.mat(), image2.umat(), target.umat());

    return cv::bitwise_and(image1.mat(), image2.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::bitwise_and(image1.mat(), image2.mat(), target.umat());

  cv::bitwise_and(image1.mat(), image2.mat(), target.mat());
}

void _andScalar(Image &image, Rcpp::NumericVector value, Image &target)
{
  if (image.onGPU())
  {
    if (target.onGPU())
      return cv::bitwise_and(image.umat(), col2Scalar(value), target.umat());

    return cv::bitwise_and(image.umat(), col2Scalar(value), target.mat());
  }

  if (target.onGPU())
    return cv::bitwise_and(image.mat(), col2Scalar(value), target.umat());

  cv::bitwise_and(image.mat(), col2Scalar(value), target.mat());
}

void _or(Image &image1, Image &image2, Image &target)
{
  if (image1.onGPU())
  {
    if (image2.onGPU())
    {
      if (target.onGPU())
        return cv::bitwise_or(image1.umat(), image2.umat(), target.umat());

      return cv::bitwise_or(image1.umat(), image2.umat(), target.mat());
    }

    if (target.onGPU())
      return cv::bitwise_or(image1.umat(), image2.mat(), target.umat());

    return cv::bitwise_or(image1.umat(), image2.mat(), target.mat());
  }

  if (image2.onGPU())
  {
    if (target.onGPU())
      return cv::bitwise_or(image1.mat(), image2.umat(), target.umat());

    return cv::bitwise_or(image1.mat(), image2.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::bitwise_or(image1.mat(), image2.mat(), target.umat());

  cv::bitwise_or(image1.mat(), image2.mat(), target.mat());
}

void _orScalar(Image &image, Rcpp::NumericVector value, Image &target)
{
  if (image.onGPU())
  {
    if (target.onGPU())
      return cv::bitwise_or(image.umat(), col2Scalar(value), target.umat());

    return cv::bitwise_or(image.umat(), col2Scalar(value), target.mat());
  }

  if (target.onGPU())
    return cv::bitwise_or(image.mat(), col2Scalar(value), target.umat());

  cv::bitwise_or(image.mat(), col2Scalar(value), target.mat());
}

void _not(Image &image, Image &target)
{
  if (image.onGPU())
  {
    if (target.onGPU())
      return cv::bitwise_not(image.umat(), target.umat());

    return cv::bitwise_not(image.umat(), target.mat());
  }

  if (target.onGPU())
    return cv::bitwise_not(image.mat(), target.umat());

  cv::bitwise_not(image.mat(), target.mat());
}

void _findNonZeroNOVAL(cv::InputArray &_src, Rcpp::NumericMatrix &out)
{
  cv::Mat src = _src.getMat();
  int n = cv::countNonZero(src);
  out = Rcpp::NumericMatrix(n, 2);
  Rcpp::colnames(out) = Rcpp::CharacterVector::create("x", "y");

  if (n > 0)
  {
    int depth = src.depth();
    int rows = src.rows, cols = src.cols;
    int k = 0;
    int i;

    for (i = 0; i < rows; i++)
    {
      int j;
      const uchar *ptr8 = src.ptr(i);

      if (depth == CV_8U || depth == CV_8S)
      {
        for (j = 0; j < cols; j++)
        {
          if (ptr8[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            k += 1;
          }
        }
      }
      else if (depth == CV_16U || depth == CV_16S)
      {
        const ushort *ptr16 = (const ushort *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr16[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            k += 1;
          }
        }
      }
      else if (depth == CV_32S)
      {
        const int *ptr32s = (const int *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr32s[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            k += 1;
          }
        }
      }
      else if (depth == CV_32F)
      {
        const float *ptr32f = (const float *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr32f[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            k += 1;
          }
        }
      }
      else
      {
        const double *ptr64f = (const double *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr64f[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            k += 1;
          }
        }
      }

      if (k >= n)
      {
        break;
      }
    }
  }
}

void _findNonZeroVAL(cv::InputArray &_src, Rcpp::NumericMatrix &out)
{
  cv::Mat src = _src.getMat();
  int n = cv::countNonZero(src);
  out = Rcpp::NumericMatrix(n, 3);
  Rcpp::colnames(out) = Rcpp::CharacterVector::create("x", "y", "value");

  if (n > 0)
  {
    int depth = src.depth();
    int rows = src.rows, cols = src.cols;
    int k = 0;
    int i;

    for (i = 0; i < rows; i++)
    {
      int j;
      const uchar *ptr8 = src.ptr(i);

      if (depth == CV_8U || depth == CV_8S)
      {
        for (j = 0; j < cols; j++)
        {
          if (ptr8[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            out(k, 2) = ptr8[j];
            k += 1;
          }
        }
      }
      else if (depth == CV_16U || depth == CV_16S)
      {
        const ushort *ptr16 = (const ushort *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr16[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            out(k, 2) = ptr16[j];
            k += 1;
          }
        }
      }
      else if (depth == CV_32S)
      {
        const int *ptr32s = (const int *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr32s[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            out(k, 2) = ptr32s[j];
            k += 1;
          }
        }
      }
      else if (depth == CV_32F)
      {
        const float *ptr32f = (const float *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr32f[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            out(k, 2) = ptr32f[j];
            k += 1;
          }
        }
      }
      else
      {
        const double *ptr64f = (const double *)ptr8;
        for (j = 0; j < cols; j++)
        {
          if (ptr64f[j] != 0)
          {
            out(k, 0) = j + 1;
            out(k, 1) = -i + rows;
            out(k, 2) = ptr64f[j];
            k += 1;
          }
        }
      }

      if (k >= n)
      {
        break;
      }
    }
  }
}

Rcpp::NumericMatrix _findNonZero(Image &image, bool values)
{
  Rcpp::NumericMatrix out;

  if (values)
  {
    if (image.onGPU())
    {
      _findNonZeroVAL(image.umat(), out);
    }
    else
    {
      _findNonZeroVAL(image.mat(), out);
    }
  }
  else
  {
    if (image.onGPU())
    {
      _findNonZeroNOVAL(image.umat(), out);
    }
    else
    {
      _findNonZeroNOVAL(image.mat(), out);
    }
  }

  return out;
}