class Image {
public:
  Image();
  Image(std::string filename);
  Image(cv::Mat inputImage);
  Image(cv::UMat inputImage);
  Image(arma::icube inputArray);
  Image(arma::fcube inputArray);
  Image(Rcpp::IntegerMatrix inputArray);
  Image(Rcpp::NumericMatrix inputArray);
  Image(const Image& image);
  cv::Mat image;
  cv::UMat uimage;
  bool write(std::string outputFile);
  Rcpp::NumericMatrix pget(Rcpp::IntegerVector x, Rcpp::IntegerVector y);
  void pset(Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color);
  Rcpp::NumericVector toR();
  void toGPU(), fromGPU();
  bool GPU;
  Rcpp::NumericVector dim();
  int nrow(), ncol(), nchan();
  std::string depth();
};

Image::Image() : GPU(false) {

}

Image::Image(std::string filename) {
  this->image = cv::imread(filename, cv::IMREAD_UNCHANGED);

  if (!this->image.data) {
    Rcpp::stop("Could not open the image file.");
  }

  this->GPU = false;
}

Image::Image(cv::Mat inputMat) {
  this->image = inputMat;
  this->GPU = false;
}

Image::Image(cv::UMat inputMat) {
  this->uimage = inputMat;
  this->GPU = true;
}

Image::Image(arma::icube inputArray) {
  arma2cv(inputArray, this->image);
  this->GPU = false;
}

Image::Image(arma::fcube inputArray) {
  arma2cv(inputArray, this->image);
  this->GPU = false;
}

Image::Image(Rcpp::IntegerMatrix inputArray) {
  arma::icube tmp = arma::icube(inputArray.begin(), inputArray.nrow(),
                                inputArray.ncol(), 1, false);
  arma2cv(tmp, this->image);
  this->GPU = false;
}

Image::Image(Rcpp::NumericMatrix inputArray) {
  arma::cube tmp = arma::cube(inputArray.begin(), inputArray.nrow(),
                              inputArray.ncol(), 1, false);
  arma2cv(tmp, this->image);
  this->GPU = false;
}

// Copy constructor
Image::Image(const Image& image) {
  image.image.copyTo(this->image);
  image.uimage.copyTo(this->uimage);
  this->GPU = image.GPU;
}

void Image::toGPU() {
  if (!this->GPU) {
    this->image.copyTo(this->uimage);
    this->GPU = true;
  } else {
    Rcpp::warning("The image is already on the GPU.");
  }
}

void Image::fromGPU() {
  if (this->GPU) {
    this->uimage.copyTo(this->image);
    this->GPU = false;
  } else {
    Rcpp::warning("The image is already on the CPU.");
  }
}

bool Image::write(std::string outputFile) {
  if (this->GPU)
    return cv::imwrite(outputFile, this->uimage);

  return cv::imwrite(outputFile, this->image);
}

template <typename F>
void dispatchDepth(int depth, F &&f) {
  switch (depth) {
  case CV_8U:
    f(uchar());
    break;
  case CV_8S:
    f(schar());
    break;
  case CV_16U:
    f(ushort());
    break;
  case CV_16S:
    f(short());
    break;
  case CV_32S:
    f(int());
    break;
  case CV_32F:
    f(float());
    break;
  case CV_64F:
    f(double());
    break;
  default:
    Rcpp::stop("Invalid bit depth.");
  }
}

template <typename T>
void getPixels(const cv::Mat &m, const Rcpp::IntegerVector &x,
               const Rcpp::IntegerVector &y, Rcpp::NumericMatrix &out) {
  const int nch = m.channels();

  for (int i = 0; i < x.length(); ++i) {
    const T *p = m.ptr<T>(m.rows - y[i]) + (x[i] - 1) * nch;
    for (int k = 0; k < nch; ++k)
      out(k, i) = static_cast<double>(p[k]);
  }
}

template <typename T>
void setPixels(cv::Mat &m, const Rcpp::IntegerVector &x,
               const Rcpp::IntegerVector &y, const Rcpp::NumericMatrix &color) {
  const int nch = m.channels();

  for (int i = 0; i < x.length(); ++i) {
    T *p = m.ptr<T>(m.rows - y[i]) + (x[i] - 1) * nch;
    for (int k = 0; k < nch; ++k)
      p[k] = cv::saturate_cast<T>(color(k, i));
  }
}

Rcpp::NumericMatrix Image::pget(Rcpp::IntegerVector x, Rcpp::IntegerVector y) {
  if (this->image.channels() > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  Rcpp::NumericMatrix out(this->image.channels(), x.length());
  dispatchDepth(this->image.depth(), [&](auto t) {
    getPixels<decltype(t)>(this->image, x, y, out);
  });

  return out;
}

void Image::pset(Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color) {
  if (this->image.channels() > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  dispatchDepth(this->image.depth(), [&](auto t) {
    setPixels<decltype(t)>(this->image, x, y, color);
  });
}

Rcpp::NumericVector Image::dim() {
  if (this->GPU)
    return Rcpp::NumericVector::create(this->uimage.rows, this->uimage.cols, this->uimage.channels());

  return Rcpp::NumericVector::create(this->image.rows, this->image.cols, this->image.channels());
}

int Image::nrow() {
  if (this->GPU)
    return this->uimage.rows;

  return this->image.rows;
}

int Image::ncol() {
  if (this->GPU)
    return this->uimage.cols;

  return this->image.cols;
}

int Image::nchan() {
  if (this->GPU)
    return this->uimage.channels();

  return this->image.channels();
}

std::string Image::depth() {
  if (this->GPU)
    return type2str(this->uimage.depth());

  return type2str(this->image.depth());
}

// Fill an R array (column-major, with row 1 at the bottom of the image) from a
// cv::Mat in a single pass. Values are converted to double.
template <typename T, int NC>
void fillR(const cv::Mat &src, double *out) {
  const int nr = src.rows;
  const int nc = src.cols;
  const R_xlen_t plane = static_cast<R_xlen_t>(nr) * nc;

  for (int r = 0; r < nr; ++r) {
    const T *row = src.ptr<T>(r);
    double *dst = out + (nr - 1 - r);
    for (int c = 0; c < nc; ++c) {
      for (int k = 0; k < NC; ++k)
        dst[static_cast<R_xlen_t>(c) * nr + k * plane] =
          static_cast<double>(row[c * NC + k]);
    }
  }
}

template <typename T>
void fillRByChannels(const cv::Mat &src, double *out) {
  switch (src.channels()) {
  case 1:
    fillR<T, 1>(src, out);
    break;
  case 2:
    fillR<T, 2>(src, out);
    break;
  case 3:
    fillR<T, 3>(src, out);
    break;
  case 4:
    fillR<T, 4>(src, out);
    break;
  default:
    Rcpp::stop("Images with more than 4 channels are not supported yet.");
  }
}

Rcpp::NumericVector Image::toR() {
  if (this->GPU)
    Rcpp::stop("Conversion to R array is not available when 'image' is on the GPU.");

  const int nr = this->image.rows;
  const int nc = this->image.cols;
  const int nch = this->image.channels();

  if (nch > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  Rcpp::NumericVector out(Rcpp::no_init(static_cast<R_xlen_t>(nr) * nc * nch));
  out.attr("dim") = Rcpp::IntegerVector::create(nr, nc, nch);
  double *ptr = out.begin();

  switch (this->image.depth()) {
  case CV_8U:
    fillRByChannels<uchar>(this->image, ptr);
    break;
  case CV_8S:
    fillRByChannels<schar>(this->image, ptr);
    break;
  case CV_16U:
    fillRByChannels<ushort>(this->image, ptr);
    break;
  case CV_16S:
    fillRByChannels<short>(this->image, ptr);
    break;
  case CV_32S:
    fillRByChannels<int>(this->image, ptr);
    break;
  case CV_32F:
    fillRByChannels<float>(this->image, ptr);
    break;
  case CV_64F:
    fillRByChannels<double>(this->image, ptr);
    break;
  default:
    Rcpp::stop("Invalid bit depth.");
  }

  return out;
}

void _changeBitDepth(Image& image, int depth, double scale, Image& target) {
  if (image.GPU) {
    if (target.GPU)
      return image.uimage.convertTo(target.uimage, depth, scale);

    return image.uimage.convertTo(target.image, depth, scale);
  }

  if (target.GPU)
    return image.image.convertTo(target.uimage, depth, scale);

  image.image.convertTo(target.image, depth, scale);
}

void _changeColorSpace(Image& image, std::string from, std::string to, Image& target) {
  int code = string2conv(from + "2" + to);

  if (image.GPU) {
    if (target.GPU) {
      cv::cvtColor(image.uimage, target.uimage, code);
      return;
    }

    cv::cvtColor(image.uimage, target.image, code);
    return;
  }

  if (target.GPU) {
    cv::cvtColor(image.image, target.uimage, code);
    return;
  }

  cv::cvtColor(image.image, target.image, code);
}

// Image _cloneImage(Image& image) {
//   return Image(image);
// }

void _cloneImage(Image& image, Image& target) {
  image.image.copyTo(target.image);
  image.uimage.copyTo(target.uimage);
  target.GPU = image.GPU;
}

Rcpp::List _split(Image& image) {
  Rcpp::List out(image.nchan());

  if (image.GPU) {
    std::vector<cv::UMat> channels(image.nchan());
    cv::split(image.uimage, channels);
    for (int i = 0; i < image.nchan(); i++) {
      out[i] = Image(channels[i]);
    }
  } else {
    std::vector<cv::Mat> channels(image.nchan());
    cv::split(image.image, channels);
    for (int i = 0; i < image.nchan(); i++) {
      out[i] = Image(channels[i]);
    }
  }

  return out;
}

void _merge(Rcpp::List& channels, Image& target) {
  if (target.GPU) {
    std::vector<cv::UMat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      if (!as<Image>(channels[i]).GPU)
        Rcpp::stop("All images in x must be on the GPU.");

      tomerge[i] = as<Image>(channels[i]).uimage;
    }
    cv::merge(tomerge, target.uimage);
  } else {
    std::vector<cv::Mat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      if (as<Image>(channels[i]).GPU)
        Rcpp::stop("All images in x must be on the CPU.");

      tomerge[i] = as<Image>(channels[i]).image;
    }
    cv::merge(tomerge, target.image);
  }
}

void _extractChannel(Image& image, int channel, Image& target) {
  if (image.GPU) {
    if (target.GPU)
      return cv::extractChannel(image.uimage, target.uimage, channel);

    return cv::extractChannel(image.uimage, target.image, channel);
  }

  if (target.GPU)
    return cv::extractChannel(image.image, target.uimage, channel);

  cv::extractChannel(image.image, target.image, channel);
}

void _insertChannel(Image& image, int channel, Image& insert) {
  if (image.GPU) {
    if (insert.GPU)
      return cv::insertChannel(insert.uimage, image.uimage, channel);

    return cv::insertChannel(insert.image, image.uimage, channel);
  }

  if (insert.GPU)
    return cv::insertChannel(insert.uimage, image.image, channel);

  cv::insertChannel(insert.image, image.image, channel);
}

Rcpp::List _readMulti(std::string file) {
  std::vector<cv::Mat> mats;
  cv::imreadmulti(file, mats, cv::IMREAD_ANYCOLOR+cv::IMREAD_ANYDEPTH);

  Rcpp::List out(mats.size());

  for (unsigned int i = 0; i < mats.size(); i++) {
    out[i] = Image(mats[i]);
  }

  return out;
}

bool _writeMulti(std::string file, Rcpp::List imgList) {
  std::vector<cv::Mat> mats;
  for (unsigned int i = 0; i < imgList.size(); i++) {
    mats.push_back(as<Image>(imgList[i]).image);
  }

  return cv::imwritemulti(file, mats);
}

void _subimage(Image& image, int x, int y, int width, int height, Image& target) {
  if (image.GPU) {
    if (target.GPU)
      return image.uimage(cv::Rect(x - 1, -(y - 1) + image.nrow() - height, width, height)).copyTo(target.uimage);

    return image.uimage(cv::Rect(x - 1, -(y - 1) + image.nrow() - height, width, height)).copyTo(target.image);
  }

  if (target.GPU)
    return image.image(cv::Rect(x - 1, -(y - 1) + image.nrow() - height, width, height)).copyTo(target.uimage);

  image.image(cv::Rect(x - 1, -(y - 1) + image.nrow() - height, width, height)).copyTo(target.image);
}

void _copyMakeBorder(Image &image, int top, int bottom, int left, int right,
                     int borderType, Rcpp::NumericVector borderColor, Image& target) {
  if (image.GPU) {
    if (target.GPU)
      return cv::copyMakeBorder(image.uimage, target.uimage, top, bottom, left, right,
                                borderType, col2Scalar(borderColor));

    return cv::copyMakeBorder(image.uimage, target.image, top, bottom, left, right,
                              borderType, col2Scalar(borderColor));
  }

  if (target.GPU)
    return cv::copyMakeBorder(image.image, target.uimage, top, bottom, left, right,
                              borderType, col2Scalar(borderColor));

  cv::copyMakeBorder(image.image, target.image, top, bottom, left, right,
                     borderType, col2Scalar(borderColor));
}

Image _zeros(int nrow, int ncol, std::string type) {
  return Image(cv::Mat::zeros(nrow, ncol, str2type(type)));
}

void _repeat(Image& image, int ny, int nx, Image& target) {
  if (image.GPU) {
    if (target.GPU)
      return cv::repeat(image.uimage, ny, nx, target.uimage);

    return cv::repeat(image.uimage, ny, nx, target.image);
  }

  if (target.GPU)
    return cv::repeat(image.image, ny, nx, target.uimage);

  cv::repeat(image.image, ny, nx, target.image);
}

void _randu(Image& image, Rcpp::NumericVector low, Rcpp::NumericVector high) {
  if (image.GPU)
    return cv::randu(image.uimage, col2Scalar(low), col2Scalar(high));

  cv::randu(image.image, col2Scalar(low), col2Scalar(high));
}

void _randn(Image& image, Rcpp::NumericVector mean, Rcpp::NumericVector stddev) {
  if (image.GPU)
    return cv::randn(image.uimage, col2Scalar(mean), col2Scalar(stddev));

  cv::randn(image.image, col2Scalar(mean), col2Scalar(stddev));
}

Image _readHIS(std::string filename) {
  std::ifstream his(filename.c_str(), std::ios::in|std::ios::binary);

  if (!his.is_open()) {
    stop("Error: File cannot be opened.");
  }

  int16_t nrow(0);
  int16_t ncol(0);
  his.seekg(8 * sizeof(int16_t), his.beg);
  his.read(reinterpret_cast<char*>(&nrow), sizeof(int16_t));
  his.seekg(9 * sizeof(int16_t), his.beg);
  his.read(reinterpret_cast<char*>(&ncol), sizeof(int16_t));

  Image out = _zeros(nrow, ncol, "16UC1");
  his.seekg(49 * sizeof(int16_t), his.beg);

  for (int i = 0; i < nrow; ++i) {
    ushort* row_ptr = out.image.ptr<ushort>(nrow - 1 - i);
    for (int j = 0; j < ncol; ++j) {
      his.read(reinterpret_cast<char*>(&row_ptr[j]), sizeof(int16_t));
    }
  }

  his.close();

  return out;
}
