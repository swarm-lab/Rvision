#include <algorithm>
#include <cctype>
#include <variant>
#include <fstream>

bool isPam(const std::string& file) {
  std::string ext = file.substr(file.find_last_of('.') + 1);
  std::transform(ext.begin(), ext.end(), ext.begin(), ::tolower);
  return ext == "pam";
}

// .pam stores colors as RGB, and OpenCV does not swap them
cv::Mat swapPam(const std::string& file, const cv::Mat& m) {
  if (!isPam(file) || (m.channels() != 3 && m.channels() != 4))
    return m;
  const int order[] = {0, 2, 1, 1, 2, 0, 3, 3};
  cv::Mat out(m.size(), m.type());
  cv::mixChannels(&m, 1, &out, 1, order, m.channels());
  return out;
}

class Image {
public:
  Image();
  Image(std::string filename);
  Image(cv::Mat inputImage);
  Image(cv::UMat inputImage);
  Image(Rcpp::IntegerVector inputArray);
  Image(Rcpp::NumericVector inputArray);
  Image(Rcpp::IntegerMatrix inputArray);
  Image(Rcpp::NumericMatrix inputArray);
  Image(const Image& image);
  cv::Mat& mat();
  cv::UMat& umat();
  bool onGPU() const { return this->data_.index() == 1; }
  void cloneTo(Image& target) const;
  bool write(std::string outputFile);
  Rcpp::NumericMatrix pget(Rcpp::IntegerVector x, Rcpp::IntegerVector y);
  void pset(Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color);
  Rcpp::NumericVector toR();
  void toGPU(), fromGPU();
  Rcpp::NumericVector dim();
  int nrow(), ncol(), nchan();
  std::string depth();

private:
  std::variant<cv::Mat, cv::UMat> data_;
};

cv::Mat& Image::mat() {
  cv::Mat* m = std::get_if<cv::Mat>(&this->data_);
  if (!m)
    Rcpp::stop("This operation needs the image on the CPU. Call fromGPU() first.");
  return *m;
}

cv::UMat& Image::umat() {
  cv::UMat* m = std::get_if<cv::UMat>(&this->data_);
  if (!m)
    Rcpp::stop("This operation needs the image on the GPU. Call toGPU() first.");
  return *m;
}

Image::Image() {

}

Image::Image(std::string filename) {
  cv::Mat tmp = cv::imread(filename, cv::IMREAD_UNCHANGED);

  if (!tmp.data) {
    Rcpp::stop("'...' must be the path to a readable image file. Could not open '%s'.", filename);
  }

  this->data_.emplace<cv::Mat>(swapPam(filename, tmp));
}

Image::Image(cv::Mat inputMat) {
  this->data_.emplace<cv::Mat>(inputMat);
}

Image::Image(cv::UMat inputMat) {
  this->data_.emplace<cv::UMat>(inputMat);
}

Image::Image(Rcpp::IntegerVector inputArray) {
  this->data_.emplace<cv::Mat>(r2cv3<int, INTSXP>(inputArray));
}

Image::Image(Rcpp::NumericVector inputArray) {
  this->data_.emplace<cv::Mat>(r2cv3<float, REALSXP>(inputArray));
}

Image::Image(Rcpp::IntegerMatrix inputArray) {
  this->data_.emplace<cv::Mat>(
      r2cv3<int, INTSXP>(inputArray, inputArray.nrow(), inputArray.ncol(), 1));
}

Image::Image(Rcpp::NumericMatrix inputArray) {
  this->data_.emplace<cv::Mat>(
      r2cv3<double, REALSXP>(inputArray, inputArray.nrow(), inputArray.ncol(), 1));
}

// Copy constructor
Image::Image(const Image& image) {
  image.cloneTo(*this);
}

void Image::cloneTo(Image& target) const {
  if (this->onGPU()) {
    cv::UMat copy;
    std::get<cv::UMat>(this->data_).copyTo(copy);
    target.data_.emplace<cv::UMat>(std::move(copy));
  } else {
    cv::Mat copy;
    std::get<cv::Mat>(this->data_).copyTo(copy);
    target.data_.emplace<cv::Mat>(std::move(copy));
  }
}

void Image::toGPU() {
  if (this->onGPU()) {
    Rcpp::warning("The image is already on the GPU.");
    return;
  }

  cv::UMat gpu;
  this->mat().copyTo(gpu);
  this->data_.emplace<cv::UMat>(std::move(gpu));
}

void Image::fromGPU() {
  if (!this->onGPU()) {
    Rcpp::warning("The image is already on the CPU.");
    return;
  }

  cv::Mat cpu;
  this->umat().copyTo(cpu);
  this->data_.emplace<cv::Mat>(std::move(cpu));
}

// OpenCV cannot read a .pam file back without its tuple type
std::vector<int> writeParams(const std::string& file, int channels) {
  if (isPam(file)) {
    if (channels == 1) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_GRAYSCALE};
    if (channels == 3) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_RGB};
    if (channels == 4) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_RGB_ALPHA};
  }
  return {};
}

bool Image::write(std::string outputFile) {
  try {
    cv::Mat m = this->onGPU() ? this->umat().getMat(cv::ACCESS_READ) : this->mat();
    return cv::imwrite(outputFile, swapPam(outputFile, m), writeParams(outputFile, m.channels()));
  } catch (const cv::Exception&) {
    return false;
  }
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
  if (this->mat().channels() > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  Rcpp::NumericMatrix out(this->mat().channels(), x.length());
  dispatchDepth(this->mat().depth(), [&](auto t) {
    getPixels<decltype(t)>(this->mat(), x, y, out);
  });

  return out;
}

void Image::pset(Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color) {
  if (this->mat().channels() > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  dispatchDepth(this->mat().depth(), [&](auto t) {
    setPixels<decltype(t)>(this->mat(), x, y, color);
  });
}

inline cv::_InputArray inArr(Image &im) {
  return im.onGPU() ? cv::_InputArray(im.umat()) : cv::_InputArray(im.mat());
}

inline cv::_OutputArray outArr(Image &im) {
  return im.onGPU() ? cv::_OutputArray(im.umat()) : cv::_OutputArray(im.mat());
}

inline cv::_InputOutputArray ioArr(Image &im) {
  return im.onGPU() ? cv::_InputOutputArray(im.umat()) : cv::_InputOutputArray(im.mat());
}

Rcpp::NumericVector Image::dim() {
  const cv::_InputArray a = inArr(*this);
  return Rcpp::NumericVector::create(a.rows(), a.cols(), a.channels());
}

int Image::nrow() {
  return inArr(*this).rows();
}

int Image::ncol() {
  return inArr(*this).cols();
}

int Image::nchan() {
  return inArr(*this).channels();
}

std::string Image::depth() {
  return type2str(inArr(*this).depth());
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
  if (this->onGPU())
    Rcpp::stop("Conversion to R array is not available when 'image' is on the GPU.");

  const int nr = this->mat().rows;
  const int nc = this->mat().cols;
  const int nch = this->mat().channels();

  if (nch > 4)
    Rcpp::stop("Images with more than 4 channels are not supported yet.");

  Rcpp::NumericVector out(Rcpp::no_init(static_cast<R_xlen_t>(nr) * nc * nch));
  out.attr("dim") = Rcpp::IntegerVector::create(nr, nc, nch);
  double *ptr = out.begin();

  switch (this->mat().depth()) {
  case CV_8U:
    fillRByChannels<uchar>(this->mat(), ptr);
    break;
  case CV_8S:
    fillRByChannels<schar>(this->mat(), ptr);
    break;
  case CV_16U:
    fillRByChannels<ushort>(this->mat(), ptr);
    break;
  case CV_16S:
    fillRByChannels<short>(this->mat(), ptr);
    break;
  case CV_32S:
    fillRByChannels<int>(this->mat(), ptr);
    break;
  case CV_32F:
    fillRByChannels<float>(this->mat(), ptr);
    break;
  case CV_64F:
    fillRByChannels<double>(this->mat(), ptr);
    break;
  default:
    Rcpp::stop("Invalid bit depth.");
  }

  return out;
}

void _changeBitDepth(Image& image, int depth, double scale, Image& target) {
  if (image.onGPU())
    return image.umat().convertTo(outArr(target), depth, scale);

  image.mat().convertTo(outArr(target), depth, scale);
}

void _changeColorSpace(Image& image, std::string from, std::string to, Image& target) {
  cv::cvtColor(inArr(image), outArr(target), string2conv(from + "2" + to));
}

void _cloneImage(Image& image, Image& target) {
  image.cloneTo(target);
}

bool _write(Image& image, std::string outputFile) {
  return image.write(outputFile);
}

Rcpp::NumericMatrix _pget(Image& image, Rcpp::IntegerVector x, Rcpp::IntegerVector y) {
  return image.pget(x, y);
}

void _pset(Image& image, Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color) {
  image.pset(x, y, color);
}

void _toGPU(Image& image) { image.toGPU(); }

void _fromGPU(Image& image) { image.fromGPU(); }

Rcpp::List _split(Image& image) {
  Rcpp::List out(image.nchan());

  if (image.onGPU()) {
    std::vector<cv::UMat> channels(image.nchan());
    cv::split(image.umat(), channels);
    for (int i = 0; i < image.nchan(); i++) {
      out[i] = Image(channels[i]);
    }
  } else {
    std::vector<cv::Mat> channels(image.nchan());
    cv::split(image.mat(), channels);
    for (int i = 0; i < image.nchan(); i++) {
      out[i] = Image(channels[i]);
    }
  }

  return out;
}

void _merge(Rcpp::List& channels, Image& target) {
  if (target.onGPU()) {
    std::vector<cv::UMat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      if (!Rcpp::as<Image>(channels[i]).onGPU())
        Rcpp::stop("All images in x must be on the GPU.");

      tomerge[i] = Rcpp::as<Image>(channels[i]).umat();
    }
    cv::merge(tomerge, target.umat());
  } else {
    std::vector<cv::Mat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      if (Rcpp::as<Image>(channels[i]).onGPU())
        Rcpp::stop("All images in x must be on the CPU.");

      tomerge[i] = Rcpp::as<Image>(channels[i]).mat();
    }
    cv::merge(tomerge, target.mat());
  }
}

void _extractChannel(Image& image, int channel, Image& target) {
  cv::extractChannel(inArr(image), outArr(target), channel);
}

void _insertChannel(Image& image, int channel, Image& insert) {
  cv::insertChannel(inArr(insert), ioArr(image), channel);
}

Rcpp::List _readMulti(std::string file) {
  std::vector<cv::Mat> mats;
  cv::imreadmulti(file, mats, cv::IMREAD_UNCHANGED);

  Rcpp::List out(mats.size());

  for (unsigned int i = 0; i < mats.size(); i++) {
    out[i] = Image(swapPam(file, mats[i]));
  }

  return out;
}

bool _writeMulti(std::string file, Rcpp::List imgList) {
  std::vector<cv::Mat> mats;
  for (unsigned int i = 0; i < imgList.size(); i++) {
    mats.push_back(swapPam(file, Rcpp::as<Image>(imgList[i]).mat()));
  }

  try {
    return cv::imwritemulti(file, mats, writeParams(file, mats.empty() ? 0 : mats[0].channels()));
  } catch (const cv::Exception&) {
    return false;
  }
}

void _subimage(Image& image, int x, int y, int width, int height, Image& target) {
  const cv::Rect roi(x - 1, -(y - 1) + image.nrow() - height, width, height);

  if (image.onGPU())
    return image.umat()(roi).copyTo(outArr(target));

  image.mat()(roi).copyTo(outArr(target));
}

void _copyMakeBorder(Image &image, int top, int bottom, int left, int right,
                     int borderType, Rcpp::NumericVector borderColor, Image& target) {
  if (&image == &target && image.onGPU()) {
    cv::UMat src = image.umat().clone();
    cv::copyMakeBorder(src, target.umat(), top, bottom, left, right,
                       borderType, col2Scalar(borderColor));
    return;
  }
  cv::copyMakeBorder(inArr(image), outArr(target), top, bottom, left, right,
                     borderType, col2Scalar(borderColor));
}

Image _zeros(int nrow, int ncol, std::string type) {
  return Image(cv::Mat::zeros(nrow, ncol, str2type(type)));
}

void _repeat(Image& image, int ny, int nx, Image& target) {
  cv::repeat(inArr(image), ny, nx, outArr(target));
}

void _randu(Image& image, Rcpp::NumericVector low, Rcpp::NumericVector high) {
  cv::randu(ioArr(image), col2Scalar(low), col2Scalar(high));
}

void _randn(Image& image, Rcpp::NumericVector mean, Rcpp::NumericVector stddev) {
  cv::randn(ioArr(image), col2Scalar(mean), col2Scalar(stddev));
}

Image _readHIS(std::string filename) {
  std::ifstream his(filename.c_str(), std::ios::in|std::ios::binary);

  if (!his.is_open()) {
    Rcpp::stop("Error: File cannot be opened.");
  }

  int16_t nrow(0);
  int16_t ncol(0);
  uint16_t header_size(0);
  his.seekg(5 * sizeof(int16_t), his.beg);
  his.read(reinterpret_cast<char*>(&header_size), sizeof(uint16_t));
  his.seekg(8 * sizeof(int16_t), his.beg);
  his.read(reinterpret_cast<char*>(&nrow), sizeof(int16_t));
  his.seekg(9 * sizeof(int16_t), his.beg);
  his.read(reinterpret_cast<char*>(&ncol), sizeof(int16_t));

  Image out = _zeros(nrow, ncol, "16UC1");
  his.seekg(68 + header_size, his.beg);

  for (int i = 0; i < nrow; ++i) {
    ushort* row_ptr = out.mat().ptr<ushort>(nrow - 1 - i);
    for (int j = 0; j < ncol; ++j) {
      his.read(reinterpret_cast<char*>(&row_ptr[j]), sizeof(int16_t));
    }
  }

  his.close();

  return out;
}
