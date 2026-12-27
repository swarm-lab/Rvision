#include <algorithm>
#include <cctype>
#include <variant>
#include <fstream>

// Intent: true if the file name has the extension .pam, in any letter case. It
// looks only at the name.
bool isPam(const std::string& file) {
  std::string ext = file.substr(file.find_last_of('.') + 1);
  std::transform(ext.begin(), ext.end(), ext.begin(), ::tolower);
  return ext == "pam";
}

class Image {
public:
  Image();
  Image(std::string filename);
  Image(cv::Mat inputImage);
  Image(cv::UMat inputImage);
  Image(SEXP inputArray, std::string bitdepth);
  // An image is never copied: hand it over with Rcpp::object<Image> or a
  // reference. Use cloneTo() for a copy of the pixels.
  Image(const Image&) = delete;
  Image& operator=(const Image&) = delete;
  cv::Mat& mat();
  cv::UMat& umat();
  // Intent: true if the pixels are in GPU memory (cv::UMat), false if they are
  // in CPU memory (cv::Mat).
  bool onGPU() const { return std::holds_alternative<cv::UMat>(this->data_); }
  void cloneTo(Image& target) const;
  bool write(std::string outputFile);
  Rcpp::NumericMatrix pget(Rcpp::IntegerVector x, Rcpp::IntegerVector y);
  void pset(Rcpp::IntegerVector x, Rcpp::IntegerVector y, Rcpp::NumericMatrix color);
  Rcpp::NumericVector toR();
  void toGPU(), fromGPU();
  Rcpp::IntegerVector dim();
  int nrow(), nchan();
  std::string depth();

private:
  std::variant<cv::Mat, cv::UMat> data_;
};

// Intent: the CPU pixels, without a copy. It stops for an image on the GPU and
// never moves the pixels.
cv::Mat& Image::mat() {
  cv::Mat* m = std::get_if<cv::Mat>(&this->data_);
  if (!m)
    Rcpp::stop("This operation needs the image on the CPU. Call fromGPU() first.");
  return *m;
}

// Intent: the GPU pixels, without a copy. It stops for an image on the CPU and
// never moves the pixels.
cv::UMat& Image::umat() {
  cv::UMat* m = std::get_if<cv::UMat>(&this->data_);
  if (!m)
    Rcpp::stop("This operation needs the image on the GPU. Call toGPU() first.");
  return *m;
}

// Intent: an image with no pixels, used as an output that OpenCV fills. R does
// not accept it as an Image until it has pixels.
Image::Image() {

}

// Intent: read an image file with the depth and channels that OpenCV returns for
// it, in BGR(A) order. OpenCV decides, so a gray + alpha PNG has 4 channels.
Image::Image(std::string filename) {
  cv::Mat tmp = cv::imread(filename, cv::IMREAD_UNCHANGED);

  if (!tmp.data) {
    Rcpp::stop("'...' must be the path to a readable image file. Could not open '%s'.", filename);
  }

  this->data_.emplace<cv::Mat>(tmp);
}

// Intent: wrap an OpenCV result as an image. The pixels are shared, not copied,
// so the caller must not change the Mat afterwards.
Image::Image(cv::Mat inputMat) {
  this->data_.emplace<cv::Mat>(inputMat);
}

Image::Image(cv::UMat inputMat) {
  this->data_.emplace<cv::UMat>(inputMat);
}

// Copy a matrix or a 3-D array to an image of the given depth.
template <int RTYPE>
cv::Mat r2image(const Rcpp::Vector<RTYPE> &src, int depth) {
  Rcpp::IntegerVector dim = src.attr("dim");
  const int ns = dim.length() == 3 ? dim[2] : 1;
  cv::Mat out;

  dispatchDepth(depth, [&](auto t) {
    out = r2cv3<decltype(t), RTYPE>(src, dim[0], dim[1], ns);
  });

  return out;
}

// Intent: build an image of depth 'bitdepth' from an integer or double matrix or
// 3-D array. R checks the type and the dimensions.
Image::Image(SEXP inputArray, std::string bitdepth) {
  const int depth = str2depth(bitdepth);

  if (TYPEOF(inputArray) == INTSXP)
    this->data_.emplace<cv::Mat>(r2image<INTSXP>(inputArray, depth));
  else
    this->data_.emplace<cv::Mat>(r2image<REALSXP>(inputArray, depth));
}

// Intent: move the pixels to GPU memory, unchanged. It warns and does nothing
// for an image that is already there.
void Image::toGPU() {
  if (this->onGPU()) {
    Rcpp::warning("The image is already on the GPU.");
    return;
  }

  cv::UMat gpu;
  this->mat().copyTo(gpu);
  this->data_.emplace<cv::UMat>(std::move(gpu));
}

// Intent: move the pixels to CPU memory, unchanged. It warns and does nothing
// for an image that is already there.
void Image::fromGPU() {
  if (!this->onGPU()) {
    Rcpp::warning("The image is already on the CPU.");
    return;
  }

  cv::Mat cpu;
  this->umat().copyTo(cpu);
  this->data_.emplace<cv::Mat>(std::move(cpu));
}

// Intent: the tuple type of a .pam file with 1, 3 or 4 channels. Without it,
// OpenCV cannot read back 4-channel or 16-bit files. Nothing for other files.
std::vector<int> writeParams(const std::string& file, int channels) {
  if (isPam(file)) {
    if (channels == 1) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_GRAYSCALE};
    if (channels == 3) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_RGB};
    if (channels == 4) return {cv::IMWRITE_PAM_TUPLETYPE, cv::IMWRITE_PAM_FORMAT_RGB_ALPHA};
  }
  return {};
}

// Intent: write the image in the format of the file extension, without changing
// it. False if OpenCV cannot write it, which can delete an existing file.
bool Image::write(std::string outputFile) {
  try {
    cv::Mat m = this->onGPU() ? this->umat().getMat(cv::ACCESS_READ) : this->mat();
    return cv::imwrite(outputFile, m, writeParams(outputFile, m.channels()));
  } catch (const cv::Exception&) {
    return false;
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

// Intent: an image as a read-only input of an OpenCV function, on the device
// that holds its pixels. No copy.
inline cv::_InputArray inArr(Image &im) {
  return im.onGPU() ? cv::_InputArray(im.umat()) : cv::_InputArray(im.mat());
}

// Intent: an image as the output of an OpenCV function, on the device that
// holds its pixels. OpenCV replaces the buffer if the size or type differ, so R
// must check a 'target' before the call.
inline cv::_OutputArray outArr(Image &im) {
  return im.onGPU() ? cv::_OutputArray(im.umat()) : cv::_OutputArray(im.mat());
}

// Intent: an image that an OpenCV function reads and changes in place, on the
// device that holds its pixels. No copy.
inline cv::_InputOutputArray ioArr(Image &im) {
  return im.onGPU() ? cv::_InputOutputArray(im.umat()) : cv::_InputOutputArray(im.mat());
}

// Intent: copy the pixels into 'target', which stays on its device. An empty
// 'target' takes the device of the image. The two share no memory afterward.
void Image::cloneTo(Image& target) const {
  if (target.nrow() == 0 && this->onGPU())
    target.data_.emplace<cv::UMat>();

  std::visit([&](const auto& src) { src.copyTo(outArr(target)); }, this->data_);
}

// Intent: rows, columns and channels as integers. CPU or GPU, no copy.
Rcpp::IntegerVector Image::dim() {
  const cv::_InputArray a = inArr(*this);
  return Rcpp::IntegerVector::create(a.rows(), a.cols(), a.channels());
}

// Intent: the height of the image in pixels, 0 for an empty image. CPU or GPU.
int Image::nrow() {
  return inArr(*this).rows();
}

// Intent: the number of channels of the image. CPU or GPU, no copy.
int Image::nchan() {
  return inArr(*this).channels();
}

// Intent: the bit depth as a string such as "8U". CPU or GPU, no copy. It stops
// for a depth that Rvision does not handle.
std::string Image::depth() {
  return depth2str(inArr(*this).depth());
}

Rcpp::NumericVector Image::toR() {
  if (this->onGPU())
    Rcpp::stop("Conversion to R array is not available when 'image' is on the GPU.");

  return cv2r3(this->mat());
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
      out[i] = Rcpp::object<Image>(new Image(channels[i]));
    }
  } else {
    std::vector<cv::Mat> channels(image.nchan());
    cv::split(image.mat(), channels);
    for (int i = 0; i < image.nchan(); i++) {
      out[i] = Rcpp::object<Image>(new Image(channels[i]));
    }
  }

  return out;
}

void _merge(Rcpp::List& channels, Image& target) {
  if (target.onGPU()) {
    std::vector<cv::UMat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      Image* channel = Rcpp::as<Image*>(channels[i]);
      if (!channel->onGPU())
        Rcpp::stop("All images in x must be on the GPU.");

      tomerge[i] = channel->umat();
    }
    cv::merge(tomerge, target.umat());
  } else {
    std::vector<cv::Mat> tomerge(channels.size());
    for (int i = 0; i < channels.size(); i++) {
      Image* channel = Rcpp::as<Image*>(channels[i]);
      if (channel->onGPU())
        Rcpp::stop("All images in x must be on the CPU.");

      tomerge[i] = channel->mat();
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
    out[i] = Rcpp::object<Image>(new Image(mats[i]));
  }

  return out;
}

// To fix: a failed cv::imwritemulti() probably deletes an existing file, as
// cv::imwrite() does (not tested). See write.Image().
bool _writeMulti(std::string file, Rcpp::List imgList) {
  std::vector<cv::Mat> mats;
  for (unsigned int i = 0; i < imgList.size(); i++) {
    mats.push_back(Rcpp::as<Image*>(imgList[i])->mat());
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
                       borderType, r2scalar(borderColor));
    return;
  }
  cv::copyMakeBorder(inArr(image), outArr(target), top, bottom, left, right,
                     borderType, r2scalar(borderColor));
}

Rcpp::object<Image> _zeros(int nrow, int ncol, std::string bitdepth, int nchan) {
  return Rcpp::object<Image>(
      new Image(cv::Mat::zeros(nrow, ncol, CV_MAKETYPE(str2depth(bitdepth), nchan))));
}

void _repeat(Image& image, int ny, int nx, Image& target) {
  cv::repeat(inArr(image), ny, nx, outArr(target));
}

void _randu(Image& image, Rcpp::NumericVector low, Rcpp::NumericVector high) {
  cv::randu(ioArr(image), r2scalar(low), r2scalar(high));
}

void _randn(Image& image, Rcpp::NumericVector mean, Rcpp::NumericVector stddev) {
  cv::randn(ioArr(image), r2scalar(mean), r2scalar(stddev));
}

Rcpp::object<Image> _readHIS(std::string filename) {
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

  cv::Mat out = cv::Mat::zeros(nrow, ncol, CV_16UC1);
  his.seekg(68 + header_size, his.beg);

  for (int i = 0; i < nrow; ++i) {
    ushort* row_ptr = out.ptr<ushort>(nrow - 1 - i);
    for (int j = 0; j < ncol; ++j) {
      his.read(reinterpret_cast<char*>(&row_ptr[j]), sizeof(int16_t));
    }
  }

  his.close();

  return Rcpp::object<Image>(new Image(out));
}
