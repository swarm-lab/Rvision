// Shared by all copies of a source, so each copy sees the same mark and lock
struct CaptureState {
  std::mutex mutex;
  bool queued = false;
};

class Capture {
public:
  Capture();
  virtual ~Capture();
  void check_free();
  bool isOpened();
  virtual void release();
  virtual void readNext(Image& target);
  bool set(std::string propId, double value);
  double get(std::string propId);
  Rcpp::NumericVector dim();
  cv::VideoCapture cap;
  std::shared_ptr<CaptureState> state = std::make_shared<CaptureState>();

private:
};

Capture::Capture() {

}

Capture::~Capture() {
  this->cap.release();
}

void Capture::check_free() {
  if (this->state->queued)
    throw Rcpp::exception(
      "The source is in a queue. Call release() on the Queue object first.",
      false);
}

bool Capture::isOpened() {
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return this->cap.isOpened();
}

void Capture::release() {
  this->check_free();
  std::lock_guard<std::mutex> lock(this->state->mutex);
  this->cap.release();
}

bool Capture::set(std::string propId, double value) {
  this->check_free();
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return this->cap.set(getCapPropId(propId), value);
}

double Capture::get(std::string propId) {
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return this->cap.get(getCapPropId(propId));
}

Rcpp::NumericVector Capture::dim() {
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return Rcpp::NumericVector::create(this->cap.get(cv::CAP_PROP_FRAME_HEIGHT),
                                     this->cap.get(cv::CAP_PROP_FRAME_WIDTH));
}

// An empty target takes any frame. Another one must match it.
inline bool frame_fits(Image& target, const cv::Mat& frame) {
  cv::Size size = target.onGPU() ? target.umat().size() : target.mat().size();
  int type = target.onGPU() ? target.umat().type() : target.mat().type();
  return size.area() == 0 || (size == frame.size() && type == frame.type());
}

// Read into a local matrix, so that a failure leaves 'target' unchanged
// 'pos' is the position to restore when 'target' is rejected
inline void read_frame(cv::VideoCapture& cap, Image& target, double pos) {
  cv::Mat frame;
  if (!cap.read(frame))
    Rcpp::stop("No more frames available.");
  if (!frame_fits(target, frame)) {
    cap.set(cv::CAP_PROP_POS_FRAMES, pos);
    Rcpp::stop("'target' must have the channels and bit depth of the frame.");
  }
  if (target.onGPU())
    frame.copyTo(target.umat());
  else
    frame.copyTo(target.mat());
}

void Capture::readNext(Image& target) {
  this->check_free();
  std::lock_guard<std::mutex> lock(this->state->mutex);

  read_frame(this->cap, target, this->cap.get(cv::CAP_PROP_POS_FRAMES));
}
