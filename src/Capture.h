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

void Capture::readNext(Image& target) {
  this->check_free();
  std::lock_guard<std::mutex> lock(this->state->mutex);

  if (target.onGPU()) {
    if (!this->cap.read(target.umat()))
      Rcpp::stop("No more frames available.");
    return;
  }

  if (!this->cap.read(target.mat()))
    Rcpp::stop("No more frames available.");
}
