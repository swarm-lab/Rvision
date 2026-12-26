class Queue {
public:
  Queue(Video& source, int size, int delay, int overflow);
  Queue(Stream& source, int size, int delay, int overflow);
  ~Queue();
  bool full(), empty();
  double capacity(), length();
  void reset();
  bool isOpened();
  void release();
  Rcpp::NumericVector dim();
  int frame(), readNext(Image& target);

private:
  Capture _source;
  cv::Mat _frame;
  int _delay, _overflow;
  std::size_t _capacity, _size, _head;
  bool _video, _end, _full, _empty, _run;
  std::deque<cv::Mat> _buffer;
  std::deque<int> _frameN;
  std::mutex _mutex;
  std::condition_variable _cv;
  std::thread _thread;
  std::string _error; // why the thread stopped, empty if it did not fail
  void _push();
  void _pop();
  void _loop();
};

Queue::Queue(Video& source, int size, int delay, int overflow) {
  source.check_free();
  this->_capacity = size;
  this->_overflow = overflow;
  this->_video = true;
  this->_end = false;
  this->_delay = delay;
  this->_full = false;
  this->_empty = true;
  this->_head = 0;
  this->_size = 0;
  this->_run = true;
  this->_source = source;
  this->_source.state->queued = true;
  this->_thread = std::thread(&Queue::_loop, this);
}

Queue::Queue(Stream& source, int size, int delay, int overflow) {
  source.check_free();
  this->_capacity = size;
  this->_overflow = overflow;
  this->_video = false;
  this->_end = false;
  this->_delay = delay;
  this->_full = false;
  this->_empty = true;
  this->_head = 0;
  this->_size = 0;
  this->_run = true;
  this->_source = source;
  this->_source.state->queued = true;
  this->_thread = std::thread(&Queue::_loop, this);
}

Queue::~Queue() {
  this->release();
}

bool Queue::isOpened() {
  return this->_run;
}

void Queue::release() {
  {
    std::lock_guard<std::mutex> lock(this->_mutex);
    this->_run = false;
  }
  this->_cv.notify_all();
  // False on a second call, which must not clear the mark of a newer queue
  if (this->_thread.joinable()) {
    this->_thread.join();
    std::lock_guard<std::mutex> lock(this->_source.state->mutex);
    this->_source.cap.release();
    this->_source.state->queued = false;
  }
  this->reset();
}

bool Queue::full() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  return this->_full;
}

bool Queue::empty() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  return this->_buffer.empty();
}

double Queue::capacity() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  return (double)this->_capacity;
}

double Queue::length() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  return (double)this->_size;
}

Rcpp::NumericVector Queue::dim() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  std::lock_guard<std::mutex> decoder(this->_source.state->mutex);
  return Rcpp::NumericVector::create(this->_source.cap.get(cv::CAP_PROP_FRAME_HEIGHT),
                                     this->_source.cap.get(cv::CAP_PROP_FRAME_WIDTH));
}

int Queue::frame() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  if (this->_head >= this->_frameN.size())
    return NA_INTEGER;
  return this->_frameN[this->_head];
}

void Queue::reset() {
  std::lock_guard<std::mutex> lock(this->_mutex);
  std::deque<cv::Mat> empty_mat;
  std::deque<int> empty_int;
  std::swap(this->_buffer, empty_mat);
  std::swap(this->_frameN, empty_int);
  this->_full = false;
  this->_empty = true;
  this->_head = 0;
  this->_size = 0;
  this->_end = false;
}

void Queue::_pop() {
  this->_buffer.pop_front();
  this->_frameN.pop_front();
  if (this->_head > 0)
    this->_head -= 1;
}

void Queue::_push() {
  if (this->_video && this->_end)
    return;

  std::lock_guard<std::mutex> decoder(this->_source.state->mutex);
  this->_source.cap >> this->_frame;

  if (this->_video && this->_frame.empty())
    this->_end = true;

  this->_buffer.push_back(_frame.clone());
  this->_frameN.push_back(this->_source.cap.get(cv::CAP_PROP_POS_FRAMES));
  this->_size += 1;
  this->_empty = false;
  this->_full = this->_size >= this->_capacity;
}

void Queue::_loop() {
  while (true) {
    std::unique_lock<std::mutex> lock(this->_mutex);
    // An exception that leaves a thread ends R
    try {
      if (this->_head > 0) {
        this->_pop();
      }

      if (!this->_full) {
        this->_push();
      } else {
        if (this->_overflow == 1 && !this->_end) {
          this->_pop();
          this->_size -= 1;
          this->_push();
        } else if (this->_overflow == 2) {
          this->_capacity *= 2;
          this->_push();
        }
      }
    } catch (const cv::Exception& e) {
      this->_error = "The queue stopped: " + e.err;
      break;
    } catch (const std::exception& e) {
      this->_error = std::string("The queue stopped: ") + e.what();
      break;
    } catch (...) {
      this->_error = "The queue stopped: unknown error.";
      break;
    }

    if (this->_cv.wait_for(lock, std::chrono::microseconds(this->_delay),
                           [this] { return !this->_run; }))
      break;
  }
}

int Queue::readNext(Image& target) {
  std::lock_guard<std::mutex> lock(this->_mutex);

  if (!this->_error.empty()) {
    if (this->_head >= this->_buffer.size())
      Rcpp::stop(this->_error);
  } else if (this->_empty) {
    if (this->_end)
      return 1;
    return 2;
  }

  if (this->_buffer[this->_head].empty()) {
    if (this->_video)
      return 1;

    this->_head += 1;
    this->_size -= 1;
    this->_full = false;
    this->_empty = this->_head >= (this->_buffer.size() - 1);
    return 2;
  }

  if (!frame_fits(target, this->_buffer[this->_head]))
    Rcpp::stop("'target' must have the channels and bit depth of the frame.");

  if (target.onGPU()) {
    this->_buffer[this->_head].copyTo(target.umat());
  } else {
    target.mat() = this->_buffer[this->_head];
  }

  this->_head += 1;
  this->_size -= 1;
  this->_full = false;
  this->_empty = this->_head >= (this->_buffer.size() - 1);

  return 0;
}