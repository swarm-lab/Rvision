class Video : public Capture {
public:
  Video(std::string filename, std::string api);
  void readFrame(int frameId, Image& target);
  int nframes(), frame();
  double fps();
  std::string codec();

private:
  int _nf;
};

Video::Video(std::string filename, std::string api) : Capture() {
  if (!this->cap.open(filename, getAPIId(api))) {
    Rcpp::stop("Could not open the video.");
  } else {
    this->_nf = -1;
  }
}

int Video::nframes() {
  cv::Mat tmpFrame;
  int tmp;
  std::lock_guard<std::mutex> lock(this->state->mutex);

  // Counting would move the read position of a queued video
  if (this->_nf == -1 && this->state->queued)
    return NA_INTEGER;

  if (this->_nf == -1) {
    tmp = this->cap.get(cv::CAP_PROP_FRAME_COUNT);

    if (tmp > 0) {
      this->_nf = tmp;
      this->cap.set(cv::CAP_PROP_POS_FRAMES, this->_nf);
      this->cap >> tmpFrame;

      while(tmpFrame.empty()) {
        this->_nf = this->_nf - 10;
        this->cap.set(cv::CAP_PROP_POS_FRAMES, this->_nf);
        this->cap >> tmpFrame;
      }

      while(!tmpFrame.empty()) {
        this->_nf += 1;
        this->cap >> tmpFrame;
      }
    } else {
      this->_nf = 0;
      this->cap.set(cv::CAP_PROP_POS_FRAMES, 0);
      this->cap >> tmpFrame;

      while(!tmpFrame.empty()) {
        this->_nf += 1;
        this->cap >> tmpFrame;
      }
    }

    this->cap.set(cv::CAP_PROP_POS_FRAMES, 0);
  }

  return this->_nf;
}

int Video::frame() {
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return this->cap.get(cv::CAP_PROP_POS_FRAMES) + 1;
}

double Video::fps() {
  std::lock_guard<std::mutex> lock(this->state->mutex);
  return this->cap.get(cv::CAP_PROP_FPS);
}

std::string Video::codec() {
  union {
  char    c[5];
  int     i;
} fourcc;
  std::lock_guard<std::mutex> lock(this->state->mutex);
  fourcc.i = this->cap.get(cv::CAP_PROP_FOURCC);
  fourcc.c[4] = '\0';
  return fourcc.c;
}

void Video::readFrame(int frameId, Image& target) {
  this->check_free();
  std::lock_guard<std::mutex> lock(this->state->mutex);
  this->cap.set(cv::CAP_PROP_POS_FRAMES, frameId - 1);

  if (target.onGPU()) {
    if (!this->cap.read(target.umat()))
      Rcpp::stop("No more frames available.");
    return;
  }

  if (!this->cap.read(target.mat()))
    Rcpp::stop("No more frames available.");
}
