// Intent: the OpenCV number of a video or stream property, named as in
// cv::VideoCaptureProperties without the "CAP_PROP_" prefix.
int getCapPropId(const std::string &propId) {
#define CAP_PROP(name) {#name, cv::CAP_PROP_##name}
  static const std::unordered_map<std::string, int> ids = {
    CAP_PROP(POS_MSEC), CAP_PROP(POS_FRAMES), CAP_PROP(POS_AVI_RATIO),
    CAP_PROP(FRAME_WIDTH), CAP_PROP(FRAME_HEIGHT), CAP_PROP(FPS),
    CAP_PROP(FOURCC), CAP_PROP(FRAME_COUNT), CAP_PROP(FORMAT), CAP_PROP(MODE),
    CAP_PROP(BRIGHTNESS), CAP_PROP(CONTRAST), CAP_PROP(SATURATION),
    CAP_PROP(HUE), CAP_PROP(GAIN), CAP_PROP(EXPOSURE), CAP_PROP(CONVERT_RGB),
    CAP_PROP(WHITE_BALANCE_BLUE_U), CAP_PROP(RECTIFICATION),
    CAP_PROP(MONOCHROME), CAP_PROP(SHARPNESS), CAP_PROP(AUTO_EXPOSURE),
    CAP_PROP(GAMMA), CAP_PROP(TEMPERATURE), CAP_PROP(TRIGGER),
    CAP_PROP(TRIGGER_DELAY), CAP_PROP(WHITE_BALANCE_RED_V), CAP_PROP(ZOOM),
    CAP_PROP(FOCUS), CAP_PROP(GUID), CAP_PROP(ISO_SPEED), CAP_PROP(BACKLIGHT),
    CAP_PROP(PAN), CAP_PROP(TILT), CAP_PROP(ROLL), CAP_PROP(IRIS),
    CAP_PROP(SETTINGS), CAP_PROP(BUFFERSIZE), CAP_PROP(AUTOFOCUS),
    CAP_PROP(SAR_NUM), CAP_PROP(SAR_DEN), CAP_PROP(BACKEND), CAP_PROP(CHANNEL),
    CAP_PROP(AUTO_WB), CAP_PROP(WB_TEMPERATURE), CAP_PROP(CODEC_PIXEL_FORMAT),
    CAP_PROP(BITRATE), CAP_PROP(ORIENTATION_META), CAP_PROP(ORIENTATION_AUTO),
    CAP_PROP(HW_ACCELERATION), CAP_PROP(HW_DEVICE),
    CAP_PROP(HW_ACCELERATION_USE_OPENCL), CAP_PROP(OPEN_TIMEOUT_MSEC),
    CAP_PROP(READ_TIMEOUT_MSEC), CAP_PROP(STREAM_OPEN_TIME_USEC),
    CAP_PROP(VIDEO_TOTAL_CHANNELS), CAP_PROP(VIDEO_STREAM),
    CAP_PROP(AUDIO_STREAM), CAP_PROP(AUDIO_POS), CAP_PROP(AUDIO_SHIFT_NSEC),
    CAP_PROP(AUDIO_DATA_DEPTH), CAP_PROP(AUDIO_SAMPLES_PER_SECOND),
    CAP_PROP(AUDIO_BASE_INDEX), CAP_PROP(AUDIO_TOTAL_CHANNELS),
    CAP_PROP(AUDIO_TOTAL_STREAMS), CAP_PROP(AUDIO_SYNCHRONIZE),
    CAP_PROP(LRF_HAS_KEY_FRAME), CAP_PROP(CODEC_EXTRADATA_INDEX),
    CAP_PROP(FRAME_TYPE), CAP_PROP(N_THREADS), CAP_PROP(PTS),
    CAP_PROP(DTS_DELAY), CAP_PROP(IMAGE_SEQ_START),
    CAP_PROP(DC1394_OFF), CAP_PROP(DC1394_MODE_MANUAL),
    CAP_PROP(DC1394_MODE_AUTO), CAP_PROP(DC1394_MODE_ONE_PUSH_AUTO),
    CAP_PROP(IOS_DEVICE_FOCUS), CAP_PROP(IOS_DEVICE_EXPOSURE),
    CAP_PROP(IOS_DEVICE_FLASH), CAP_PROP(IOS_DEVICE_WHITEBALANCE),
    CAP_PROP(IOS_DEVICE_TORCH)
  };
#undef CAP_PROP

  const auto it = ids.find(propId);

  if (it == ids.end())
    Rcpp::stop("'property' must be a known property name.");

  return it->second;
}

// Intent: the OpenCV number of a video writer property, named as in
// cv::VideoWriterProperties without the "VIDEOWRITER_PROP_" prefix.
int getVWPropId(const std::string &propId) {
#define VW_PROP(name) {#name, cv::VIDEOWRITER_PROP_##name}
  static const std::unordered_map<std::string, int> ids = {
    VW_PROP(QUALITY), VW_PROP(FRAMEBYTES), VW_PROP(NSTRIPES),
    VW_PROP(IS_COLOR), VW_PROP(DEPTH), VW_PROP(HW_ACCELERATION),
    VW_PROP(HW_DEVICE), VW_PROP(HW_ACCELERATION_USE_OPENCL)
  };
#undef VW_PROP

  const auto it = ids.find(propId);

  if (it == ids.end())
    Rcpp::stop("'property' must be a known property name.");

  return it->second;
}

// Intent: call f with a value of the C++ type of an OpenCV bit depth, so that one
// template serves all depths.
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

// Intent: name an OpenCV bit depth, "8U" to "64F". It does not name channels.
std::string depth2str(int depth) {
  switch (depth) {
  case CV_8U:
    return "8U";
  case CV_8S:
    return "8S";
  case CV_16U:
    return "16U";
  case CV_16S:
    return "16S";
  case CV_32S:
    return "32S";
  case CV_32F:
    return "32F";
  case CV_64F:
    return "64F";
  default:
    Rcpp::stop("Invalid bit depth.");
  }
}

// Intent: the OpenCV bit depth named "8U" to "64F". The reverse of depth2str.
int str2depth(const std::string &str) {
  for (int depth : {CV_8U, CV_8S, CV_16U, CV_16S, CV_32S, CV_32F, CV_64F}) {
    if (str == depth2str(depth)) return depth;
  }

  Rcpp::stop("Invalid bit depth.");
}

// Intent: the OpenCV number of a video backend, named as in
// cv::VideoCaptureAPIs without the "CAP_" prefix. The help of video() lists the
// same names.
int getAPIId(const std::string &APIId) {
#define API(name) {#name, cv::CAP_##name}
  static const std::unordered_map<std::string, int> ids = {
    API(ANY), API(V4L), API(V4L2), API(FIREWIRE), API(FIREWARE), API(IEEE1394),
    API(DC1394), API(CMU1394), API(DSHOW), API(PVAPI), API(ANDROID), API(XIAPI),
    API(AVFOUNDATION), API(MSMF), API(WINRT), API(INTELPERC), API(REALSENSE),
    API(OPENNI2), API(OPENNI2_ASUS), API(OPENNI2_ASTRA), API(GPHOTO2),
    API(GSTREAMER), API(FFMPEG), API(IMAGES), API(ARAVIS), API(OPENCV_MJPEG),
    API(INTEL_MFX), API(XINE), API(UEYE), API(OBSENSOR)
  };
#undef API

  const auto it = ids.find(APIId);

  if (it == ids.end())
    Rcpp::stop("'api' must be a known API name.");

  return it->second;
}

// Intent: copy up to 4 values to a Scalar, one for each channel. Value 1 goes to
// channel 1 (blue in a color image). Channels without a value get 0.
cv::Scalar r2scalar(Rcpp::NumericVector color) {
  if (color.size() > 4) {
    Rcpp::stop("A color vector cannot have more than 4 numerical values.");
  }

  cv::Scalar scalar;

  for (int i = 0; i < color.size(); i++) {
    scalar[i] = color(i);
  }

  return scalar;
}

// Intent: copy the first n values of a Scalar, one for each channel (n <= 4), to
// an R vector. The reverse of r2scalar.
Rcpp::NumericVector scalar2r(cv::Scalar scalar, int n) {
  Rcpp::NumericVector color(n);

  for (int i = 0; i < n; i++) {
    color(i) = scalar[i];
  }

  return color;
}

// Intent: the OpenCV number of a color conversion, named as in
// cv::ColorConversionCodes without the "COLOR_" prefix.
int string2conv(const std::string &str) {
#define CONV(name) {#name, cv::COLOR_##name}
  static const std::unordered_map<std::string, int> ids = {
    CONV(BGR2BGRA), CONV(RGB2RGBA), CONV(BGRA2BGR), CONV(RGBA2RGB),
    CONV(BGR2RGBA), CONV(RGB2BGRA), CONV(RGBA2BGR), CONV(BGRA2RGB),
    CONV(BGR2RGB), CONV(RGB2BGR), CONV(BGRA2RGBA), CONV(RGBA2BGRA),
    CONV(BGR2GRAY), CONV(RGB2GRAY), CONV(GRAY2BGR), CONV(GRAY2RGB),
    CONV(GRAY2BGRA), CONV(GRAY2RGBA), CONV(BGRA2GRAY), CONV(RGBA2GRAY),
    CONV(BGR2BGR565), CONV(RGB2BGR565), CONV(BGR5652BGR), CONV(BGR5652RGB),
    CONV(BGRA2BGR565), CONV(RGBA2BGR565), CONV(BGR5652BGRA), CONV(BGR5652RGBA),
    CONV(GRAY2BGR565), CONV(BGR5652GRAY), CONV(BGR2BGR555), CONV(RGB2BGR555),
    CONV(BGR5552BGR), CONV(BGR5552RGB), CONV(BGRA2BGR555), CONV(RGBA2BGR555),
    CONV(BGR5552BGRA), CONV(BGR5552RGBA), CONV(GRAY2BGR555), CONV(BGR5552GRAY),
    CONV(BGR2XYZ), CONV(RGB2XYZ), CONV(XYZ2BGR), CONV(XYZ2RGB), CONV(BGR2YCrCb),
    CONV(RGB2YCrCb), CONV(YCrCb2BGR), CONV(YCrCb2RGB), CONV(BGR2HSV),
    CONV(RGB2HSV), CONV(BGR2Lab), CONV(RGB2Lab), CONV(BGR2Luv), CONV(RGB2Luv),
    CONV(BGR2HLS), CONV(RGB2HLS), CONV(HSV2BGR), CONV(HSV2RGB), CONV(Lab2BGR),
    CONV(Lab2RGB), CONV(Luv2BGR), CONV(Luv2RGB), CONV(HLS2BGR), CONV(HLS2RGB),
    CONV(BGR2HSV_FULL), CONV(RGB2HSV_FULL), CONV(BGR2HLS_FULL),
    CONV(RGB2HLS_FULL), CONV(HSV2BGR_FULL), CONV(HSV2RGB_FULL),
    CONV(HLS2BGR_FULL), CONV(HLS2RGB_FULL), CONV(LBGR2Lab), CONV(LRGB2Lab),
    CONV(LBGR2Luv), CONV(LRGB2Luv), CONV(Lab2LBGR), CONV(Lab2LRGB),
    CONV(Luv2LBGR), CONV(Luv2LRGB), CONV(BGR2YUV), CONV(RGB2YUV), CONV(YUV2BGR),
    CONV(YUV2RGB), CONV(YUV2RGB_NV12), CONV(YUV2BGR_NV12), CONV(YUV2RGB_NV21),
    CONV(YUV2BGR_NV21), CONV(YUV420sp2RGB), CONV(YUV420sp2BGR),
    CONV(YUV2RGBA_NV12), CONV(YUV2BGRA_NV12), CONV(YUV2RGBA_NV21),
    CONV(YUV2BGRA_NV21), CONV(YUV420sp2RGBA), CONV(YUV420sp2BGRA),
    CONV(YUV2RGB_YV12), CONV(YUV2BGR_YV12), CONV(YUV2RGB_IYUV),
    CONV(YUV2BGR_IYUV), CONV(YUV2RGB_I420), CONV(YUV2BGR_I420),
    CONV(YUV420p2RGB), CONV(YUV420p2BGR), CONV(YUV2RGBA_YV12),
    CONV(YUV2BGRA_YV12), CONV(YUV2RGBA_IYUV), CONV(YUV2BGRA_IYUV),
    CONV(YUV2RGBA_I420), CONV(YUV2BGRA_I420), CONV(YUV420p2RGBA),
    CONV(YUV420p2BGRA), CONV(YUV2GRAY_420), CONV(YUV2GRAY_NV21),
    CONV(YUV2GRAY_NV12), CONV(YUV2GRAY_YV12), CONV(YUV2GRAY_IYUV),
    CONV(YUV2GRAY_I420), CONV(YUV420sp2GRAY), CONV(YUV420p2GRAY),
    CONV(YUV2RGB_UYVY), CONV(YUV2BGR_UYVY), CONV(YUV2RGB_Y422),
    CONV(YUV2BGR_Y422), CONV(YUV2RGB_UYNV), CONV(YUV2BGR_UYNV),
    CONV(YUV2RGBA_UYVY), CONV(YUV2BGRA_UYVY), CONV(YUV2RGBA_Y422),
    CONV(YUV2BGRA_Y422), CONV(YUV2RGBA_UYNV), CONV(YUV2BGRA_UYNV),
    CONV(YUV2RGB_YUY2), CONV(YUV2BGR_YUY2), CONV(YUV2RGB_YVYU),
    CONV(YUV2BGR_YVYU), CONV(YUV2RGB_YUYV), CONV(YUV2BGR_YUYV),
    CONV(YUV2RGB_YUNV), CONV(YUV2BGR_YUNV), CONV(YUV2RGBA_YUY2),
    CONV(YUV2BGRA_YUY2), CONV(YUV2RGBA_YVYU), CONV(YUV2BGRA_YVYU),
    CONV(YUV2RGBA_YUYV), CONV(YUV2BGRA_YUYV), CONV(YUV2RGBA_YUNV),
    CONV(YUV2BGRA_YUNV), CONV(YUV2GRAY_UYVY), CONV(YUV2GRAY_YUY2),
    CONV(YUV2GRAY_Y422), CONV(YUV2GRAY_UYNV), CONV(YUV2GRAY_YVYU),
    CONV(YUV2GRAY_YUYV), CONV(YUV2GRAY_YUNV), CONV(RGBA2mRGBA),
    CONV(mRGBA2RGBA), CONV(RGB2YUV_I420), CONV(BGR2YUV_I420),
    CONV(RGB2YUV_IYUV), CONV(BGR2YUV_IYUV), CONV(RGBA2YUV_I420),
    CONV(BGRA2YUV_I420), CONV(RGBA2YUV_IYUV), CONV(BGRA2YUV_IYUV),
    CONV(RGB2YUV_YV12), CONV(BGR2YUV_YV12), CONV(RGBA2YUV_YV12),
    CONV(BGRA2YUV_YV12), CONV(BayerBG2BGR), CONV(BayerGB2BGR),
    CONV(BayerRG2BGR), CONV(BayerGR2BGR), CONV(BayerBG2RGB), CONV(BayerGB2RGB),
    CONV(BayerRG2RGB), CONV(BayerGR2RGB), CONV(BayerBG2GRAY),
    CONV(BayerGB2GRAY), CONV(BayerRG2GRAY), CONV(BayerGR2GRAY),
    CONV(BayerBG2BGR_VNG), CONV(BayerGB2BGR_VNG), CONV(BayerRG2BGR_VNG),
    CONV(BayerGR2BGR_VNG), CONV(BayerBG2RGB_VNG), CONV(BayerGB2RGB_VNG),
    CONV(BayerRG2RGB_VNG), CONV(BayerGR2RGB_VNG), CONV(BayerBG2BGR_EA),
    CONV(BayerGB2BGR_EA), CONV(BayerRG2BGR_EA), CONV(BayerGR2BGR_EA),
    CONV(BayerBG2RGB_EA), CONV(BayerGB2RGB_EA), CONV(BayerRG2RGB_EA),
    CONV(BayerGR2RGB_EA), CONV(BayerBG2BGRA), CONV(BayerGB2BGRA),
    CONV(BayerRG2BGRA), CONV(BayerGR2BGRA), CONV(BayerBG2RGBA),
    CONV(BayerGB2RGBA), CONV(BayerRG2RGBA), CONV(BayerGR2RGBA),
    CONV(BayerRGGB2BGR), CONV(BayerGRBG2BGR), CONV(BayerBGGR2BGR),
    CONV(BayerGBRG2BGR), CONV(BayerRGGB2RGB), CONV(BayerGRBG2RGB),
    CONV(BayerBGGR2RGB), CONV(BayerGBRG2RGB), CONV(BayerRGGB2GRAY),
    CONV(BayerGRBG2GRAY), CONV(BayerBGGR2GRAY), CONV(BayerGBRG2GRAY),
    CONV(BayerRGGB2BGR_VNG), CONV(BayerGRBG2BGR_VNG), CONV(BayerBGGR2BGR_VNG),
    CONV(BayerGBRG2BGR_VNG), CONV(BayerRGGB2RGB_VNG), CONV(BayerGRBG2RGB_VNG),
    CONV(BayerBGGR2RGB_VNG), CONV(BayerGBRG2RGB_VNG), CONV(BayerRGGB2BGR_EA),
    CONV(BayerGRBG2BGR_EA), CONV(BayerBGGR2BGR_EA), CONV(BayerGBRG2BGR_EA),
    CONV(BayerRGGB2RGB_EA), CONV(BayerGRBG2RGB_EA), CONV(BayerBGGR2RGB_EA),
    CONV(BayerGBRG2RGB_EA), CONV(BayerRGGB2BGRA), CONV(BayerGRBG2BGRA),
    CONV(BayerBGGR2BGRA), CONV(BayerGBRG2BGRA), CONV(BayerRGGB2RGBA),
    CONV(BayerGRBG2RGBA), CONV(BayerBGGR2RGBA), CONV(BayerGBRG2RGBA),
    CONV(RGB2YUV_UYVY), CONV(BGR2YUV_UYVY), CONV(RGB2YUV_Y422),
    CONV(BGR2YUV_Y422), CONV(RGB2YUV_UYNV), CONV(BGR2YUV_UYNV),
    CONV(RGBA2YUV_UYVY), CONV(BGRA2YUV_UYVY), CONV(RGBA2YUV_Y422),
    CONV(BGRA2YUV_Y422), CONV(RGBA2YUV_UYNV), CONV(BGRA2YUV_UYNV),
    CONV(RGB2YUV_YUY2), CONV(BGR2YUV_YUY2), CONV(RGB2YUV_YVYU),
    CONV(BGR2YUV_YVYU), CONV(RGB2YUV_YUYV), CONV(BGR2YUV_YUYV),
    CONV(RGB2YUV_YUNV), CONV(BGR2YUV_YUNV), CONV(RGBA2YUV_YUY2),
    CONV(BGRA2YUV_YUY2), CONV(RGBA2YUV_YVYU), CONV(BGRA2YUV_YVYU),
    CONV(RGBA2YUV_YUYV), CONV(BGRA2YUV_YUYV), CONV(RGBA2YUV_YUNV),
    CONV(BGRA2YUV_YUNV), CONV(BGR2Oklab), CONV(RGB2Oklab), CONV(Oklab2BGR),
    CONV(Oklab2RGB)
  };
#undef CONV

  const auto it = ids.find(str);

  if (it == ids.end())
    Rcpp::stop("'from' and 'to' do not name a conversion (%s). See cc_table.",
               str);

  return it->second;
}
