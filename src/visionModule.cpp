#include <Rcpp.h>

using namespace Rcpp;

#include "opencv2/opencv.hpp"
#include "opencv2/ximgproc.hpp"
#include <unordered_map>
#include "utils.h"
#include "opencvR.h"
#include "helpers.h"
#include <queue>
#include <thread>
#include <mutex>
#include <chrono>
#include <condition_variable>

#include "Image.h"
RCPP_EXPOSED_CLASS(Image)
RCPP_MODULE(class_Image) {

  Rcpp::class_<Image>("Image");

  Rcpp::function("_emptyImage", &_new<Image>, "");
  Rcpp::function("_imageFromFile", &_new<Image, std::string>,
    List::create(_["filename"]), "");
  Rcpp::function("_imageFromIntArray", &_new<Image, Rcpp::IntegerVector>,
    List::create(_["inputArray"]), "");
  Rcpp::function("_imageFromNumArray", &_new<Image, Rcpp::NumericVector>,
    List::create(_["inputArray"]), "");
  Rcpp::function("_imageFromIntMatrix", &_new<Image, Rcpp::IntegerMatrix>,
    List::create(_["inputArray"]), "");
  Rcpp::function("_imageFromNumMatrix", &_new<Image, Rcpp::NumericMatrix>,
    List::create(_["inputArray"]), "");

  Rcpp::function("_changeBitDepth", &_changeBitDepth, List::create(_["image"], _["depth"],
    _["scale"], _["target"]), "");
  Rcpp::function("_changeColorSpace", &_changeColorSpace, List::create(_["image"],
    _["from"], _["to"], _["target"]), "");
  Rcpp::function("_cloneImage", &_cloneImage, List::create(_["image"], _["target"]), "");
  Rcpp::function("_write", &_write, List::create(_["image"], _["outputFile"]), "");
  Rcpp::function("_pget", &_pget, List::create(_["image"], _["x"], _["y"]), "");
  Rcpp::function("_pset", &_pset, List::create(_["image"], _["x"], _["y"], _["color"]), "");
  Rcpp::function("_toGPU", &_toGPU, List::create(_["image"]), "");
  Rcpp::function("_fromGPU", &_fromGPU, List::create(_["image"]), "");
  Rcpp::function("_split", &_split, List::create(_["image"]), "");
  Rcpp::function("_merge", &_merge, List::create(_["channels"], _["target"]), "");
  Rcpp::function("_extractChannel", &_extractChannel, List::create(_["image"], _["channel"], _["target"]), "");
  Rcpp::function("_insertChannel", &_insertChannel, List::create(_["image"], _["channel"], _["insert"]), "");
  Rcpp::function("_readMulti", &_readMulti, List::create(_["file"]), "");
  Rcpp::function("_writeMulti", &_writeMulti, List::create(_["file"], _["imgList"]), "");
  Rcpp::function("_subimage", &_subimage, List::create(_["image"], _["x"], _["y"],
    _["width"], _["height"], _["target"]), "");
  Rcpp::function("_copyMakeBorder", &_copyMakeBorder, List::create(_["image"], _["top"],
    _["bottom"], _["left"], _["right"], _["borderType"], _["borderColor"], _["target"]), "");
  Rcpp::function("_zeros", &_zeros, List::create(_["nrow"], _["ncol"], _["bitdepth"], _["nchan"]), "");
  Rcpp::function("_repeat", &_repeat, List::create(_["image"], _["ny"], _["nx"], _["target"]), "");
  Rcpp::function("_randu", &_randu, List::create(_["image"], _["low"], _["high"]), "");
  Rcpp::function("_randn", &_randn, List::create(_["image"], _["mean"], _["stddev"]), "");
  Rcpp::function("_readHIS", &_readHIS, List::create(_["filename"]), "");
  Rcpp::function("_dimImage", &_dim<Image>, List::create(_["image"]), "");
  Rcpp::function("_nchan", &_nchan<Image>, List::create(_["image"]), "");
  Rcpp::function("_depth", &_depth<Image>, List::create(_["image"]), "");
  Rcpp::function("_toR", &_toR<Image>, List::create(_["image"]), "");
  Rcpp::function("_onGPU", &_onGPU<Image>, List::create(_["image"]), "");
}

#include "Capture.h"
#include "Video.h"
#include "Stream.h"
#include "Queue.h"
RCPP_EXPOSED_CLASS(Video)
RCPP_EXPOSED_CLASS(Stream)
RCPP_EXPOSED_CLASS(Queue)

template <class T>
double _getProp(T& capture, std::string property) { return capture.get(property); }

template <class T>
bool _setProp(T& capture, std::string property, double value) { return capture.set(property, value); }

template <class T>
void _readNext(T& capture, Image& target) { capture.readNext(target); }

void _readFrame(Video& video, int frameId, Image& target) { video.readFrame(frameId, target); }

int _readNextQueue(Queue& queue, Image& target) { return queue.readNext(target); }

RCPP_MODULE(class_Capture) {

  Rcpp::class_<Capture>("Capture");

  Rcpp::class_<Video>("Video")
    .derives<Capture>("Capture")
  ;

  Rcpp::class_<Stream>("Stream")
    .derives<Capture>("Capture")
  ;

  Rcpp::class_<Queue>("Queue");

  Rcpp::function("_video", &_new<Video, std::string, std::string>,
    List::create(_["filename"], _["api"]), "");
  Rcpp::function("_streamIndex", &_new<Stream, int, std::string>,
    List::create(_["index"], _["api"]), "");
  Rcpp::function("_streamString", &_new<Stream, std::string, std::string>,
    List::create(_["stream_string"], _["api"]), "");
  Rcpp::function("_queueVideo", &_new<Queue, Video&, int, int, int>,
    List::create(_["source"], _["size"], _["delay"], _["overflow"]), "");
  Rcpp::function("_queueStream", &_new<Queue, Stream&, int, int, int>,
    List::create(_["source"], _["size"], _["delay"], _["overflow"]), "");

  Rcpp::function("_fullQueue", &_full<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_emptyQueue", &_empty<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_capacityQueue", &_capacity<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_lengthQueue", &_length<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_resetQueue", &_reset<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_isOpenedQueue", &_isOpened<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_releaseQueue", &_release<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_frameQueue", &_frame<Queue>, List::create(_["queue"]), "");

  Rcpp::function("_getVideo", &_getProp<Video>, List::create(_["video"], _["property"]), "");
  Rcpp::function("_setVideo", &_setProp<Video>, List::create(_["video"], _["property"], _["value"]), "");
  Rcpp::function("_readNextVideo", &_readNext<Video>, List::create(_["video"], _["target"]), "");
  Rcpp::function("_readFrame", &_readFrame, List::create(_["video"], _["frameId"], _["target"]), "");
  Rcpp::function("_getStream", &_getProp<Stream>, List::create(_["stream"], _["property"]), "");
  Rcpp::function("_setStream", &_setProp<Stream>, List::create(_["stream"], _["property"], _["value"]), "");
  Rcpp::function("_readNextStream", &_readNext<Stream>, List::create(_["stream"], _["target"]), "");
  Rcpp::function("_readNextQueue", &_readNextQueue, List::create(_["queue"], _["target"]), "");
  Rcpp::function("_dimQueue", &_dim<Queue>, List::create(_["queue"]), "");
  Rcpp::function("_dimVideo", &_dim<Video>, List::create(_["video"]), "");
  Rcpp::function("_nframesVideo", &_nframes<Video>, List::create(_["video"]), "");
  Rcpp::function("_frameVideo", &_frame<Video>, List::create(_["video"]), "");
  Rcpp::function("_fpsVideo", &_fps<Video>, List::create(_["video"]), "");
  Rcpp::function("_codecVideo", &_codec<Video>, List::create(_["video"]), "");
  Rcpp::function("_isOpenedVideo", &_isOpened<Video>, List::create(_["video"]), "");
  Rcpp::function("_releaseVideo", &_release<Video>, List::create(_["video"]), "");
  Rcpp::function("_isOpenedStream", &_isOpened<Stream>, List::create(_["stream"]), "");
  Rcpp::function("_releaseStream", &_release<Stream>, List::create(_["stream"]), "");
  Rcpp::function("_dimStream", &_dim<Stream>, List::create(_["stream"]), "");
}

#include "VideoWriter.h"
RCPP_EXPOSED_CLASS(VideoWriter)

void _writeFrame(VideoWriter& writer, Image& image) { writer.write(image); }

RCPP_MODULE(class_VideoWriter) {

  Rcpp::class_<VideoWriter>("VideoWriter");

  Rcpp::function("_videoWriterString",
    &_new<VideoWriter, std::string, std::string, double, int, int, bool, std::string>,
    List::create(_["outputFile"], _["fourcc"], _["fps"], _["height"], _["width"],
    _["isColor"], _["api"]), "");
  Rcpp::function("_videoWriterInt",
    &_new<VideoWriter, std::string, int, double, int, int, bool, std::string>,
    List::create(_["outputFile"], _["fourcc"], _["fps"], _["height"], _["width"],
    _["isColor"], _["api"]), "");

  Rcpp::function("_isOpenedVideoWriter", &_isOpened<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_releaseVideoWriter", &_release<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_codecVideoWriter", &_codec<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_fpsVideoWriter", &_fps<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_apiVideoWriter", &_api<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_outputVideoWriter", &_output<VideoWriter>, List::create(_["writer"]), "");

  Rcpp::function("_getVideoWriter", &_getProp<VideoWriter>, List::create(_["writer"], _["property"]), "");
  Rcpp::function("_setVideoWriter", &_setProp<VideoWriter>, List::create(_["writer"], _["property"], _["value"]), "");
  Rcpp::function("_dimVideoWriter", &_dim<VideoWriter>, List::create(_["writer"]), "");
  Rcpp::function("_writeFrame", &_writeFrame, List::create(_["writer"], _["image"]), "");

  Rcpp::function("_fourcc", &_fourcc, List::create(_["c1"], _["c2"], _["c3"], _["c4"]), "");
  Rcpp::function("_invertFourcc", &_invertFourcc, List::create(_["fourcc"]), "");
}

#include "arithmetic.h"
RCPP_MODULE(methods_Arithmetic) {

  Rcpp::function("_plus", &_plus, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_plusScalar", &_plusScalar, List::create(_["image"], _["value"], _["target"]), "");
  Rcpp::function("_minus", &_minus, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_minusScalar", &_minusScalar, List::create(_["image"], _["value"],
    _["order"], _["target"]), "");
  Rcpp::function("_multiply", &_multiply, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_multiplyScalar", &_multiplyScalar, List::create(_["image"],
    _["value"], _["target"]), "");
  Rcpp::function("_divide", &_divide, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_divideScalar", &_divideScalar, List::create(_["image"], _["value"],
    _["order"], _["target"]), "");
  Rcpp::function("_absdiff", &_absdiff, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_absdiffScalar", &_absdiffScalar, List::create(_["image"], _["value"], _["target"]), "");
  Rcpp::function("_addWeighted", &_addWeighted, List::create(_["image1"], _["alpha"],
    _["image2"], _["beta"], _["target"]), "");
  Rcpp::function("_cartToPolar", &_cartToPolar, List::create(_["x"], _["y"], _["magnitude"],
    _["angle"], _["angleInDegrees"]), "");
  Rcpp::function("_polarToCart", &_polarToCart, List::create(_["magnitude"], _["angle"],
    _["x"], _["y"], _["angleInDegrees"]), "");
  Rcpp::function("_sqrt", &_sqrt, List::create(_["image1"], _["target"]), "");
  Rcpp::function("_exp", &_exp, List::create(_["image1"], _["target"]), "");
  Rcpp::function("_log", &_log, List::create(_["image1"], _["target"]), "");
  Rcpp::function("_pow", &_pow, List::create(_["image1"], _["power"], _["target"]), "");
}

#include "statistics.h"
RCPP_MODULE(methods_Statistics) {

  Rcpp::function("_sumPx", &_sumPx, List::create(_["image"]), "");
  Rcpp::function("_meanPx", &_meanPx, List::create(_["image"], _["mask"]), "");
  Rcpp::function("_meanPxNOMASK", &_meanPxNOMASK, List::create(_["image"]), "");
  Rcpp::function("_countNonZero", &_countNonZero, List::create(_["image"]), "");
  Rcpp::function("_min", &_min, List::create(_["image"]), "");
  Rcpp::function("_max", &_max, List::create(_["image"]), "");
  Rcpp::function("_minMaxLoc", &_minMaxLoc, List::create(_["image"], _["mask"]), "");
  Rcpp::function("_imhist", &_imhist, List::create(_["image"], _["nbins"],
    _["range"], _["mask"]), "");
  Rcpp::function("_bitMin", &_bitMin, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_bitMax", &_bitMax, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_bitMinScalar", &_bitMinScalar, List::create(_["image"], _["value"], _["target"]), "");
  Rcpp::function("_bitMaxScalar", &_bitMaxScalar, List::create(_["image"], _["value"], _["target"]), "");
}

#include "comparisons.h"
RCPP_MODULE(methods_Comparisons) {

  Rcpp::function("_compare", &_compare, List::create(_["image1"], _["image2"], _["comp"],
    _["target"]), "");
  Rcpp::function("_compareScalar", &_compareScalar, List::create(_["image"], _["value"],
    _["comp"], _["target"]), "");
  Rcpp::function("_matchTemplate", &_matchTemplate, List::create(_["image"], _["templ"],
    _["method"], _["mask"], _["target"]), "");
  Rcpp::function("_matchTemplateNoMask", &_matchTemplateNoMask, List::create(_["image"],
    _["templ"], _["method"], _["target"]), "");
  Rcpp::function("_inRange", &_inRange, List::create(_["image"], _["low"], _["up"],
    _["target"]), "");
}

#include "logical.h"
RCPP_MODULE(methods_Logical) {

  Rcpp::function("_and", &_and, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_andScalar", &_andScalar, List::create(_["image"], _["value"], _["target"]), "");
  Rcpp::function("_or", &_or, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_orScalar", &_orScalar, List::create(_["image"], _["value"], _["target"]), "");
  Rcpp::function("_not", &_not, List::create(_["image"], _["target"]), "");
  Rcpp::function("_findNonZero", &_findNonZero, List::create(_["image"], _["values"]), "");
}

#include "opticalFlow.h"
RCPP_MODULE(methods_OpticalFlow) {

  Rcpp::function("_farneback", &_farneback, List::create(_["image1"], _["image2"],
    _["pyr_scale"], _["levels"], _["winsize"], _["iterations"], _["poly_n"],
    _["poly_sigma"], _["use_init"], _["Gaussian"], _["target"]), "");
}

#include "blob.h"
RCPP_MODULE(methods_Blob) {

  Rcpp::function("_simpleBlobDetector", &_simpleBlobDetector, List::create(_["image"],
    _["min_threshold"], _["max_threshold"], _["threshold_step"],
    _["min_repeatability"], _["min_dist_between_blobs"], _["filter_by_area"],
    _["min_area"], _["max_area"], _["filter_by_color"], _["blob_color"],
    _["filter_by_circularity"], _["min_circularity"], _["max_circularity"],
    _["filter_by_convexity"], _["min_convexity"], _["max_convexity"],
    _["filter_by_inertia"], _["min_inertia_ratio"], _["max_inertia_ratio"]), "");
}

#include "morphology.h"
RCPP_MODULE(methods_Morphology) {

  Rcpp::function("_morph", &_morph, List::create(_["image"], _["operation"], _["k_shape"],
    _["k_height"], _["k_width"], _["iterations"], _["target"]), "");
  Rcpp::function("_morphCustom", &_morphCustom, List::create(_["image"], _["operation"],
    _["kernel"], _["iterations"], _["target"]), "");
}

#include "filters.h"
RCPP_MODULE(methods_Filters) {
  Rcpp::function("_filter2D", &_filter2D, List::create(_["image"], _["kernel"], _["target"]), "");
  Rcpp::function("_sepFilter2D", &_sepFilter2D, List::create(_["image"], _["kernel_x"],
    _["kernel_y"], _["target"]), "");
  Rcpp::function("_gaussianBlur", &_gaussianBlur, List::create(_["image"], _["k_height"],
    _["k_width"], _["sigma_x"], _["sigma_y"], _["target"]), "");
  // Rcpp::function("_ugaussianBlur", &_ugaussianBlur, List::create(_["image"], _["k_height"],
  //   _["k_width"], _["sigma_x"], _["sigma_y"], _["target"]), "");
  Rcpp::function("_boxFilter", &_boxFilter, List::create(_["image"], _["k_height"],
    _["k_width"], _["target"]), "");
  Rcpp::function("_blur", &_blur, List::create(_["image"], _["k_height"], _["k_width"],
    _["target"]), "");
  Rcpp::function("_medianBlur", &_medianBlur, List::create(_["image"], _["k_size"],
    _["target"]), "");
  Rcpp::function("_sqrBoxFilter", &_sqrBoxFilter, List::create(_["image"], _["k_height"],
    _["k_width"], _["normalize"], _["target"]), "");
  Rcpp::function("_scharr", &_scharr, List::create(_["image"], _["dx"], _["dy"],
    _["scale"], _["target"]), "");
  Rcpp::function("_sobel", &_sobel, List::create(_["image"], _["dx"], _["dy"],
    _["k_size"], _["scale"], _["target"]), "");
  Rcpp::function("_laplacian", &_laplacian, List::create(_["image"], _["k_size"],
    _["scale"], _["target"]), "");
  Rcpp::function("_bilateralFilter", &_bilateralFilter, List::create(_["image"], _["d"],
    _["sigma_color"], _["sigma_space"], _["target"]), "");
  Rcpp::function("_adaptiveThreshold", &_adaptiveThreshold, List::create(_["image"], _["max_value"],
    _["method"], _["threshold_type"], _["block_size"], _["C"], _["target"]), "");
  Rcpp::function("_threshold", &_threshold, List::create(_["image"], _["thresh"], _["max_value"],
    _["threshold_type"], _["target"]), "");
  Rcpp::function("_getGaborKernel", &_getGaborKernel, List::create(_["width"], _["height"],
    _["sigma"], _["theta"], _["lambda"], _["gamma"], _["psi"]), "");
  Rcpp::function("_getStructuringElement", &_getStructuringElement,
           List::create(_["k_shape"], _["k_width"], _["k_height"],
                        _["anchor_x"], _["anchor_y"]), "");
  // Rcpp::function("_getGaussianKernel", &_getGaussianKernel, List::create(_["ksize"],
  //   _["sigma"]), "");
  Rcpp::function("_pyrDown", &_pyrDown, List::create(_["image"], _["target"]), "");
  Rcpp::function("_pyrUp", &_pyrUp, List::create(_["image"], _["target"]), "");
}

#include "display.h"
RCPP_MODULE(methods_Display) {
  Rcpp::function("_newDisplay", &_newDisplay, List::create(_["window_name"], _["height"],
    _["width"]), "");
  Rcpp::function("_display", &_display, List::create(_["image"], _["window_name"],
    _["delay"], _["height"], _["width"], _["interpolation"]), "");
  Rcpp::function("_destroyDisplay", &_destroyDisplay, List::create(_["window_name"]), "");
  Rcpp::function("_destroyAllDisplays", &_destroyAllDisplays, List::create(), "");
  Rcpp::function("_selectBoundingBoxes", &_selectBoundingBoxes, List::create(_["image"],
    _["window_name"], _["crosshair"]), "");
  Rcpp::function("_click", &_click, List::create(_["window_name"]), "");
}

#include "draw.h"
RCPP_MODULE(methods_Draw) {
  Rcpp::function("_drawRectangles", &_drawRectangles, List::create(_["image"], _["pt1_x"],
    _["pt1_y"], _["pt2_x"], _["pt2_y"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawRotatedRectangles", &_drawRotatedRectangles, List::create(_["image"],
    _["x"], _["y"], _["axis1"], _["axis2"], _["angle"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawCircles", &_drawCircles, List::create(_["image"], _["x"], _["y"],
    _["radius"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawEllipses", &_drawEllipses, List::create(_["image"], _["x"], _["y"],
    _["axis1"], _["axis2"], _["angle"], _["start_angle"], _["end_angle"],
    _["color"], _["thickness"]), "");
  Rcpp::function("_drawLines", &_drawLines, List::create(_["image"], _["pt1_x"], _["pt1_y"],
    _["pt2_x"], _["pt2_y"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawPolyLines", &_drawPolyLines, List::create(_["image"],
    _["line"], _["isClosed"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawArrows", &_drawArrows, List::create(_["image"], _["pt1_x"], _["pt1_y"],
    _["pt2_x"], _["pt2_y"], _["tip_length"], _["color"], _["thickness"]), "");
  Rcpp::function("_drawTexts", &_drawTexts, List::create(_["image"], _["text"], _["x"], _["y"],
    _["font_face"], _["font_scale"], _["color"], _["thickness"], _["bl_orig"]), "");
  Rcpp::function("_getTextSize", &_getTextSize, List::create(_["text"], _["font_face"],
    _["font_scale"], _["thickness"]), "");
  Rcpp::function("_fillPoly", &_fillPoly, List::create(_["image"], _["polygon"],
    _["color"]), "");
  Rcpp::function("_fillConvexPoly", &_fillConvexPoly, List::create(_["image"], _["polygon"],
    _["color"]), "");
  Rcpp::function("_inpaint", &_inpaint, List::create(_["image"], _["mask"], _["radius"],
    _["method"], _["target"]), "");
  Rcpp::function("_setTo", &_setTo, List::create(_["image"], _["mask"], _["color"]), "");
}

#include "geometry.h"
RCPP_MODULE(methods_Geometry) {
  Rcpp::function("_resize", &_resize, List::create(_["image"], _["height"], _["width"],
    _["fx"], _["fy"], _["interpolation"], _["target"]), "");
  Rcpp::function("_flip", &_flip, List::create(_["image"], _["flipCode"], _["target"]), "");
}

#include "shape.h"
RCPP_MODULE(methods_Shape) {
  Rcpp::function("_findContours", &_findContours, List::create(_["image"], _["mode"],
    _["method"], _["offset"]), "");
  Rcpp::function("_connectedComponentsTAB", &_connectedComponentsTAB, List::create(_["image"],
    _["connectivity"], _["algorithm"], _["target"]), "");
  Rcpp::function("_connectedComponentsNOTAB", &_connectedComponentsNOTAB, List::create(_["image"],
    _["connectivity"], _["algorithm"], _["target"]), "");
  Rcpp::function("_connectedComponentsWithStatsTAB", &_connectedComponentsWithStatsTAB,
           List::create(_["image"], _["connectivity"], _["algorithm"], _["target"]), "");
  Rcpp::function("_connectedComponentsWithStatsNOTAB", &_connectedComponentsWithStatsNOTAB,
           List::create(_["image"], _["connectivity"], _["algorithm"], _["target"]), "");
  Rcpp::function("_watershed", &_watershed, List::create(_["image"], _["markers"]), "");
  Rcpp::function("_fitEllipse", &_fitEllipse, List::create(_["points"]), "");
  Rcpp::function("_fitEllipseAMS", &_fitEllipseAMS, List::create(_["points"]), "");
  Rcpp::function("_fitEllipseDirect", &_fitEllipseDirect, List::create(_["points"]), "");
  Rcpp::function("_contourArea", &_contourArea, List::create(_["x"], _["y"], _["oriented"]), "");
  Rcpp::function("_convexHull", &_convexHull, List::create(_["points"], _["clockwise"]), "");
  Rcpp::function("_convexityDefects", &_convexityDefects, List::create(_["contour"],
           _["convexHull"]), "");
  Rcpp::function("_momentsCT", &_momentsCT, List::create(_["contour"]), "");
  Rcpp::function("_momentsIMG", &_momentsIMG, List::create(_["image"], _["binary"]), "");
  Rcpp::function("_matchShapesCT", &_matchShapesCT, List::create(_["contour1"],
            _["contour2"], _["method"]), "");
  Rcpp::function("_matchShapesIMG", &_matchShapesIMG, List::create(_["image1"],
           _["image2"], _["method"]), "");
  Rcpp::function("_minAreaRect", &_minAreaRect, List::create(_["points"]), "");
  Rcpp::function("_arcLength", &_arcLength, List::create(_["curve"], _["closed"]), "");
  Rcpp::function("_approxPolyDP", &_approxPolyDP, List::create(_["curve"], _["epsilon"], _["closed"]), "");
  Rcpp::function("_pline", &_pline, List::create(_["image"], _["xi"], _["yi"],
           _["connectivity"], _["leftToRight"]), "");
}

#include "transform.h"
RCPP_MODULE(methods_Transform) {
  Rcpp::function("_findHomography", &_findHomography, List::create(_["from"], _["to"],
    _["method"], _["ransacReprojThreshold"], _["maxIters"], _["confidence"]), "");
  Rcpp::function("_findTransformECC", &_findTransformECC, List::create(_["image1"], _["image2"],
    _["warpMatrix"], _["warpMode"], _["count"], _["eps"],  _["mask"], _["gaussFiltSize"]), "");
  Rcpp::function("_computeECC", &_computeECC, List::create(_["image1"], _["image2"], _["mask"]), "");
  Rcpp::function("_findTransformORB", &_findTransformORB, List::create(_["image1"], _["image2"],
    _["warpMode"], _["maxFeatures"], _["descriptorMatcher"], _["matchFrac"],
    _["homographyMethod"]), "");
  Rcpp::function("_getRotationMatrix2D", &_getRotationMatrix2D, List::create(_["center"],
    _["angle"], _["scale"]), "");
  Rcpp::function("_rotate", &_rotate, List::create(_["image"], _["rotateCode"], _["target"]), "");
  Rcpp::function("_getPerspectiveTransform", &_getPerspectiveTransform,
    List::create(_["from"], _["to"]), "");
  Rcpp::function("_getAffineTransform", &_getAffineTransform,
    List::create(_["from"], _["to"]), "");
  Rcpp::function("_warpAffine", &_warpAffine, List::create(_["image"], _["m"],
    _["interpMode"], _["borderType"], _["borderColor"], _["target"]), "");
  Rcpp::function("_warpPerspective", &_warpPerspective, List::create(_["image"], _["m"],
    _["interpMode"], _["borderType"], _["borderColor"], _["target"]), "");
  Rcpp::function("_warpPolar", &_warpPolar, List::create(_["image"], _["center"],
    _["maxRadius"], _["flags"], _["target"]), "");
  Rcpp::function("_distanceTransform", &_distanceTransform, List::create(_["image"],
    _["distanceType"], _["maskSize"], _["target"]), "");
  Rcpp::function("_floodFill", &_floodFill, List::create(_["image"], _["seedPoint"],
    _["newVal"], _["loDiff"], _["upDiff"], _["connectivity"]), "");
  Rcpp::function("_LUT", &_LUT, List::create(_["image"], _["lut"], _["target"]), "");
  Rcpp::function("_histEqGRAY", &_histEqGRAY, List::create(_["image"], _["target"]), "");
  Rcpp::function("_histEqBGR", &_histEqBGR, List::create(_["image"], _["target"]), "");
  Rcpp::function("_grabCut", &_grabCut, List::create(_["image"], _["mask"], _["rect"],
    _["bgdModel"], _["fgdModel"], _["iterCount"], _["mode"]), "");
  Rcpp::function("_vconcat", &_vconcat, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_hconcat", &_hconcat, List::create(_["image1"], _["image2"], _["target"]), "");
  Rcpp::function("_reduce", &_reduce, List::create(_["image"], _["dim"], _["rtype"], _["target"]), "");
  Rcpp::function("_CLAHE", &_CLAHE, List::create(_["image"], _["clipLimit"],
    _["nTiles"], _["target"]), "");
}

#include "feature.h"
RCPP_MODULE(methods_Feature) {
  Rcpp::function("_canny", &_canny, List::create(_["image"], _["threshold1"],
    _["threshold2"], _["apertureSize"], _["L2gradient"], _["target"]), "");
  Rcpp::function("_houghCircles", &_houghCircles, List::create(_["image"], _["method"],
    _["dp"], _["minDist"], _["param1"], _["param2"], _["minRadius"], _["maxRadius"]), "");
  Rcpp::function("_houghLinesP", &_houghLinesP, List::create(_["image"], _["rho"],
    _["theta"], _["threshold"], _["minLineLength"], _["maxLineGap"]), "");
  Rcpp::function("_goodFeaturesToTrack", &_goodFeaturesToTrack, List::create(_["image"],
  _["maxCorners"], _["qualityLevel"], _["minDistance"], _["mask"],
    _["blockSize"], _["gradientSize"], _["useHarrisDetector"],  _["k"]), "");
  Rcpp::function("_ORBkeypoints", &_ORBkeypoints, List::create(_["image"], _["mask"],
    _["nfeatures"], _["scaleFactor"], _["nlevels"], _["edgeThreshold"],
    _["firstLevel"], _["WTA_K"], _["scoreType"], _["patchSize"], _["fastThreshold"]), "");
  Rcpp::function("_matchKeypoints", &_matchKeypoints, List::create(_["descriptor1"], _["descriptor2"],
    _["descriptorMatcher"], _["matchFrac"]), "");
}

#include "autothresh.h"
RCPP_MODULE(methods_Autothresh) {
  Rcpp::function("_autothreshIJ", &_autothreshIJ, List::create(_["data"]), "");
  Rcpp::function("_autothreshHuang", &_autothreshHuang, List::create(_["data"]), "");
  Rcpp::function("_autothreshHuang2", &_autothreshHuang2, List::create(_["data"]), "");
  Rcpp::function("_autothreshIM", &_autothreshIM, List::create(_["data"]), "");
  Rcpp::function("_autothreshIsoData", &_autothreshIsoData, List::create(_["data"]), "");
  Rcpp::function("_autothreshLi", &_autothreshLi, List::create(_["data"]), "");
  Rcpp::function("_autothreshME", &_autothreshME, List::create(_["data"]), "");
  Rcpp::function("_autothreshMean", &_autothreshMean, List::create(_["data"]), "");
  Rcpp::function("_autothreshMinErrorI", &_autothreshMinErrorI, List::create(_["data"]), "");
  Rcpp::function("_autothreshMinimum", &_autothreshMinimum, List::create(_["data"]), "");
  Rcpp::function("_autothreshMoments", &_autothreshMoments, List::create(_["data"]), "");
  Rcpp::function("_autothreshOtsu", &_autothreshOtsu, List::create(_["data"]), "");
  Rcpp::function("_autothreshPercentile", &_autothreshPercentile, List::create(_["data"]), "");
  Rcpp::function("_autothreshRenyiEntropy", &_autothreshRenyiEntropy, List::create(_["data"]), "");
  Rcpp::function("_autothreshShanbhag", &_autothreshShanbhag, List::create(_["data"]), "");
  Rcpp::function("_autothreshTriangle", &_autothreshTriangle, List::create(_["data"]), "");
  Rcpp::function("_autothreshYen", &_autothreshYen, List::create(_["data"]), "");
}

#include "ximgproc.h"
RCPP_MODULE(methods_Ximgproc) {
  Rcpp::function("_anisotropicDiffusion", &_anisotropicDiffusion,
           List::create(_["image"], _["alpha"], _["K"], _["niters"], _["target"]), "");
  Rcpp::function("_edgePreservingFilter", &_edgePreservingFilter,
           List::create(_["image"], _["d"], _["threshold"], _["target"]), "");
  Rcpp::function("_niBlackThreshold", &_niBlackThreshold,
           List::create(_["image"], _["maxValue"], _["type"], _["blockSize"],
                        _["k"], _["binarizationMethod"], _["r"], _["target"]), "");
  Rcpp::function("_thinning", &_thinning,
           List::create(_["image"], _["thinningType"], _["target"]), "");
}

#include "calib3d.h"
RCPP_MODULE(methods_Calib3d) {
  Rcpp::function("_findChessboardCorners", &_findChessboardCorners,
           List::create(_["image"], _["pprow"], _["ppcol"], _["flags"]), "");
  Rcpp::function("_cornerSubPix", &_cornerSubPix,
           List::create(_["image"], _["corners"], _["winSize"], _["zeroZone"],
                        _["maxit"], _["eps"]), "");
  Rcpp::function("_calibrateCameraRO", &_calibrateCameraRO,
           List::create(_["refPoints"], _["imgPoints"], _["imgSize"], _["iFixedPoint"],
                        _["flags"], _["maxit"], _["eps"]), "");
  Rcpp::function("_getOptimalNewCameraMatrix", &_getOptimalNewCameraMatrix,
           List::create(_["cameraMatrix"], _["distCoeffs"], _["imgSize"], _["alpha"],
                        _["centerPrincipalPoint"]), "");
  Rcpp::function("_undistort", &_undistort, List::create(_["image"], _["cameraMatrix"],
    _["distCoeffs"], _["newCameraMatrix"], _["target"]), "");
  Rcpp::function("_undistortPoints", &_undistortPoints, List::create(_["points"],
    _["cameraMatrix"], _["distCoeffs"], _["newCameraMatrix"]), "");
  Rcpp::function("_initUndistortRectifyMap", &_initUndistortRectifyMap, List::create(
    _["cameraMatrix"], _["distCoeffs"], _["R"], _["newCameraMatrix"],
    _["height"], _["width"]), "");
  Rcpp::function("_remap", &_remap, List::create(_["image"], _["map1"],
    _["map2"], _["interpolation"], _["borderMode"], _["borderColor"],
    _["target"]), "");
}

#include "motion.h"
RCPP_MODULE(methods_Motion) {
  Rcpp::function("_createHanningWindow", &_createHanningWindow, List::create(_["winSize"], _["type"], _["target"]), "");
  Rcpp::function("_phaseCorrelate", &_phaseCorrelate, List::create(_["image1"], _["image2"]), "");
  Rcpp::function("_phaseCorrelateWin", &_phaseCorrelateWin, List::create(_["image1"], _["image2"], _["window"]), "");
}