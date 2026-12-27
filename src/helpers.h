// Intent of the forwarders below: call the method of the same name (_new: the
// constructor) and return its result unchanged, so that R can bind it.
template <class T>
auto _dim(T& x) { return x.dim(); }

template <class T>
bool _onGPU(T& x) { return x.onGPU(); }

template <class T, class... Args>
Rcpp::object<T> _new(Args... args) { return Rcpp::object<T>(new T(args...)); }

template <class T>
int _nchan(T& x) { return x.nchan(); }

template <class T>
bool _full(T& x) { return x.full(); }

template <class T>
bool _empty(T& x) { return x.empty(); }

template <class T>
double _capacity(T& x) { return x.capacity(); }

template <class T>
double _length(T& x) { return x.length(); }

template <class T>
void _reset(T& x) { x.reset(); }

template <class T>
int _nframes(T& x) { return x.nframes(); }

template <class T>
int _frame(T& x) { return x.frame(); }

template <class T>
bool _isOpened(T& x) { return x.isOpened(); }

template <class T>
void _release(T& x) { x.release(); }

template <class T>
std::string _codec(T& x) { return x.codec(); }

template <class T>
double _fps(T& x) { return x.fps(); }

template <class T>
std::string _api(T& x) { return x.api(); }

template <class T>
std::string _output(T& x) { return x.output(); }
