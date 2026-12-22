template <class T>
auto _dim(T& x) { return x.dim(); }

template <class T>
bool _onGPU(T& x) { return x.onGPU(); }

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
int _frame(T& x) { return x.frame(); }
