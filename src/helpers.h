template <class T>
auto _dim(T& x) { return x.dim(); }

template <class T>
bool _onGPU(T& x) { return x.onGPU(); }
