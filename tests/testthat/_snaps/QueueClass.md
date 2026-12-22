# readNext() on a queue names the valid values of target

    Code
      readNext(q, target = "x")
    Condition
      Error in `readNext.Rcpp_Queue()`:
      ! 'target' must be an Image object or "new".

# dim.Rcpp_Queue() names the invalid argument

    Code
      dim.Rcpp_Queue(1)
    Condition
      Error in `dim.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

# frame() gives an error when a queue has no unread frame

    Code
      frame(q)
    Condition
      Error in `frame.Rcpp_Queue()`:
      ! The queue has no unread frame.

