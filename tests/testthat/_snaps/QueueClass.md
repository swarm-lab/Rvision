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
      ! 'x' must be a Queue object that was not restored from a file.

# frame() gives an error when a queue has no unread frame

    Code
      frame(q)
    Condition
      Error in `frame.Rcpp_Queue()`:
      ! The queue has no unread frame.

# frame() and length() of a queue name the invalid argument

    Code
      frame.Rcpp_Queue(1)
    Condition
      Error in `frame.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

---

    Code
      length.Rcpp_Queue(1)
    Condition
      Error in `length.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

# queue() names the invalid argument

    Code
      queue(v, size = "a")
    Condition
      Error in `queue()`:
      ! 'size' must be one whole number, at least 1.

---

    Code
      queue(v, size = NA)
    Condition
      Error in `queue()`:
      ! 'size' must be one whole number, at least 1.

---

    Code
      queue(v, delay = "a")
    Condition
      Error in `queue()`:
      ! 'delay' must be one whole number, at least 0.

# a source in a queue cannot be read until the queue is released

    Code
      readNext(v)
    Condition
      Error:
      ! The source is in a queue. Call release() on the Queue object first.

---

    Code
      readFrame(v, 1)
    Condition
      Error:
      ! The source is in a queue. Call release() on the Queue object first.

---

    Code
      setProp(v, "POS_FRAMES", 1)
    Condition
      Error:
      ! The source is in a queue. Call release() on the Queue object first.

---

    Code
      release(v)
    Condition
      Error:
      ! The source is in a queue. Call release() on the Queue object first.

---

    Code
      queue(v)
    Condition
      Error:
      ! The source is in a queue. Call release() on the Queue object first.

# release() closes a queue for every reference to it

    Code
      length(keep)
    Condition
      Error in `length.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

---

    Code
      dim(keep)
    Condition
      Error in `dim.Rcpp_Queue()`:
      ! 'x' must be a Queue object that was not released.

# queue() rejects a wrong overflow

    Code
      queue(v, overflow = 2)
    Condition
      Error in `queue()`:
      ! 'overflow' must be one of: pause, replace, grow

---

    Code
      queue(v, overflow = 5)
    Condition
      Error in `queue()`:
      ! 'overflow' must be one of: pause, replace, grow

