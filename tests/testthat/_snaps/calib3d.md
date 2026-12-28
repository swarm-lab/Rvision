# undistort() names the valid values of target

    Code
      undistort(img, k, matrix(0, 1, 5), target = "x")
    Condition
      Error in `undistort()`:
      ! 'target' must be an Image object or "new".

# undistortPoints() rejects input that it cannot use

    Code
      f(p, k * NA, d, k, 240)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(p, k, d, k * 0, 240)
    Condition
      Error in `f()`:
      ! 'new_camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(p, k, d * NA, k, 240)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(c(1, 2), k, d, k, 240)
    Condition
      Error in `f()`:
      ! 'points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      f(p == 1, k, d, k, 240)
    Condition
      Error in `f()`:
      ! 'points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      f(cbind(p, 1), k, d, k, 240)
    Condition
      Error in `f()`:
      ! 'points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      f(p[0, ], k, d, k, 240)
    Condition
      Error in `f()`:
      ! 'points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      f(replace(p, 1, NA), k, d, k, 240)
    Condition
      Error in `f()`:
      ! 'points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      f(p, k, d, k, 0)
    Condition
      Error in `f()`:
      ! 'nrow' must be one positive whole number.
    Code
      f(p, k, d, k, 240.5)
    Condition
      Error in `f()`:
      ! 'nrow' must be one positive whole number.

# getOptimalNewCameraMatrix() rejects input that it cannot use

    Code
      f(NULL, d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k * NA, d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k * 0, d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(matrix(1, 2, 3), d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(matrix(as.character(k), 3), d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k > 0, d, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k, NULL, 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, rep(0, 5), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, matrix("0", 1, 5), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, matrix(FALSE, 1, 5), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, matrix(0, 1, 6), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, t(d), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, matrix(0, 5, 5), 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, d * NA, 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, d, 0, 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, 240, -320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, NA, 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, 240, c(320, 1))
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, 240.7, 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, c(240, 1), 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, 240, 320.7)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, 240, 320, alpha = "0.5")
    Condition
      Error in `f()`:
      ! 'alpha' must be one number from 0 to 1.
    Code
      f(k, d, 240, 320, alpha = -1)
    Condition
      Error in `f()`:
      ! 'alpha' must be one number from 0 to 1.
    Code
      f(k, d, 240, 320, alpha = 2)
    Condition
      Error in `f()`:
      ! 'alpha' must be one number from 0 to 1.
    Code
      f(k, d, 240, 320, alpha = NA_real_)
    Condition
      Error in `f()`:
      ! 'alpha' must be one number from 0 to 1.
    Code
      f(k, d, 240, 320, alpha = c(0, 1))
    Condition
      Error in `f()`:
      ! 'alpha' must be one number from 0 to 1.
    Code
      f(k, d, 240, 320, center_principal_point = NA)
    Condition
      Error in `f()`:
      ! 'center_principal_point' must be TRUE or FALSE.

# initUndistortRectifyMap() rejects input that it cannot use

    Code
      f(k * NA, d, k, 240, 320)
    Condition
      Error in `f()`:
      ! 'camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k, d, k * 0, 240, 320)
    Condition
      Error in `f()`:
      ! 'new_camera_matrix' must be a 3x3 numeric matrix with only finite values and a positive diagonal.
    Code
      f(k, d * NA, k, 240, 320)
    Condition
      Error in `f()`:
      ! 'dist_coefs' must be a numeric matrix with 1 row, 4, 5, 8, 12 or 14 columns and only finite values.
    Code
      f(k, d, k, 0, 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, k, 240, -1)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, k, 240.7, 320)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, k, 240, 320.7)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' must each be one positive whole number.
    Code
      f(k, d, k, 1e+09, 1e+09)
    Condition
      Error in `f()`:
      ! 'nrow' and 'ncol' set an image size above the memory limit, see mem.maxVSize().

# calibrateCamera() rejects input that it cannot use

    Code
      run(r = list(), i = list())
    Condition
      Error in `calibrateCamera()`:
      ! 'ref_points' and 'img_points' must be lists that are not empty and have the same length.
    Code
      run(r = ref, i = img)
    Condition
      Error in `calibrateCamera()`:
      ! 'ref_points' and 'img_points' must be lists that are not empty and have the same length.
    Code
      run(r = "a")
    Condition
      Error in `calibrateCamera()`:
      ! 'ref_points' and 'img_points' must be lists that are not empty and have the same length.
    Code
      run(i = "a")
    Condition
      Error in `calibrateCamera()`:
      ! 'ref_points' and 'img_points' must be lists that are not empty and have the same length.
    Code
      run(i = list(array(img, c(9, 2, 1))))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'img_points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      run(fixed_point = TRUE)
    Condition
      Error in `calibrateCamera()`:
      ! 'fixed_point' must be one whole number.
    Code
      run(i = list(img, img))
    Condition
      Error in `calibrateCamera()`:
      ! 'ref_points' and 'img_points' must be lists that are not empty and have the same length.
    Code
      run(r = list(ref[, 1:2]))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'ref_points' must be a numeric matrix with 3 columns, at least 1 row and only finite values.
    Code
      run(r = list(cbind(ref, 1)))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'ref_points' must be a numeric matrix with 3 columns, at least 1 row and only finite values.
    Code
      run(r = list(cbind(ref[, 1:2], 1)))
    Condition
      Error in `calibrateCamera()`:
      ! The third column (z) of each matrix in 'ref_points' must be 0.
    Code
      run(r = list(replace(ref, 1, NA)))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'ref_points' must be a numeric matrix with 3 columns, at least 1 row and only finite values.
    Code
      run(r = list(ref[0, ]))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'ref_points' must be a numeric matrix with 3 columns, at least 1 row and only finite values.
    Code
      run(i = list(img[, 1, drop = FALSE]))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'img_points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      run(i = list(replace(img, 1, Inf)))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'img_points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      run(i = list(as.data.frame(img)))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'img_points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      run(i = list(img == 1))
    Condition
      Error in `calibrateCamera()`:
      ! Each element of 'img_points' must be a numeric matrix with 2 columns, at least 1 row and only finite values.
    Code
      run(i = list(img[-1, ]))
    Condition
      Error in `calibrateCamera()`:
      ! Each matrix in 'ref_points' must have the same number of rows as the corresponding matrix in 'img_points'.
    Code
      run(nr = c(10, 10))
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(nr = 0)
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(nc = 1.5)
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(nc = "10")
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(maxit = 0)
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(maxit = 1e+10)
    Condition
      Error in `calibrateCamera()`:
      ! 'nrow', 'ncol' and 'maxit' must each be one positive whole number.
    Code
      run(fixed_point = 1.7)
    Condition
      Error in `calibrateCamera()`:
      ! 'fixed_point' must be one whole number.
    Code
      run(fixed_point = NA)
    Condition
      Error in `calibrateCamera()`:
      ! 'fixed_point' must be one whole number.
    Code
      run(eps = NA_real_)
    Condition
      Error in `calibrateCamera()`:
      ! 'eps' must be one finite number.
    Code
      run(eps = c(1, 2))
    Condition
      Error in `calibrateCamera()`:
      ! 'eps' must be one finite number.

# remap() scales border color and alpha for new and Image targets

    Code
      invisible(remap(one, map, map, border_color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(remap(two, map, map, border_color = "red"))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# remap() names the valid values of border_type

    Code
      remap(img, map, map, border_type = "x")
    Condition
      Error in `remap()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent.

# remap() names the valid values of target

    Code
      remap(img, map, map, target = "x")
    Condition
      Error in `remap()`:
      ! 'target' must be an Image object or "new".

