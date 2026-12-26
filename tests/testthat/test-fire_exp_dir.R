test_that("fire_exp_dir() input checks and function messages work", {
  pt <- pts(1)
  pts <- pts(2)
  exp <- exposure()
  expect_error(fire_exp_dir(2, pt),
               "`exposure` must be a SpatRaster object")
  expect_error(fire_exp_dir(exp, 2),
               "`value` must be a SpatVector object")
  expect_message(fire_exp_dir(exp, pts),
                 "Value object provided has more than one feature")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c("a", 2, 3)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt,
                            t_lengths = matrix(c(1000, 2000, 3000), nrow = 1)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt, t_lengths = numeric(0)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c(1000, NA)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c(1000, Inf)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c(1000, NaN)),
               "`t_lengths` must be a vector of numeric values")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c(1000, 0)),
               "`t_lengths` values must be greater than 0")
  expect_error(fire_exp_dir(exp, pt, t_lengths = c(1000, -500)),
               "`t_lengths` values must be greater than 0")
  expect_error(fire_exp_dir(exp, pt, interval = "a"),
               "`interval` must be one of: ")
  expect_error(fire_exp_dir(exp, pt, thresh_exp = "a"),
               "`thresh_exp` must be a numeric value between 0-1")
  expect_error(fire_exp_dir(exp, pt, thresh_viable = 2),
               "`thresh_viable` must be a numeric value between 0-1")
})


test_that("fire_exp_dir() returns object with correct class", {
  pt <- pts(1)
  exp <- exposure()
  expect_s4_class(fire_exp_dir(exp, pt), "SpatVector")
  expect_s3_class(fire_exp_dir(exp, pt, table = TRUE), "data.frame")
})

test_that("fire_exp_dir() runs when input conditions are met", {
  pt <- pts(1)
  v <- polygon()
  exp <- exposure()
  expect_no_error(fire_exp_dir(exp, pt))
  expect_no_error(fire_exp_dir(exp, v))
  expect_no_error(fire_exp_dir(exp, pt, table = TRUE))
  expect_no_error(fire_exp_dir(exp, v, table = TRUE))
  expect_no_error(fire_exp_dir(exp, v, t_lengths = c(2000, 2000, 2000)))
  expect_no_error(fire_exp_dir(exp, v, interval = 5))
  expect_no_error(fire_exp_dir(exp, pt, thresh_exp = 0.5))
  expect_no_error(fire_exp_dir(exp, pt, thresh_viable = 0.5))
})

test_that("fire_exp_dir() supports variable numbers of segments in t_lengths", {
  pt <- pts(1)
  v <- polygon()
  exp <- exposure()

  t_one <- fire_exp_dir(exp, pt, t_lengths = 5000, interval = 10)
  expect_equal(nrow(t_one), 36)
  expect_equal(unique(as.data.frame(t_one)$seg), "seg1")

  t_two <- fire_exp_dir(exp, pt, t_lengths = c(3000, 4000), interval = 10)
  df_two <- as.data.frame(t_two)
  expect_equal(nrow(t_two), 72)
  expect_equal(unique(df_two$seg), c("seg1", "seg2"))
  seg_lens_two <- terra::perim(terra::project(t_two, "EPSG:4326"))[1:2]
  expect_equal(round(seg_lens_two), c(3000, 4000), tolerance = 5)

  t_four <- fire_exp_dir(exp, v, t_lengths = c(1000, 2000, 3000, 4000),
                         interval = 10, table = TRUE)
  expect_equal(nrow(t_four), 144)
  expect_equal(unique(t_four$seg), c("seg1", "seg2", "seg3", "seg4"))

  t_named <- fire_exp_dir(exp, pt, t_lengths = c(a = 3000, b = 4000),
                          interval = 10, table = TRUE)
  expect_equal(nrow(t_named), 72)

  t_ten <- fire_exp_dir(exp, pt, t_lengths = rep(1000, 10), interval = 10,
                        table = TRUE)
  expect_equal(nrow(t_ten), 360)
  expect_equal(unique(t_ten$seg), paste0("seg", 1:10))
})
