test_that("plot.pacea_area works with pmfc_major_4b", {
  expect_no_error(plot(pmfc_major_4b))
})

test_that("plot.pacea_area works with pmfc_minor_1", {
  expect_no_error(plot(pmfc_minor_1))
})

test_that("plot.pacea_area works with bc and eez layers", {
  expect_no_error(plot(pmfc_major_4b, bc = TRUE, eez = TRUE))
})

test_that("plot.pacea_area works with restrict_plot", {
  expect_no_error(plot(pmfc_major_4b, restrict_plot = TRUE))
})

test_that("plot.pacea_area works with custom area_outline_col and linewidth", {
  expect_no_error(plot(pmfc_major_4b, area_outline_col = "red", area_outline_linewidth = 2))
})

test_that("plot.pacea_area works with all options combined", {
  expect_no_error(plot(pmfc_major_4b,
                       bc = TRUE,
                       eez = TRUE,
                       area_outline_col = "blue",
                       area_outline_linewidth = 1.5,
                       restrict_plot = TRUE,
                       buffer_proportion = 0.1))
})

test_that("plot.pacea_area requires pacea_area object", {
  expect_error(plot.pacea_area(data.frame(x = 1)),
               "'x' must be a 'pacea_area' object")
})

test_that("plot.pacea_area works with custom axis labels", {
  expect_no_error(plot(pmfc_major_4b,
                       restrict_plot = TRUE,
                       x_axis_labels = c(-128, -125, -122),
                       y_axis_labels = c(48, 50, 52)))
})
