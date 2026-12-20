# print() and plot() methods for the five post-estimation classes
library(UtopiaPlanitia)

test_that("print methods run and return their object invisibly", {
  d <- dp_d2(); fn <- dp_fit(d, "none"); fc <- dp_fit(d, "crossfit")
  objs <- list(dr_curve(fn, c("G", "X1")), dr_project(fn), dr_vimp(fc), dr_omnibus(fc), dr_diagnose(fc))
  for (o in objs) {
    out <- capture.output(v <- withVisible(print(o)))
    expect_false(v$visible); expect_identical(v$value, o); expect_gt(length(out), 3)
  }
})

test_that("plot methods return ggplot objects that build", {
  skip_if_not_installed("ggplot2")
  d <- dp_d2(); fn <- dp_fit(d, "none"); fc <- dp_fit(d, "crossfit")
  p <- plot(dr_curve(fn, c("G", "X1"))); expect_s3_class(p, "ggplot"); expect_no_error(ggplot2::ggplot_build(p))
  v <- dr_vimp(fc)
  for (sc in c("relative", "absolute")) { p <- plot(v, scale = sc); expect_s3_class(p, "ggplot"); expect_no_error(ggplot2::ggplot_build(p)) }
  dg <- dr_diagnose(fc)
  for (w in c("overlap", "calibration", "learners", "scores")) { p <- plot(dg, which = w); expect_s3_class(p, "ggplot"); expect_no_error(ggplot2::ggplot_build(p)) }
})
