skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("splines")
skip_if_not_installed("withr")

withr::with_environment(
  new.env(),
  test_that("ggpredict, custom spline function", {
    # custom function for splines (#260)
    fit <- lm(
      barthtot ~ c12hour + splines::bs(neg_c_7, df = 9) * c161sex + e42dep,
      data = efc
    )
    p1 <- ggpredict(fit, terms = c("neg_c_7", "c161sex", "e42dep"))
    bs9 <<- function(x) splines::bs(x, df = 9) # <---- put spline in a custom function
    fit <- lm(barthtot ~ c12hour + bs9(neg_c_7) * c161sex + e42dep, data = efc)
    p2 <- ggpredict(fit, terms = c("neg_c_7", "c161sex", "e42dep"))
    expect_equal(p1$predicted[1:8], p2$predicted[1:8], tolerance = 1e-4)
  })
)

test_that("ggpredict, zero-inflated glmmTMB with ns() and knots (#240)", {
  skip_if_not_installed("glmmTMB")
  data_e <- data.frame(
    positives = c(3L, 2L, 0L, 7L, 0L, 5L, 0L, 3L, 6L, 0L, 2L, 0L, 2L, 3L, 2L, 14L, 1L, 3L, 3L, 0L),
    values = c(
      86.1702127659574, 100, 81.0344827586207, 98.7341772151899, 97.5903614457831,
      98.1308411214953, 96.551724137931, 100, 100, 96.045197740113, 99.1150442477876,
      98.8888888888889, 100, 91.6279069767442, 33.3333333333333, 0,
      92.3076923076923, 24, 0, 93.5483870967742
    )
  )
  m <- glmmTMB::glmmTMB(
    positives ~ splines::ns(values, 3, knots = seq(min(values), max(values), length = 4)[2:3]),
    data = data_e,
    ziformula = ~1,
    family = poisson
  )
  out <- ggpredict(m, "values [all]", type = "zero_inflated", verbose = FALSE)
  expect_s3_class(out, "ggeffects")
  expect_identical(nrow(out), length(unique(data_e$values)))
  expect_true(all(is.finite(out$predicted)))
  expect_output(print(out), "Expected counts")
})
