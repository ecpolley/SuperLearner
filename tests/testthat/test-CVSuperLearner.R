if (requireNamespace("testthat", quietly = TRUE)) {

if (!exists("CV.SuperLearner", mode = "function")) {
  library(SuperLearner)
}

testthat::context("CV.SuperLearner and CVFolds")

n <- 12
X <- data.frame(x1 = c(-2, -1.5, -1, -0.5, -0.3, -0.1, 0.1, 0.3, 0.5, 1, 1.5, 2))
Y <- c(0, 0, 0, 1, 0, 1, 0, 1, 0, 1, 1, 1)
SL.testLogit <- function(Y, X, newX, family, ...) {
  p0 <- min(max(mean(Y), 0.1), 0.9)
  slope <- 0.8
  fit <- list(intercept = stats::qlogis(p0), slope = slope)
  pred <- stats::plogis(fit$intercept + fit$slope * newX[, 1])
  list(pred = pred, fit = fit)
}
sl_lib <- c("SL.mean", "SL.testLogit")

testthat::test_that("CV.SuperLearner clamps V > nrow(X) with a warning", {
  set.seed(123)
  w <- testthat::capture_warnings(
    cv_sl <- CV.SuperLearner(
      Y = Y, X = X, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik",
      cvControl = list(V = 15)
    )
  )
  testthat::expect_length(w, 1L)
  testthat::expect_match(w, "greater than nrow\\(X\\)")
  testthat::expect_equal(cv_sl$V, n)
  testthat::expect_length(cv_sl$folds, n)
  testthat::expect_equal(nrow(cv_sl$coef), n)
  testthat::expect_length(cv_sl$SL.predict, n)
  testthat::expect_equal(nrow(cv_sl$library.predict), n)
  testthat::expect_true(all(is.finite(cv_sl$SL.predict)))
  s <- summary(cv_sl)
  testthat::expect_s3_class(s, "summary.CV.SuperLearner")
  testthat::expect_true(all(is.finite(s$Table$Ave)))
})

testthat::test_that("CV.SuperLearner clamps legacy V argument > nrow(X)", {
  w <- testthat::capture_warnings(
    cv_sl <- CV.SuperLearner(
      Y = Y, X = X, V = 15, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik"
    )
  )
  testthat::expect_length(w, 1L)
  testthat::expect_match(w, "greater than nrow\\(X\\)")
  testthat::expect_equal(cv_sl$V, n)
  testthat::expect_length(cv_sl$folds, n)
})

testthat::test_that("CV.SuperLearner clamps default V when nrow(X) < 10", {
  n_small <- 8
  X_small <- data.frame(x1 = c(-2, -1.2, -0.5, -0.1, 0.1, 0.5, 1.2, 2))
  Y_small <- c(0, 0, 1, 0, 1, 0, 1, 1)
  w <- testthat::capture_warnings(
    cv_sl <- CV.SuperLearner(
      Y = Y_small, X = X_small,
      family = binomial(), SL.library = sl_lib, method = "method.NNloglik"
    )
  )
  testthat::expect_length(w, 1L)
  testthat::expect_match(w, "greater than nrow\\(X\\)")
  testthat::expect_equal(cv_sl$V, n_small)
  testthat::expect_length(cv_sl$folds, n_small)
})

testthat::test_that("CV.SuperLearner clamps V > length(unique(id)) with a warning", {
  id <- rep(1:6, each = 2)
  w <- testthat::capture_warnings(
    cv_sl <- CV.SuperLearner(
      Y = Y, X = X, id = id, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik",
      cvControl = list(V = 10)
    )
  )
  testthat::expect_length(w, 1L)
  testthat::expect_match(w, "greater than length\\(unique\\(id\\)\\)")
  testthat::expect_equal(cv_sl$V, 6L)
  testthat::expect_length(cv_sl$folds, 6L)
})

testthat::test_that("CV.SuperLearner supports V == nrow(X) and inner V > nrow(X)", {
  testthat::expect_silent(
    cv_loocv <- CV.SuperLearner(
      Y = Y, X = X, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik",
      cvControl = list(V = n)
    )
  )
  testthat::expect_equal(cv_loocv$V, n)
  testthat::expect_length(cv_loocv$folds, n)

  w <- testthat::capture_warnings(
    cv_inner <- CV.SuperLearner(
      Y = Y, X = X, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik",
      cvControl = list(V = 5),
      innerCvControl = list(list(V = 15))
    )
  )
  testthat::expect_length(w, 1L)
  testthat::expect_match(w, "replicated across all cross-validation split calls")
  testthat::expect_equal(cv_inner$V, 5L)
  testthat::expect_length(cv_inner$folds, 5L)
})

testthat::test_that("CVFolds handles V > length(unique(id)) for shuffle TRUE and FALSE", {
  id_cl <- rep(1:5, each = 2)
  Y_cl <- rep(c(0, 1), length.out = 10)

  for (shuf in c(TRUE, FALSE)) {
    set.seed(42)
    folds <- CVFolds(
      N = 10, id = id_cl, Y = Y_cl,
      cvControl = SuperLearner.CV.control(V = 10, shuffle = shuf)
    )
    testthat::expect_length(folds, 5L)
    testthat::expect_setequal(unlist(folds, use.names = FALSE), seq_len(10))
    testthat::expect_length(unlist(folds, use.names = FALSE), 10L)
    testthat::expect_true(
      all(vapply(folds, function(idx) length(unique(id_cl[idx])) == 1L, logical(1)))
    )
  }

  id_sl <- rep(1:6, each = 2)
  sl_id <- SuperLearner(
    Y = Y, X = X, id = id_sl, family = binomial(),
    SL.library = sl_lib, method = "method.NNloglik",
    cvControl = list(V = 10)
  )
  testthat::expect_length(sl_id$validRows, 6L)
  testthat::expect_setequal(unlist(sl_id$validRows, use.names = FALSE), seq_len(n))

  testthat::expect_warning(
    cv_id_inner <- CV.SuperLearner(
      Y = Y, X = X, id = id_sl, family = binomial(),
      SL.library = sl_lib, method = "method.NNloglik",
      cvControl = list(V = 4),
      innerCvControl = list(list(V = 10))
    ),
    "replicated across all cross-validation split calls"
  )
  testthat::expect_length(cv_id_inner$AllSL[[1]]$validRows, 4L)
})

}
