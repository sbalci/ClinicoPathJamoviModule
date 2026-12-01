test_that("lassocox keeps a Cox CV path with uncapped grouped deviances", {
  skip_if(utils::packageVersion("glmnet") != "5.0")
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  lassocox <- getExportedValue(package, "lassocox")

  set.seed(5)
  x <- scale(matrix(rnorm(200), nrow = 20L), scale = FALSE)
  time <- rank(x[, 1L] + x[, 2L] + runif(20L, 0, 0.2))
  status <- sample(rep(0:1, each = 10L))
  data <- cbind(data.frame(time, status), as.data.frame(x))
  result <- lassocox(data = data, elapsedtime = "time", outcome = "status",
    outcomeLevel = "1", censorLevel = "0", explanatory = names(data)[-(1:2)],
    lambda = "lambda.min", nfolds = 5L, random_seed = 123456L,
    showReproducibility = TRUE, showRCode = TRUE, suitabilityCheck = FALSE,
    survival_plot = FALSE)
  cv <- result$cv_plot$state
  path <- cv$lambda
  size <- with(result$reproducibility$asDF, value[item == "Lambda values used / searched"])
  n_searched <- as.integer(sub(".* / ", "", size))
  grid <- if (length(path) < n_searched) path else NULL

  set.seed(123456)
  fold <- integer(length(time))
  fold[status == 1L] <- sample(rep(1:5, 2L))
  fold[status == 0L] <- sample(rep(1:5, 2L))
  y <- survival::Surv(time, status)
  x <- sweep(x, 2L, colMeans(x), "-")
  breslow <- function(eta, outcome) {
    events <- outcome[, "status"] == 1L
    tm <- outcome[, "time"]
    risk <- outer(tm[events], tm, "<=")
    colSums(eta[events, , drop = FALSE] - log(risk %*% exp(eta)))
  }
  losses <- vapply(1:5, function(k) {
    train <- fold != k
    fold_fit <- glmnet::glmnet(x[train, ], y[train, ], family = "cox", cox.ties = "breslow",
      lambda = grid)
    eta <- x %*% as.matrix(stats::coef(fold_fit, s = path))
    2 * (breslow(eta[train, , drop = FALSE], y[train, ]) - breslow(eta, y))
  }, numeric(length(path)))
  # Upstream fits the coefficients. Independent Breslow risk-set arithmetic
  # evaluates each fold's grouped losses at those coefficients with no clipping.
  expect_equal(cv$cvm, unname(rowSums(losses) / nrow(x)), tolerance = 1e-7)

  code <- sub("</code></pre>$", "", sub("^[^>]*><code>", "", result$rCode$content))
  code <- gsub("&lt;", "<", code, fixed = TRUE)
  code <- gsub("&gt;", ">", code, fixed = TRUE)
  code <- gsub("&amp;", "&", code, fixed = TRUE)
  refit <- new.env()
  refit$data <- data
  eval(parse(text = code), envir = refit)
  expect_equal(refit$lassocox_fit$cv_fit$cvm, cv$cvm, tolerance = 1e-12)
  expect_equal(refit$lassocox_fit$lambda, cv$lambda_min, tolerance = 1e-12)
})
