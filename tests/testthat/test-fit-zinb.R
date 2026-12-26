test_that("TaxaNorm_Normalization handles model fitting errors without atomic vector error", {
  set.seed(1)
  m <- matrix(rpois(30 * 5, lambda = 10), nrow = 5, ncol = 30)
  m[5, ] <- rep(5, 30)
  rownames(m) <- paste0("T", 1:5)
  colnames(m) <- paste0("S", 1:30)
  meta <- data.frame(group = rep(c("A", "B"), each = 15), row.names = colnames(m))
  ps <- phyloseq::phyloseq(
    phyloseq::otu_table(m, taxa_are_rows = TRUE),
    phyloseq::sample_data(meta)
  )

  res_nogrp <- TaxaNorm_Normalization(ps, filter.cell.num = 0, random = FALSE, ncores = 1)
  expect_s4_class(res_nogrp, "TaxaNorm_Results")
  expect_type(converge(res_nogrp), "logical")
  expect_length(converge(res_nogrp), 5)
  expect_false(converge(res_nogrp)[5])
  expect_true(is.na(llk(res_nogrp)[5]))
  expect_equal(dim(normdata(res_nogrp)), c(5, 30))
  expect_equal(dim(coefficients(model_pars(res_nogrp))), c(5, 5))

  res_grp <- TaxaNorm_Normalization(
    ps,
    group = factor(meta$group),
    filter.cell.num = 0,
    random = TRUE,
    ncores = 1
  )
  expect_s4_class(res_grp, "TaxaNorm_Results")
  expect_type(converge(res_grp), "logical")
  expect_length(converge(res_grp), 5)
  expect_false(converge(res_grp)[5])
  expect_true(is.na(llk(res_grp)[5]))
  expect_equal(dim(normdata(res_grp)), c(5, 30))
  expect_equal(dim(coefficients(model_pars(res_grp))), c(5, 6))
})

test_that("TaxaNorm_Normalization handles zinb.reg errors gracefully", {
  set.seed(2)
  m <- matrix(rpois(30 * 4, lambda = 10), nrow = 4, ncol = 30)
  m[4, ] <- c(runif(5, 0.1, 5), rep(0, 10), runif(5, 0.1, 5), rep(0, 10))
  rownames(m) <- paste0("T", 1:4)
  colnames(m) <- paste0("S", 1:30)
  meta <- data.frame(group = rep(c("A", "B"), each = 15), row.names = colnames(m))
  ps <- phyloseq::phyloseq(
    phyloseq::otu_table(m, taxa_are_rows = TRUE),
    phyloseq::sample_data(meta)
  )

  res <- TaxaNorm_Normalization(
    ps,
    group = factor(meta$group),
    filter.cell.num = 0,
    ncores = 1
  )
  expect_s4_class(res, "TaxaNorm_Results")
  expect_false(converge(res)[4])
  expect_true(is.na(llk(res)[4]))
  expect_equal(dim(normdata(res)), c(4, 30))
  expect_equal(dim(coefficients(model_pars(res))), c(4, 6))
})

test_that("fit_zinb returns well-formed NA structure on try-error", {
  set.seed(3)
  depth <- round(exp(runif(30, 5, 8)))
  covar <- factor(rep(c("A", "B", "C"), each = 10))

  res_zero <- TaxaNorm:::fit_zinb(rep(0, 30), depth, covar)
  expect_identical(res_zero$converge, FALSE)
  expect_true(is.na(res_zero$llk))
  expect_true(is.na(res_zero$df))
  expect_length(res_zero$coefficients, 7)
  expect_length(res_zero$mu, 30)
  expect_length(res_zero$theta, 30)
  expect_length(res_zero$pi, 30)

  covar_unused <- factor(rep(c("A", "B"), each = 15), levels = c("A", "B", "C"))
  res_unused_ok <- TaxaNorm:::fit_zinb(rpois(30, 10), depth, covar_unused)
  res_unused_fail <- TaxaNorm:::fit_zinb(rep(5, 30), depth, covar_unused)
  expect_length(res_unused_fail$coefficients, length(res_unused_ok$coefficients))
  expect_length(res_unused_fail$coefficients, 6)

  covar_char <- rep(c("A", "B", "C"), each = 10)
  res_char_ok <- TaxaNorm:::fit_zinb(rpois(30, 10), depth, covar_char)
  res_char_fail <- TaxaNorm:::fit_zinb(rep(5, 30), depth, covar_char)
  expect_length(res_char_fail$coefficients, length(res_char_ok$coefficients))
  expect_length(res_char_fail$coefficients, 7)

  covar_num <- seq_len(30)
  res_num_ok <- TaxaNorm:::fit_zinb(rpois(30, 10), depth, covar_num)
  res_num_fail <- TaxaNorm:::fit_zinb(rep(5, 30), depth, covar_num)
  expect_length(res_num_fail$coefficients, length(res_num_ok$coefficients))
  expect_length(res_num_fail$coefficients, 6)
})

test_that("zinb.reg sets converged = FALSE and length-n estimates when Mstep fails", {
  set.seed(4)
  depth <- round(exp(runif(30, 5, 8)))
  y <- c(rpois(15, 5), rep(0, 15))

  fit <- suppressWarnings(
    TaxaNorm:::zinb.reg(
      y ~ log(depth) | 1 | log(depth),
      optim_method = "invalid_method",
      control = TaxaNorm:::zinb.control(trace = FALSE)
    )
  )
  expect_s3_class(fit, "zinb.reg")
  expect_identical(fit$converged, FALSE)
  expect_true(is.na(fit$loglik))
  expect_length(fit$coefficients, 5)
  expect_length(fit$estimates$mu, 30)
  expect_length(fit$estimates$pi, 30)
  expect_length(fit$estimates$theta, 30)
})
