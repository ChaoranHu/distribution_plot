test_that("all default univariate distributions support direct tails and all plot views", {
  for (id in names(distributions)) {
    spec <- distributions[[id]]
    curve <- test_curve(id)
    par <- curve$par
    limits <- auto_range(id, par)
    x <- spec$q(c(0.25, 0.5, 0.75), par)
    expect_equal(spec$p(x, par) + spec$p(x, par, lower.tail = FALSE), rep(1, 3), info = id)
    expect_equal(exp(spec$d(x, par, log = TRUE)), spec$d(x, par), info = id)
    for (view in names(fun_labels)) {
      xlim <- if (view == "quantile") c(0, 1) else limits
      expect_true(any(is.finite(curve_values(curve, view, xlim)$y)), info = paste(id, view))
    }
  }
})

test_that("interval probabilities and hazards retain precision in the tails", {
  normal <- test_curve("normal")
  expected <- pnorm(9, lower.tail = FALSE) - pnorm(10, lower.tail = FALSE)
  result <- interval_probability(distributions$normal, normal$par, 9, 10)
  expect_gt(result, 0)
  expect_equal(result / expected, 1)
  expect_match(format_probability(result), "e-19$")
  expect_equal(interval_probability(distributions$normal, normal$par, -10, -9) / expected, 1)

  exponential <- test_curve("exponential")
  expect_equal(curve_values(exponential, "hazard", c(0, 50), 51)$y, rep(1, 51))
  survival <- curve_values(exponential, "surv", c(49, 50))
  expect_equal(tail(survival$y, 1) / exp(-50), 1)

  geometric <- test_curve("geometric", list(prob = 0.3))
  expect_equal(curve_values(geometric, "hazard", c(998, 1000))$y, rep(0.3, 3))
})

test_that("custom distributions evaluate the correct tail at support boundaries", {
  laplace <- defaults(distributions$laplace)
  expect_equal(distributions$laplace$p(100, laplace, lower.tail = FALSE, log.p = TRUE), -100 - log(2))
  expect_equal(distributions$laplace$p(-100, laplace, log.p = TRUE), -100 - log(2))

  inverse <- defaults(distributions$invgamma)
  expect_equal(distributions$invgamma$p(c(-1, 0, Inf), inverse, lower.tail = FALSE), c(1, 1, 0))
  expect_equal(distributions$invgamma$d(c(-1, 0, Inf), inverse), rep(0, 3))

  uniform <- defaults(distributions$dunif)
  expect_equal(distributions$dunif$p(c(0.9, 2, 6), uniform, lower.tail = FALSE), c(1, 4/6, 0))
})

test_that("a wide discrete range retains its ends and peak with a bounded grid", {
  curve <- test_curve("negbin", list(size = 50, prob = 0.01))
  limits <- c(-4, 7410)
  points <- curve_values(curve, "pdf", limits)
  expect_true(isTRUE(attr(points, "reduced")))
  expect_lte(nrow(points), 3001)
  expect_equal(range(points$x), c(0, 7410))
  modal_integer <- distributions$negbin$mode(curve$par)
  expect_equal(max(points$y), dnbinom(modal_integer, 50, 0.01))

  plot <- make_uni_plot(list(test_curve("normal", live = FALSE), curve), "pdf", limits,
                        shade = c(-100, 1e8))
  expect_match(plot$labels$caption, "Reduced resolution")
  shade <- Filter(function(layer) inherits(layer$geom, "GeomCol"), plot$layers)[[1]]$data
  expect_lte(nrow(shade), 3001)
  expect_equal(range(shade$x), range(points$x))

  cdf <- curve_values(curve, "cdf", limits)
  expect_equal(range(cdf$x), limits)
  expect_equal(tail(cdf$y, 1), pnbinom(7410, 50, 0.01))
})

test_that("single-integer probability shading and gaps in discrete support are handled", {
  curve <- test_curve("binomial")
  probability <- interval_probability(distributions$binomial, curve$par, 5, 5)
  expect_equal(probability, dbinom(5, 10, 0.5))
  expect_equal(interval_probability(distributions$binomial, curve$par, 5.1, 5.9), 0)

  plot <- make_uni_plot(list(curve), "pdf", c(0, 10), shade = c(5, 5))
  shade <- Filter(function(layer) inherits(layer$geom, "GeomCol"), plot$layers)[[1]]$data
  expect_equal(shade$x, 5)
  expect_equal(shade$y, probability)

  points <- curve_values(curve, "cdf", c(5.1, 5.9))
  expect_equal(points$x, c(5.1, 5.9))
  expect_equal(points$y, rep(pbinom(5, 10, 0.5), 2))
  degenerate <- test_curve("binomial", list(n = 10, prob = 1))
  expect_equal(curve_values(degenerate, "pdf", c(-100, 100))$y, 1)
})

test_that("a fixed quantile window evaluates and displays its own probability range", {
  curve <- test_curve("normal")
  window <- c(0.0001, 0.0002)
  plot <- make_uni_plot(list(curve), "quantile", window, fixed_x = TRUE)
  points <- plot$layers[[1]]$data
  expect_equal(range(points$x), window)
  expect_equal(points$y, qnorm(points$x))
  expect_equal(plot_limits(plot)$x, window)
  frozen_y <- plot_limits(plot)$y
  fixed <- make_uni_plot(list(curve), "quantile", window, ylim = frozen_y, fixed_x = TRUE)
  expect_equal(plot_limits(fixed)$y, frozen_y)
})

test_that("the auto density scale includes histogram heights and uses the full sample size", {
  sample <- c(rep(0.3, 9), 100)
  plot <- make_uni_plot(list(test_curve("normal")), "pdf", c(-3, 3), sample = sample)
  bars <- plot$layers[[1]]$data
  expect_equal(sum(bars$density * (bars$xmax - bars$xmin)), 0.9)
  expect_gte(plot_limits(plot)$y[2], max(bars$density))

  binomial <- test_curve("binomial")
  plot <- make_uni_plot(list(binomial), "pdf", c(0, 10), sample = rep(5, 10))
  expect_gte(plot_limits(plot)$y[2], 1)
})

test_that("identical rounded labels retain separate plot groups", {
  one <- test_curve("normal", list(mu = 0, sigma = 1))
  two <- test_curve("normal", list(mu = 0, sigma = 1.00001))
  expect_identical(one$label, two$label)
  plot <- make_uni_plot(list(one, two), "cdf", c(-4, 4))
  expect_length(unique(plot$layers[[1]]$data$curve), 2)
})

test_that("all default bivariate grids follow the raw density and axis orientation", {
  for (id in names(bivariates)) {
    spec <- bivariates[[id]]
    par <- defaults(spec)
    ranges <- spec$range(par)
    grid <- bv_grid(id, par, ranges$x1, ranges$x2, n = 31)
    expect_true(all(is.finite(grid$z) & grid$z >= 0), info = id)
    expect_equal(grid$z[4, 9], spec$density(grid$x1[9], grid$x2[4], par), info = id)
    expect_equal(dim(bv_moments(id, par)$cov), c(2L, 2L), info = id)
  }
})

test_that("Student t distinguishes undefined covariances from infinite marginal variances", {
  par <- defaults(bivariates$bvt)
  par$rho <- -0.5
  for (df in c(1.5, 2)) {
    par$nu <- df
    moments <- bv_moments("bvt", par)
    expect_equal(moments$mean, c(par$mu1, par$mu2))
    expect_equal(diag(moments$cov), c(Inf, Inf))
    expect_true(is.na(moments$cov[1, 2]) && is.na(moments$cov[2, 1]))
  }
  par$nu <- 1
  moments <- bv_moments("bvt", par)
  expect_true(all(is.na(moments$mean)) && all(is.na(moments$cov)))
  par$nu <- 3
  expect_equal(bv_moments("bvt", par)$cov, 3 * bvn_sigma(par))
})
