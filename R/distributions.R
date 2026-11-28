# Registry of univariate distributions.
#
# Every distribution is a list with:
#   label, type ("continuous" or "discrete"), params (list of slider specs),
#   d, p, q, r   functions of (x, par) where par is a named list of parameters,
#               d also accepts log; p accepts lower.tail and log.p like stats::pnorm
#   mean, var    functions of par (NA = undefined, Inf = infinite),
#   check        optional function of par returning an error message or NULL,
#   range        optional function of par giving a default x range,
#   bounds, mode actual bounds and a modal integer for wide discrete plots
#   heavy        TRUE for heavy tailed distributions (narrower auto range),
#   formula      LaTeX for the pdf / pmf, support, notation (character vector).
#   mean_tex, var_tex  LaTeX for E[X] and Var(X), with the conditions they need.

param <- function(id, label, min, max, value, step = NULL) {
  list(id = id, label = label, min = min, max = max, value = value, step = step)
}

distributions <- list(

  # ---------------------------------------------------------------- continuous
  normal = list(
    label = "Normal", type = "continuous",
    params = list(param("mu", "Mean \u03bc", -25, 25, 0, 0.1),
                  param("sigma", "Std. deviation \u03c3", 0.1, 10, 1, 0.1)),
    d = function(x, p, log = FALSE) dnorm(x, p$mu, p$sigma, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pnorm(x, p$mu, p$sigma, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qnorm(u, p$mu, p$sigma),
    r = function(n, p) rnorm(n, p$mu, p$sigma),
    mean = function(p) p$mu,
    var = function(p) p$sigma^2,
    formula = "f(x) = \\frac{1}{\\sigma\\sqrt{2\\pi}} \\exp\\left(-\\frac{(x-\\mu)^2}{2\\sigma^2}\\right)",
    support = "x \\in \\mathbb{R}",
    mean_tex = "\\mu",
    var_tex = "\\sigma^2",
    notation = c("\\(\\mu\\): mean (location)",
                 "\\(\\sigma > 0\\): standard deviation (scale)")
  ),

  t = list(
    label = "Student t", type = "continuous", heavy = TRUE,
    params = list(param("nu", "Degrees of freedom \u03bd", 0.5, 50, 3, 0.5)),
    d = function(x, p, log = FALSE) dt(x, p$nu, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pt(x, p$nu, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qt(u, p$nu),
    r = function(n, p) rt(n, p$nu),
    mean = function(p) if (p$nu > 1) 0 else NA,
    var = function(p) if (p$nu > 2) p$nu / (p$nu - 2) else if (p$nu > 1) Inf else NA,
    range = function(p) c(-6, 6),
    formula = "f(x) = \\frac{\\Gamma\\left(\\frac{\\nu+1}{2}\\right)}{\\sqrt{\\nu\\pi}\\,\\Gamma\\left(\\frac{\\nu}{2}\\right)} \\left(1+\\frac{x^2}{\\nu}\\right)^{-\\frac{\\nu+1}{2}}",
    support = "x \\in \\mathbb{R}",
    mean_tex = "\\begin{cases} 0 & \\nu > 1 \\\\ \\text{undefined} & \\nu \\le 1 \\end{cases}",
    var_tex = "\\begin{cases} \\frac{\\nu}{\\nu-2} & \\nu > 2 \\\\ \\infty & 1 < \\nu \\le 2 \\\\ \\text{undefined} & \\nu \\le 1 \\end{cases}",
    notation = c("\\(\\nu > 0\\): degrees of freedom",
                 "\\(\\Gamma(\\cdot)\\): the gamma function")
  ),

  cauchy = list(
    label = "Cauchy", type = "continuous", heavy = TRUE,
    params = list(param("x0", "Location x\u2080", -10, 10, 0, 0.1),
                  param("gamma", "Scale \u03b3", 0.1, 10, 1, 0.1)),
    d = function(x, p, log = FALSE) dcauchy(x, p$x0, p$gamma, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pcauchy(x, p$x0, p$gamma, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qcauchy(u, p$x0, p$gamma),
    r = function(n, p) rcauchy(n, p$x0, p$gamma),
    mean = function(p) NA,
    var = function(p) NA,
    range = function(p) p$x0 + c(-8, 8) * p$gamma,
    formula = "f(x) = \\frac{1}{\\pi\\gamma\\left[1+\\left(\\frac{x-x_0}{\\gamma}\\right)^2\\right]}",
    support = "x \\in \\mathbb{R}",
    mean_tex = "\\text{undefined}",
    var_tex = "\\text{undefined}",
    notation = c("\\(x_0\\): location (median and mode)",
                 "\\(\\gamma > 0\\): scale (half width at half maximum)",
                 "The mean and variance do not exist.")
  ),

  logistic = list(
    label = "Logistic", type = "continuous",
    params = list(param("mu", "Location \u03bc", -10, 10, 0, 0.1),
                  param("s", "Scale s", 0.1, 5, 1, 0.1)),
    d = function(x, p, log = FALSE) dlogis(x, p$mu, p$s, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      plogis(x, p$mu, p$s, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qlogis(u, p$mu, p$s),
    r = function(n, p) rlogis(n, p$mu, p$s),
    mean = function(p) p$mu,
    var = function(p) p$s^2 * pi^2 / 3,
    formula = "f(x) = \\frac{e^{-(x-\\mu)/s}}{s\\left(1+e^{-(x-\\mu)/s}\\right)^2}",
    support = "x \\in \\mathbb{R}",
    mean_tex = "\\mu",
    var_tex = "\\frac{\\pi^2 s^2}{3}",
    notation = c("\\(\\mu\\): location (mean)", "\\(s > 0\\): scale")
  ),

  laplace = list(
    label = "Laplace", type = "continuous",
    params = list(param("mu", "Location \u03bc", -10, 10, 0, 0.1),
                  param("b", "Scale b", 0.1, 5, 1, 0.1)),
    d = function(x, p, log = FALSE) {
      ld <- -abs(x - p$mu) / p$b - log(2 * p$b)
      if (log) ld else exp(ld)
    },
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      z <- (x - p$mu) / p$b
      small_tail <- -abs(z) - log(2)
      lp <- ifelse((z < 0) == lower.tail, small_tail, log1p(-exp(small_tail)))
      if (log.p) lp else exp(lp)
    },
    q = function(u, p) {
      small_tail <- ifelse(u < 0.5, u, 1 - u)
      p$mu - p$b * sign(u - 0.5) * log(2 * small_tail)
    },
    r = function(n, p) distributions$laplace$q(runif(n), p),
    mean = function(p) p$mu,
    var = function(p) 2 * p$b^2,
    formula = "f(x) = \\frac{1}{2b} \\exp\\left(-\\frac{|x-\\mu|}{b}\\right)",
    support = "x \\in \\mathbb{R}",
    mean_tex = "\\mu",
    var_tex = "2b^2",
    notation = c("\\(\\mu\\): location (mean, median, mode)", "\\(b > 0\\): scale")
  ),

  uniform = list(
    label = "Uniform", type = "continuous",
    params = list(param("a", "Lower bound a", -10, 10, 0, 0.1),
                  param("b", "Upper bound b", -10, 10, 1, 0.1)),
    d = function(x, p, log = FALSE) dunif(x, p$a, p$b, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      punif(x, p$a, p$b, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qunif(u, p$a, p$b),
    r = function(n, p) runif(n, p$a, p$b),
    mean = function(p) (p$a + p$b) / 2,
    var = function(p) (p$b - p$a)^2 / 12,
    check = function(p) if (p$a >= p$b) "The lower bound a must be smaller than b.",
    range = function(p) {
      w <- p$b - p$a
      c(p$a - 0.25 * w, p$b + 0.25 * w)
    },
    formula = "f(x) = \\frac{1}{b-a}",
    support = "a \\le x \\le b",
    mean_tex = "\\frac{a+b}{2}",
    var_tex = "\\frac{(b-a)^2}{12}",
    notation = c("\\(a < b\\): the end points of the interval")
  ),

  lognormal = list(
    label = "Log-normal", type = "continuous", heavy = TRUE,
    params = list(param("mu", "Log mean \u03bc", -3, 3, 0, 0.05),
                  param("sigma", "Log std. deviation \u03c3", 0.05, 2.5, 0.5, 0.05)),
    d = function(x, p, log = FALSE) dlnorm(x, p$mu, p$sigma, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      plnorm(x, p$mu, p$sigma, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qlnorm(u, p$mu, p$sigma),
    r = function(n, p) rlnorm(n, p$mu, p$sigma),
    mean = function(p) exp(p$mu + p$sigma^2 / 2),
    var = function(p) (exp(p$sigma^2) - 1) * exp(2 * p$mu + p$sigma^2),
    formula = "f(x) = \\frac{1}{x\\sigma\\sqrt{2\\pi}} \\exp\\left(-\\frac{(\\ln x-\\mu)^2}{2\\sigma^2}\\right)",
    support = "x > 0",
    mean_tex = "e^{\\mu + \\sigma^2/2}",
    var_tex = "\\left(e^{\\sigma^2} - 1\\right) e^{2\\mu + \\sigma^2}",
    notation = c("\\(\\mu\\): mean of \\(\\ln X\\)",
                 "\\(\\sigma > 0\\): standard deviation of \\(\\ln X\\)")
  ),

  exponential = list(
    label = "Exponential", type = "continuous",
    params = list(param("lambda", "Rate \u03bb", 0.05, 10, 1, 0.05)),
    d = function(x, p, log = FALSE) dexp(x, p$lambda, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pexp(x, p$lambda, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qexp(u, p$lambda),
    r = function(n, p) rexp(n, p$lambda),
    mean = function(p) 1 / p$lambda,
    var = function(p) 1 / p$lambda^2,
    formula = "f(x) = \\lambda e^{-\\lambda x}",
    support = "x \\ge 0",
    mean_tex = "\\frac{1}{\\lambda}",
    var_tex = "\\frac{1}{\\lambda^2}",
    notation = c("\\(\\lambda > 0\\): rate, so the mean is \\(1/\\lambda\\)")
  ),

  gamma = list(
    label = "Gamma", type = "continuous",
    params = list(param("shape", "Shape k", 0.1, 20, 2, 0.1),
                  param("scale", "Scale \u03b8", 0.1, 10, 1, 0.1)),
    d = function(x, p, log = FALSE) dgamma(x, shape = p$shape, scale = p$scale, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pgamma(x, shape = p$shape, scale = p$scale, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qgamma(u, shape = p$shape, scale = p$scale),
    r = function(n, p) rgamma(n, shape = p$shape, scale = p$scale),
    mean = function(p) p$shape * p$scale,
    var = function(p) p$shape * p$scale^2,
    formula = "f(x) = \\frac{1}{\\Gamma(k)\\,\\theta^k} x^{k-1} e^{-x/\\theta}",
    support = "x > 0",
    mean_tex = "k\\theta",
    var_tex = "k\\theta^2",
    notation = c("\\(k > 0\\): shape", "\\(\\theta > 0\\): scale",
                 "\\(\\Gamma(\\cdot)\\): the gamma function")
  ),

  invgamma = list(
    label = "Inverse gamma", type = "continuous", heavy = TRUE,
    params = list(param("shape", "Shape \u03b1", 0.1, 20, 3, 0.1),
                  param("scale", "Scale \u03b2", 0.1, 20, 2, 0.1)),
    # If Y ~ Gamma(shape = alpha, rate = beta) then X = 1 / Y ~ InvGamma(alpha, beta)
    d = function(x, p, log = FALSE) {
      positive_x <- ifelse(x > 0, x, Inf)
      ld <- p$shape * log(p$scale) - lgamma(p$shape) -
        (p$shape + 1) * log(positive_x) - p$scale / positive_x
      if (log) ld else exp(ld)
    },
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pgamma(ifelse(x > 0, 1 / x, Inf), shape = p$shape, rate = p$scale,
             lower.tail = !lower.tail, log.p = log.p)
    },
    q = function(u, p) 1 / qgamma(u, shape = p$shape, rate = p$scale, lower.tail = FALSE),
    r = function(n, p) 1 / rgamma(n, shape = p$shape, rate = p$scale),
    mean = function(p) if (p$shape > 1) p$scale / (p$shape - 1) else Inf,
    var = function(p) if (p$shape > 2) p$scale^2 / ((p$shape - 1)^2 * (p$shape - 2)) else Inf,
    formula = "f(x) = \\frac{\\beta^\\alpha}{\\Gamma(\\alpha)} x^{-\\alpha-1} e^{-\\beta/x}",
    support = "x > 0",
    mean_tex = "\\begin{cases} \\frac{\\beta}{\\alpha-1} & \\alpha > 1 \\\\ \\infty & \\alpha \\le 1 \\end{cases}",
    var_tex = "\\begin{cases} \\frac{\\beta^2}{(\\alpha-1)^2(\\alpha-2)} & \\alpha > 2 \\\\ \\infty & \\alpha \\le 2 \\end{cases}",
    notation = c("\\(\\alpha > 0\\): shape", "\\(\\beta > 0\\): scale",
                 "If \\(Y \\sim \\text{Gamma}(\\alpha, \\text{rate}=\\beta)\\) then \\(1/Y\\) has this distribution.")
  ),

  chisq = list(
    label = "Chi-squared", type = "continuous",
    params = list(param("k", "Degrees of freedom k", 0.5, 50, 3, 0.5)),
    d = function(x, p, log = FALSE) dchisq(x, p$k, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pchisq(x, p$k, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qchisq(u, p$k),
    r = function(n, p) rchisq(n, p$k),
    mean = function(p) p$k,
    var = function(p) 2 * p$k,
    formula = "f(x) = \\frac{1}{2^{k/2}\\,\\Gamma(k/2)} x^{k/2-1} e^{-x/2}",
    support = "x > 0",
    mean_tex = "k",
    var_tex = "2k",
    notation = c("\\(k > 0\\): degrees of freedom",
                 "\\(\\Gamma(\\cdot)\\): the gamma function")
  ),

  f = list(
    label = "F", type = "continuous", heavy = TRUE,
    params = list(param("d1", "Numerator df d\u2081", 0.5, 100, 5, 0.5),
                  param("d2", "Denominator df d\u2082", 0.5, 100, 10, 0.5)),
    d = function(x, p, log = FALSE) df(x, p$d1, p$d2, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pf(x, p$d1, p$d2, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qf(u, p$d1, p$d2),
    r = function(n, p) rf(n, p$d1, p$d2),
    mean = function(p) if (p$d2 > 2) p$d2 / (p$d2 - 2) else NA,
    var = function(p) {
      if (p$d2 > 4) 2 * p$d2^2 * (p$d1 + p$d2 - 2) / (p$d1 * (p$d2 - 2)^2 * (p$d2 - 4))
      else if (p$d2 > 2) Inf else NA
    },
    formula = "f(x) = \\frac{1}{x\\,B\\left(\\frac{d_1}{2},\\frac{d_2}{2}\\right)} \\sqrt{\\frac{(d_1x)^{d_1} d_2^{d_2}}{(d_1x+d_2)^{d_1+d_2}}}",
    support = "x > 0",
    mean_tex = "\\begin{cases} \\frac{d_2}{d_2-2} & d_2 > 2 \\\\ \\text{undefined} & d_2 \\le 2 \\end{cases}",
    var_tex = "\\begin{cases} \\frac{2d_2^2(d_1+d_2-2)}{d_1(d_2-2)^2(d_2-4)} & d_2 > 4 \\\\ \\infty & 2 < d_2 \\le 4 \\\\ \\text{undefined} & d_2 \\le 2 \\end{cases}",
    notation = c("\\(d_1, d_2 > 0\\): numerator and denominator degrees of freedom",
                 "\\(B(\\cdot,\\cdot)\\): the beta function")
  ),

  beta = list(
    label = "Beta", type = "continuous",
    params = list(param("a", "Shape \u03b1", 0.1, 20, 2, 0.1),
                  param("b", "Shape \u03b2", 0.1, 20, 5, 0.1)),
    d = function(x, p, log = FALSE) dbeta(x, p$a, p$b, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pbeta(x, p$a, p$b, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qbeta(u, p$a, p$b),
    r = function(n, p) rbeta(n, p$a, p$b),
    mean = function(p) p$a / (p$a + p$b),
    var = function(p) p$a * p$b / ((p$a + p$b)^2 * (p$a + p$b + 1)),
    range = function(p) c(0, 1),
    formula = "f(x) = \\frac{x^{\\alpha-1}(1-x)^{\\beta-1}}{B(\\alpha,\\beta)}",
    support = "0 < x < 1",
    mean_tex = "\\frac{\\alpha}{\\alpha+\\beta}",
    var_tex = "\\frac{\\alpha\\beta}{(\\alpha+\\beta)^2(\\alpha+\\beta+1)}",
    notation = c("\\(\\alpha, \\beta > 0\\): shape parameters",
                 "\\(B(\\alpha,\\beta) = \\Gamma(\\alpha)\\Gamma(\\beta)/\\Gamma(\\alpha+\\beta)\\): the beta function")
  ),

  weibull = list(
    label = "Weibull", type = "continuous",
    params = list(param("shape", "Shape k", 0.2, 10, 1.5, 0.1),
                  param("scale", "Scale \u03bb", 0.1, 10, 1, 0.1)),
    d = function(x, p, log = FALSE) dweibull(x, p$shape, p$scale, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pweibull(x, p$shape, p$scale, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qweibull(u, p$shape, p$scale),
    r = function(n, p) rweibull(n, p$shape, p$scale),
    mean = function(p) p$scale * gamma(1 + 1 / p$shape),
    var = function(p) p$scale^2 * (gamma(1 + 2 / p$shape) - gamma(1 + 1 / p$shape)^2),
    formula = "f(x) = \\frac{k}{\\lambda}\\left(\\frac{x}{\\lambda}\\right)^{k-1} e^{-(x/\\lambda)^k}",
    support = "x \\ge 0",
    mean_tex = "\\lambda\\,\\Gamma\\left(1+\\frac{1}{k}\\right)",
    var_tex = "\\lambda^2\\left[\\Gamma\\left(1+\\frac{2}{k}\\right) - \\Gamma\\left(1+\\frac{1}{k}\\right)^2\\right]",
    notation = c("\\(k > 0\\): shape", "\\(\\lambda > 0\\): scale",
                 "\\(\\Gamma(\\cdot)\\): the gamma function")
  ),

  # ------------------------------------------------------------------ discrete
  binomial = list(
    label = "Binomial", type = "discrete",
    params = list(param("n", "Number of trials n", 1, 100, 10, 1),
                  param("prob", "Success probability p", 0, 1, 0.5, 0.01)),
    d = function(x, p, log = FALSE) dbinom(x, p$n, p$prob, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pbinom(x, p$n, p$prob, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qbinom(u, p$n, p$prob),
    r = function(n, p) rbinom(n, p$n, p$prob),
    mean = function(p) p$n * p$prob,
    var = function(p) p$n * p$prob * (1 - p$prob),
    range = function(p) c(0, p$n),
    bounds = function(p) {
      if (p$prob == 0) return(c(0, 0))
      if (p$prob == 1) return(rep(p$n, 2))
      c(0, p$n)
    },
    formula = "P(X = x) = \\binom{n}{x} p^x (1-p)^{n-x}",
    support = "x \\in \\{0, 1, \\dots, n\\}",
    mean_tex = "np",
    var_tex = "np(1-p)",
    notation = c("\\(n\\): number of independent trials",
                 "\\(p \\in [0,1]\\): probability of success in each trial",
                 "\\(X\\): number of successes")
  ),

  poisson = list(
    label = "Poisson", type = "discrete",
    params = list(param("lambda", "Rate \u03bb", 0.1, 50, 4, 0.1)),
    d = function(x, p, log = FALSE) dpois(x, p$lambda, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      ppois(x, p$lambda, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qpois(u, p$lambda),
    r = function(n, p) rpois(n, p$lambda),
    mean = function(p) p$lambda,
    var = function(p) p$lambda,
    bounds = function(p) c(0, Inf),
    mode = function(p) floor(p$lambda),
    formula = "P(X = x) = \\frac{\\lambda^x e^{-\\lambda}}{x!}",
    support = "x \\in \\{0, 1, 2, \\dots\\}",
    mean_tex = "\\lambda",
    var_tex = "\\lambda",
    notation = c("\\(\\lambda > 0\\): expected number of events (mean and variance)")
  ),

  geometric = list(
    label = "Geometric", type = "discrete",
    params = list(param("prob", "Success probability p", 0.01, 1, 0.3, 0.01)),
    d = function(x, p, log = FALSE) dgeom(x, p$prob, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pgeom(x, p$prob, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qgeom(u, p$prob),
    r = function(n, p) rgeom(n, p$prob),
    mean = function(p) (1 - p$prob) / p$prob,
    var = function(p) (1 - p$prob) / p$prob^2,
    bounds = function(p) c(0, if (p$prob == 1) 0 else Inf),
    mode = function(p) 0,
    formula = "P(X = x) = (1-p)^x p",
    support = "x \\in \\{0, 1, 2, \\dots\\}",
    mean_tex = "\\frac{1-p}{p}",
    var_tex = "\\frac{1-p}{p^2}",
    notation = c("\\(p \\in (0,1]\\): probability of success in each trial",
                 "\\(X\\): number of failures before the first success")
  ),

  negbin = list(
    label = "Negative binomial", type = "discrete",
    params = list(param("size", "Target successes r", 1, 50, 3, 1),
                  param("prob", "Success probability p", 0.01, 1, 0.5, 0.01)),
    d = function(x, p, log = FALSE) dnbinom(x, p$size, p$prob, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      pnbinom(x, p$size, p$prob, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qnbinom(u, p$size, p$prob),
    r = function(n, p) rnbinom(n, p$size, p$prob),
    mean = function(p) p$size * (1 - p$prob) / p$prob,
    var = function(p) p$size * (1 - p$prob) / p$prob^2,
    bounds = function(p) c(0, if (p$prob == 1) 0 else Inf),
    mode = function(p) floor((p$size - 1) * (1 - p$prob) / p$prob),
    formula = "P(X = x) = \\binom{x+r-1}{x} p^r (1-p)^x",
    support = "x \\in \\{0, 1, 2, \\dots\\}",
    mean_tex = "\\frac{r(1-p)}{p}",
    var_tex = "\\frac{r(1-p)}{p^2}",
    notation = c("\\(r\\): number of successes to wait for",
                 "\\(p \\in (0,1]\\): probability of success in each trial",
                 "\\(X\\): number of failures before the \\(r\\)th success")
  ),

  hyper = list(
    label = "Hypergeometric", type = "discrete",
    params = list(param("N", "Population size N", 1, 100, 50, 1),
                  param("K", "Successes in population K", 0, 100, 20, 1),
                  param("n", "Number of draws n", 0, 100, 10, 1)),
    d = function(x, p, log = FALSE) dhyper(x, p$K, p$N - p$K, p$n, log = log),
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      phyper(x, p$K, p$N - p$K, p$n, lower.tail = lower.tail, log.p = log.p)
    },
    q = function(u, p) qhyper(u, p$K, p$N - p$K, p$n),
    r = function(n, p) rhyper(n, p$K, p$N - p$K, p$n),
    mean = function(p) p$n * p$K / p$N,
    var = function(p) {
      if (p$N <= 1) return(0)
      p$n * (p$K / p$N) * ((p$N - p$K) / p$N) * ((p$N - p$n) / (p$N - 1))
    },
    check = function(p) {
      if (p$K > p$N) return("K cannot exceed the population size N.")
      if (p$n > p$N) return("The number of draws n cannot exceed N.")
      NULL
    },
    range = function(p) c(max(0, p$n - (p$N - p$K)), min(p$n, p$K)),
    formula = "P(X = x) = \\frac{\\binom{K}{x}\\binom{N-K}{n-x}}{\\binom{N}{n}}",
    support = "\\max(0, n+K-N) \\le x \\le \\min(n, K)",
    mean_tex = "\\frac{nK}{N}",
    var_tex = "n\\,\\frac{K}{N}\\,\\frac{N-K}{N}\\,\\frac{N-n}{N-1}",
    notation = c("\\(N\\): population size", "\\(K\\): number of successes in the population",
                 "\\(n\\): number of draws without replacement",
                 "\\(X\\): number of successes drawn")
  ),

  dunif = list(
    label = "Discrete uniform", type = "discrete",
    params = list(param("a", "Lower bound a", -20, 20, 1, 1),
                  param("b", "Upper bound b", -20, 20, 6, 1)),
    d = function(x, p, log = FALSE) {
      ld <- ifelse(x >= p$a & x <= p$b & x == floor(x), -log(p$b - p$a + 1), -Inf)
      if (log) ld else exp(ld)
    },
    p = function(x, p, lower.tail = TRUE, log.p = FALSE) {
      n <- p$b - p$a + 1
      count <- if (lower.tail) floor(x) - p$a + 1 else p$b - floor(x)
      count <- pmin(pmax(count, 0), n)
      if (log.p) log(count) - log(n) else count / n
    },
    q = function(u, p) pmax(p$a, p$a + ceiling(u * (p$b - p$a + 1)) - 1),
    r = function(n, p) p$a + sample.int(p$b - p$a + 1, n, replace = TRUE) - 1,
    mean = function(p) (p$a + p$b) / 2,
    var = function(p) ((p$b - p$a + 1)^2 - 1) / 12,
    check = function(p) if (p$a > p$b) "The lower bound a cannot exceed b.",
    range = function(p) c(p$a, p$b),
    formula = "P(X = x) = \\frac{1}{b-a+1}",
    support = "x \\in \\{a, a+1, \\dots, b\\}",
    mean_tex = "\\frac{a+b}{2}",
    var_tex = "\\frac{(b-a+1)^2-1}{12}",
    notation = c("\\(a \\le b\\): integer end points")
  )
)

dist_choices <- function(type) {
  ids <- names(distributions)[vapply(distributions, function(d) d$type == type, logical(1))]
  stats::setNames(ids, vapply(distributions[ids], `[[`, character(1), "label"))
}

# Short Greek or Latin symbol for a parameter, taken from the end of its label.
param_symbol <- function(prm) sub(".* ", "", prm$label)

curve_label <- function(dist_id, par) {
  spec <- distributions[[dist_id]]
  vals <- vapply(spec$params, function(prm) {
    paste0(param_symbol(prm), " = ", format(signif(par[[prm$id]], 4)))
  }, character(1))
  paste0(spec$label, "(", paste(vals, collapse = ", "), ")")
}

# Default x range for one curve, before any user override.
auto_range <- function(dist_id, par) {
  spec <- distributions[[dist_id]]
  if (!is.null(spec$range)) return(spec$range(par))
  probs <- if (isTRUE(spec$heavy)) c(0.001, 0.97) else c(0.001, 0.999)
  rng <- spec$q(probs, par)
  if (spec$type == "discrete") rng <- c(floor(rng[1]), ceiling(rng[2]))
  if (!all(is.finite(rng)) || rng[1] >= rng[2]) rng <- c(rng[1], rng[1] + 1)
  rng
}

# Subtract the two endpoints using the tail with the smaller minuend.
interval_probability <- function(spec, par, a, b) {
  if (spec$type == "discrete") {
    a <- ceiling(a) - 1
    b <- floor(b)
  }
  if (a >= b) return(0)

  log_cdf_b <- spec$p(b, par, log.p = TRUE)
  log_tail_a <- spec$p(a, par, lower.tail = FALSE, log.p = TRUE)
  if (log_cdf_b <= log_tail_a) {
    outer <- log_cdf_b
    inner <- spec$p(a, par, log.p = TRUE)
  } else {
    outer <- log_tail_a
    inner <- spec$p(b, par, lower.tail = FALSE, log.p = TRUE)
  }
  if (inner >= outer) return(0)
  exp(outer) * -expm1(inner - outer)
}

format_probability <- function(p) {
  if (p > 0 && p < 0.00005) return(formatC(p, digits = 3, format = "e"))
  formatC(p, digits = 4, format = "f")
}

fmt_num <- function(v) {
  if (length(v) == 0 || is.na(v)) return("undefined")
  if (is.infinite(v)) return("\u221e")
  trimws(formatC(v, digits = 4, format = "g"))
}
