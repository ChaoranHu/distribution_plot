# Helpers that turn a set of curves into a ggplot.
#
# A "curve" is list(dist = <id>, par = <named list>, label = <chr>,
#                   colour = <hex>, live = <lgl>).

fun_labels <- c(pdf = "Density / mass", cdf = "Cumulative distribution F(x)",
                surv = "Survival 1 − F(x)", hazard = "Hazard h(x)",
                quantile = "Quantile F⁻¹(u)")

# Categorical curve colours, assigned in this fixed order (pinned curves first, then
# the live curve): the Okabe and Ito colour blind safe palette (yellow dropped, as it
# is too light on white), extended with wine, green and grey for the last slots.
palette_curves <- c("#0072B2", "#D55E00", "#009E73", "#E69F00", "#CC79A7",
                    "#56B4E9", "#882255", "#117733", "#555555")

# Ink colours shared by the ggplot theme and the plotly layouts.
ink <- list(text = "#1F2328", muted = "#5B6472", grid = "#ECEAE4", axis = "#C9C5BC")

# ggplot theme matching the app's cards.
theme_explorer <- function(base_size = 15) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(colour = ink$text),
      plot.title = element_text(face = "bold", size = rel(0.85), colour = ink$text,
                                margin = margin(b = 4)),
      plot.title.position = "plot",
      axis.title = element_text(colour = ink$muted, size = rel(0.85)),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      axis.text = element_text(colour = ink$muted, size = rel(0.8)),
      axis.line.x = element_line(colour = ink$axis, linewidth = 0.5),
      axis.ticks.x = element_line(colour = ink$axis, linewidth = 0.5),
      axis.ticks.length.x = unit(4, "pt"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = ink$grid, linewidth = 0.5),
      legend.position = "top", legend.justification = "left",
      legend.direction = "vertical", legend.margin = margin(0, 0, 2, 0),
      legend.text = element_text(size = rel(0.78), colour = ink$text),
      legend.key.width = unit(22, "pt"), legend.key.height = unit(14, "pt"),
      plot.margin = margin(10, 14, 8, 8),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

# Use all visible support integers up to the plot budget. On wider ranges,
# keep both ends and the mode, and spend part of the budget near the mass.
discrete_plot_grid <- function(spec, par, xlim) {
  bounds <- if (is.null(spec$bounds)) spec$range(par) else spec$bounds(par)
  lo <- max(ceiling(xlim[1]), bounds[1])
  hi <- min(floor(xlim[2]), bounds[2])
  if (lo > hi) return(list(x = numeric(), reduced = FALSE))

  budget <- 3001L
  if (hi - lo < budget) return(list(x = seq.int(lo, hi), reduced = FALSE))

  evenly_spaced <- round(seq(lo, hi, length.out = 1500))
  quantiles <- spec$q(seq(0.0005, 0.9995, length.out = 1500), par)
  x <- c(evenly_spaced, quantiles, spec$mode(par))
  list(x = sort(unique(x[is.finite(x) & x >= lo & x <= hi])), reduced = TRUE)
}

# Evaluate one function of one curve over the x limits.
curve_values <- function(cv, fun, xlim, n_grid = 801) {
  spec <- distributions[[cv$dist]]
  disc <- spec$type == "discrete"

  if (fun == "quantile") {
    pad <- if (disc) 0.0005 else 0.001
    umin <- if (xlim[1] == 0) pad * diff(xlim) else xlim[1]
    umax <- if (xlim[2] == 1) 1 - pad * diff(xlim) else xlim[2]
    u <- seq(umin, umax, length.out = if (disc) 2000 else n_grid)
    u <- u[u > 0 & u < 1]
    return(data.frame(x = u, y = spec$q(u, cv$par)))
  }

  reduced <- FALSE
  if (disc) {
    grid <- discrete_plot_grid(spec, cv$par, xlim)
    reduced <- grid$reduced
    x <- grid$x
    # The CDF and survival function also have values between support points.
    if (fun %in% c("cdf", "surv")) x <- sort(unique(c(x, xlim)))
  } else {
    x <- seq(xlim[1], xlim[2], length.out = n_grid)
  }

  eval_x <- if (disc) floor(x) else x
  y <- switch(fun,
    pdf = spec$d(x, cv$par),
    cdf = spec$p(eval_x, cv$par),
    surv = spec$p(eval_x, cv$par, lower.tail = FALSE),
    hazard = {
      # Continuous: f(x) / (1 - F(x)). Discrete: P(X = x) / P(X >= x).
      tail_x <- if (disc) x - 1 else x
      log_tail <- spec$p(tail_x, cv$par, lower.tail = FALSE, log.p = TRUE)
      h <- exp(spec$d(x, cv$par, log = TRUE) - log_tail)
      h[log_tail == -Inf] <- NA
      h
    }
  )
  y[!is.finite(y)] <- NA
  result <- data.frame(x = x, y = y)
  attr(result, "reduced") <- reduced
  result
}

# Robust upper y limit for densities that diverge at the edge of the support,
# e.g. Gamma with shape < 1 or Beta with a shape < 1.
robust_ymax <- function(y) {
  y <- y[is.finite(y)]
  if (!length(y)) return(1)
  m <- max(y)
  i <- which.max(y)
  q <- stats::quantile(y, 0.95, names = FALSE)
  if ((i <= 2 || i >= length(y) - 1) && m > 4 * q && q > 0) return(q * 2)
  m
}

# Build the plot for one function.
#   curves  list of curves
#   fun     one of names(fun_labels)
#   xlim    x limits (data scale) used for evaluation and display
#   ylim    NULL for automatic, or c(lo, hi)
#   shade   NULL or c(a, b): shade P(a <= X <= b) for the live curve
#   sample  NULL or numeric vector drawn from the live curve
#   fixed_x suppresses extra axis padding so fixed or frozen limits are exact
make_uni_plot <- function(curves, fun, xlim, ylim = NULL, shade = NULL, sample = NULL,
                          fixed_x = FALSE) {
  keys <- as.character(seq_along(curves))
  labels <- vapply(curves, `[[`, character(1), "label")
  colours <- stats::setNames(vapply(curves, `[[`, character(1), "colour"), keys)
  is_live <- vapply(curves, `[[`, logical(1), "live")
  widths <- stats::setNames(ifelse(is_live, 1.5, 1), keys)
  live_index <- which(is_live)
  live <- if (length(live_index)) curves[[live_index[1]]]

  n_disc <- sum(vapply(curves, function(cv) distributions[[cv$dist]]$type == "discrete", logical(1)))
  disc_i <- 0
  cont_df <- list(); lolli_df <- list(); step_df <- list()
  auto_ymax <- 0
  reduced <- FALSE

  for (i in seq_along(curves)) {
    cv <- curves[[i]]
    v <- curve_values(cv, fun, xlim)
    if (!nrow(v)) next
    curve_reduced <- isTRUE(attr(v, "reduced"))
    reduced <- reduced || curve_reduced
    v$curve <- keys[i]
    disc <- distributions[[cv$dist]]$type == "discrete"
    if (!disc || (curve_reduced && fun %in% c("cdf", "surv"))) {
      cont_df[[length(cont_df) + 1]] <- v
      auto_ymax <- max(auto_ymax, if (fun %in% c("pdf", "hazard")) robust_ymax(v$y) else max(0, v$y, na.rm = TRUE))
    } else {
      disc_i <- disc_i + 1
      if (fun %in% c("pdf", "hazard")) {
        # Small horizontal offsets so that several pmfs do not hide each other.
        v$x <- v$x + (disc_i - (n_disc + 1) / 2) * min(0.12, 0.6 / n_disc)
        lolli_df[[length(lolli_df) + 1]] <- v
      } else {
        step_df[[length(step_df) + 1]] <- v
      }
      auto_ymax <- max(auto_ymax, max(0, v$y, na.rm = TRUE))
    }
  }
  bind <- function(l) if (length(l)) do.call(rbind, l) else NULL
  cont_df <- bind(cont_df); lolli_df <- bind(lolli_df); step_df <- bind(step_df)

  g <- ggplot()

  # Random sample overlay (density view only)
  if (length(sample) && fun == "pdf" && !is.null(live)) {
    if (distributions[[live$dist]]$type == "discrete") {
      tab <- as.data.frame(table(sample) / length(sample), stringsAsFactors = FALSE)
      names(tab) <- c("x", "y")
      tab$x <- as.numeric(tab$x)
      width <- 0.7
      tab <- tab[tab$x + width / 2 >= xlim[1] & tab$x - width / 2 <= xlim[2], , drop = FALSE]
      auto_ymax <- max(auto_ymax, tab$y)
      g <- g + geom_col(data = tab, aes(x, y), fill = live$colour, alpha = 0.2, width = width)
    } else {
      visible <- sample[is.finite(sample) & sample >= xlim[1] & sample <= xlim[2]]
      if (length(visible)) {
        breaks <- unique(seq(xlim[1], xlim[2], length.out = 41))
        bins <- graphics::hist(visible, breaks = breaks, plot = FALSE)
        tab <- data.frame(xmin = head(breaks, -1), xmax = tail(breaks, -1),
                          density = bins$counts / length(sample) / diff(breaks))
        auto_ymax <- max(auto_ymax, tab$density)
        g <- g + geom_rect(data = tab, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = density),
                           fill = live$colour, alpha = 0.2, colour = "white", linewidth = 0.4)
      }
    }
  }

  # Probability shading for the live curve
  if (!is.null(shade) && !is.null(live)) {
    spec <- distributions[[live$dist]]
    a <- max(shade[1], xlim[1]); b <- min(shade[2], xlim[2])
    if (fun == "pdf" && a <= b) {
      if (spec$type == "continuous") {
        if (a < b) {
          xs <- seq(a, b, length.out = 400)
          ys <- spec$d(xs, live$par); ys[!is.finite(ys)] <- NA
          g <- g + geom_area(data = data.frame(x = xs, y = ys), aes(x, y),
                             fill = live$colour, alpha = 0.25)
        }
      } else {
        grid <- discrete_plot_grid(spec, live$par, c(a, b))
        xs <- grid$x
        reduced <- reduced || grid$reduced
        if (length(xs)) {
          g <- g + geom_col(data = data.frame(x = xs, y = spec$d(xs, live$par)), aes(x, y),
                            fill = live$colour, alpha = 0.25, width = 0.8)
        }
      }
    }
    if (fun %in% c("cdf", "surv")) {
      g <- g + geom_vline(xintercept = shade, linetype = "dashed", colour = live$colour, alpha = 0.6)
    }
  }

  # Soft fill under the live density so it reads as the curve in focus.
  if (fun == "pdf" && !is.null(live) && !is.null(cont_df) && is.null(sample) && is.null(shade)) {
    lf <- cont_df[cont_df$curve == keys[live_index[1]] & !is.na(cont_df$y), ]
    if (nrow(lf)) g <- g + geom_area(data = lf, aes(x, y), fill = live$colour, alpha = 0.10)
  }

  if (!is.null(cont_df)) {
    g <- g + geom_line(data = cont_df, aes(x, y, colour = curve, linewidth = curve),
                       lineend = "round", na.rm = TRUE)
  }
  if (!is.null(lolli_df)) {
    g <- g +
      geom_segment(data = lolli_df, aes(x = x, xend = x, y = 0, yend = y, colour = curve),
                   linewidth = 0.8, na.rm = TRUE) +
      geom_point(data = lolli_df, aes(x, y, fill = curve), shape = 21, colour = "white",
                 stroke = 0.7, size = 2.6, na.rm = TRUE)
  }
  if (!is.null(step_df)) {
    g <- g +
      geom_step(data = step_df, aes(x, y, colour = curve, linewidth = curve),
                direction = if (fun == "quantile") "vh" else "hv", na.rm = TRUE)
    if (fun != "quantile") {
      g <- g + geom_point(data = step_df, aes(x, y, fill = curve), shape = 21, colour = "white",
                          stroke = 0.6, size = 2.1, na.rm = TRUE)
    }
  }

  expand_y <- is.null(ylim)
  if (expand_y) {
    ylim <- switch(fun,
      cdf = c(0, 1), surv = c(0, 1),
      quantile = NULL,
      c(0, if (auto_ymax > 0) auto_ymax * 1.05 else 1)
    )
  }
  expand_x <- !fixed_x && fun != "quantile"
  coord <- coord_cartesian(xlim = xlim, ylim = ylim,
                           expand = c(top = expand_y, right = expand_x,
                                      bottom = expand_y, left = expand_x))

  y_title <- switch(fun,
    pdf = if (n_disc == length(curves)) "P(X = x)" else if (n_disc == 0) "f(x)" else "f(x)  or  P(X = x)",
    cdf = "F(x) = P(X ≤ x)", surv = "S(x) = P(X > x)", hazard = "h(x)",
    quantile = "x")

  g <- g + coord +
    scale_colour_manual(values = colours, breaks = keys, labels = labels, name = NULL) +
    scale_fill_manual(values = colours, breaks = keys, guide = "none") +
    scale_linewidth_manual(values = widths, breaks = keys, guide = "none") +
    labs(x = if (fun == "quantile") "u" else "x", y = y_title, title = fun_labels[[fun]]) +
    theme_explorer()
  if (reduced) {
    g <- g + labs(caption = "Reduced resolution. Narrow the x range to see every integer.")
  }
  g
}

plot_limits <- function(plot) {
  panel <- ggplot_build(plot)$layout$panel_params[[1]]
  list(x = panel$x.range, y = panel$y.range)
}

save_uni_plots <- function(file, main, cdf = NULL) {
  if (is.null(cdf)) {
    ggsave(file, main, device = "png", width = 9, height = 6, dpi = 150, bg = "white")
    return(invisible(NULL))
  }

  grDevices::png(file, width = 16, height = 6, units = "in", res = 150, bg = "white")
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 2)))
  print(main, vp = grid::viewport(layout.pos.col = 1), newpage = FALSE)
  print(cdf, vp = grid::viewport(layout.pos.col = 2), newpage = FALSE)
  invisible(NULL)
}
