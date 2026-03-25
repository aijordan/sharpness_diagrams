library(ggplot2)

### Families for examples

# (a) Gaussian, location
make_Gaussian_location <- function(m) {
  lapply(m, \(m) {
    list(
      d = \(x) dnorm(x, mean = m),
      p = \(q, lower.tail = TRUE) pnorm(q, mean = m, lower.tail = lower.tail),
      q = \(p, lower.tail = TRUE) qnorm(p, mean = m, lower.tail = lower.tail)
    )
  })
}

# (b) Gaussian, scale
make_Gaussian_scale <- function(sd) {
  lapply(sd, \(s) {
    list(
      d = \(x) dnorm(x, sd = s),
      p = \(q, lower.tail = TRUE) pnorm(q, sd = s, lower.tail = lower.tail),
      q = \(p, lower.tail = TRUE) qnorm(p, sd = s, lower.tail = lower.tail)
    )
  })
}

# (c) Log-normal
make_log_norm <- function(sd) {
  lapply(sd, \(s) {
    list(
      d = \(x) dlnorm(x, sd = s),
      p = \(q, lower.tail = TRUE) plnorm(q, sd = s, lower.tail = lower.tail),
      q = \(p, lower.tail = TRUE) qlnorm(p, sd = s, lower.tail = lower.tail)
    )
  })
}

# Climatology
make_Climatology <- function(Ideal) {
  Clim <- list(list())
  Clim[[1]]$d <- \(x) rowMeans(sapply(Ideal, \(I) I$d(x)))
  Clim[[1]]$p <- function(q, lower.tail = TRUE) {
    lapply(Ideal, \(I) I$p(q, lower.tail)) |>
      do.call(cbind, args = _) |>
      rowMeans()
  }
  Clim[[1]]$q <- function(p, lower.tail = TRUE) {
    find_q <- function(p) {
      f <- \(q) Clim[[1]]$p(q, lower.tail) - p
      uniroot(f, c(-10, 10))$root
    }
    sapply(p, find_q)
  }
  Clim
}

### Sharpness measures

# traditional sharpness
# (average length of the central prediction interval)
sharpness_T <- function(Prediction, coverage, alpha = 1 - coverage) {
  tail_prob <- 0.5 * alpha
  lapply(Prediction, \(P) {
    P$q(tail_prob, lower.tail = FALSE) - P$q(tail_prob, lower.tail = TRUE)
  }) |>
    do.call(cbind, args = _) |>
    rowMeans()
}

# sharpness based on entropies
sharpness_E <- function(Ideal, Entropy, ...) {
  Clim <- make_Climatology(Ideal)
  Entropy_Clim <- as.vector(Entropy(Clim, ...))
  avgEntropy_Ideal <- rowMeans(Entropy(Ideal, ...))
  signif(Entropy_Clim) - signif(avgEntropy_Ideal)
}

# interval score entropy
entropy_IS <- function(Prediction, coverage, alpha = 1 - coverage) {
  tail_prob <- 0.5 * alpha
  lapply(Prediction, \(P) {
    q_upper <- P$q(tail_prob, lower.tail = FALSE)
    q_lower <- P$q(tail_prob, lower.tail = TRUE)
    tail_expectation_lower <- sapply(q_lower, \(q) {
      integrate(\(x) (q - x) * P$d(x), -Inf, q)$value
    })
    tail_expectation_upper <- sapply(q_upper, \(q) {
      integrate(\(x) (x - q) * P$d(x), q, Inf)$value
    })
    q_upper - q_lower +
      2 / alpha * (tail_expectation_lower + tail_expectation_upper)
  }) |>
    do.call(cbind, args = _)
}

# smallest tail probability
# (entropy of the zero-one loss for fixed-length modal interval)
entropy_TP <- function(Prediction, intLength) {
  theta <- 0.5 * intLength
  lapply(Prediction, \(P) {
    sapply(theta, \(th) {
      f <- \(m) P$p(m - th) + P$p(m + th, lower.tail = FALSE)
      optimize(f, c(-3, 3))$objective
    })
  }) |>
    do.call(cbind, args = _)
}


### Plotting functions

# base line plot
make_lineplot <- function(data) {
  margins <- margin(t = 5.5, r = 7.5, b = 5.5, l = 7.5)
  colors <- c(Ideal = "red", Ideal1 = "red", Ideal2 = "red", Clim = "blue")
  
  ggplot(data = data) +
    geom_line(mapping = aes(x, y, colour = Forecast)) +
    scale_colour_manual(values = colors, guide = "none") +
    theme_bw() +
    theme(plot.margin = margins) +
    ylim(c(0, NA))
}

# density plot
plot_density <- function(Ideal, from, to, n = 101) {
  x <- seq(from, to, length.out = n)
  Clim <- make_Climatology(Ideal)
  df <- data.frame(
    Forecast = rep(c("Ideal1", "Ideal2", "Clim"), each = length(x)),
    x = rep(x, 3L),
    y = c(Ideal[[1]]$d(x), Ideal[[2]]$d(x), Clim[[1]]$d(x))
  )
  
  make_lineplot(df) +
    labs(y = "Density")
}
# traditional
plot_sharpness_traditional <- function(Ideal, from, to, n = 19) {
  x <- seq(from, to, length.out = n)
  Clim <- make_Climatology(Ideal)
  sharpness_Ideal <- sharpness_T(Ideal, x)
  sharpness_Clim <- sharpness_T(Clim, x)
  df <- data.frame(
    Forecast = rep(c("Ideal", "Clim"), each = length(x)),
    x = rep(x, 2L),
    y = c(sharpness_Ideal, sharpness_Clim)
  )
  make_lineplot(df) +
    labs(x = "Central interval coverage") +
    labs(y = "Average interval length")
}
# interval score sharpness
plot_sharpness_IS <- function(Ideal, from, to, n = 19) {
  x <- seq(from, to, length.out = n)
  Clim <- make_Climatology(Ideal)
  sharpness_Ideal <- sharpness_E(Ideal, entropy_IS, x)
  sharpness_Clim <- sharpness_E(Clim, entropy_IS, x)
  df <- data.frame(
    Forecast = rep(c("Ideal", "Clim"), each = length(x)),
    x = rep(x, 2L),
    y = c(sharpness_Ideal, sharpness_Clim)
  )
  make_lineplot(df) +
    labs(x = "Central interval coverage") +
    labs(y = "Interval score sharpness")
}
# tail probability sharpness
plot_sharpness_TP <- function(Ideal, from, to, n = 20) {
  x <- seq(from, to, length.out = n)
  Clim <- make_Climatology(Ideal)
  sharpness_Ideal <- sharpness_E(Ideal, entropy_TP, x)
  sharpness_Clim <- sharpness_E(Clim, entropy_TP, x)
  df <- data.frame(
    Forecast = rep(c("Ideal", "Clim"), each = length(x)),
    x = rep(x, 2L),
    y = c(sharpness_Ideal, sharpness_Clim)
  )
  make_lineplot(df) +
    labs(x = "Modal interval length") +
    labs(y = "Tail probability sharpness")
}
