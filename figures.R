library(ggplot2)
library(gridExtra)

source("functions.R")

save_figures <- TRUE
plot_width <- 10
plot_height <- 8

loc <- make_Gaussian_location(c(-1, 1))
sc <- make_Gaussian_scale(c(1, .5))
lognorm <- make_log_norm(c(1, .5))

density_location <- plot_density(loc, -4, 4) +
  labs(title = "(a) Gaussian, location") +
  labs(x = "Real line")

density_scale <- plot_density(sc, -3, 3) +
  labs(title = "(b) Gaussian, scale") +
  labs(x = "Real line")

density_lognorm <- plot_density(lognorm, 0, 3.5) +
  labs(title = "(c) Log-normal") +
  labs(x = "Positive half-line")

sharpness_traditional_location <- plot_sharpness_traditional(loc, 0.05, 0.95)
sharpness_traditional_scale <- plot_sharpness_traditional(sc, 0.05, 0.95)
sharpness_traditional_lognorm <- plot_sharpness_traditional(lognorm, 0.05, 0.95)

sharpness_intervalScore_location <- plot_sharpness_IS(loc, 0.05, 0.95)
sharpness_intervalScore_scale <- plot_sharpness_IS(sc, 0.05, 0.95)
sharpness_intervalScore_lognorm <- plot_sharpness_IS(lognorm, 0.05, 0.95)

sharpness_tailProbability_location <- plot_sharpness_TP(loc, 0.01, 7)
sharpness_tailProbability_scale <- plot_sharpness_TP(sc, 0.01, 5)
sharpness_tailProbability_lognorm <- plot_sharpness_TP(lognorm, 0.01, 3.5)


# Figure 1
Fig1 <- grid.arrange(
    density_location,
    density_scale,
    density_lognorm,
    #
    sharpness_traditional_location,
    sharpness_traditional_scale,
    sharpness_traditional_lognorm,
    #
    nrow = 2
  )

# Figure2
Fig2 <- grid.arrange(
  density_scale,
  density_lognorm,
  #
  sharpness_intervalScore_scale,
  sharpness_intervalScore_lognorm,
  #
  sharpness_tailProbability_scale,
  sharpness_tailProbability_lognorm,
  #
  nrow = 3
)

if (save_figures) {
  ggsave(
    "Fig1.pdf",
    Fig1,
    width = 3 * plot_width + 2,
    height = 2 * plot_height,
    units = "cm"
  )
  ggsave(
    "Fig2.pdf",
    Fig2,
    width = 2 * plot_width,
    height = 3 * plot_height,
    units = "cm"
  )
}
