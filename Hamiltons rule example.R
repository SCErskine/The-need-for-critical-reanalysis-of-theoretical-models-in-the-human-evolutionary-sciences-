library(ggplot2)
library(dplyr)
library(patchwork)

set.seed(123)

# Baseline parameter values
set_r <- 0.25
set_b <- 5
set_c <- 1

# Number of simulations per analysis
n_sims <- 10000

# Parameter ranges
r_min <- 0
r_max <- 0.5

b_min <- 0
b_max <- 10

c_min <- 0
c_max <- 5


########### fix all but one

# Vary r
fabo_r <- data.frame(
  r = runif(n_sims, r_min, r_max),
  b = set_b,
  c = set_c
) %>%
  mutate(cooperation = as.integer(r * b > c))

# Vary b
fabo_b <- data.frame(
  r = set_r,
  b = runif(n_sims, b_min, b_max),
  c = set_c
) %>%
  mutate(cooperation = as.integer(r * b > c))

# Vary c
fabo_c <- data.frame(
  r = set_r,
  b = set_b,
  c = runif(n_sims, c_min, c_max)
) %>%
  mutate(cooperation = as.integer(r * b > c))

##### fix none

fix_none <- data.frame(
  r = runif(n_sims, r_min, r_max),
  b = runif(n_sims, b_min, b_max),
  c = runif(n_sims, c_min, c_max)
) %>%
  mutate(cooperation = as.integer(r * b > c))

###### histograms 
make_hist <- function(data, parameter, limits) {
  
  ggplot(
    data %>% filter(cooperation == 1),
    aes(x = .data[[parameter]])
  ) +
    geom_histogram(
      bins = 20,
      boundary = limits[1],
      fill = "grey",
      colour = "black",
      linewidth = 0.3
    ) +
    scale_x_continuous(
      limits = limits,
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.05))
    ) +
    labs(
      x = parameter,
      y = "Frequency"
    ) +
    theme_classic(base_size = 12) +
    theme(
      axis.text  = element_text(size = 14),
      axis.title = element_text(size = 16)
    )
}

p1_r <- make_hist(fabo_r, "r", c(0, 0.5))
p1_b <- make_hist(fabo_b, "b", c(0, 10))
p1_c <- make_hist(fabo_c, "c", c(0, 5))

panel_A <- (p1_r | p1_b | p1_c) +
  plot_annotation(title = "A. Fix All But One")

p2_r <- make_hist(fix_none, "r", c(0, 0.5))
p2_b <- make_hist(fix_none, "b", c(0, 10))
p2_c <- make_hist(fix_none, "c", c(0, 5))

panel_B <- (p2_r | p2_b | p2_c) +
  plot_annotation(title = "B. Fix None")


make_scatter <- function(data, x_param, y_param,
                         x_limits, y_limits) {
  
  ggplot(
    data %>% filter(cooperation == 1),
    aes(
      x = .data[[x_param]],
      y = .data[[y_param]]
    )
  ) +
    geom_point(
      colour = "grey",
      alpha = 0.6,
      size = 1.5
    ) +
    scale_x_continuous(
      limits = x_limits,
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      limits = y_limits,
      expand = expansion(mult = 0)
    ) +
    labs(
      x = x_param,
      y = y_param
    ) +
    theme_classic(base_size = 12) +
    theme(
      axis.text  = element_text(size = 14),
      axis.title = element_text(size = 16)
    )
}


# Panel C: pairwise views of the fix-none simulations
# (only the cooperating sims, cooperation == 1, are plotted)
p3_rb <- make_scatter(fix_none, "r", "b", c(0, 0.5), c(0, 10))
p3_rc <- make_scatter(fix_none, "r", "c", c(0, 0.5), c(0, 5))
p3_bc <- make_scatter(fix_none, "b", "c", c(0, 10), c(0, 5))

panel_C <- (p3_rb | p3_rc | p3_bc) +
  plot_annotation(title = "C. Targeted pairs")



####### make figure for box

final_plot <- (
  wrap_elements(full = panel_A) /
    wrap_elements(full = panel_B) /
    wrap_elements(full = panel_C)
)

final_plot

