# Simulation chart: how reviewer label uncertainty degrades model evaluation metrics
#
# Output: simulation_chart.png (2400 x 1600px, 300dpi)
#
# Requirements: ggplot2, dplyr, tidyr, patchwork, ggtext
# Install if needed: install.packages(c("ggplot2", "dplyr", "tidyr", "patchwork", "ggtext"))

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(ggtext)

# ── 1. Load and filter data ───────────────────────────────────────────────────

df_raw <- read.csv("scenario_results_data.csv")

# Keep only diagonal scenarios (precision == recall) and the two prevalence
# levels we want to show (5% and 20%), plus the three noise levels.
df <- df_raw |>
  filter(
    !is.na(target_precision),
    target_precision == target_recall,
    prevalence %in% c(0.05, 0.20),
    rater1_positive_noise %in% c(0, 0.05, 0.10, 0.15, 0.20, 0.25)
  ) |>
  mutate(
    scenario = factor(
      paste0("True P/R = ", sprintf("%.2f", target_precision)),
      levels = c("True P/R = 0.50", "True P/R = 0.75", "True P/R = 0.90")
    ),
    noise_pct   = rater1_positive_noise * 100,
    prevalence_label = factor(
      ifelse(prevalence == 0.05, "Prevalence = 5%", "Prevalence = 20%"),
      levels = c("Prevalence = 5%", "Prevalence = 20%")
    )
  ) |>
  select(scenario, noise_pct, prevalence_label, target_precision,
         precision_mean, recall_mean, kappa_mean)

# ── 2. Reshape to long form for faceting ─────────────────────────────────────

df_long <- df |>
  pivot_longer(
    cols = c(precision_mean, recall_mean, kappa_mean),
    names_to  = "metric_raw",
    values_to = "value"
  ) |>
  mutate(
    metric = factor(
      case_when(
        metric_raw == "precision_mean" ~ "Observed precision",
        metric_raw == "recall_mean"    ~ "Observed recall",
        metric_raw == "kappa_mean"     ~ "Cohen's kappa"
      ),
      levels = c("Observed precision", "Observed recall", "Cohen's kappa")
    )
  )

# Reference lines: true precision/recall values per scenario
# (kappa has no single "true" reference in this framing)
ref_lines <- df |>
  distinct(scenario, target_precision, prevalence_label) |>
  crossing(metric = factor(
    c("Observed precision", "Observed recall"),
    levels = c("Observed precision", "Observed recall", "Cohen's kappa")
  )) |>
  mutate(ref_value = target_precision)

# ── 3. Design tokens ──────────────────────────────────────────────────────────

# Colours chosen to be colourblind-safe and print-legible
SCENARIO_COLORS <- c(
  "True P/R = 0.50" = "#888780",
  "True P/R = 0.75" = "#1D9E75",
  "True P/R = 0.90" = "#3266AD"
)
SCENARIO_SHAPES <- c(
  "True P/R = 0.50" = 21,   # circle
  "True P/R = 0.75" = 22,   # square
  "True P/R = 0.90" = 24    # triangle
)
SCENARIO_LINES <- c(
  "True P/R = 0.50" = "dotted",
  "True P/R = 0.75" = "dashed",
  "True P/R = 0.90" = "solid"
)

BASE_FONT   <- "sans"
AXIS_COLOR  <- "#888780"
GRID_COLOR  <- "#e8e6e0"
STRIP_COLOR <- "#f1efe8"

# Landis & Koch (1977) kappa interpretation bands
# Clipped to the y-axis range (0.30–1.00) used in this chart.
# Alpha kept low so data lines remain prominent.
kappa_bands <- tibble::tribble(
  ~ymin, ~ymax,  ~fill,    ~label,
  0.81,  1.00,  "#1D9E75", "Almost perfect",   # teal
  0.61,  0.81,  "#3266AD", "Substantial",      # blue
  0.41,  0.61,  "#F5C4B3", "Moderate",         # coral-light
  0.30,  0.41,  "#FAC775", "Fair"              # amber-light (band clipped at axis min)
) |>
  # Expand across both prevalence columns so geom_rect covers every kappa facet
  tidyr::crossing(
    prevalence_label = factor(
      c("Prevalence = 5%", "Prevalence = 20%"),
      levels = c("Prevalence = 5%", "Prevalence = 20%")
    )
  ) |>
  mutate(metric = factor("Cohen's kappa",
                         levels = c("Observed precision", "Observed recall", "Cohen's kappa")))

# Band label positions (right edge of plot, mid-band y) — one set, applied to
# only the right-hand prevalence column to avoid duplication.
kappa_band_labels <- kappa_bands |>
  filter(prevalence_label == "Prevalence = 20%") |>
  mutate(y_mid = (ymin + ymax) / 2)

# ── 4. Build the plot ─────────────────────────────────────────────────────────

p <- ggplot(df_long, aes(x = noise_pct, y = value,
                         colour = scenario,
                         shape  = scenario,
                         linetype = scenario)) +
  
  # Kappa row: Landis & Koch coloured bands (drawn first, behind everything)
  geom_rect(
    data = kappa_bands,
    aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax, fill = fill),
    inherit.aes = FALSE,
    alpha = 0.18, colour = NA
  ) +
  scale_fill_identity() +   # use hex values directly
  
  # Band labels on right-hand kappa panels only
  geom_text(
    data = kappa_band_labels,
    aes(x = Inf, y = y_mid, label = label),
    inherit.aes = FALSE,
    hjust = 1.08, size = 2.6, colour = AXIS_COLOR, fontface = "italic"
  ) +
  
  # True value reference lines (precision/recall rows only — excluded from kappa)
  geom_hline(
    data = ref_lines,
    aes(yintercept = ref_value, colour = scenario),
    linetype = "dotted", linewidth = 0.45, alpha = 0.45,
    inherit.aes = FALSE
  ) +
  
  # Main lines + points
  geom_line(linewidth = 0.75) +
  geom_point(size = 2.2, fill = "white", stroke = 1.1) +
  
  # Facet: rows = metric, cols = prevalence
  facet_grid(
    rows = vars(metric),
    cols = vars(prevalence_label),
    switch = "y"
  ) +
  
  # Scales
  scale_x_continuous(
    name   = "Reviewer noise on positive cases (%)",
    breaks = c(5, 10, 20),
    labels = function(x) paste0(x, "%")
  ) +
  scale_y_continuous(
    name   = NULL,
    limits = c(0.30, 1.00),
    breaks = seq(0.3, 1.0, by = 0.1),
    labels = function(x) sprintf("%.1f", x)
  ) +
  scale_colour_manual(
    name   = NULL,
    values = SCENARIO_COLORS
  ) +
  scale_shape_manual(
    name   = NULL,
    values = SCENARIO_SHAPES
  ) +
  scale_linetype_manual(
    name   = NULL,
    values = SCENARIO_LINES
  ) +
  
  # Theme
  theme_minimal(base_family = BASE_FONT, base_size = 11) +
  theme(
    # Panel
    panel.grid.major   = element_line(colour = GRID_COLOR, linewidth = 0.35),
    panel.grid.minor   = element_blank(),
    panel.border       = element_rect(colour = GRID_COLOR, fill = NA, linewidth = 0.5),
    panel.spacing.x    = unit(10, "pt"),
    panel.spacing.y    = unit(6,  "pt"),
    
    # Strip labels
    strip.placement    = "outside",
    strip.background   = element_rect(fill = STRIP_COLOR, colour = NA),
    strip.text.x       = element_text(size = 11, face = "bold", colour = "#444441",
                                      margin = margin(b = 4, t = 4)),
    strip.text.y.left  = element_text(size = 10, colour = "#444441",
                                      margin = margin(r = 6), angle = 90),
    
    # Axes
    axis.text          = element_text(size = 9,  colour = AXIS_COLOR),
    axis.title.x       = element_text(size = 10, colour = AXIS_COLOR, margin = margin(t = 6)),
    axis.ticks         = element_line(colour = GRID_COLOR, linewidth = 0.35),
    
    # Legend
    legend.position    = "top",
    legend.direction   = "horizontal",
    legend.text        = element_text(size = 10, colour = "#444441"),
    legend.key.width   = unit(28, "pt"),
    legend.key.height  = unit(12, "pt"),
    legend.spacing.x   = unit(6,  "pt"),
    legend.margin      = margin(b = 4),
    
    # Caption
    plot.caption       = element_text(size = 8, colour = AXIS_COLOR,
                                      hjust = 0, margin = margin(t = 8)),
    
    plot.margin = margin(12, 12, 8, 8)
  ) +
  
  labs(
    caption = paste0(
      "Dotted lines (precision/recall rows) show true model values. ",
      "Kappa bands follow Landis & Koch (1977): almost perfect \u22650.81, ",
      "substantial 0.61\u20130.80, moderate 0.41\u20130.60, fair 0.21\u20130.40.\n",
      "Simulation: n = 500, 1,000 iterations, independent Bernoulli label noise on positive cases only."
    )
  )

# ── 5. Save ───────────────────────────────────────────────────────────────────

ggsave(
  filename = "simulation_chart.png",
  plot     = p,
  width    = 10,
  height   = 7.5,
  dpi      = 300,
  bg       = "white"
)

message("Saved: simulation_chart.png (10 x 7.5 in, 300 dpi)")