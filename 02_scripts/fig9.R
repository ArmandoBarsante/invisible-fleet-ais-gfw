# ============================================================
# Figure 8 — AIS reproduction of ISS location-level vessel-size
# composition patterns across temporal scales
#
# Harmonized with manuscript figure styling:
# - area colors kept consistent with manuscript palette
# - export-safe fonts (PNG = Arial; PDF = Helvetica)
# - legend at bottom
# - temporal labels standardized to:
#     exact-match, week-centered, whole-study
# - panel text uses Spearman rho symbol
# ============================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(grid)
})

# ------------------------------------------------------------
# Fonts
# ------------------------------------------------------------
FONT_FAMILY_PNG <- "Arial"
FONT_FAMILY_PDF <- "Helvetica"

# ------------------------------------------------------------
# Paths
# ------------------------------------------------------------
in_csv <- "01_input_data/size/SizeComp_summary_corrected.csv"
out_dir <- "03_outputs_figures_tables/fig9_fig10"
out_png <- file.path(out_dir,"Fig9_AIS_ISS_size_agreement_corrected.png")
out_pdf <- file.path(out_dir,"Fig9_AIS_ISS_size_agreement_corrected.pdf")
out_stats <- "03_outputs_figures_tables/fig9_fig10/Fig9_statistics.csv"

# ------------------------------------------------------------
# Read data
# ------------------------------------------------------------
dat <- read_csv(in_csv, show_col_types = FALSE)

stopifnot(all(c(
  "Area", "STRATUM_CODE", "Label", "Location", "Source",
  "n_total", "pct_small", "pct_medium", "pct_large"
) %in% names(dat)))

# ------------------------------------------------------------
# Scenario map
# ------------------------------------------------------------
dat2 <- dat %>%
  mutate(
    scenario = case_when(
      Source == "SS_size" ~ "ISS",
      Source == "AIS_exactMatch_MMSIperDay_size"    ~ "AIS (exact-match)",
      Source == "AIS_weekCentered_MMSIperDay_size"  ~ "AIS (week-centered)",
      Source == "AIS_wholeStudy_MMSIperDay_size"    ~ "AIS (whole-study)",
      Source == "AIS_fullSpan_2y_MMSIperDay_size"   ~ "AIS (whole-study)",
      TRUE ~ NA_character_
    ),
    scenario = factor(
      scenario,
      levels = c("ISS", "AIS (exact-match)", "AIS (week-centered)", "AIS (whole-study)")
    ),
    Area = factor(Area, levels = c("Destin", "St. Petersburg", "Sarasota")),
    loc_id = paste(Area, STRATUM_CODE, sep = "|"),
    loc_num = suppressWarnings(as.integer(Label)),
    loc_lab = sprintf("%d - %s", loc_num, Location)
  ) %>%
  filter(!is.na(scenario), !is.na(Area), is.finite(loc_num))

# ------------------------------------------------------------
# ISS location universe
# ------------------------------------------------------------
iss_loc <- dat2 %>%
  filter(scenario == "ISS") %>%
  transmute(
    loc_id, Area, loc_num, loc_lab,
    iss_small  = pct_small,
    iss_medium = pct_medium,
    iss_large  = pct_large
  ) %>%
  distinct()

# ------------------------------------------------------------
# AIS by scenario
# ------------------------------------------------------------
ais_loc <- dat2 %>%
  filter(scenario %in% c("AIS (exact-match)", "AIS (week-centered)", "AIS (whole-study)")) %>%
  transmute(
    loc_id, scenario,
    n_ais = n_total,
    ais_small  = pct_small,
    ais_medium = pct_medium,
    ais_large  = pct_large
  )

# ------------------------------------------------------------
# Full grid: all ISS locations x AIS scenarios
# ------------------------------------------------------------
scenarios <- tibble(
  scenario = factor(
    c("AIS (exact-match)", "AIS (week-centered)", "AIS (whole-study)"),
    levels = c("AIS (exact-match)", "AIS (week-centered)", "AIS (whole-study)")
  )
)

pairs_wide <- iss_loc %>%
  tidyr::crossing(scenarios) %>%
  left_join(ais_loc, by = c("loc_id", "scenario"))

# ------------------------------------------------------------
# Long format
# ------------------------------------------------------------
plot_df <- bind_rows(
  pairs_wide %>% transmute(
    loc_id, Area, loc_num, scenario,
    metric = "% Small",
    iss = iss_small, ais = ais_small, n_ais = n_ais
  ),
  pairs_wide %>% transmute(
    loc_id, Area, loc_num, scenario,
    metric = "% Medium",
    iss = iss_medium, ais = ais_medium, n_ais = n_ais
  ),
  pairs_wide %>% transmute(
    loc_id, Area, loc_num, scenario,
    metric = "% Large",
    iss = iss_large, ais = ais_large, n_ais = n_ais
  )
) %>%
  mutate(
    metric = factor(metric, levels = c("% Small", "% Medium", "% Large")),
    has_ais = !is.na(n_ais) & n_ais > 0 & is.finite(ais)
  )

# ------------------------------------------------------------
# Stats per facet
# ------------------------------------------------------------
safe_spearman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok], method = "spearman"))
}

facet_stats <- plot_df %>%
  group_by(metric, scenario) %>%
  summarise(
    total_locs = n_distinct(loc_id[is.finite(iss)]),
    used_locs  = n_distinct(loc_id[has_ais & is.finite(iss)]),
    rho        = safe_spearman(iss[has_ais], ais[has_ais]),
    mae_pp     = mean(abs(ais[has_ais] - iss[has_ais]), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    label = paste0(
      "Spearman \u03c1 = ", ifelse(is.na(rho), "undefined", sprintf("%.2f", rho)),
      "\nMAE = ", ifelse(is.na(mae_pp), "NA", sprintf("%.1f", mae_pp)), " pp",
      "\nCoverage = ", used_locs, "/", total_locs
    ),
    x = 97,
    y = 27
  )

write_csv(facet_stats, out_stats)

# ------------------------------------------------------------
# Keep only AIS-present points in the plot
# ------------------------------------------------------------
present <- plot_df %>%
  filter(has_ais, is.finite(iss), is.finite(ais))

# ------------------------------------------------------------
# Aesthetics
# ------------------------------------------------------------
AREA_COLORS <- c(
  "Destin"         = "#0072B2",
  "St. Petersburg" = "#D55E00",
  "Sarasota"       = "#009E73"
)

AREA_SHAPES <- c(
  "Destin"         = 21,
  "St. Petersburg" = 24,
  "Sarasota"       = 22
)

# Keep these exactly as in the version you liked
BASE_SIZE  <- 16
POINT_SIZE <- 3.0
STROKE_W   <- 1.15
STAT_TXT   <- 3.6
NUM_TXT    <- 3.0

build_plot <- function(font_family) {
  ggplot(present, aes(x = iss, y = ais)) +
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      linewidth = 0.7,
      color = "grey45"
    ) +
    geom_point(
      aes(shape = Area, color = Area),
      size = POINT_SIZE,
      stroke = STROKE_W,
      fill = "white"
    ) +
    geom_text(
      aes(label = loc_num, color = Area),
      size = NUM_TXT,
      vjust = -0.9,
      family = font_family,
      show.legend = FALSE,
      check_overlap = TRUE
    ) +
    facet_grid(
      metric ~ scenario,
      labeller = labeller(
        scenario = c(
          "AIS (exact-match)"   = "AIS (exact-match)",
          "AIS (week-centered)" = "AIS (week-centered)",
          "AIS (whole-study)"   = "AIS (whole-study)"
        )
      )
    ) +
    geom_text(
      data = facet_stats,
      aes(x = x, y = y, label = label),
      inherit.aes = FALSE,
      hjust = 1,
      vjust = 1,
      size = STAT_TXT,
      family = font_family
    ) +
    scale_shape_manual(values = AREA_SHAPES) +
    scale_color_manual(values = AREA_COLORS) +
    scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.02))
    ) +
    scale_y_continuous(
      limits = c(-5, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.10))
    ) +
    labs(
      x = "ISS (% of records)",
      y = "AIS (% of records)",
      shape = "Area",
      color = "Area"
    ) +
    theme_bw(base_size = BASE_SIZE, base_family = font_family) +
    theme(
      text = element_text(family = font_family),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey85", linewidth = 0.35),
      panel.spacing = unit(0.8, "lines"),
      strip.background = element_rect(fill = "grey92", color = "grey40"),
      strip.text = element_text(face = "bold", family = font_family),
      axis.title = element_text(face = "bold", family = font_family),
      axis.text = element_text(family = font_family),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.title = element_text(face = "bold", family = font_family),
      legend.text = element_text(family = font_family)
    )
}

p_png <- build_plot(FONT_FAMILY_PNG)
p_pdf <- build_plot(FONT_FAMILY_PDF)

# ------------------------------------------------------------
# Save
# ------------------------------------------------------------
ggsave(
  filename = out_png,
  plot = p_png,
  width = 13.2,
  height = 9.2,
  units = "in",
  dpi = 320,
  bg = "white"
)

ggsave(
  filename = out_pdf,
  plot = p_pdf,
  width = 13.2,
  height = 9.2,
  units = "in",
  device = grDevices::pdf,
  bg = "white"
)

message(
  "Saved:\n",
  "- ", out_png, "\n",
  "- ", out_pdf, "\n",
  "- ", out_stats
)