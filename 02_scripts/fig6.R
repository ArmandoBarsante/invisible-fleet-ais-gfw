# ============================================================
# Fig. 6 (revision): pattern reproduction scatter, ISS vs AIS only
# Sentinel-2 (GFW inferred speed) removed in the revision.
# Usage: Rscript Fig6_AIS_only.R "<Note_data_set folder>" "<output folder>"
# FINAL robust version
# - 3 rows x 2 columns
# - rows = scenario
# - cols = metric
# - no panel letters
# - AIS = blue (#0072B2)
# - Sentinel-2 = orange (#D55E00)
# - PDF-safe export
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
FONT_FAMILY_PDF <- "Helvetica"   # safer for PDF export

# ------------------------------------------------------------
# Paths
# ------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2)
base_note_dir <- normalizePath(args[1])
out_dir <- args[2]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

orig_csv <- file.path(
  base_note_dir,
  "Speeds/No_size_just_location/SpeedRegimes_summary_byArea_STRATUM_CODE.csv"
)

out_png <- file.path(out_dir, "Fig6_PatternReproduction_scatter_ISS_vs_AIS.png")
out_pdf <- file.path(out_dir, "Fig6_PatternReproduction_scatter_ISS_vs_AIS.pdf")

# ------------------------------------------------------------
# Read ISS/AIS source file
# ------------------------------------------------------------
orig <- read_csv(orig_csv, show_col_types = FALSE)

stopifnot(all(c(
  "Area", "STRATUM_CODE", "Label", "Location", "Source", "n", "pct_gt_40", "pct_15_40"
) %in% names(orig)))

orig2 <- orig %>%
  mutate(
    scenario = case_when(
      Source == "SS_obs" ~ "ISS",
      Source == "AIS_exactMatch_MMSIperDay" ~ "exact-match",
      Source == "AIS_weekCentered_MMSIperDay" ~ "week-centered",
      Source == "AIS_wholeStudy_MMSIperDay" ~ "whole-study",
      str_detect(Source, "AIS_exact") ~ "exact-match",
      str_detect(Source, "AIS_week") ~ "week-centered",
      str_detect(Source, "AIS_wholeStudy|fullSpan_2y|studyPeriod") ~ "whole-study",
      TRUE ~ NA_character_
    ),
    loc_id  = paste(Area, STRATUM_CODE, sep = "|"),
    loc_num = suppressWarnings(as.integer(Label))
  ) %>%
  filter(!is.na(scenario))

# ------------------------------------------------------------
# ISS location universe
# ------------------------------------------------------------
iss_loc <- orig2 %>%
  filter(scenario == "ISS") %>%
  transmute(
    loc_id, Area, STRATUM_CODE, loc_num,
    iss_fast = pct_15_40,
    iss_cat  = pct_gt_40
  ) %>%
  distinct()

total_locs <- n_distinct(iss_loc$loc_id)

# ------------------------------------------------------------
# AIS remote layer
# ------------------------------------------------------------
ais_loc <- orig2 %>%
  filter(scenario %in% c("exact-match", "week-centered", "whole-study")) %>%
  transmute(
    loc_id,
    scenario,
    layer = "AIS",
    n_remote = n,
    remote_fast = pct_15_40,
    remote_cat  = pct_gt_40
  )

# ------------------------------------------------------------
# Build ISS vs remote pairs
# ------------------------------------------------------------
make_pairs <- function(remote_df) {
  bind_rows(
    remote_df %>%
      transmute(
        loc_id, scenario, layer, n_remote,
        metric = "% high speed (15–40 km/h)",
        remote = remote_fast
      ),
    remote_df %>%
      transmute(
        loc_id, scenario, layer, n_remote,
        metric = "% very high speed (>40 km/h)",
        remote = remote_cat
      )
  ) %>%
    left_join(iss_loc, by = "loc_id") %>%
    mutate(
      iss = ifelse(metric == "% high speed (15–40 km/h)", iss_fast, iss_cat)
    ) %>%
    select(loc_id, Area, STRATUM_CODE, loc_num, scenario, layer, metric, iss, remote, n_remote)
}

pairs <- make_pairs(ais_loc) %>%
  mutate(
    scenario = factor(
      scenario,
      levels = c("exact-match", "week-centered", "whole-study")
    ),
    metric = factor(
      metric,
      levels = c("% high speed (15–40 km/h)", "% very high speed (>40 km/h)")
    ),
    metric_facet = factor(
      as.character(metric),
      levels = c("% high speed (15–40 km/h)", "% very high speed (>40 km/h)")
    ),
    Area = factor(Area, levels = c("Destin", "St. Petersburg", "Sarasota")),
    layer = factor(layer, levels = c("AIS")),
    has_remote = !is.na(n_remote) & n_remote > 0 & is.finite(remote) & is.finite(iss)
  )

present <- pairs %>%
  filter(has_remote)

# ------------------------------------------------------------
# Stats per facet x layer
# ------------------------------------------------------------
safe_spearman <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok], method = "spearman"))
}

safe_mae <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) == 0) return(NA_real_)
  mean(abs(x[ok] - y[ok]), na.rm = TRUE)
}

facet_stats <- pairs %>%
  group_by(scenario, metric, layer) %>%
  summarise(
    used_locs = n_distinct(loc_id[has_remote]),
    rho = safe_spearman(iss[has_remote], remote[has_remote]),
    mae_pp = safe_mae(iss[has_remote], remote[has_remote]),
    .groups = "drop"
  ) %>%
  complete(
    scenario = levels(pairs$scenario),
    metric = levels(pairs$metric),
    layer = levels(pairs$layer),
    fill = list(used_locs = 0, rho = NA_real_, mae_pp = NA_real_)
  ) %>%
  mutate(
    metric_facet = factor(
      as.character(metric),
      levels = c("% high speed (15–40 km/h)", "% very high speed (>40 km/h)")
    ),
    layer_label = ifelse(layer == "Sentinel", "Sentinel-2", as.character(layer)),
    label = case_when(
      used_locs == 0 ~ paste0(layer_label, ": no data"),
      TRUE ~ paste0(
        layer_label, ": \u03c1 = ",
        ifelse(is.na(rho), "NA", sprintf("%.2f", rho)),
        ", MAE = ",
        ifelse(is.na(mae_pp), "NA", sprintf("%.1f", mae_pp)),
        " pp, n = ", used_locs, "/", total_locs
      )
    ),
    x = 1.2,
    y = ifelse(layer == "AIS", 98, 84)
  )

# ------------------------------------------------------------
# Aesthetics
# ------------------------------------------------------------
AREA_SHAPES <- c(
  "Destin"         = 1,  # hollow circle
  "St. Petersburg" = 2,  # hollow triangle
  "Sarasota"       = 0   # hollow square
)

LAYER_COLORS <- c(
  "AIS"      = "#0072B2",
  "Sentinel" = "#D55E00"
)

layer_labels <- c(
  "AIS"      = "AIS",
  "Sentinel" = "Sentinel-2"
)

BASE_SIZE  <- 19.5
POINT_SIZE <- 4.6
STROKE_W   <- 1.3
STAT_TXT   <- 4.8

# ------------------------------------------------------------
# Build plot function
# ------------------------------------------------------------
build_plot <- function(font_family) {
  ggplot(present, aes(x = iss, y = remote)) +
    geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      linewidth = 0.7,
      color = "grey45"
    ) +
    geom_point(
      aes(shape = Area, color = layer),
      size = POINT_SIZE,
      stroke = STROKE_W
    ) +
    facet_grid(
      scenario ~ metric_facet,
      labeller = labeller(
        scenario = c(
          "exact-match"   = "exact-match",
          "week-centered" = "week-centered",
          "whole-study"   = "whole-study"
        ),
        metric_facet = c(
          "% high speed (15–40 km/h)"       = "% high speed (15–40 km/h)",
          "% very high speed (>40 km/h)" = "% very high speed (>40 km/h)"
        )
      ),
      switch = "y"
    ) +
    geom_text(
      data = facet_stats,
      aes(x = x, y = y, label = label, color = layer),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 1,
      size = STAT_TXT,
      family = font_family,
      show.legend = FALSE
    ) +
    scale_shape_manual(values = AREA_SHAPES) +
    scale_color_manual(
      values = LAYER_COLORS,
      labels = layer_labels
    ) +
    scale_x_continuous(
      limits = c(-2, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.02))
    ) +
    scale_y_continuous(
      limits = c(-4, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.04))
    ) +
    labs(
      x = "ISS (% of records)",
      y = "AIS (% of records)",
      shape = "Area",
      color = "Layer"
    ) +
    theme_bw(base_size = BASE_SIZE, base_family = font_family) +
    theme(
      text = element_text(family = font_family),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey85", linewidth = 0.35),
      panel.spacing = grid::unit(0.9, "lines"),
      strip.background = element_rect(fill = "grey92", color = "grey40"),
      strip.text = element_text(face = "bold", family = font_family),
      strip.text.y.left = element_text(
        angle = 90,
        face = "bold",
        family = font_family
      ),
      strip.placement = "outside",
      axis.title = element_text(face = "bold", family = font_family),
      axis.text = element_text(family = font_family),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.title = element_text(face = "bold", family = font_family),
      legend.text = element_text(family = font_family)
    ) +
    guides(
      shape = guide_legend(
        order = 1,
        override.aes = list(color = "black", size = 4.5)
      ),
      color = "none"
    )
}

# ------------------------------------------------------------
# Build PNG and PDF versions
# ------------------------------------------------------------
p_png <- build_plot(FONT_FAMILY_PNG)
p_pdf <- build_plot(FONT_FAMILY_PDF)

# ------------------------------------------------------------
# Save
# ------------------------------------------------------------
ggsave(
  filename = out_png,
  plot = p_png,
  width = 10.8,
  height = 13.8,
  units = "in",
  dpi = 320,
  bg = "white"
)

ggsave(
  filename = out_pdf,
  plot = p_pdf,
  width = 10.8,
  height = 13.8,
  units = "in",
  device = grDevices::cairo_pdf,
  bg = "white"
)

message(
  "Saved:\n",
  "- ", out_png, "\n",
  "- ", out_pdf
)

# Preserve the verified raster typography in the PDF when cairo is unavailable.
im_export <- magick::image_read(out_png)
info_export <- magick::image_info(im_export)
grDevices::pdf(out_pdf, width=info_export$width/300, height=info_export$height/300)
grid::grid.newpage(); grid::grid.raster(as.raster(im_export),width=1,height=1); grDevices::dev.off()
