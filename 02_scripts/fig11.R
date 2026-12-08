# ============================================================
# LOCATION FIGURE — Small/Medium/Large ONLY (AIS MEAN)
# NESTED-ROW VERSION
#
# Updated:
# - one continuous panel layout; no split by area
# - x-axis labels = "number – location name"
# - all right-side strip labels uniform
# - more vertical room so each panel is taller
# - space below zero so points at 0 are fully visible
# - shorter y-axis title
# - compact legend with manuscript terminology:
#   exact-match, week-centered, whole-study
# ============================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(tibble)
})

# ------------------------------------------------------------
# Package check for nested facet strips
# ------------------------------------------------------------
if (!requireNamespace("ggh4x", quietly = TRUE)) {
  stop("Required installed package ggh4x is unavailable")
}
suppressPackageStartupMessages(library(ggh4x))

# ----------------------------
# #1 Paths
# ----------------------------
# Corrected run (2026-10): ISS rows rebuilt from the original spreadsheet rows (4,973 vessels)
# Usage: Rscript Fig11_corrected.R "<JOINED_speed_by_size_corrected.csv>" "<output folder>"
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2)
IN_ALL  <- normalizePath(args[1])
OUT_DIR <- args[2]
DAT_DIR <- file.path(OUT_DIR, "Data")
FIG_DIR <- OUT_DIR
dir.create(DAT_DIR, recursive = TRUE, showWarnings = FALSE)
message("Using JOINED file:
  ", IN_ALL)
stopifnot(file.exists(IN_ALL))

# ----------------------------
# #3 Thresholds (km/h)
# ----------------------------
FAST_MIN <- 15
FAST_MAX <- 40
CAT_MIN  <- 40

# ----------------------------
# #4 Styling
# ----------------------------
BASE_SIZE  <- 24

STRIP_X    <- 18
STRIP_Y    <- 18   # uniform for Fast/Catastrophic + Small/Medium/Large

AXIS_TTL   <- 24
AXIS_TXT_X <- 17
AXIS_TXT_Y <- 17

LEG_TXT   <- 17
LEG_KEY_H <- 0.85
LEG_KEY_W <- 1.00

PT_ALPHA_MAIN  <- 1
PT_ALPHA_EXACT <- 1
PT_STROKE      <- 1.3

DODGE_W <- 0.20
pos <- position_dodge(width = DODGE_W)

SIZE_LEVELS <- c("Small", "Medium", "Large")

SCEN_LEVELS <- c(
  "ISS",
  "AIS (exact-match)",
  "AIS (week-centered)",
  "AIS (whole-study)"
)

shape_vals <- c(
  "ISS"                 = 1,
  "AIS (exact-match)"   = 2,
  "AIS (week-centered)" = 0,
  "AIS (whole-study)"   = 6
)

col_vals <- c(
  "ISS"                 = "black",
  "AIS (exact-match)"   = "grey55",
  "AIS (week-centered)" = "black",
  "AIS (whole-study)"   = "black"
)

N_MIN <- 5

SIZE_BIN_LEVELS <- c("Low n", "Medium n", "High n")
SIZE_BIN_VALUES <- c(
  "Low n"    = 2.9,
  "Medium n" = 4.4,
  "High n"   = 6.0
)

# ----------------------------
# #5 Location LUT fixed manuscript order 1–20
# ----------------------------
loc_lut <- tibble::tribble(
  ~Order, ~Area,            ~STRATUM_CODE, ~Location_corrected,
  1,  "Destin",         "D-DB-LB",   "Brooks Bridge Marina",
  2,  "Destin",         "D-DB-VB",   "East Bay",
  3,  "Destin",         "D-EGV",     "Gulf Pass",
  4,  "Destin",         "D-EPB",     "Captain Leonard Destin Park",
  5,  "Destin",         "D-EPCHBM",  "Harbor Bridge Marina",
  6,  "Destin",         "D-EPCLB",   "East Pass Channel",
  7,  "Destin",         "D-EPI",     "East Pass Inlet",
  8,  "St. Petersburg", "SP-BCM",    "Boca Ciega Bay",
  9,  "St. Petersburg", "SP-BPCD",   "Egan Park",
  10, "St. Petersburg", "SP-BPCE",   "Sunset Park",
  11, "St. Petersburg", "SP-JPC",    "John's Pass Channel",
  12, "St. Petersburg", "SP-JPCA",   "John's Pass Bridge",
  13, "St. Petersburg", "SP-JPCB",   "John's Pass Village and Boardwalk",
  14, "St. Petersburg", "SP-JPCC",   "Jungle Prada & de Navarez Park",
  15, "St. Petersburg", "SP-NGV",    "North Gulf",
  16, "Sarasota",       "SR-RB",     "Roberts Bay Bridge",
  17, "Sarasota",       "SR-BSPCB",  "South Lido Key",
  18, "Sarasota",       "SR-NPBS",   "New Pass Bay South",
  19, "Sarasota",       "SR-NPCB",   "New Pass Bridge",
  20, "Sarasota",       "SR-SGV",    "South Gulf"
) %>%
  mutate(
    Location_label = paste0(Order, " – ", Location_corrected)
  )

write_csv(loc_lut, file.path(DAT_DIR, "LUT_location_by_STRATUM_CODE.csv"))

loc_levels <- loc_lut$Location_label

# ----------------------------
# #6 Read joined file + join location LUT
# ----------------------------
dat <- read_csv(IN_ALL, show_col_types = FALSE, guess_max = 100000) %>%
  rename_with(~str_trim(.x)) %>%
  mutate(
    scenario = case_when(
      str_detect(tolower(as.character(scenario)), "iss")   ~ "ISS",
      str_detect(tolower(as.character(scenario)), "exact") ~ "AIS (exact-match)",
      str_detect(tolower(as.character(scenario)), "week")  ~ "AIS (week-centered)",
      str_detect(tolower(as.character(scenario)), "study") ~ "AIS (whole-study)",
      TRUE ~ as.character(scenario)
    ),
    Size_cat = case_when(
      str_detect(tolower(as.character(Size_cat)), "small")  ~ "Small",
      str_detect(tolower(as.character(Size_cat)), "medium") ~ "Medium",
      str_detect(tolower(as.character(Size_cat)), "large")  ~ "Large",
      TRUE ~ as.character(Size_cat)
    ),
    STRATUM_CODE = as.character(STRATUM_CODE),
    Area = as.character(Area)
  ) %>%
  filter(scenario %in% SCEN_LEVELS) %>%
  filter(is.finite(Speed_kmh), !is.na(Size_cat), Size_cat %in% SIZE_LEVELS) %>%
  left_join(
    loc_lut %>% select(Area, STRATUM_CODE, Order, Location_label),
    by = c("Area", "STRATUM_CODE")
  ) %>%
  filter(!is.na(Location_label)) %>%
  mutate(
    Location_label = factor(Location_label, levels = loc_levels),
    Size_cat = factor(Size_cat, levels = SIZE_LEVELS),
    scenario = factor(scenario, levels = SCEN_LEVELS),
    is_fast  = Speed_kmh >= FAST_MIN & Speed_kmh <= FAST_MAX,
    is_cat   = Speed_kmh > CAT_MIN
  )

# ----------------------------
# #7 Summaries
# ----------------------------
sum_loc_size <- dat %>%
  group_by(Location_label, Order, Size_cat, scenario) %>%
  summarise(
    n = dplyr::n(),
    pct_fast = mean(is_fast) * 100,
    pct_cat  = mean(is_cat)  * 100,
    .groups = "drop"
  ) %>%
  arrange(Order)

write_csv(
  sum_loc_size,
  file.path(DAT_DIR, "Summary_fast_cat_byLocation_bySizeCat_speed_mean.csv")
)

df_long_all <- sum_loc_size %>%
  pivot_longer(
    cols = c(pct_fast, pct_cat),
    names_to = "metric",
    values_to = "pct"
  ) %>%
  mutate(
    metric = recode(
      metric,
      pct_fast = "High speed",
      pct_cat  = "Very high speed"
    ),
    metric = factor(metric, levels = c("High speed", "Very high speed")),
    Location_label = factor(Location_label, levels = loc_levels)
  )

df_long <- df_long_all %>%
  filter(n >= N_MIN)

write_csv(
  df_long_all %>% filter(n < N_MIN),
  file.path(DAT_DIR, "QC_dropped_smallN_location_forPlot_speed_mean.csv")
)

if (nrow(df_long) == 0) {
  stop("After filtering n >= ", N_MIN, ", nothing remains to plot.", call. = FALSE)
}

# ----------------------------
# #8 n bins
# ----------------------------
qs <- quantile(
  df_long$n,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE,
  type = 7
)

q1 <- 46
q2 <- 128

df_long <- df_long %>%
  mutate(
    n_bin = case_when(
      n <= q1 ~ "Low n",
      n <= q2 ~ "Medium n",
      TRUE    ~ "High n"
    ),
    n_bin = factor(n_bin, levels = SIZE_BIN_LEVELS)
  )

write_csv(
  tibble(
    metric_used = "speed_mean",
    N_MIN = N_MIN,
    q33 = q1,
    q67 = q2,
    n_min_plotted = min(df_long$n),
    n_max_plotted = max(df_long$n)
  ),
  file.path(DAT_DIR, "QC_nBin_cutpoints_speed_mean_byLocation.csv")
)

df_exact <- df_long %>% filter(scenario == "AIS (exact-match)")
df_main  <- df_long %>% filter(scenario != "AIS (exact-match)")

# ----------------------------
# #9 Plot
# ----------------------------
p <- ggplot() +
  geom_point(
    data = df_main,
    aes(
      x = Location_label,
      y = pct,
      shape = scenario,
      colour = scenario,
      size = n_bin
    ),
    alpha = PT_ALPHA_MAIN,
    stroke = PT_STROKE,
    position = pos
  ) +
  geom_point(
    data = df_exact,
    aes(
      x = Location_label,
      y = pct,
      shape = scenario,
      colour = scenario,
      size = n_bin
    ),
    alpha = PT_ALPHA_EXACT,
    stroke = PT_STROKE,
    position = pos
  ) +
  ggh4x::facet_nested(
    rows = vars(metric, Size_cat)
  ) +
  scale_x_discrete(drop = FALSE, limits = loc_levels) +
  scale_shape_manual(values = shape_vals, breaks = SCEN_LEVELS) +
  scale_colour_manual(values = col_vals, breaks = SCEN_LEVELS) +
  scale_size_manual(values = SIZE_BIN_VALUES, breaks = SIZE_BIN_LEVELS, labels = c("n = 5–46", "n = 47–128", "n ≥ 129"), drop = FALSE) +
  scale_y_continuous(
    limits = c(-8, 105),
    breaks = c(0, 25, 50, 75, 100),
    expand = expansion(mult = c(0, 0.01))
  ) +
  labs(
    x = "Location",
    y = "% classified as high or very high speed",
    shape  = NULL,
    colour = NULL,
    size   = "Common sample-size scale for ISS and AIS"
  ) +
  guides(
    colour = "none",
    shape = guide_legend(
      order = 1,
      nrow = 1,
      byrow = TRUE,
      override.aes = list(size = 5.0, alpha = 1, colour = unname(col_vals[SCEN_LEVELS]))
    ),
    size = guide_legend(
      order = 2,
      nrow = 1,
      byrow = TRUE,
      override.aes = list(alpha = 1, shape = 1, colour = "black")
    )
  ) +
  theme_bw(base_size = BASE_SIZE) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.text = element_text(size = LEG_TXT),
    legend.key.height = unit(LEG_KEY_H, "lines"),
    legend.key.width  = unit(LEG_KEY_W, "lines"),
    legend.spacing.y  = unit(0.02, "cm"),
    legend.spacing.x  = unit(0.12, "cm"),
    legend.box.spacing = unit(0.18, "cm"),
    legend.margin = margin(t = 2, r = 0, b = 2, l = 0),
    
    strip.text.x = element_text(size = STRIP_X),
    strip.text.y = element_text(size = STRIP_Y, face = "plain"),
    
    axis.title.x = element_text(size = AXIS_TTL, margin = margin(t = 10)),
    axis.title.y = element_text(size = AXIS_TTL, margin = margin(r = 12)),
    axis.text.x  = element_text(
      size = AXIS_TXT_X,
      angle = 45,
      hjust = 1,
      vjust = 1
    ),
    axis.text.y = element_text(size = AXIS_TXT_Y),
    
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.spacing.y = unit(0.55, "lines"),
    
    plot.margin = margin(t = 10, r = 10, b = 28, l = 34)
  )

# ----------------------------
# #10 Save
# ----------------------------
out_png <- file.path(
  FIG_DIR,
  "Fig11_common_sample_size_scale.png"
)

out_pdf <- file.path(
  FIG_DIR,
  "Fig11_common_sample_size_scale.pdf"
)

ggsave(out_png, p, width = 19.0, height = 12.5, dpi = 300)
ggsave(out_pdf, p, width = 19.0, height = 12.5, device = grDevices::pdf)

message("Saved figure to:\n  ", out_png)
message("Saved figure to:\n  ", out_pdf)

# Preserve the verified raster typography in the PDF when cairo is unavailable.
im_export <- magick::image_read(out_png)
info_export <- magick::image_info(im_export)
grDevices::pdf(out_pdf, width=info_export$width/300, height=info_export$height/300)
grid::grid.newpage(); grid::grid.raster(as.raster(im_export),width=1,height=1); grDevices::dev.off()
