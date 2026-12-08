# ============================================================
# Figure 9 - Size-category composition by location
#
# Full R version with:
#   - fixed manuscript order for locations 1-20
#   - complete x-axis labels: "Order - Location"
#   - panel strips: a) ISS, b) AIS exact-match,
#     c) AIS week-centered, d) AIS whole-study
# ============================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(tibble)
  library(grid)
  library(gtable)
})

# ------------------------------------------------------------
# Fonts
# ------------------------------------------------------------
FONT_FAMILY_PNG <- "Arial"
FONT_FAMILY_PDF <- "Helvetica"

# ------------------------------------------------------------
# Paths
# ------------------------------------------------------------
IN_BASE <- "01_input_data/size/SizeComp_bars_corrected.csv"
OUT_DIR <- "03_outputs_figures_tables/fig9_fig10"
OUT_PNG <- file.path(OUT_DIR,"Fig10_location_size_composition_corrected.png")
OUT_PDF <- file.path(OUT_DIR,"Fig10_location_size_composition_corrected.pdf")

# ------------------------------------------------------------
# Typography and layout
# ------------------------------------------------------------
BASE_SIZE    <- 16
STRIP_TXT    <- 14
AXIS_TITLE_Y <- 18
AXIS_TEXT_Y  <- 14
AXIS_TEXT_X  <- 16
LEG_TITLE    <- 16
LEG_TEXT     <- 15
N_TXT        <- 4.1

BAR_WIDTH <- 0.34

# ------------------------------------------------------------
# Colors and levels
# ------------------------------------------------------------
SIZE_LEVELS <- c("Small", "Medium", "Large")

FILL_COLS <- c(
  "Small"  = "grey78",
  "Medium" = "grey58",
  "Large"  = "grey22"
)

SCENARIO_LEVELS <- c(
  "ISS",
  "AIS (exact-match)",
  "AIS (week-centered)",
  "AIS (whole-study)"
)

SCENARIO_STRIPS <- c(
  "ISS"                 = "ISS",
  "AIS (exact-match)"   = "exact-match",
  "AIS (week-centered)" = "week-centered",
  "AIS (whole-study)"   = "whole-study"
)

SCENARIO_TAGS <- c(
  "ISS"                 = "a)",
  "AIS (exact-match)"   = "b)",
  "AIS (week-centered)" = "c)",
  "AIS (whole-study)"   = "d)"
)

# ------------------------------------------------------------
# Location LUT fixed manuscript order 1-20
# ------------------------------------------------------------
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
    Location_label = paste0(Order, " - ", Location_corrected)
  )

# ------------------------------------------------------------
# Read and standardize source data
# ------------------------------------------------------------
base_full <- read_csv(IN_BASE, show_col_types = FALSE) %>%
  mutate(
    scenario = case_when(
      scenario %in% c("ISS", "SS", "SS_size") ~ "ISS",
      scenario %in% c("AIS (exact)", "AIS (match)", "AIS (exact-match)") ~ "AIS (exact-match)",
      scenario %in% c("AIS (week)", "AIS (week-centered)") ~ "AIS (week-centered)",
      scenario %in% c("AIS (study)", "AIS (whole study)", "AIS (whole-study)") ~ "AIS (whole-study)",
      TRUE ~ as.character(scenario)
    ),
    STRATUM_CODE = as.character(STRATUM_CODE),
    n_total = as.numeric(n_total)
  ) %>%
  filter(scenario %in% SCENARIO_LEVELS)

# ------------------------------------------------------------
# Summarize one row per location x scenario
# ------------------------------------------------------------
comp_summary <- base_full %>%
  left_join(loc_lut, by = c("Area", "STRATUM_CODE")) %>%
  filter(!is.na(Order)) %>%
  group_by(Order, Area, STRATUM_CODE, Location_corrected, Location_label, scenario) %>%
  summarise(
    n_total  = sum(n_total, na.rm = TRUE),
    c_small  = sum(n_small, na.rm = TRUE),
    c_medium = sum(n_medium, na.rm = TRUE),
    c_large  = sum(n_large, na.rm = TRUE),
    .groups = "drop"
  )

# ------------------------------------------------------------
# Complete all location x scenario combinations
# ------------------------------------------------------------
all_combos <- tidyr::expand_grid(
  loc_lut[, c("Order", "Area", "STRATUM_CODE", "Location_corrected", "Location_label")],
  scenario = SCENARIO_LEVELS
)

comp_wide <- left_join(
  all_combos,
  comp_summary,
  by = c("Order", "Area", "STRATUM_CODE", "Location_corrected", "Location_label", "scenario")
) %>%
  mutate(
    across(c(n_total, c_small, c_medium, c_large), ~replace_na(.x, 0)),
    c_all = c_small + c_medium + c_large,
    pct_small  = if_else(c_all > 0, 100 * c_small / c_all, 0),
    pct_medium = if_else(c_all > 0, 100 * c_medium / c_all, 0),
    pct_large  = if_else(c_all > 0, 100 * c_large / c_all, 0),
    scenario = factor(scenario, levels = SCENARIO_LEVELS),
    strip_lab = factor(
      unname(SCENARIO_STRIPS[as.character(scenario)]),
      levels = unname(SCENARIO_STRIPS[SCENARIO_LEVELS])
    ),
    panel_tag = factor(
      unname(SCENARIO_TAGS[as.character(scenario)]),
      levels = unname(SCENARIO_TAGS[SCENARIO_LEVELS])
    )
  )

# ------------------------------------------------------------
# Long format
# ------------------------------------------------------------
plot_long <- comp_wide %>%
  pivot_longer(
    cols = c("pct_small", "pct_medium", "pct_large"),
    names_to = "size_class",
    values_to = "pct"
  ) %>%
  mutate(
    size_class = recode(
      size_class,
      "pct_small"  = "Small",
      "pct_medium" = "Medium",
      "pct_large"  = "Large"
    ),
    size_class = factor(size_class, levels = SIZE_LEVELS)
  )

# ------------------------------------------------------------
# n labels
# ------------------------------------------------------------
n_labels <- comp_wide %>%
  mutate(n_label = format(round(n_total), big.mark = ","))

panel_tags <- comp_wide %>%
  distinct(strip_lab, panel_tag) %>%
  arrange(strip_lab)

# ------------------------------------------------------------
# Plot
# ------------------------------------------------------------
make_plot <- function(font_family = "Arial") {
  ggplot(plot_long, aes(x = Order, y = pct, fill = size_class)) +
    geom_col(width = BAR_WIDTH, color = NA) +
    geom_text(
      data = n_labels,
      aes(x = Order, y = 105.0, label = n_label),
      inherit.aes = FALSE,
      size = N_TXT,
      family = font_family
    ) +
    facet_grid(
      rows = vars(strip_lab),
      switch = "y"
    ) +
    scale_fill_manual(
      values = FILL_COLS,
      breaks = SIZE_LEVELS,
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = loc_lut$Order,
      labels = loc_lut$Location_label,
      limits = c(0.65, 20.35),
      expand = expansion(mult = c(0, 0))
    ) +
    scale_y_continuous(
      limits = c(0, 107),
      breaks = seq(0, 100, 25),
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0, 0))
    ) +
    labs(
      x = "Location",
      y = "Composition (%)",
      fill = "Size category"
    ) +
    theme_minimal(base_size = BASE_SIZE, base_family = font_family) +
    theme(
      text = element_text(family = font_family),

      panel.grid = element_blank(),
      panel.border = element_blank(),
      axis.line.x = element_line(color = "grey45", linewidth = 0.55),
      axis.line.y = element_line(color = "grey45", linewidth = 0.55),
      axis.ticks.x = element_line(color = "grey45", linewidth = 0.45),
      axis.ticks.y = element_blank(),

      axis.title.x = element_text(face = "bold", size = AXIS_TITLE_Y, margin = margin(t = 13)),
      axis.title.y = element_text(face = "bold", size = AXIS_TITLE_Y, margin = margin(r = 12)),

      axis.text.y = element_text(size = AXIS_TEXT_Y),
      axis.text.x = element_text(
        size = AXIS_TEXT_X,
        angle = 50,
        hjust = 1,
        vjust = 1,
        margin = margin(t = 5)
      ),

      strip.background.y = element_rect(
        fill = "grey88",
        color = "grey55",
        linewidth = 0.45
      ),
      strip.placement = "outside",
      strip.text.y.left = element_text(
        size = STRIP_TXT,
        face = "bold",
        angle = 90,
        lineheight = 0.95,
        margin = margin(t = 5, r = 4, b = 5, l = 4)
      ),

      legend.position = "bottom",
      legend.justification = "center",
      legend.box.just = "center",
      legend.direction = "horizontal",
      legend.title = element_text(size = LEG_TITLE, face = "bold"),
      legend.text  = element_text(size = LEG_TEXT, margin = margin(r = 9)),

      panel.spacing.y = unit(0.85, "lines"),
      plot.margin = margin(t = 8, r = 10, b = 8, l = 8)
    ) +
    coord_cartesian(clip = "off")
}

add_panel_tags <- function(p, font_family = "Arial") {
  gt <- ggplotGrob(p)
  strip_rows <- gt$layout[grepl("^strip-l", gt$layout$name), , drop = FALSE]
  strip_rows <- strip_rows[order(strip_rows$t), , drop = FALSE]
  tag_insert_pos <- min(strip_rows$l) - 1
  tag_col <- tag_insert_pos + 1

  gt <- gtable_add_cols(gt, unit(0.24, "in"), pos = tag_insert_pos)

  for (i in seq_len(nrow(strip_rows))) {
    gt <- gtable_add_grob(
      gt,
      grobs = textGrob(
        label = as.character(panel_tags$panel_tag[i]),
        gp = gpar(fontfamily = font_family, fontface = "bold", fontsize = 14),
        x = unit(0.50, "npc"),
        y = unit(0.50, "npc"),
        just = c("center", "center")
      ),
      t = strip_rows$t[i],
      b = strip_rows$b[i],
      l = tag_col,
      r = tag_col,
      name = paste0("panel-tag-", i)
    )
  }

  gt
}

# ------------------------------------------------------------
# Build
# ------------------------------------------------------------
p_png <- add_panel_tags(make_plot(FONT_FAMILY_PNG), FONT_FAMILY_PNG)
p_pdf <- add_panel_tags(make_plot(FONT_FAMILY_PDF), FONT_FAMILY_PDF)

# ------------------------------------------------------------
# Save
# ------------------------------------------------------------
ggsave(
  filename = OUT_PNG,
  plot = p_png,
  width = 13.4,
  height = 10.8,
  units = "in",
  dpi = 320,
  bg = "white"
)

ggsave(
  filename = OUT_PDF,
  plot = p_pdf,
  width = 13.4,
  height = 10.8,
  units = "in",
  device = grDevices::pdf,
  bg = "white"
)

message(
  "Saved:\n",
  "- ", OUT_PNG, "\n",
  "- ", OUT_PDF
)

write_csv(comp_wide, "03_outputs_figures_tables/fig9_fig10/Fig10_all_80_location_scale_combinations.csv")
