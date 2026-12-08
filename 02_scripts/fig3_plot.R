# ============================================================
# FIGURE 2 (harmonized publication-style version)
# UPDATED:
# - corrected location names
# - St. Petersburg fixed in the middle
# - panel b points hollow and black
# - smaller location-label text (like before)
# - wider output to avoid clipping
# - location labels now include fixed manuscript number: "1 – Location name"
#
# Output:
#   Figure_2_AIS_representativeness_panels_ab_plainLabels_v2_largerLegend.png
#   Figure_2_AIS_representativeness_panels_ab_plainLabels_v2_largerLegend.pdf
# ============================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(ggplot2)
  library(stringr)
  library(patchwork)
  library(grid)
})

# ------------------------------------------------------------
# Paths
# ------------------------------------------------------------
BOOT_DIR <- "03_outputs_figures_tables/fig3"
in_boot_csv <- file.path(BOOT_DIR, "AIS_representation_summary_bootstrap.csv")
in_loc_csv <- file.path(BOOT_DIR, "AIS_representation_location_level_summary.csv")
out_png <- "03_outputs_figures_tables/fig3/Fig3_cluster.png"
out_pdf <- "03_outputs_figures_tables/fig3/Fig3_cluster.pdf"
# # Shared settings
# ------------------------------------------------------------
FONT_FAMILY <- "Arial"   # if Arial causes issues on your system, try "Helvetica"

# Panel a order: top to bottom = Destin, St. Petersburg, Sarasota
AREA_LEVELS_A <- c("Sarasota", "St. Petersburg", "Destin")

# Panel b facet order: left to right = Destin, St. Petersburg, Sarasota
AREA_LEVELS_B <- c("Destin", "St. Petersburg", "Sarasota")

metric_cols <- c(
  "AIS pings"   = "#2C7FB8",
  "Unique MMSI" = "#1B9E77"
)

# ------------------------------------------------------------
# Text sizes
# keep most text at 16, but location labels smaller as requested
# ------------------------------------------------------------
BASE_SIZE        <- 16
STRIP_TEXT_SIZE  <- 16
LOCATION_TEXT    <- 15
AXIS_TITLE_SIZE  <- 16
LEGEND_TEXT_SIZE <- 16
TAG_SIZE         <- 20
AXIS_TEXT_X_SIZE <- 16

# ------------------------------------------------------------
# Helpers
# ------------------------------------------------------------
clean_area <- function(x) {
  x <- str_squish(as.character(x))
  dplyr::case_when(
    x %in% c("Petersburg", "St Petersburg", "St. Petersburg") ~ "St. Petersburg",
    x %in% c("Destin") ~ "Destin",
    x %in% c("Sarasota") ~ "Sarasota",
    TRUE ~ x
  )
}

# ------------------------------------------------------------
# Corrected location names LUT
# Added fixed manuscript Order 1–20
# ------------------------------------------------------------
loc_lut <- tibble::tribble(
  ~Order, ~Area,            ~STRATUM_CODE, ~Location_corrected,
  1,  "Destin",         "D-DB-LB",     "Brooks Bridge Marina",
  2,  "Destin",         "D-DB-VB",     "East Bay",
  3,  "Destin",         "D-EGV",       "Gulf Pass",
  4,  "Destin",         "D-EPB",       "Captain Leonard Destin Park",
  5,  "Destin",         "D-EPCHBM",    "Harbor Bridge Marina",
  6,  "Destin",         "D-EPCLB",     "East Pass Channel",
  7,  "Destin",         "D-EPI",       "East Pass Inlet",
  8,  "St. Petersburg", "SP-BCM",      "Boca Ciega Bay",
  9,  "St. Petersburg", "SP-BPCD",     "Egan Park",
  10, "St. Petersburg", "SP-BPCE",     "Sunset Park",
  11, "St. Petersburg", "SP-JPC",      "John's Pass Channel",
  12, "St. Petersburg", "SP-JPCA",     "John's Pass Bridge",
  13, "St. Petersburg", "SP-JPCB",     "John's Pass Village and Boardwalk",
  14, "St. Petersburg", "SP-JPCC",     "Jungle Prada & de Navarez Park",
  15, "St. Petersburg", "SP-NGV",      "North Gulf",
  16, "Sarasota",       "SR-RB",       "Roberts Bay Bridge",
  17, "Sarasota",       "SR-BSPCB",    "South Lido Key",
  18, "Sarasota",       "SR-NPBS",     "New Pass Bay South",
  19, "Sarasota",       "SR-NPCB",     "New Pass Bridge",
  20, "Sarasota",       "SR-SGV",      "South Gulf"
) %>%
  mutate(
    Location_numbered = paste0(Order, " – ", Location_corrected)
  )

# ------------------------------------------------------------
# Panel a: area-level bootstrap figure
# ------------------------------------------------------------
df_a <- read_csv(in_boot_csv, show_col_types = FALSE) %>%
  mutate(Area = clean_area(Area)) %>%
  filter(metric %in% c("R_pings", "R_unique")) %>%
  mutate(
    Metric = recode(
      metric,
      "R_pings"  = "AIS pings",
      "R_unique" = "Unique MMSI"
    ),
    Area = factor(as.character(Area), levels = AREA_LEVELS_A),
    y = as.numeric(Area) + if_else(Metric == "AIS pings", -0.12, 0.12)
  )

xmax_a <- max(df_a$hi_95_per100, na.rm = TRUE)
xmax_a <- max(6, ceiling(xmax_a * 10) / 10)

raw_points <- read_csv(in_loc_csv, show_col_types=FALSE) %>%
  tidyr::pivot_longer(cols=c(R_pings,R_unique), names_to="metric", values_to="per100") %>%
  mutate(Metric=if_else(metric=="R_pings","AIS pings","Unique MMSI"),
         Area=factor(as.character(Area),levels=AREA_LEVELS_A),
         y=as.numeric(Area)+if_else(Metric=="AIS pings",-0.12,0.12))
xmax_a <- max(xmax_a,raw_points$per100,na.rm=TRUE)
p_a <- ggplot(df_a, aes(x = per100, y = y, colour = Metric)) +
  geom_point(data=raw_points,position=position_jitter(width=0,height=.035,seed=13),size=1.8,alpha=.35,show.legend=FALSE) +
  geom_errorbarh(
    aes(xmin = lo_95_per100, xmax = hi_95_per100),
    height = 0.08,
    linewidth = 0.75
  ) +
  geom_point(size = 3.2) +
  scale_colour_manual(
    values = metric_cols,
    guide = guide_legend(
      order = 1,
      override.aes = list(size = 4)
    )
  ) +
  scale_y_continuous(
    breaks = 1:3,
    labels = AREA_LEVELS_A,
    expand = expansion(mult = c(0.08, 0.08))
  ) +
  scale_x_continuous(
    breaks = pretty(c(0, xmax_a), n = 4)
  ) +
  coord_cartesian(xlim = c(0, xmax_a)) +
  labs(
    tag = "a)",
    x = "AIS detections per 100 ISS vessel observations",
    y = NULL,
    colour = NULL
  ) +
  theme_classic(base_size = BASE_SIZE, base_family = FONT_FAMILY) +
  theme(
    text = element_text(family = FONT_FAMILY, size = 16),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
    plot.background = element_blank(),
    axis.text.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 16),
    axis.title.x = element_text(size = 16),
    legend.text = element_text(size = 16),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.margin = margin(0, 0, 0, 0),
    plot.tag = element_text(face = "bold", size = 20),
    plot.tag.position = c(0.01, 0.99),
    plot.margin = margin(6, 6, 3, 6)
  )

# ------------------------------------------------------------
# Panel b: location-level Unique MMSI diagnostic
# corrected names, numbered labels, hollow black points, facet order fixed
# ------------------------------------------------------------
loc_raw <- read_csv(in_loc_csv, show_col_types = FALSE) %>%
  mutate(
    Area = clean_area(Area),
    Location = str_squish(as.character(Location))
  ) %>%
  left_join(loc_lut, by = c("Area", "STRATUM_CODE")) %>%
  mutate(
    Location_plot = if_else(!is.na(Location_numbered), Location_numbered, Location),
    Area = factor(as.character(Area), levels = AREA_LEVELS_B)
  ) %>%
  filter(!is.na(Area), !is.na(Location_plot), Location_plot != "")

# Order locations within each area by descending unique-MMSI representation
loc_ord <- loc_raw %>%
  arrange(Area, desc(R_unique), Location_plot) %>%
  mutate(loc_area = paste(Area, Location_plot, sep = "___"))

# Reverse levels so highest values appear at the top within each facet
loc_levels <- rev(unique(loc_ord$loc_area))

df_b <- loc_ord %>%
  mutate(loc_area = factor(loc_area, levels = loc_levels))

label_fun <- function(x) {
  sapply(strsplit(as.character(x), "___", fixed = TRUE), `[`, 2)
}

xmax_b <- max(df_b$R_unique, na.rm = TRUE)
xmax_b <- max(5, ceiling((xmax_b + 0.2) * 10) / 10)

p_b <- ggplot(df_b, aes(x = R_unique, y = loc_area)) +
  geom_point(
    aes(size = ISS_obs),
    shape = 21,
    fill = "white",
    colour = "black",
    stroke = 0.5,
    alpha = 1
  ) +
  facet_wrap(~ Area, nrow = 1, scales = "free_y") +
  scale_size_continuous(
    range = c(2.8, 7.2),
    breaks = c(20, 100, 250, 400),
    limits = c(20, 440),
    guide = guide_legend(
      order = 1,
      override.aes = list(fill = "white", colour = "black")
    )
  ) +
  scale_y_discrete(labels = label_fun) +
  scale_x_continuous(
    breaks = pretty(c(0, xmax_b), n = 4)
  ) +
  coord_cartesian(xlim = c(0, xmax_b), clip = "off") +
  labs(
    tag = "b)",
    x = "Unique MMSI per 100 ISS vessel observations",
    y = NULL,
    size = "Total ISS vessels"
  ) +
  theme_classic(base_size = BASE_SIZE, base_family = FONT_FAMILY) +
  theme(
    text = element_text(family = FONT_FAMILY, size = 16),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
    plot.background = element_blank(),
    strip.background = element_rect(fill = "grey90", colour = "black", linewidth = 0.5),
    strip.text = element_text(face = "bold", size = 16),
    axis.text.y = element_text(size = LOCATION_TEXT),
    axis.text.x = element_text(size = 16),
    axis.title.x = element_text(size = 16),
    legend.text = element_text(size = 16),
    legend.title = element_text(size = 16),
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.margin = margin(0, 0, 0, 0),
    panel.spacing.x = unit(1.1, "lines"),
    plot.tag = element_text(face = "bold", size = 20),
    plot.tag.position = c(0.01, 0.99),
    plot.margin = margin(3, 18, 6, 18)
  )

# ------------------------------------------------------------
# Combine panels
# ------------------------------------------------------------
p_final <- p_a / p_b +
  plot_layout(heights = c(1.0, 2.3))

# ------------------------------------------------------------
# Save
# ------------------------------------------------------------
ggsave(out_png, p_final, width = 16.5, height = 9.4, dpi = 400, bg = "white")
ggsave(out_pdf, p_final, width = 16.5, height = 9.4, device = function(filename, width, height, ...) grDevices::quartz(file=filename, type="pdf", width=width, height=height, ...), bg = "white")

message("Saved:\n- ", out_png, "\n- ", out_pdf)
stopifnot(file.exists(out_png), file.exists(out_pdf), file.info(out_pdf)$size > 1000)
