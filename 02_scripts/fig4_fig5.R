# ============================================================
# Figs 2-3 adjusted: original layout + aligned x ticks
# Fixes panel b alignment by standardizing y-axis label width
# ============================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(stringr)
  library(grid)
  library(patchwork)
  library(scales)
  library(tibble)
  library(ragg)
})

OUT_DIR <- '03_outputs_figures_tables/fig4_fig5'
TARGET_WINDOW_SECONDS <- 30L
SCENARIOS_TO_PLOT <- c("week", "study")
FONT_FAMILY_PNG <- "Arial"
OUTPUT_SUFFIX <- "alignedTicks_v1"

BASE_SIZE        <- 20
TAG_TXT          <- 20
AXIS_X_TXT       <- 18
AXIS_Y_TXT       <- 18
AXIS_TEXT_X_TXT  <- 16
AXIS_TEXT_Y_TXT  <- 18
LEG_TITLE        <- 18
LEG_TEXT         <- 18

TARGET_WINDOW_SUFFIX <- dplyr::case_when(
  TARGET_WINDOW_SECONDS == 30L  ~ "30sec",
  TARGET_WINDOW_SECONDS == 60L  ~ "1min",
  TARGET_WINDOW_SECONDS == 300L ~ "5min",
  TARGET_WINDOW_SECONDS == 900L ~ "15min",
  TRUE ~ paste0(TARGET_WINDOW_SECONDS, "sec")
)

stratum_lut <- tibble::tribble(
  ~Area,            ~STRATUM_CODE, ~Label, ~Location,
  "Destin",         "D-DB-LB",         1, "Brooks Bridge Marina",
  "Destin",         "D-DB-VB",         2, "East Bay",
  "Destin",         "D-EGV",           3, "Gulf Pass",
  "Destin",         "D-EPB",           4, "Captain Leonard Destin Park",
  "Destin",         "D-EPCHBM",        5, "Harbor Bridge Marina",
  "Destin",         "D-EPCLB",         6, "East Pass Channel",
  "Destin",         "D-EPI",           7, "East Pass Inlet",
  "St. Petersburg", "SP-BCM",          8, "Boca Ciega Bay",
  "St. Petersburg", "SP-BPCD",         9, "Egan Park",
  "St. Petersburg", "SP-BPCE",        10, "Sunset Park",
  "St. Petersburg", "SP-JPC",         11, "John's Pass Channel",
  "St. Petersburg", "SP-JPCA",        12, "John's Pass Bridge",
  "St. Petersburg", "SP-JPCB",        13, "John's Pass Village and Boardwalk",
  "St. Petersburg", "SP-JPCC",        14, "Jungle Prada & de Navarez Park",
  "St. Petersburg", "SP-NGV",         15, "North Gulf",
  "Sarasota",       "SR-RB",          16, "Roberts Bay Bridge",
  "Sarasota",       "SR-BSPCB",       17, "South Lido Key",
  "Sarasota",       "SR-NPBS",        18, "New Pass Bay South",
  "Sarasota",       "SR-NPCB",        19, "New Pass Bridge",
  "Sarasota",       "SR-SGV",         20, "South Gulf"
) %>%
  mutate(row_lab = sprintf("%d - %s", Label, Location))

row_levels <- stratum_lut %>%
  arrange(Label) %>%
  pull(row_lab)

COL_SCENE <- c(
  "Not retained" = "#bdbdbd",
  "Retained, zero detections" = "#8c8c8c",
  "Retained, with detections" = "#cc7722"
)

COL_LAYER <- c(
  "AIS MMSI/retained scene" = "#2f6fb0",
  "GFW detections/retained scene" = "#cc7722"
)

COL_PAIR <- c(
  "AIS only" = "#2f6fb0",
  "GFW only" = "#cc7722",
  "Both" = "#7a68a6",
  "Neither" = "#bdbdbd"
)

norm_chr <- function(x) {
  x %>%
    as.character() %>%
    stringr::str_trim() %>%
    na_if("")
}

mean_ci_df <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  
  if (n == 0) {
    return(tibble(n = 0L, mean = NA_real_, sd = NA_real_,
                  se = NA_real_, lower = NA_real_, upper = NA_real_))
  }
  
  m <- mean(x)
  sdv <- if (n > 1) stats::sd(x) else 0
  se <- if (n > 1) sdv / sqrt(n) else 0
  
  tibble(
    n = n,
    mean = m,
    sd = sdv,
    se = se,
    lower = max(0, m - 1.96 * se),
    upper = m + 1.96 * se
  )
}

common_theme <- function(font_family = "Arial") {
  theme_minimal(base_size = BASE_SIZE) +
    theme(
      text = element_text(family = font_family),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size = AXIS_Y_TXT, lineheight = 0.95),
      axis.text.x = element_text(size = AXIS_TEXT_X_TXT),
      axis.text.y = element_text(size = AXIS_TEXT_Y_TXT),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(size = LEG_TITLE),
      legend.text = element_text(size = LEG_TEXT),
      legend.box = "horizontal",
      plot.margin = margin(5, 8, 5, 2)
    )
}

aligned_x_scale <- function() {
  scale_x_discrete(
    limits = row_levels,
    drop = FALSE,
    expand = expansion(add = c(0.5, 0.5))
  )
}

x_ticks_only_theme <- function() {
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_line(color = "grey35", linewidth = 0.45),
    axis.ticks.length.x = unit(3, "pt")
  )
}

x_labels_theme <- function() {
  theme(
    axis.text.x = element_text(
      angle = 62,
      hjust = 1,
      vjust = 1,
      size = AXIS_TEXT_X_TXT,
      margin = margin(t = 1)
    ),
    axis.ticks.x = element_line(color = "grey35", linewidth = 0.45),
    axis.ticks.length.x = unit(3, "pt")
  )
}

make_tag_grob <- function(tag_text, font_family = "Arial") {
  patchwork::wrap_elements(
    full = grid::textGrob(
      label = tag_text,
      x = 1, y = 1,
      hjust = 1, vjust = 1,
      gp = grid::gpar(
        fontfamily = font_family,
        fontsize = TAG_TXT,
        fontface = "bold"
      )
    )
  )
}

make_figure_one_scenario <- function(scenario_name, font_family = "Arial") {
  scen_file_label <- dplyr::case_when(
    scenario_name == "week"  ~ "week_centered",
    scenario_name == "study" ~ "whole_study",
    TRUE ~ scenario_name
  )
  
  a_df <- panel_a_counts %>% filter(scenario == scenario_name)
  b_df <- panel_b_df %>% filter(scenario == scenario_name)
  c_df <- panel_c_counts %>% filter(scenario == scenario_name)
  
  pair_breaks_this <- if (
    c_df %>%
    filter(pair_class_std == "Both") %>%
    summarise(total = sum(n, na.rm = TRUE)) %>%
    pull(total) > 0
  ) {
    pair_levels_legend
  } else {
    setdiff(pair_levels_legend, "Both")
  }
  
  p_a <- ggplot(a_df, aes(x = row_lab, y = n, fill = scene_class)) +
    geom_col(position = "fill", width = 0.9, color = NA, linewidth = 0) +
    aligned_x_scale() +
    scale_fill_manual(
      values = COL_SCENE,
      breaks = scene_levels_legend,
      guide = guide_legend(nrow = 1, byrow = TRUE),
      drop = FALSE
    ) +
    scale_y_continuous(
      labels = percent_format(accuracy = 1),
      breaks = c(0, 0.25, 0.50, 0.75, 1.00),
      expand = expansion(mult = c(0, 0.01))
    ) +
    labs(y = "Sentinel-2 scene\nopportunities (%)", fill = NULL) +
    common_theme(font_family) +
    x_ticks_only_theme()
  
  p_b <- ggplot(b_df, aes(x = row_lab, y = mean, color = layer)) +
    geom_hline(yintercept = 0, color = "grey80", linewidth = 0.4) +
    geom_errorbar(
      aes(ymin = lower, ymax = upper),
      width = 0.12,
      linewidth = 0.85,
      position = position_dodge(width = 0.35)
    ) +
    geom_point(size = 3.5, position = position_dodge(width = 0.35)) +
    aligned_x_scale() +
    scale_color_manual(
      values = COL_LAYER,
      guide = guide_legend(nrow = 1, byrow = TRUE),
      drop = FALSE
    ) +
    scale_y_continuous(
      labels = scales::number_format(accuracy = 0.01),
      expand = expansion(mult = c(0.06, 0.10))
    ) +
    labs(y = "Mean detections\nper retained scene", color = NULL) +
    common_theme(font_family) +
    x_ticks_only_theme()
  
  p_c <- ggplot(c_df, aes(x = row_lab, y = n, fill = pair_class_plot)) +
    geom_col(position = "fill", width = 0.9, color = NA, linewidth = 0) +
    aligned_x_scale() +
    scale_fill_manual(
      values = COL_PAIR,
      breaks = pair_breaks_this,
      guide = guide_legend(nrow = 1, byrow = TRUE),
      drop = FALSE
    ) +
    scale_y_continuous(
      labels = percent_format(accuracy = 1),
      breaks = c(0, 0.25, 0.50, 0.75, 1.00),
      expand = expansion(mult = c(0, 0.01))
    ) +
    labs(y = "Pair-class composition\n(%)", fill = NULL) +
    common_theme(font_family) +
    x_labels_theme()
  
  tag_a <- make_tag_grob("a)", font_family)
  tag_b <- make_tag_grob("b)", font_family)
  tag_c <- make_tag_grob("c)", font_family)
  
  row_a <- tag_a + p_a + plot_layout(widths = c(0.055, 0.945))
  row_b <- tag_b + p_b + plot_layout(widths = c(0.055, 0.945))
  row_c <- tag_c + p_c + plot_layout(widths = c(0.055, 0.945))
  
  final_plot <- row_a / row_b / row_c +
    plot_layout(heights = c(1, 1, 1.08))
  
  out_png <- file.path(
    OUT_DIR,
    paste0(
      "Fig_scenePairing_", scen_file_label, "_primary",
      TARGET_WINDOW_SUFFIX, "_ALT_v2_", OUTPUT_SUFFIX, ".png"
    )
  )
  
  out_pdf <- file.path(
    OUT_DIR,
    paste0(
      "Fig_scenePairing_", scen_file_label, "_primary",
      TARGET_WINDOW_SUFFIX, "_ALT_v2_", OUTPUT_SUFFIX, ".pdf"
    )
  )
  
  ggsave(
    filename = out_png,
    plot = final_plot,
    width = 13.8,
    height = 16.6,
    units = "in",
    dpi = 320,
    bg = "white",
    device = ragg::agg_png
  )
  
  ggsave(sub(".png$", ".tif", out_png), final_plot, width=13.8, height=16.6, units="in", dpi=320, bg="white", device=ragg::agg_tiff, compression="lzw")
  message("Saved PNG: ", out_png)
}

d <- read.csv('01_input_data/optical/optical_pairing_reconciled.csv')
set.seed(20261007)
for (sc in SCENARIOS_TO_PLOT) {
 z <- d[d$scenario==sc,]; z$local10 <- as.logical(z$local10)
 s <- z %>% group_by(buffer_label) %>% summarise(`Not retained`=mean(!local10)*100,`Retained, zero detections`=mean(local10 & n_detections==0)*100,`Retained, with detections`=mean(local10 & n_detections>0)*100) %>% pivot_longer(-buffer_label,names_to='scene_class',values_to='n')
 r <- z[z$local10,]
 c <- r %>% group_by(buffer_label) %>% summarise(Neither=mean(n_detections==0 & ais_30==0)*100,`GFW only`=mean(n_detections>0 & ais_30==0)*100,`AIS only`=mean(n_detections==0 & ais_30>0)*100,Both=mean(n_detections>0 & ais_30>0)*100) %>% pivot_longer(-buffer_label,names_to='pair_class_std',values_to='n')
 m <- bind_rows(lapply(split(r,r$buffer_label),function(v){
 v$acq <- sub('_[^_]+$','',v$scene_id)
 g <- v %>% group_by(acq) %>% summarise(n=n(),GFW=sum(n_detections),AIS=sum(ais_30))
 ix <- replicate(5000,sample.int(nrow(g),nrow(g),replace=TRUE));den <- colSums(matrix(g$n[ix],nrow=nrow(g)))
 bind_rows(lapply(c('GFW','AIS'),function(src){bb <- colSums(matrix(g[[src]][ix],nrow=nrow(g)))/den;data.frame(buffer_label=v$buffer_label[1],layer=ifelse(src=='GFW','GFW detections/retained scene','AIS MMSI/retained scene'),mean=sum(g[[src]])/nrow(v),lower=quantile(bb,.025),upper=quantile(bb,.975))}))
 }))
 add_labels <- function(x) x %>% left_join(stratum_lut,by=c('buffer_label'='Label')) %>% mutate(row_lab=factor(row_lab,levels=row_levels),scenario=sc)
 panel_a_counts <- add_labels(s) %>% mutate(scene_class=factor(scene_class,levels=c('Retained, with detections','Retained, zero detections','Not retained')))
 panel_b_df <- add_labels(m) %>% mutate(layer=factor(layer,levels=names(COL_LAYER)))
 panel_c_counts <- add_labels(c) %>% mutate(pair_class_plot=factor(pair_class_std,levels=names(COL_PAIR)))
 pair_levels_legend <- names(COL_PAIR)
 scene_levels_legend <- names(COL_SCENE)
 write.csv(panel_a_counts,file.path(OUT_DIR,paste0(sc,'_panel_a.csv')),row.names=FALSE)
 write.csv(panel_b_df,file.path(OUT_DIR,paste0(sc,'_panel_b.csv')),row.names=FALSE)
 write.csv(panel_c_counts,file.path(OUT_DIR,paste0(sc,'_panel_c.csv')),row.names=FALSE)
  make_figure_one_scenario(sc, font_family = FONT_FAMILY_PNG)
}
