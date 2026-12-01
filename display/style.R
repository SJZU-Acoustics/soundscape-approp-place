# =============================================================================
# style.R  --  Shared publication-plot style for Project 14 (soundscape
# appropriateness: the place-and-stimulus paper, pooled 30-site design).
# Follows knowledge/Academic_plot_style.md: A4 journal, single/double column,
# Helvetica 8-10 pt at print scale, left+bottom spines only, outward ticks,
# no grid, Okabe-Ito palette, PNG @ 600 dpi, opaque white background.
# In-plot text kept minimal (stats annotations + direct data labels only);
# descriptive text lives in captions. Panels split out (no facet-strip titles).
# All estimates are read from the vetted exploration outcome CSVs -- this file
# never refits models (tables.R refits only the documented sensitivity rerun).
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
  library(ggrepel)
  library(ggtext)
  library(ragg)
})

# ---- Paths -------------------------------------------------------------------
P14_ROOT  <- "."  # repository root (run from there)
EXPLORE   <- "."
FIG_DIR   <- file.path(P14_ROOT, "figures")
SIFIG_DIR <- file.path(P14_ROOT, "figures", "si")
OUT_DIR   <- file.path(P14_ROOT, "output")
CLEAN_CSV <- file.path(EXPLORE,
  "analysis_01_appropriateness_inventory/outcome/clean_data/clean_core_analysis.csv")
TYPOLOGY_CSV <- file.path(EXPLORE, "_shared/site_typology.csv")
odir <- function(analysis, f) file.path(EXPLORE, analysis, "outcome", f)
adir <- function(f) file.path(EXPLORE,
  "analysis_01_appropriateness_inventory/outcome/audit_tables", f)
for (d in c(FIG_DIR, SIFIG_DIR, OUT_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

# ---- Width constants (mm -> in) ----------------------------------------------
WIDTH_MM  <- c(single_column = 85, double_column = 178)
mm2in     <- function(mm) as.numeric(mm) / 25.4
fig_width <- function(mode = "single_column") mm2in(WIDTH_MM[[mode]])

BASE_FAMILY <- "Helvetica"

# ---- Palettes ------------------------------------------------------------------
okabe_ito <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7",
               "#F0E442", "#000000")

# Space classes (class4), consistent across all figures.
CLASS_LEVELS <- c("park", "civic", "heritage", "transport")
CLASS_LABELS <- c(park = "Park", civic = "Civic", heritage = "Heritage",
                  transport = "Transport")
CLASS_COLS   <- c(park = "#009E73", civic = "#0072B2", heritage = "#E69F00",
                  transport = "#D55E00")

# Survey arms (kept clear of the class colours).
ARM_LEVELS <- c("china", "europe")
ARM_LABELS <- c(china = "China", europe = "Europe")
ARM_COLS   <- c(china = "#CC79A7", europe = "#56B4E9")

# Perceived sound sources (same mapping as the sister projects).
SOURCE_LEVELS <- c("traffic_noise", "other_noise", "human_sounds", "natural_sounds")
SOURCE_LABELS <- c(traffic_noise = "Traffic noise", other_noise = "Other noise",
                   human_sounds = "Human sounds", natural_sounds = "Natural sounds")
SOURCE_COLS   <- c(traffic_noise = "#D55E00", other_noise = "#CC79A7",
                   human_sounds  = "#0072B2", natural_sounds = "#009E73")

# Outcomes compared in the dissociation panels.
OUTCOME_LABELS <- c(soundscape_appropriateness = "Appropriateness",
                    overall_soundscape = "Overall evaluation",
                    isop = "Pleasantness")

# ---- Site label map (English) --------------------------------------------------
# China: pinyin scheme shared with projects 10/12. Europe: SSID display names.
SITE_EN <- c(
  "CN_001_中山广场"        = "Zhongshan Square",
  "CN_002_大东广场"        = "Dadong Square",
  "CN_003_奥林匹克"        = "Olympic Park",
  "CN_004_中山公园"        = "Zhongshan Park",
  "CN_005_劝工园"          = "Quan Park",
  "CN_006_邻里公园"        = "Linli Park",
  "CN_007_长白岛森林公园"  = "Changbaidao Park",
  "CN_009_劳动公园"        = "Laodong Park",
  "CN_010_罗士圈生态公园"  = "Luoshiquan Ecological Park",
  "CN_011_方塔园"          = "Fangta Park",
  "CN_012_南湖公园"        = "Nanhu Park",
  "CN_013_北陵公园"        = "Beiling Park",
  "EU_021_CamdenTown"        = "Camden Town",
  "EU_022_CarloV"            = "Carlo V",
  "EU_023_EustonTap"         = "Euston Tap",
  "EU_024_MarchmontGarden"   = "Marchmont Garden",
  "EU_025_PancrasLock"       = "Pancras Lock",
  "EU_026_RegentsParkFields" = "Regents Park Fields",
  "EU_027_RegentsParkJapan"  = "Regents Park Japan",
  "EU_028_RussellSq"         = "Russell Square",
  "EU_029_StPaulsCross"      = "St Pauls Cross",
  "EU_030_StPaulsRow"        = "St Pauls Row",
  "EU_031_TateModern"        = "Tate Modern",
  "EU_032_TorringtonSq"      = "Torrington Square",
  "EU_033_CampoPrincipe"     = "Campo Principe",
  "EU_034_MiradorSanNicolas" = "Mirador San Nicolas",
  "EU_035_PlazaBibRambla"    = "Plaza Bib-Rambla",
  "EU_036_MonumentoGaribaldi"= "Monumento Garibaldi",
  "EU_037_SanMarco"          = "San Marco",
  "EU_038_Noorderplantsoen"  = "Noorderplantsoen")

SITE_CITY <- c(
  "CN_001_中山广场" = "Shenyang", "CN_002_大东广场" = "Shenyang",
  "CN_003_奥林匹克" = "Shenyang", "CN_004_中山公园" = "Shenyang",
  "CN_005_劝工园" = "Shenyang",   "CN_006_邻里公园" = "Shenyang",
  "CN_007_长白岛森林公园" = "Shenyang", "CN_009_劳动公园" = "Shenyang",
  "CN_010_罗士圈生态公园" = "Shenyang", "CN_011_方塔园" = "Changshu",
  "CN_012_南湖公园" = "Shenyang", "CN_013_北陵公园" = "Shenyang",
  "EU_021_CamdenTown" = "London", "EU_022_CarloV" = "Granada",
  "EU_023_EustonTap" = "London",  "EU_024_MarchmontGarden" = "London",
  "EU_025_PancrasLock" = "London","EU_026_RegentsParkFields" = "London",
  "EU_027_RegentsParkJapan" = "London", "EU_028_RussellSq" = "London",
  "EU_029_StPaulsCross" = "London", "EU_030_StPaulsRow" = "London",
  "EU_031_TateModern" = "London", "EU_032_TorringtonSq" = "London",
  "EU_033_CampoPrincipe" = "Granada", "EU_034_MiradorSanNicolas" = "Granada",
  "EU_035_PlazaBibRambla" = "Granada", "EU_036_MonumentoGaribaldi" = "Venice",
  "EU_037_SanMarco" = "Venice", "EU_038_Noorderplantsoen" = "Groningen")

# space_class (6 levels) -> class4 used in all class analyses.
CLASS4_FROM_SPACE <- c(park = "park", civic_square = "civic",
                       civic_cultural = "civic", heritage_civic = "heritage",
                       transport_street = "transport",
                       transport_waterside = "transport")

# ---- Reusable theme -------------------------------------------------------------
theme_pub <- function(base_size = 9, axis_title_size = 10) {
  theme_classic(base_size = base_size, base_family = BASE_FAMILY) %+replace%
    theme(
      axis.line         = element_line(colour = "black", linewidth = 0.4),
      axis.ticks        = element_line(colour = "black", linewidth = 0.4),
      axis.ticks.length = unit(0.09, "cm"),
      axis.title        = element_text(size = axis_title_size, colour = "black"),
      axis.title.x      = element_text(margin = margin(t = 2.5)),
      axis.title.y      = element_text(margin = margin(r = 2.5), angle = 90),
      axis.text         = element_text(size = base_size, colour = "black"),
      legend.text       = element_text(size = base_size),
      legend.title      = element_text(size = base_size, colour = "black"),
      legend.key        = element_blank(),
      legend.key.size   = unit(0.32, "cm"),
      legend.background = element_blank(),
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.spacing = unit(2, "pt"),
      panel.grid        = element_blank(),
      plot.title        = element_blank(),
      plot.background   = element_rect(fill = "white", colour = NA),
      panel.background  = element_rect(fill = "white", colour = NA),
      plot.tag          = element_text(size = axis_title_size + 1, face = "bold",
                                       family = BASE_FAMILY, hjust = 0),
      strip.background  = element_blank(),
      strip.text        = element_text(size = base_size, colour = "black")
    )
}

add_tags <- function(p, size = 11) {
  p + plot_annotation(tag_levels = "a") &
    theme(plot.tag = element_text(size = size, face = "bold",
                                  family = BASE_FAMILY, hjust = 0))
}

# ---- Minus sign on numeric axes ---------------------------------------------------
# Tick labels keep ggplot's default number format but print negatives with the
# minus sign (U+2212). Defining the two constructors here covers every continuous
# position scale, explicit or default; a scale that passes its own `labels` keeps it.
minus_labels <- function(x) {
  out <- format(x, trim = TRUE, justify = "left")
  out[is.na(x)] <- NA
  gsub("-", "−", out, fixed = TRUE)
}
# Values outside explicit axis limits are dropped by ggplot without a warning
# (an interval vanishes while its point stays), so the build stops instead.
oob_stop <- function(x, range = c(0, 1)) {
  bad <- is.finite(x) & (x < range[1] - 1e-9 | x > range[2] + 1e-9)
  if (any(bad))
    stop(sprintf("axis limits [%s, %s] exclude plotted values: %s",
                 range[1], range[2],
                 paste(signif(unique(x[bad]), 3), collapse = ", ")), call. = FALSE)
  x
}
scale_x_continuous <- function(..., labels = minus_labels, oob = oob_stop)
  ggplot2::scale_x_continuous(..., labels = labels, oob = oob)
scale_y_continuous <- function(..., labels = minus_labels, oob = oob_stop)
  ggplot2::scale_y_continuous(..., labels = labels, oob = oob)

# ---- Saver ----------------------------------------------------------------------
save_fig <- function(plot, file, width_mode = "double_column",
                     height_in = NULL, aspect = 0.62, dir = FIG_DIR) {
  w <- fig_width(width_mode)
  h <- if (is.null(height_in)) w * aspect else height_in
  path <- file.path(dir, file)
  ggsave(path, plot, width = w, height = h, units = "in", dpi = 600,
         device = ragg::agg_png, bg = "white")
  message(sprintf("  wrote %-32s (%.2f x %.2f in)", file, w, h))
  invisible(path)
}

# ---- Forest-panel group headers ---------------------------------------------------
# Group labels in forest panels are bold pseudo-rows on the y axis, not a left
# strip column (facet_grid switch = "y" spent 20-30 mm of panel width on
# horizontal strip text and pushed centred x-axis titles off the canvas).
# `items` arrives in display order (top -> bottom) with a character `label`
# (may contain <br> for wrapped lines) and a `block` factor whose levels are
# also in display order. Pair with scale_y_discrete(drop = FALSE) and
# theme_forest_y(); blank rows of spaces keep the between-block gaps.
forest_headers <- function(items, block_col = "block", label_col = "label") {
  blocks <- levels(items[[block_col]])
  display <- character(0)
  for (i in seq_along(blocks)) {
    hdr <- paste0("**", gsub("\n", "**<br>**", blocks[i], fixed = TRUE), "**")
    display <- c(display, hdr,
                 as.character(items[[label_col]][items[[block_col]] == blocks[i]]))
    if (i < length(blocks)) display <- c(display, strrep(" ", i))
  }
  items[[label_col]] <- factor(items[[label_col]], levels = rev(display))
  items
}

theme_forest_y <- function(size = 9) {
  theme(axis.text.y  = ggtext::element_markdown(size = size, colour = "black",
                                                family = BASE_FAMILY,
                                                lineheight = 1.05),
        axis.ticks.y = element_blank())
}

# ---- Small helpers ----------------------------------------------------------------
fmt_p <- function(p) ifelse(p < 0.001, "italic(p) < 0.001",
                            paste0("italic(p) == ", formatC(p, digits = 3, format = "f")))
fmt_b <- function(b) sprintf("%+.2f", b)
ci_lo <- function(est, se) est - 1.96 * se
ci_hi <- function(est, se) est + 1.96 * se

label_sites <- function(df, key = "site_key") {
  df$site_en   <- unname(SITE_EN[df[[key]]])
  df$site_city <- unname(SITE_CITY[df[[key]]])
  df
}

message("style.R loaded; FIG_DIR = ", FIG_DIR)
