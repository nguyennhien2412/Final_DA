# Shared figure standard for every R figure (same rules as src/figstyle.py):
# final print size 89 mm (one column) or 183 mm (two columns), height <= 170 mm;
# Arial/Helvetica 5-7 pt (Liberation Sans is the metric-compatible fallback);
# vector PDF with embedded fonts + 600 dpi PNG; Okabe-Ito colours with fixed meanings;
# no titles or source lines inside figures (captions carry them); panel labels a, b, c;
# the values each figure plots are written to tables/<name>_values.csv.
suppressPackageStartupMessages({ library(ggplot2) })

FONT <- "Arial"
OI <- c(black = "#000000", orange = "#E69F00", sky = "#56B4E9", green = "#009E73",
        yellow = "#F0E442", blue = "#0072B2", vermillion = "#D55E00", purple = "#CC79A7")
F1_COL <- OI[["blue"]]; F2_COL <- OI[["vermillion"]]          # F1 code production, F2 context & communication
F_COL <- c(F1 = F1_COL, F2 = F2_COL)
LIKERT_FILL <- c("1" = OI[["orange"]], "2" = "#BBBBBB", "3" = "#A9D7F5", "4" = OI[["sky"]])
GREY_LIGHT <- "#D9D9D9"; GREY_MID <- "#999999"; GREY_DARK <- "#4D4D4D"
# diverging scale for signed values (residual correlations): Okabe-Ito orange (below 0) - white - sky blue (above 0);
# the same poles as the usefulness scale, and distinct from the F1 blue / F2 vermillion identity colours
DIV <- c(OI[["orange"]], "#F3D08A", "#FFFFFF", "#AEDAF3", OI[["sky"]])
TEXT <- "#000000"; TEXT2 <- "#555555"; GRID <- "#E5E5E5"
STEP_FILL <- "#E3F1FB"; STEP_LINE <- OI[["sky"]]                # role: estimation step (diagram)
DATA_FILL <- "#F2F2F2"; DATA_LINE <- GREY_MID                    # role: data (diagram)
SEQ <- c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B")  # one-hue sequential (Blues)
PT <- 1 / ggplot2::.pt                                           # ggplot text size for 1 pt

theme_pub <- function(base = 6.5) {
  theme_classic(base_size = base, base_family = FONT) +
    theme(axis.line = element_line(linewidth = 0.25, colour = TEXT2),
          axis.ticks = element_line(linewidth = 0.25, colour = TEXT2),
          axis.text = element_text(size = 6, colour = TEXT), axis.title = element_text(size = 6.5, colour = TEXT),
          legend.text = element_text(size = 6), legend.title = element_text(size = 6),
          legend.key.size = unit(3, "mm"), legend.background = element_blank(),
          strip.background = element_blank(), strip.text = element_text(size = 6.5, face = "bold"),
          plot.tag = element_text(size = 8, face = "bold"), plot.tag.position = c(0, 1),
          plot.margin = margin(2, 3, 2, 2, "mm"))
}
save_pub <- function(p, name, w_mm, h_mm, values = NULL, root = ROOT) {
  stopifnot(w_mm <= 183, h_mm <= 170)
  ggsave(file.path(root, "figures", paste0(name, ".pdf")), p, width = w_mm, height = h_mm, units = "mm", device = cairo_pdf, bg = "white")
  ggsave(file.path(root, "figures", paste0(name, ".png")), p, width = w_mm, height = h_mm, units = "mm", dpi = 600, type = "cairo", bg = "white")
  if (!is.null(values)) readr::write_csv(values, file.path(root, "tables", paste0(name, "_values.csv")))
}
