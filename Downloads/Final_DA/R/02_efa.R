# 02_efa.R: plain-script version of R/02_efa.Rmd (generated with knitr::purl; the .Rmd is the source).
# Run from the project root:  LANG=C.UTF-8 Rscript R/02_efa.R
# Produces the same tables, figures and data outputs as the .Rmd, without the HTML report.

## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE, fig.align = "left",
                      dev = "png", dpi = 150, dev.args = list(type = "cairo"))
suppressPackageStartupMessages({
  library(psych); library(GPArotation); library(ggplot2)
  library(dplyr); library(tidyr); library(readr); library(patchwork)
})
ROOT <- if (basename(getwd()) == "R") ".." else "."
FIG  <- file.path(ROOT, "figures"); TAB <- file.path(ROOT, "tables")
dir.create(TAB, showWarnings = FALSE)
# when run as a plain script (Rscript R/0x.R), print plots to a cairo device instead of the default PDF device
if (!isTRUE(getOption("knitr.in.progress")))
  options(device = function(...) grDevices::png(tempfile(fileext = ".png"), type = "cairo"))
options(mc.cores = 1)   # psych::fa.parallel runs in parallel by default; one core keeps the simulation reproducible
set.seed(2026)

source(file.path(ROOT, "R", "figstyle.R"))   # journal standard shared by all figures


## ----data---------------------------------------------------------------------
d <- read_csv(file.path(ROOT, "data/processed/ai_usefulness_analytic.csv"), show_col_types = FALSE) |>
  mutate(across(c(straightliner, efa_complete), as.logical))
ITEMS <- c("design", "implementation", "review", "debugging", "documentation", "architecture", "communication")
LAB <- c(design = "Design", implementation = "Implementation", review = "Review", debugging = "Debugging/refactoring",
         documentation = "Documentation", architecture = "Architecture exploration", communication = "Communication")
SHORT <- c(design = "Design", implementation = "Impl.", review = "Review", debugging = "Debug.",
           documentation = "Docs", architecture = "Arch.", communication = "Comm.")
E <- d |> filter(efa_complete) |> select(all_of(ITEMS)) |> as.data.frame()
N <- nrow(E)
cat("EFA sample:", N, "respondents x", ncol(E), "items\n")


## ----suitability--------------------------------------------------------------
pc <- polychoric(E)
R  <- pc$rho
kmo <- KMO(R)
bart <- cortest.bartlett(R, n = N)
suit <- tibble(check = c("Kaiser–Meyer–Olkin (overall MSA)", "Lowest item MSA", "Bartlett's test χ² (df)", "Bartlett p-value",
                         "Polychoric r: min – max"),
               value = c(sprintf("%.2f", kmo$MSA), sprintf("%.2f (%s)", min(kmo$MSAi), LAB[names(which.min(kmo$MSAi))]),
                         sprintf("%.0f (%d)", bart$chisq, bart$df), format.pval(bart$p.value, digits = 2),
                         sprintf("%.2f – %.2f", min(R[upper.tri(R)]), max(R[upper.tri(R)]))),
               rule = c("> 0.80 = meritorious", "> 0.50", "approximate with polychoric input", "< .05: correlations not all zero (approximate; near-certain with large n)", ""))
write_csv(suit, file.path(TAB, "t1_suitability.csv")); suit


## ----residual-logic-----------------------------------------------------------
# worked example for the diagram: one-factor implied correlations vs observed
f1 <- fa(R, nfactors = 1, n.obs = N, fm = "minres", rotate = "none")   # one factor: no rotation
l1 <- setNames(as.numeric(f1$loadings), ITEMS)
pairs <- tibble(a = c("implementation", "communication", "debugging"),
                b = c("debugging", "documentation", "communication")) |>
  mutate(observed = R[cbind(a, b)], implied = l1[a] * l1[b], residual = observed - implied,
         pair = paste(SHORT[a], "–", SHORT[b]))
pairs


## ----fig03-framework, fig.width=7.2, fig.height=5.1---------------------------
# ---- Figure 3: framework figure of the technique (183 mm, one reading direction, real data at both ends)
f2 <- fa(R, nfactors = 2, n.obs = N, fm = "minres", rotate = "oblimin")
L2 <- unclass(f2$loadings)
# align factor labels: F1 = factor on which Debugging loads most
if (abs(L2["debugging", 1]) < abs(L2["debugging", 2])) { L2 <- L2[, 2:1]; }
colnames(L2) <- c("F1", "F2"); PHI <- f2$Phi[1, 2]
ORD <- c("debugging", "implementation", "review", "architecture", "design", "documentation", "communication")

box <- function(x0, x1, y0, y1, fill, col, lty = "solid", lw = 0.35)
  annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, colour = col, linetype = lty, linewidth = lw)
# text size is kept within 5-8 pt
txt <- function(x, y, s, size = 2.3, face = "plain", col = TEXT, hjust = 0.5, vjust = 0.5, lh = 0.95)
  annotate("text", x = x, y = y, label = s, size = min(max(size, 5 * PT), 8 * PT), fontface = face, colour = col, family = FONT,
           hjust = hjust, vjust = vjust, lineheight = lh)
arr <- function(x0, y0, x1, y1, col = TEXT2, lty = "solid", lw = 0.4, head = TRUE) {
  if (head) annotate("segment", x = x0, y = y0, xend = x1, yend = y1, colour = col, linetype = lty, linewidth = lw,
                     arrow = arrow(length = unit(1.3, "mm"), type = "closed"))
  else annotate("path", x = c(x0, x1), y = c(y0, y1), colour = col, linetype = lty, linewidth = lw)
}

# (a) input excerpt: first 12 real respondents
inp <- E[1:12, ORD] |> mutate(row = row_number()) |> pivot_longer(-row, names_to = "item", values_to = "v") |>
  mutate(col = match(item, ORD), x = 6 + (col - 1) * 3.4, y = 109.5 - (row - 1) * 1.95)
# (a) polychoric mini heatmap
hm <- expand.grid(i = 1:7, j = 1:7) |> mutate(r = R[cbind(ORD[i], ORD[j])], x = 47 + (j - 1) * 3.4, y = 110 - (i - 1) * 3.4)
# (a) output loadings
out <- as.data.frame(L2[ORD, ]) |> mutate(item = ORD, row = row_number()) |> pivot_longer(c(F1, F2), names_to = "f", values_to = "l") |>
  mutate(x = ifelse(f == "F1", 171, 177.8), y = 112 - (row - 1) * 3.6)

hm_fill <- scales::col_numeric(SEQ, domain = c(0, 1))

p8 <- ggplot() + coord_fixed(xlim = c(0, 183), ylim = c(0, 129), expand = FALSE) + theme_void(base_family = FONT) +
  # panel labels
  txt(1, 126.8, "a", 3.4, "bold", hjust = 0) + txt(6, 126.8, "Overview: from responses to latent factors", 2.9, "bold", hjust = 0) +
  # input (data role)
  box(2, 32, 82, 119.5, DATA_FILL, DATA_LINE) +
  geom_tile(data = inp, aes(x, y, fill = factor(v)), width = 3.1, height = 1.75, colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = LIKERT_FILL, guide = "none") +
  txt(17, 84.6, "first 12 of 6,534 respondents", 1.9, col = TEXT2) +
  # legend for the ordinal ratings (input colours)
  box(2.5, 4.5, 78.9, 80.5, LIKERT_FILL[["1"]], NA, lw = 0) + txt(5.3, 79.7, "Not useful", 1.75, hjust = 0) +
  box(17.5, 19.5, 78.9, 80.5, LIKERT_FILL[["2"]], NA, lw = 0) + txt(20.3, 79.7, "No opinion", 1.75, hjust = 0) +
  box(2.5, 4.5, 76.2, 77.8, LIKERT_FILL[["3"]], NA, lw = 0) + txt(5.3, 77.0, "Useful", 1.75, hjust = 0) +
  box(17.5, 19.5, 76.2, 77.8, LIKERT_FILL[["4"]], NA, lw = 0) + txt(20.3, 77.0, "Very useful", 1.75, hjust = 0) +
  txt(17, 123, "Input: real ratings", 2.4, "bold") +
  annotate("text", x = 6 + (0:6) * 3.4, y = 111.3, label = SHORT[ORD], size = 1.78, angle = 90, hjust = 0, family = FONT, colour = TEXT2) +
  arr(32.5, 100, 42.5, 100) + txt(37.5, 102.5, "6,534 × 7", 1.9, col = TEXT2) +
  # step 1
  box(43, 74, 82, 119.5, STEP_FILL, STEP_LINE) + txt(58.5, 123, "1  Polychoric correlations", 2.4, "bold") +
  geom_point(data = hm, aes(x, y), shape = 15, size = 2.55, colour = hm_fill(hm$r)) +
  txt(58.5, 85.2, "r of latent continuous responses\n(assumed bivariate normal)", 1.75, col = TEXT2) +
  arr(74.5, 100, 84.5, 100) + txt(79.5, 102.5, "7 × 7", 1.9, col = TEXT2) +
  # step 2
  box(85, 114, 82, 119.5, STEP_FILL, STEP_LINE) + txt(99.5, 123, "2  Fit k = 1, 2, 3", 2.4, "bold") +
  txt(99.5, 100, "candidate models\n\nMINRES: minimise\nΣ (observed −\nreproduced r)²\n\noblimin (k ≥ 2):\nsimpler loadings,\nfactors may correlate", 1.85) +
  arr(114.5, 100, 123.5, 100) + txt(119, 102.5, "3 fits", 1.9, col = TEXT2) +
  # step 3
  box(124, 150, 82, 119.5, STEP_FILL, STEP_LINE) + txt(137, 123, "3  Compare, choose k", 2.4, "bold") +
  txt(137, 100, "parallel analysis\n(components; factors)\n\nMAP test\n\nresiduals (RMSR)\n\nloadings ≥ .40,\ninterpretability,\nparsimony", 1.85) +
  arr(150.5, 100, 157.5, 100) + txt(154, 102.5, "k = 2", 1.9, col = TEXT2) +
  # output
  box(158, 181.5, 82, 119.5, "white", TEXT, lw = 0.6) + txt(170, 123, "Output: loadings", 2.4, "bold") +
  geom_tile(data = out, aes(x, y), fill = ifelse(abs(out$l) >= .40, ifelse(out$f == "F1", "#CCE1F0", "#F7D5C2"), "white"),
            width = 6.6, height = 3.3, colour = GRID, linewidth = 0.15) +
  geom_text(data = out, aes(x, y, label = sprintf("%.2f", l)), size = 1.78, family = FONT, colour = TEXT) +
  annotate("text", x = 167.3, y = 112 - (0:6) * 3.6, label = SHORT[ORD], hjust = 1, size = 1.78, family = FONT, colour = TEXT2) +
  txt(171, 115.6, "F1", 1.9, "bold", col = F1_COL) + txt(177.8, 115.6, "F2", 1.9, "bold", col = F2_COL) +
  txt(170, 85.2, sprintf("pattern loadings\nΦ(F1, F2) = %.2f", PHI), 1.8) +
  # dashed zoom link from step 3 to panel b
  arr(137, 82, 137, 76.5, col = TEXT2, lty = "dashed", head = FALSE) + arr(137, 76.5, 88, 76.5, col = TEXT2, lty = "dashed", head = FALSE) +
  arr(88, 76.5, 88, 71.5, col = TEXT2, lty = "dashed") +
  # ---------- (b) zoom-in: competing measurement models
  txt(1, 70, "b", 3.4, "bold", hjust = 0) + txt(6, 70, "Zoom-in: the two models being compared", 2.9, "bold", hjust = 0)

# small path diagrams
items_y <- 61 - (0:6) * 7.2
path_model <- function(p, x_items, x_fac, title, two) {
  p <- p + txt(x_items - 6, 66.5, title, 2.3, "bold")
  for (k in seq_along(ORD)) {
    it <- ORD[k]; yy <- items_y[k]
    grp <- if (!two) "G" else if (k <= 3) "F1" else if (k >= 5) "F2" else "B"
    p <- p + box(x_items, x_items + 15, yy - 2.6, yy + 2.6, DATA_FILL, DATA_LINE) + txt(x_items + 7.5, yy, LAB[it] |> sub(" exploration", "", x = _) |> sub("/refactoring", "", x = _), 1.9) +
      arr(x_items + 19, yy, x_items + 15.4, yy, col = DATA_LINE, lw = 0.3) + txt(x_items + 20.3, yy, "e", 1.8, "italic", col = TEXT2)
    if (!two) p <- p + arr(x_fac + 4.2, 39.4, x_items - 0.4, yy, col = TEXT, lw = 0.3)
    else {
      if (grp %in% c("F1", "B")) p <- p + arr(x_fac + 4.2, 48, x_items - 0.4, yy, col = F1_COL, lw = 0.3)
      if (grp %in% c("F2", "B")) p <- p + arr(x_fac + 4.2, 26, x_items - 0.4, yy, col = F2_COL, lw = 0.3)
    }
  }
  if (!two) {
    p <- p + annotate("point", x = x_fac, y = 39.4, size = 10, shape = 21, fill = "white", colour = TEXT, stroke = 0.6) +
      txt(x_fac, 39.4, "G", 2.6, "bold", col = TEXT) + txt(x_fac, 32.2, "one general\nfactor", 1.8, col = TEXT2)
  } else {
    p <- p + annotate("point", x = x_fac, y = 48, size = 10, shape = 21, fill = "white", colour = F1_COL, stroke = 0.6) +
      annotate("point", x = x_fac, y = 26, size = 10, shape = 21, fill = "white", colour = F2_COL, stroke = 0.6) +
      txt(x_fac, 48, "F1", 2.5, "bold", col = F1_COL) + txt(x_fac, 26, "F2", 2.5, "bold", col = F2_COL) +
      annotate("curve", x = x_fac - 4.5, y = 46, xend = x_fac - 4.5, yend = 28, curvature = 0.45, colour = TEXT2, linewidth = 0.3,
               arrow = arrow(ends = "both", length = unit(1, "mm"), type = "closed")) +
      txt(x_fac - 10.5, 37, "Φ", 2.2, "italic", col = TEXT2)
  }
  p
}
p8 <- path_model(p8, 18, 7, "H1: one verdict", FALSE)
p8 <- path_model(p8, 63, 51, "H2: two correlated verdicts (simplified)", TRUE)
p8 <- p8 + txt(70.5, 9.2, "cross-loadings are estimated in H2\nbut only the main paths are drawn", 1.75, col = TEXT2)

# (c) worked example with real numbers
txc <- 98
wk <- pairs |> mutate(i = row_number(), y = 52 - (i - 1) * 14)
sx <- function(v) txc + 18 + v * 60          # scale r in [0,1] onto 60 mm
p8 <- p8 + annotate("segment", x = 97, xend = 97, y = 4, yend = 70.5, colour = GRID, linewidth = 0.3) +
  txt(txc + 2, 70, "c", 3.4, "bold", hjust = 0) + txt(txc + 7, 70, "Worked example: residuals of H1", 2.9, "bold", hjust = 0) +
  txt(txc + 2, 63.5, "Under H1 (one standardised factor) the reproduced r is λi × λj.\nResidual = observed − reproduced; patterned residuals show what H1 misses.", 1.95, col = TEXT2, hjust = 0) +
  annotate("segment", x = sx(0), xend = sx(1), y = 9.5, yend = 9.5, colour = GRID, linewidth = 0.3) +
  annotate("text", x = sx(seq(0, 1, 0.25)), y = 7, label = c("0", ".25", ".50", ".75", "1"), size = 1.8, family = FONT, colour = TEXT2) +
  txt(sx(0.5), 3.5, "correlation", 1.9, col = TEXT2)
for (k in seq_len(nrow(wk))) {
  w <- wk[k, ]
  p8 <- p8 + txt(txc + 16, w$y, w$pair, 2.1, "bold", hjust = 1) +
    annotate("segment", x = sx(w$implied), xend = sx(w$observed), y = w$y, yend = w$y,
             colour = ifelse(w$residual > 0, TEXT, GREY_MID), linewidth = 1.2) +
    annotate("point", x = sx(w$implied), y = w$y, shape = 21, size = 2.3, fill = "white", colour = TEXT2, stroke = 0.5) +
    annotate("point", x = sx(w$observed), y = w$y, shape = 21, size = 2.3, fill = TEXT, colour = "white", stroke = 0.5) +
    txt(sx(max(w$implied, w$observed)) + 2, w$y, sprintf("%+.2f", w$residual), 2, "bold",
        col = ifelse(w$residual > 0, TEXT, GREY_MID), hjust = 0) +
    txt(sx(0), w$y - 4, sprintf("%.2f × %.2f = %.2f reproduced  vs  %.2f observed",
        l1[w$a], l1[w$b], w$implied, w$observed), 1.75, col = TEXT2, hjust = 0)
}
p8 <- p8 + annotate("point", x = txc + 20, y = 15.5, shape = 21, size = 2, fill = "white", colour = TEXT2) +
  txt(txc + 22, 15.5, "reproduced by H1", 1.85, hjust = 0) +
  annotate("point", x = txc + 44, y = 15.5, shape = 21, size = 2, fill = TEXT, colour = "white") +
  txt(txc + 46, 15.5, "observed (polychoric)", 1.85, hjust = 0) +
  # legend for roles
  box(2, 6, 1.2, 3.6, DATA_FILL, DATA_LINE) + txt(7, 2.4, "data", 1.85, hjust = 0) +
  box(16, 20, 1.2, 3.6, STEP_FILL, STEP_LINE) + txt(21, 2.4, "estimation step", 1.85, hjust = 0) +
  box(41, 45, 1.2, 3.6, "white", TEXT, lw = 0.6) + txt(46, 2.4, "result", 1.85, hjust = 0) +
  arr(55, 2.4, 62, 2.4, lty = "dashed", lw = 0.5, head = FALSE) + txt(63, 2.4, "zoom-in", 1.85, hjust = 0) +
  txt(76, 2.4, "e = item-specific part", 1.85, hjust = 0, col = TEXT2)

save_pub(p8, "fig03_efa_framework", 183, 129,
         values = bind_rows(pairs |> mutate(part = "c: worked example"),
                            as_tibble(L2[ORD, ], rownames = "item") |> mutate(part = "a: output loadings")))
p8


## ----nfactors-----------------------------------------------------------------
pa_pc <- fa.parallel(R, n.obs = N, fa = "pc", n.iter = 50, plot = FALSE)
pa_fa <- fa.parallel(R, n.obs = N, fa = "fa", fm = "minres", n.iter = 50, plot = FALSE)
map   <- vss(R, n = 3, n.obs = N, fm = "minres", plot = FALSE)$map
fits  <- lapply(1:3, function(k) fa(R, nfactors = k, n.obs = N, fm = "minres", rotate = if (k == 1) "none" else "oblimin"))  # k = 1 is not rotated
n_salient_min <- sapply(fits, function(f) { L <- unclass(f$loadings); min(colSums(abs(L) >= .40)) })
crit <- tibble(k = 1:3,
               `PA components: observed` = pa_pc$pc.values[1:3], `PA components: random` = pa_pc$pc.sim[1:3],
               `PA factors: observed` = pa_fa$fa.values[1:3], `PA factors: random` = pa_fa$fa.sim[1:3],
               MAP = map, RMSR = sapply(fits, \(f) f$rms),
               `min. items ≥ .40 per factor` = n_salient_min,
               `RMSEA (suppl.)` = sapply(fits, \(f) f$RMSEA[1]), `TLI (suppl.)` = sapply(fits, \(f) f$TLI),
               `BIC (suppl.)` = sapply(fits, \(f) f$BIC))
write_csv(crit, file.path(TAB, "t2_number_of_factors.csv"))
crit |> mutate(across(where(is.double), \(x) round(x, 3)))
SUGG <- c(pc = pa_pc$ncomp, fa = pa_fa$nfact, map = which.min(map))
cat("Parallel analysis (components) suggests:", SUGG["pc"], "| (common factors) suggests:", SUGG["fa"],
    "| MAP minimum at k =", SUGG["map"], "\n")
cat(sprintf("RMSR falls from %.3f (k = 1) to %.3f (k = 2): %.0f%%\n", crit$RMSR[1], crit$RMSR[2], 100 * (crit$RMSR[2] / crit$RMSR[1] - 1)))
# the three-factor alternative, kept for transparency
L3 <- unclass(fits[[3]]$loadings); colnames(L3) <- paste0("k3_", colnames(L3))
write_csv(as_tibble(L3, rownames = "item") |> mutate(task = LAB[item], .after = item), file.path(TAB, "t2b_three_factor_loadings.csv"))
round(L3, 2); round(fits[[3]]$Phi, 2)


## ----fig06-nfactors, fig.width=7.2, fig.height=2.4----------------------------
# (a) parallel analysis; the common-factor panel is zoomed on the decision region (k = 2-4)
scree <- bind_rows(
  tibble(type = "Components", k = 1:7, Observed = pa_pc$pc.values, `Random data` = pa_pc$pc.sim),
  tibble(type = "Common factors", k = 1:7, Observed = pa_fa$fa.values, `Random data` = pa_fa$fa.sim)) |>
  pivot_longer(c(Observed, `Random data`), names_to = "series", values_to = "eig")
pa_panel <- function(tp, ylim, lab, tag, note = NULL) {
  dd <- filter(scree, type == tp)
  p <- ggplot(dd, aes(k, eig, linetype = series, shape = series)) +
    geom_hline(yintercept = 0, colour = GRID, linewidth = 0.3) +
    geom_line(linewidth = 0.4, colour = TEXT) + geom_point(size = 1.1, fill = "white", colour = TEXT, stroke = 0.4) +
    annotate("text", x = 7, y = ylim[2], label = lab, hjust = 1, vjust = 1, size = 6 * PT, family = FONT, fontface = "bold") +
    scale_linetype_manual(values = c(Observed = "solid", `Random data` = "dashed"), name = NULL) +
    scale_shape_manual(values = c(Observed = 21, `Random data` = 24), name = NULL) +
    scale_x_continuous(breaks = 1:7) + coord_cartesian(ylim = ylim, expand = FALSE, clip = "on") +
    labs(x = if (tp == "Components") "Component" else "Factor", y = "Eigenvalue", tag = tag, subtitle = tp) +
    theme_pub() + theme(plot.subtitle = element_text(size = 6.5, face = "bold", hjust = 0.5))
  if (!is.null(note)) p <- p + note
  p
}
k1_fa <- pa_fa$fa.values[1]
pa1 <- pa_panel("Components", c(-0.1, 4.4), sprintf("suggests k = %d", SUGG[["pc"]]), "a") +
  theme(legend.position = c(0.62, 0.55), legend.key.width = unit(5, "mm"))
pa2 <- pa_panel("Common factors", c(-0.12, 0.62), sprintf("suggests k = %d", SUGG[["fa"]]), NULL,
                annotate("text", x = 2.15, y = 0.47, label = sprintf("← k = 1: %.2f\n   (off-scale)", k1_fa), hjust = 0, vjust = 1, lineheight = 0.9, size = 5.5 * PT, family = FONT, colour = TEXT2)) +
  theme(legend.position = "none")
# (b) residual correlations of the 1- and 2-factor models, same colour scale
resid_df <- bind_rows(lapply(1:2, function(k) {
  rs <- unclass(fits[[k]]$residual)[ORD, ORD]
  expand.grid(i = 1:7, j = 1:7) |> filter(i > j) |>
    mutate(model = sprintf("%d factor%s · RMSR = %s", k, ifelse(k == 1, "", "s"), sub("^0", "", sprintf("%.3f", fits[[k]]$rms))),
           k = k, row = ORD[i], col = ORD[j], resid = rs[cbind(i, j)])
}))
LIM <- 0.13
pb <- ggplot(resid_df, aes(factor(col, levels = ORD), factor(row, levels = rev(ORD)))) +
  geom_tile(aes(fill = pmax(pmin(resid, LIM), -LIM)), colour = "white", linewidth = 0.4) +
  geom_text(aes(label = sub("^-\\.00$", ".00", sub("^(-?)0", "\\1", sprintf("%.2f", resid)))), size = 5 * PT, family = FONT, colour = TEXT) +
  facet_wrap(~ model, nrow = 1) +
  scale_fill_gradientn(colours = DIV, limits = c(-LIM, LIM), breaks = c(-.1, 0, .1), labels = c("−.10", "0", "+.10"),
                       name = "observed −\nreproduced r") +
  scale_x_discrete(labels = SHORT[ORD]) + scale_y_discrete(labels = SHORT[rev(ORD)]) +
  labs(x = NULL, y = NULL, tag = "b") + theme_pub() +
  theme(axis.line = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank(),
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), legend.key.height = unit(4, "mm"), legend.key.width = unit(2, "mm"))
p6 <- (pa1 + pa2) + pb + plot_layout(widths = c(0.5, 0.5, 1.1))
save_pub(p6, "fig06_number_of_factors", 183, 62,
         values = bind_rows(scree |> mutate(part = "a: parallel analysis"),
                            resid_df |> select(model, row, col, resid) |> mutate(part = "b: residuals")))
p6


## ----solution-----------------------------------------------------------------
fit2 <- fits[[2]]; L <- unclass(fit2$loadings)
if (abs(L["debugging", 1]) < abs(L["debugging", 2])) { L <- L[, 2:1]; fit2$Phi <- fit2$Phi[2:1, 2:1] }
colnames(L) <- c("F1", "F2")
sol <- tibble(item = ITEMS, task = LAB[ITEMS], F1 = L[, "F1"], F2 = L[, "F2"], h2 = fit2$communality[ITEMS],
              one_factor = as.numeric(fits[[1]]$loadings)) |>
  arrange(match(item, ORD))
write_csv(sol, file.path(TAB, "t3_loadings.csv"))
sol |> mutate(across(where(is.double), \(x) round(x, 2)))
cat(sprintf("Factor correlation Φ = %.2f | common variance of the latent response variables explained = %.0f%%\n",
            fit2$Phi[1, 2], 100 * sum(fit2$communality) / 7))


## ----figS3-loadings, fig.width=3.5, fig.height=2.4----------------------------
heat <- sol |> select(task, `One\nfactor` = one_factor, `F1 code` = F1, `F2 context` = F2) |>
  pivot_longer(-task, names_to = "model", values_to = "l") |>
  mutate(task = factor(task, levels = rev(LAB[ORD])), model = factor(model, levels = c("One\nfactor", "F1 code", "F2 context")),
         panel = ifelse(model == "One\nfactor", "One factor", "Two factors"))
tint <- function(col, v) grDevices::colorRampPalette(c("#FFFFFF", col))(101)[pmin(100, round(abs(v) * 100)) + 1]
heat <- heat |> mutate(fill = case_when(model == "F1 code" ~ tint(F1_COL, l), model == "F2 context" ~ tint(F2_COL, l),
                                         TRUE ~ tint(GREY_DARK, l)))
pS3 <- ggplot(heat, aes(model, task)) +
  geom_tile(aes(fill = I(fill)), colour = "white", linewidth = 0.6) +
  geom_tile(data = filter(heat, abs(l) >= .40), fill = NA, colour = TEXT, linewidth = 0.35, width = 0.92, height = 0.86) +
  geom_text(aes(label = sprintf("%.2f", l), colour = abs(l) > .6), size = 5.5 * PT, family = FONT) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = TEXT), guide = "none") +
  facet_grid(~ panel, scales = "free_x", space = "free_x") +
  labs(x = NULL, y = NULL) + theme_pub() +
  theme(axis.line = element_blank(), axis.ticks = element_blank())
save_pub(pS3, "figS3_loadings", 89, 62, values = sol)
pS3


## ----fig07-model, fig.width=7.2, fig.height=2.6-------------------------------
# ---- Figure 7: the retained model as a path diagram with real estimates (183 mm)
yy <- setNames(57 - (0:6) * 8.4, ORD)
fy <- c(F1 = 46, F2 = 16)
edges <- sol |> select(item, F1, F2) |> pivot_longer(c(F1, F2), names_to = "f", values_to = "l") |> filter(abs(l) >= .30)
p7 <- ggplot() + coord_fixed(xlim = c(0, 183), ylim = c(0, 64), expand = FALSE) + theme_void(base_family = FONT)
for (k in seq_len(nrow(edges))) {
  e <- edges[k, ]
  p7 <- p7 + annotate("segment", x = 50, y = fy[e$f], xend = 108.5, yend = yy[e$item], colour = F_COL[e$f],
                      linewidth = 0.2 + 1.6 * abs(e$l)^2, arrow = arrow(length = unit(1.2, "mm"), type = "closed")) +
    annotate("label", x = 50 + 0.55 * 58.5, y = fy[e$f] + 0.55 * (yy[e$item] - fy[e$f]), label = sprintf("%.2f", e$l),
             size = 6 * PT, family = FONT, label.size = 0, label.padding = unit(0.4, "mm"), fill = "white", colour = F_COL[e$f])
}
for (it in ORD) {
  s_ <- sol[sol$item == it, ]
  p7 <- p7 + annotate("rect", xmin = 109, xmax = 152, ymin = yy[it] - 3.2, ymax = yy[it] + 3.2, fill = DATA_FILL, colour = DATA_LINE, linewidth = 0.25) +
    annotate("text", x = 130.5, y = yy[it], label = LAB[it], size = 6.5 * PT, family = FONT, colour = TEXT) +
    annotate("text", x = 155, y = yy[it], label = sprintf("h² = %.2f", s_$h2), size = 6 * PT, family = FONT, colour = TEXT2, hjust = 0)
}
for (f in c("F1", "F2")) {
  p7 <- p7 + annotate("point", x = 42, y = fy[f], size = 15, shape = 21, fill = "white", colour = F_COL[f], stroke = 0.8) +
    annotate("text", x = 42, y = fy[f], label = f, size = 8 * PT, fontface = "bold", family = FONT, colour = F_COL[f])
}
p7 <- p7 +
  annotate("text", x = 30, y = fy["F1"], label = "Code\nproduction", hjust = 1, size = 6.5 * PT, family = FONT, colour = F1_COL, lineheight = 0.9) +
  annotate("text", x = 30, y = fy["F2"], label = "Context &\ncommunication", hjust = 1, size = 6.5 * PT, family = FONT, colour = F2_COL, lineheight = 0.9) +
  annotate("curve", x = 36.5, y = fy["F1"] - 5.5, xend = 36.5, yend = fy["F2"] + 5.5, curvature = 0.5, colour = TEXT2, linewidth = 0.3,
           arrow = arrow(ends = "both", length = unit(1.1, "mm"), type = "closed")) +
  annotate("text", x = 30, y = mean(fy), hjust = 1, label = sprintf("Φ = %.2f", fit2$Phi[1, 2]), size = 7 * PT, fontface = "bold", family = FONT, colour = TEXT)
save_pub(p7, "fig07_two_factor_model", 183, 64, values = edges)
p7


## ----validation---------------------------------------------------------------
fit_variant <- function(X, cormat = NULL) {
  Rx <- if (is.null(cormat)) polychoric(X)$rho else cormat
  f <- fa(Rx, nfactors = 2, n.obs = nrow(X), fm = "minres", rotate = "oblimin")
  f1x <- fa(Rx, nfactors = 1, n.obs = nrow(X), fm = "minres", rotate = "none")
  # retention criteria re-run on the variant (B5)
  ppc <- fa.parallel(Rx, n.obs = nrow(X), fa = "pc", n.iter = 50, plot = FALSE)$ncomp
  pfa <- fa.parallel(Rx, n.obs = nrow(X), fa = "fa", fm = "minres", n.iter = 50, plot = FALSE)$nfact
  mp  <- which.min(vss(Rx, n = 3, n.obs = nrow(X), fm = "minres", plot = FALSE)$map)
  Lx <- unclass(f$loadings)[ITEMS, ]
  # align columns to the main solution by congruence
  cg <- factor.congruence(L[ITEMS, ], Lx)
  if (abs(cg[1, 1]) + abs(cg[2, 2]) < abs(cg[1, 2]) + abs(cg[2, 1])) { Lx <- Lx[, 2:1]; f$Phi <- f$Phi[2:1, 2:1] }
  cg <- diag(factor.congruence(L[ITEMS, ], Lx, digits = 3))
  pairwise <- !is.null(cormat)
  list(L = Lx, phi = f$Phi[1, 2], cong = cg, n = nrow(X), k_pc = ppc, k_fa = pfa, k_map = mp,
       rmsr1 = f1x$rms, rmsr2 = f$rms,
       rmsea = if (pairwise) NA_real_ else f$RMSEA[1], tli = if (pairwise) NA_real_ else f$TLI)
}
idx <- sample(N); half <- floor(N / 2)
E_nso <- E; E_nso[E_nso == 2] <- NA; E_nso <- E_nso[complete.cases(E_nso), ]; E_nso[E_nso > 2] <- E_nso[E_nso > 2] - 1
A <- d |> select(all_of(ITEMS)) |> as.data.frame()
variants <- list(
  `Random half A` = fit_variant(E[idx[1:half], ]),
  `Random half B` = fit_variant(E[idx[(half + 1):N], ]),
  `Uniform responses removed` = fit_variant(E[!d$straightliner[d$efa_complete], ]),
  `'No strong opinion' as missing` = fit_variant(E_nso),
  `Pairwise (7,099–9,318 per pair)` = fit_variant(A, polychoric(A)$rho))
val <- bind_rows(lapply(names(variants), \(v) with(variants[[v]], tibble(variant = v, n = n,
         `φ F1` = cong[1], `φ F2` = cong[2], `Φ(F1,F2)` = phi,
         `k: PA components` = k_pc, `k: PA factors` = k_fa, `k: MAP` = k_map,
         `RMSR k=1` = rmsr1, `RMSR k=2` = rmsr2, `RMSEA (suppl.)` = rmsea, `TLI (suppl.)` = tli))))
val <- bind_rows(tibble(variant = "Main solution", n = N, `φ F1` = 1, `φ F2` = 1, `Φ(F1,F2)` = fit2$Phi[1, 2],
                        `k: PA components` = SUGG[["pc"]], `k: PA factors` = SUGG[["fa"]], `k: MAP` = SUGG[["map"]],
                        `RMSR k=1` = fits[[1]]$rms, `RMSR k=2` = fit2$rms,
                        `RMSEA (suppl.)` = fit2$RMSEA[1], `TLI (suppl.)` = fit2$TLI), val)
pw_n <- pairwiseCount(A); pw_n <- range(pw_n[upper.tri(pw_n)])
cat("Pairwise variant: n per pair", pw_n[1], "to", pw_n[2], "(n.obs = 10,091 used as upper bound)\n")
write_csv(val, file.path(TAB, "t4_validation.csv"))
val |> mutate(across(where(is.double), \(x) round(x, 3)))


## ----fig08-validation, fig.width=3.5, fig.height=2.4--------------------------
vl <- bind_rows(tibble(variant = "Main solution", item = ITEMS, F1 = L[ITEMS, "F1"], F2 = L[ITEMS, "F2"]),
                bind_rows(lapply(names(variants), \(v) tibble(variant = v, item = ITEMS, F1 = variants[[v]]$L[, 1], F2 = variants[[v]]$L[, 2])))) |>
  pivot_longer(c(F1, F2), names_to = "f", values_to = "l") |>
  mutate(task = LAB[item], y = match(item, rev(ORD)) + ifelse(f == "F1", 0.17, -0.17))
rng <- vl |> group_by(task, f, y) |> summarise(lo = min(l), hi = max(l), .groups = "drop")
mainpts <- filter(vl, variant == "Main solution")
short <- function(t) sub("/refactoring", "/refact.", sub(" exploration", " expl.", t))
p8v <- ggplot() +
  geom_vline(xintercept = 0, colour = GRID, linewidth = 0.3) +
  geom_vline(xintercept = .40, colour = TEXT2, linetype = "dashed", linewidth = 0.3) +
  geom_segment(data = rng, aes(x = lo, xend = hi, y = y, yend = y, colour = f), linewidth = 1.6, alpha = 0.35, lineend = "round") +
  geom_point(data = mainpts, aes(l, y, colour = f), size = 1.3) +
  scale_colour_manual(values = F_COL, labels = c(F1 = "F1 code production", F2 = "F2 context & communication"), name = NULL) +
  scale_y_continuous(breaks = 1:7, labels = short(LAB[rev(ORD)]), expand = expansion(add = 0.5)) +
  scale_x_continuous(limits = c(-0.2, 1.02), breaks = seq(-0.2, 1, 0.2)) +
  labs(x = "Loading (dot = main solution; bar = range over 5 re-estimations)", y = NULL) +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", axis.ticks.y = element_blank(),
                      legend.margin = margin(0, 0, -2, 0, "mm"))
save_pub(p8v, "fig08_validation", 89, 62, values = vl |> select(variant, task, factor = f, loading = l))
p8v


## ----scores-------------------------------------------------------------------
# tenBerge scores. The weights are computed from the polychoric matrix the model was fitted to (rho = R);
# psych then applies them to the standardised item codes (z-scores of 1-4), so each score is a weighted sum of all seven
# standardised ratings, with mean 0 (= the EFA-sample average) and SD close to 1. It estimates, not observes, the factor.
fsc <- factor.scores(E, fit2, method = "tenBerge", rho = R)
scores <- fsc$scores
W <- fsc$weights; if (abs(W["debugging", 1]) < abs(W["debugging", 2])) W <- W[, 2:1]; colnames(W) <- c("F1_code", "F2_context")
write_csv(as_tibble(W, rownames = "item") |> mutate(task = LAB[item], .after = item), file.path(TAB, "t9_tenberge_weights.csv"))
round(W, 3)
if (cor(scores[, 1], E$debugging) < cor(scores[, 2], E$debugging)) scores <- scores[, 2:1]
g <- factor.scores(E, fits[[1]], method = "tenBerge", rho = R)$scores[, 1]
fs <- d |> filter(efa_complete) |> select(ResponseId, freq_coding_ai, trust, complex, straightliner) |>
  mutate(F1_code = scores[, 1], F2_context = scores[, 2], G_general = g)
write_csv(fs, file.path(ROOT, "data/processed/factor_scores.csv"))
summary(select(fs, F1_code, F2_context, G_general))
cat("r(F1, F2) of scores =", round(cor(fs$F1_code, fs$F2_context), 2), "\n")


## ----session------------------------------------------------------------------
sessionInfo()

