# 03_rq3.R: plain-script version of R/03_rq3.Rmd (generated with knitr::purl; the .Rmd is the source).
# Run from the project root:  LANG=C.UTF-8 Rscript R/03_rq3.R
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
fs <- read_csv(file.path(ROOT, "data/processed/factor_scores.csv"), show_col_types = FALSE) |>
  mutate(straightliner = as.logical(straightliner))
ITEMS <- c("design", "implementation", "review", "debugging", "documentation", "architecture", "communication")
items <- read_csv(file.path(ROOT, "data/processed/ai_usefulness_analytic.csv"), show_col_types = FALSE) |>
  select(ResponseId, all_of(ITEMS))
# unit-weighted scale scores (supplementary): mean of the three items that characterise each factor in RQ2
fs <- fs |> left_join(items, by = "ResponseId") |>
  mutate(S1_code = (debugging + implementation + review) / 3,
         S2_context = (communication + documentation + design) / 3)
FREQ_LAB  <- c("Monthly or less", "Weekly", "Daily")
TRUST_LAB <- c("Not for most tasks", "Low-risk tasks only", "When easily verifiable", "Many tasks, not important", "Many tasks incl. important")
tibble(analysis = c("factor scores", "AI coding-assistant use", "trust in AI output", "AI handles complex tasks (suppl.)"),
       n = c(nrow(fs), sum(!is.na(fs$freq_coding_ai)), sum(!is.na(fs$trust)), sum(!is.na(fs$complex))))


## ----score-example------------------------------------------------------------
W <- read_csv(file.path(TAB, "t9_tenberge_weights.csv"), show_col_types = FALSE)
Z <- scale(as.matrix(fs[, ITEMS]))                       # standardisation used by psych::factor.scores
ex_i <- fs |> mutate(i = row_number()) |>
  filter(!straightliner, !is.na(freq_coding_ai), !is.na(trust),
         debugging >= 3, implementation >= 3, review >= 3, communication <= 2, documentation <= 2, design <= 2) |>
  arrange(abs(F1_code - 1), ResponseId) |> slice(1)
RATING <- c("Not useful", "No strong opinion", "Useful", "Very useful")
ORDER <- c("debugging", "implementation", "review", "architecture", "design", "documentation", "communication")
example <- W |> mutate(rating = unlist(fs[ex_i$i, item]), rating_label = RATING[rating], z = Z[ex_i$i, item],
                       contrib_F1 = F1_code * z, contrib_F2 = F2_context * z) |>
  rename(weight_F1 = F1_code, weight_F2 = F2_context) |>
  arrange(match(item, ORDER)) |>
  mutate(ResponseId = ex_i$ResponseId, F1_score = ex_i$F1_code, F2_score = ex_i$F2_context,
         ai_use = FREQ_LAB[ex_i$freq_coding_ai], trust = TRUST_LAB[ex_i$trust],
         pct_F1 = mean(fs$F1_code <= ex_i$F1_code) * 100, pct_F2 = mean(fs$F2_context <= ex_i$F2_context) * 100, .before = 1)
stopifnot(abs(sum(example$contrib_F1) - ex_i$F1_code) < 1e-6, abs(sum(example$contrib_F2) - ex_i$F2_context) < 1e-6)
write_csv(example, file.path(TAB, "t7_factor_score_example.csv"))
example |> select(task, rating_label, z, weight_F1, weight_F2, contrib_F1, contrib_F2) |> mutate(across(where(is.double), \(x) round(x, 2)))
cat(sprintf("Respondent %s: F1 = %+.2f (sum of 7 contributions), F2 = %+.2f\n", ex_i$ResponseId, ex_i$F1_code, ex_i$F2_context))


## ----bootstrap----------------------------------------------------------------
B <- 2000
boot_diff <- function(dat, x1, x2, y) {
  dat <- dat |> filter(!is.na(.data[[y]]), !is.na(.data[[x1]]), !is.na(.data[[x2]]))
  a <- dat[[x1]]; b <- dat[[x2]]; v <- dat[[y]]; n <- nrow(dat)
  r1 <- cor(a, v, method = "spearman"); r2 <- cor(b, v, method = "spearman")
  bs <- replicate(B, { i <- sample.int(n, replace = TRUE)
    c(cor(a[i], v[i], method = "spearman"), cor(b[i], v[i], method = "spearman")) })
  q <- function(x) quantile(x, c(.025, .975), names = FALSE)
  tibble(n = n, rho_F1 = r1, F1_lo = q(bs[1, ])[1], F1_hi = q(bs[1, ])[2],
         rho_F2 = r2, F2_lo = q(bs[2, ])[1], F2_hi = q(bs[2, ])[2],
         diff = r1 - r2, diff_lo = q(bs[1, ] - bs[2, ])[1], diff_hi = q(bs[1, ] - bs[2, ])[2])
}
set.seed(2026)
no_sl <- filter(fs, !straightliner)
res <- bind_rows(
  boot_diff(fs, "F1_code", "F2_context", "freq_coding_ai") |> mutate(role = "Main", correlate = "AI coding-assistant use", check = "Factor scores"),
  boot_diff(fs, "F1_code", "F2_context", "trust")          |> mutate(role = "Supplementary", correlate = "Trust (author-ranked)", check = "Factor scores"),
  boot_diff(fs, "F1_code", "F2_context", "complex")        |> mutate(role = "Supplementary", correlate = "AI handles complex tasks", check = "Factor scores"),
  boot_diff(no_sl, "F1_code", "F2_context", "freq_coding_ai") |> mutate(role = "Supplementary", correlate = "AI coding-assistant use", check = "Uniform responses removed"),
  boot_diff(fs, "S1_code", "S2_context", "freq_coding_ai") |> mutate(role = "Supplementary", correlate = "AI coding-assistant use", check = "Simple item means")) |>
  relocate(role, correlate, check)
write_csv(res, file.path(TAB, "t6_rq3_associations.csv"))
res |> mutate(across(where(is.double), \(x) round(x, 3)))
use <- res |> filter(role == "Main")


## ----trust--------------------------------------------------------------------
grp <- function(var, labs) {
  fs |> filter(!is.na(.data[[var]])) |>
    pivot_longer(c(F1_code, F2_context), names_to = "factor", values_to = "score") |>
    group_by(level = .data[[var]], factor) |>
    summarise(n = n(), mean = mean(score), se = sd(score) / sqrt(n()), .groups = "drop") |>
    mutate(lo = mean - qt(.975, n - 1) * se, hi = mean + qt(.975, n - 1) * se,
           level_lab = factor(labs[level], levels = labs))
}
eta2 <- function(var) {
  dd <- fs |> filter(!is.na(.data[[var]]))
  sapply(c(F1_code = "F1_code", F2_context = "F2_context"), function(f) {
    y <- dd[[f]]; g <- factor(dd[[var]]); m <- tapply(y, g, mean); nn <- tapply(y, g, length)
    sum(nn * (m - mean(y))^2) / sum((y - mean(y))^2)
  })
}
g_trust <- grp("trust", TRUST_LAB); g_freq <- grp("freq_coding_ai", FREQ_LAB)
e_trust <- eta2("trust"); e_freq <- eta2("freq_coding_ai")
gtab <- bind_rows(g_trust |> mutate(correlate = "Trust in AI output (categorical)"),
                  g_freq |> mutate(correlate = "AI coding-assistant use")) |>
  select(correlate, level = level_lab, factor, n, mean, lo, hi)
write_csv(gtab, file.path(TAB, "t5_group_means.csv"))
etab <- tibble(correlate = c("Trust in AI output (categorical)", "AI coding-assistant use"),
               n = c(sum(!is.na(fs$trust)), sum(!is.na(fs$freq_coding_ai))),
               eta2_F1 = c(e_trust["F1_code"], e_freq["F1_code"]), eta2_F2 = c(e_trust["F2_context"], e_freq["F2_context"]))
write_csv(etab, file.path(TAB, "t8_eta_squared.csv"))
gtab |> filter(correlate != "AI coding-assistant use") |> mutate(across(c(mean, lo, hi), \(x) round(x, 2)))
etab |> mutate(across(starts_with("eta"), \(x) round(x, 3)))


## ----fig09-rq3, fig.width=7.2, fig.height=2.5---------------------------------
FLAB <- c(F1_code = "F1 code production", F2_context = "F2 context & communication")
# (a) usage: the two coefficients and their paired difference
ua <- tibble(row = factor(c("ρ with F1", "ρ with F2", "ρ(F1) − ρ(F2)"), levels = rev(c("ρ with F1", "ρ with F2", "ρ(F1) − ρ(F2)"))),
             est = c(use$rho_F1, use$rho_F2, use$diff), lo = c(use$F1_lo, use$F2_lo, use$diff_lo), hi = c(use$F1_hi, use$F2_hi, use$diff_hi),
             col = c(F1_COL, F2_COL, TEXT))
pa9 <- ggplot(ua, aes(est, row)) +
  geom_vline(xintercept = 0, colour = TEXT2, linewidth = 0.3) +
  geom_errorbarh(aes(xmin = lo, xmax = hi, colour = I(col)), height = 0, linewidth = 0.6) +
  geom_point(aes(colour = I(col)), size = 1.5) +
  geom_text(aes(x = hi + 0.015, label = ifelse(grepl("−", row), sub("0\\.", ".", sprintf("%+.2f", est)), sub("^0", "", sprintf("%.2f", est)))), hjust = 0, size = 5.5 * PT, family = FONT, colour = TEXT) +
  scale_x_continuous(limits = c(0, 0.5), breaks = seq(0, 0.5, 0.1), labels = c("0", ".10", ".20", ".30", ".40", ".50")) +
  labs(x = "Spearman ρ (95% paired bootstrap interval)", y = NULL, tag = "a",
       subtitle = sprintf("AI coding-assistant use (n = %s)", format(use$n, big.mark = ","))) +
  theme_pub() + theme(axis.ticks.y = element_blank(), plot.subtitle = element_text(size = 6.5, face = "bold"))
# (b) trust: category means with 95% t-intervals, factors side by side
nlab <- g_trust |> distinct(level_lab, n)
pb9 <- ggplot(g_trust, aes(level_lab, mean, colour = factor)) +
  geom_hline(yintercept = 0, colour = GRID, linewidth = 0.3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.6, position = position_dodge(0.4)) +
  geom_point(size = 1.5, position = position_dodge(0.4)) +
  geom_text(data = nlab, aes(level_lab, -1.38, label = paste0("n = ", trimws(format(n, big.mark = ",")))), inherit.aes = FALSE,
            size = 5 * PT, family = FONT, colour = TEXT2) +
  scale_colour_manual(values = c(F1_code = F1_COL, F2_context = F2_COL),
                      labels = c(F1_code = sprintf("F1 code production (η² = %.2f)", e_trust["F1_code"]),
                                 F2_context = sprintf("F2 context & communication (η² = %.2f)", e_trust["F2_context"])), name = NULL) +
  scale_y_continuous(limits = c(-1.45, 1.15), breaks = seq(-1, 1, 0.5)) +
  scale_x_discrete(labels = \(x) stringr::str_wrap(x, 13)) +
  labs(x = NULL, y = "Mean factor score (0 = EFA-sample mean)", tag = "b",
       subtitle = sprintf("Trust in AI output, five categories (n = %s)", format(sum(g_trust$n) / 2, big.mark = ","))) +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -2, 0, "mm"),
                      plot.subtitle = element_text(size = 6.5, face = "bold"))
p9 <- pa9 + pb9 + plot_layout(widths = c(1, 1.75))
save_pub(p9, "fig09_rq3_difference", 183, 64,
         values = bind_rows(ua |> select(-col) |> mutate(part = "a: usage, Spearman", row = as.character(row)),
                            g_trust |> transmute(part = "b: trust group means", row = paste(level_lab, factor), est = mean, lo, hi, n)))
p9


## ----figS4-supplementary, fig.width=7.2, fig.height=2.4-----------------------
nf <- g_freq |> distinct(level_lab, n)
ps_a <- ggplot(g_freq, aes(level_lab, mean, colour = factor)) +
  geom_hline(yintercept = 0, colour = GRID, linewidth = 0.3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.6, position = position_dodge(0.35)) +
  geom_point(size = 1.4, position = position_dodge(0.35)) +
  geom_text(data = nf, aes(level_lab, -1.42, label = paste0("n = ", trimws(format(n, big.mark = ",")))), inherit.aes = FALSE,
            size = 5 * PT, family = FONT, colour = TEXT2) +
  scale_colour_manual(values = c(F1_code = F1_COL, F2_context = F2_COL), labels = FLAB, name = NULL) +
  scale_y_continuous(limits = c(-1.5, 1.0), breaks = seq(-1.5, 1, 0.5)) +
  labs(x = "AI coding-assistant use", y = "Mean factor score (0 = EFA-sample mean)", tag = "a") +
  theme_pub() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, -2, 0, "mm"))
CHK <- c("Factor scores" = "", "Uniform responses removed" = " · no uniform resp.", "Simple item means" = " · item means")
rs <- res |> mutate(row = paste0(correlate, CHK[check]), main = role == "Main") |>
  mutate(row = factor(row, levels = rev(row)))
ps_b <- ggplot(rs, aes(diff, row)) +
  geom_vline(xintercept = 0, colour = TEXT, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = diff_lo, xmax = diff_hi), height = 0, linewidth = 0.5, colour = TEXT) +
  geom_point(aes(shape = main), size = 1.4, colour = TEXT, fill = "white", stroke = 0.5) +
  geom_text(aes(x = diff_hi + 0.006, label = sprintf("%+.2f", diff)), hjust = 0, size = 5.5 * PT, family = FONT) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
  scale_x_continuous(limits = c(-0.02, 0.19), breaks = c(0, 0.05, 0.10, 0.15), labels = c("0", ".05", ".10", ".15")) +
  labs(x = "ρ(F1) − ρ(F2) (95% paired bootstrap interval)", y = NULL, tag = "b") + theme_pub() + theme(axis.ticks.y = element_blank())
pS4 <- ps_a + ps_b + plot_layout(widths = c(1, 1.3))
save_pub(pS4, "figS4_scores_by_group", 183, 62, values = bind_rows(g_freq |> mutate(part = "a"), res |> mutate(part = "b")))
pS4


## ----inline, include=FALSE----------------------------------------------------
sup <- res |> filter(role == "Supplementary")
gt <- function(lev, f) g_trust |> filter(level == lev, factor == f) |> pull(mean)


## ----session------------------------------------------------------------------
cat("Bootstrap resamples:", B, "| seed: 2026\n"); sessionInfo()

