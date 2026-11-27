# =============================================================================
# 02_table3_figure5.R
# Replication of Voigtlaender & Voth (2026), "Highway to Hitler"
#   - Table 3, Panel A, columns 1-4 (OLS, robust standard errors)
#   - Figure 5 (binscatters of the vote change before/after construction)
#
# Run 01_build_dataset.R first. Working directory = "Problem Set 3 & 4".
# Packages: dplyr, ggplot2, sandwich, lmtest (install once with install.packages()).
#
# Outputs (folder "output"):
#   table3_panelA.tex        LaTeX table for the report
#   table3_vs_paper.csv      our numbers next to the paper's
#   figure5.pdf / .png       three binscatter panels
#   figure5_slopes.csv       slope of each panel (the fitted line)
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(sandwich)
  library(lmtest)
})

dir.create("output", showWarnings = FALSE)
d <- readRDS("data/H2H_analysis_R.rds") %>%
  mutate(district = factor(Regierungsbezirk))

# -----------------------------------------------------------------------------
# TABLE 3, PANEL A
# Outcome: change in standardised pro-Nazi votes, Nov 1933 -> Aug 1934
# Variable of interest: log distance to the nearest highway under construction
# -----------------------------------------------------------------------------
baseline   <- "lnpop33 + pcunemp33 + pc33ja_broad_std"
additional <- "share_jews25 + share_cath25 + bcollar33 + ind33"

specs <- list(
  "(1)" = "diff_ja_Nov33Aug34_std ~ ln_distroad1",
  "(2)" = paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", baseline),
  "(3)" = paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", baseline, "+ district"),
  "(4)" = paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", baseline, "+", additional, "+ district"))

models <- lapply(specs, function(f) lm(as.formula(f), data = d))

# Robust standard errors: HC1 is exactly what Stata's ", r" option computes.
# District fixed effects are entered as dummies, which gives the same
# estimates and standard errors as Stata's "areg ..., absorb() r".
robust <- lapply(models, function(m) coeftest(m, vcov = vcovHC(m, type = "HC1")))

# "Vote change 1-100 km": effect of moving from 100 km to 1 km from the
# highway, converted from standard deviations back into percentage points
# (same formula as the authors' tab3_mainregs.do)
vote_change <- sapply(models, function(m) {
  s <- d[as.numeric(rownames(model.frame(m))), ]
  coef(m)["ln_distroad1"] * log(100) / sd(s$diff_ja_Nov33Aug34_std) * sd(s$diff_ja_Nov33Aug34) * 100
})

get <- function(i, v, what) {
  ct <- robust[[i]]
  if (!v %in% rownames(ct)) return(NA)
  ct[v, what]
}

# ---- comparison with the paper (for worksheet A.3) ---------------------------
paper <- data.frame(column = names(specs),
                    paper_beta = c(-0.0951, -0.0576, -0.0765, -0.0385),
                    paper_se   = c(0.0133, 0.0121, 0.0134, 0.0124),
                    paper_N    = c(3231, 3231, 3231, 3213),
                    paper_adjR2 = c(0.013, 0.186, 0.468, 0.552))
ours <- data.frame(column = names(specs),
                   our_beta = sapply(seq_along(models), get, v = "ln_distroad1", what = 1),
                   our_se   = sapply(seq_along(models), get, v = "ln_distroad1", what = 2),
                   our_N    = sapply(models, nobs),
                   our_adjR2 = sapply(models, function(m) summary(m)$adj.r.squared),
                   our_vote_change_pp = vote_change)
comparison <- left_join(paper, ours, by = "column")
write.csv(comparison, "output/table3_vs_paper.csv", row.names = FALSE)
print(comparison, digits = 4)

# ---- LaTeX table for the report ----------------------------------------------
stars <- function(p) ifelse(p < 0.01, "^{***}", ifelse(p < 0.05, "^{**}", ifelse(p < 0.10, "^{*}", "")))
coef_row <- function(v, label) {
  b  <- sapply(seq_along(models), get, v = v, what = 1)
  se <- sapply(seq_along(models), get, v = v, what = 2)
  p  <- sapply(seq_along(models), get, v = v, what = 4)
  c(paste0(label, " & ", paste(ifelse(is.na(b), "", sprintf("$%.4f%s$", b, stars(p))), collapse = " & "), " \\\\"),
    paste0(" & ", paste(ifelse(is.na(se), "", sprintf("(%.4f)", se)), collapse = " & "), " \\\\"))
}
tex <- c(
  "\\begin{tabular}{lcccc}",
  "\\toprule",
  " & (1) & (2) & (3) & (4) \\\\",
  "\\midrule",
  coef_row("ln_distroad1", "log(distance HW)"),
  paste0("Vote change 1--100 km (pp) & ", paste(sprintf("$%.1f$", vote_change), collapse = " & "), " \\\\"),
  coef_row("pc33ja_broad_std", "Pro-NSDAP votes Nov 1933"),
  coef_row("lnpop33", "ln(population) 1933"),
  coef_row("pcunemp33", "Unemployment rate 1933"),
  "\\midrule",
  "Additional controls &  &  &  & \\checkmark \\\\",
  "District FE &  &  & \\checkmark & \\checkmark \\\\",
  paste0("Observations & ", paste(format(sapply(models, nobs), big.mark = ","), collapse = " & "), " \\\\"),
  paste0("Adjusted $R^2$ & ", paste(sprintf("%.3f", sapply(models, function(m) summary(m)$adj.r.squared)), collapse = " & "), " \\\\"),
  "\\bottomrule",
  "\\end{tabular}")
writeLines(tex, "output/table3_panelA.tex")

# -----------------------------------------------------------------------------
# FIGURE 5: binscatters, as Stata's binscatter does them
#   1. remove the controls from both the vote change and the distance
#      (regress each on the controls and keep the residuals; Frisch-Waugh-Lovell)
#   2. add back the sample means so the axes keep their units
#   3. split distance into 25 equal-sized bins, plot the mean of each bin
#   4. draw the regression line (its slope = the coefficient on distance)
# Controls as in fig5_binscatters.do: population, unemployment, the four
# additional shares and district FE (NOT the Nov 1933 vote, unlike Table 3).
# Distance is in km here, not in logs.
# -----------------------------------------------------------------------------
controls_f5 <- paste("lnpop33 + pcunemp33 + share_jews25 + share_cath25 + bcollar33 + ind33 + district")

binscatter_data <- function(y, x, data, nbins = 25) {
  vars <- c(y, x, "lnpop33", "pcunemp33", "share_jews25", "share_cath25", "bcollar33", "ind33", "district")
  s <- data[complete.cases(data[, vars]), ]
  ry <- resid(lm(as.formula(paste(y, "~", controls_f5)), data = s)) + mean(s[[y]])
  rx <- resid(lm(as.formula(paste(x, "~", controls_f5)), data = s)) + mean(s[[x]])
  # equal-sized bins (quantiles of the residualised distance)
  bin <- cut(rank(rx, ties.method = "first"), breaks = nbins, labels = FALSE)
  pts <- data.frame(x = tapply(rx, bin, mean), y = tapply(ry, bin, mean))
  line <- lm(ry ~ rx)
  full <- lm(as.formula(paste(y, "~", x, "+", controls_f5)), data = s)
  ct <- coeftest(full, vcov = vcovHC(full, type = "HC1"))
  list(points = pts, intercept = coef(line)[1], slope = coef(line)[2],
       se = ct[x, 2], p = ct[x, 4], N = nrow(s))
}

panels <- c("diff_ja_Sep30Mar33_std" = "Sep 1930 - Mar 1933",
            "diff_ja_MarNov33_std"   = "Mar 1933 - Nov 1933",
            "diff_ja_Nov33Aug34_std" = "Nov 1933 - Aug 1934")
bs <- lapply(names(panels), binscatter_data, x = "distroad1", data = d)
names(bs) <- panels

pts <- bind_rows(lapply(names(bs), function(p) cbind(bs[[p]]$points, panel = p)))
lines <- bind_rows(lapply(names(bs), function(p)
  data.frame(panel = p, x = range(bs[[p]]$points$x)) %>%
    mutate(y = bs[[p]]$intercept + bs[[p]]$slope * x)))
pts$panel <- factor(pts$panel, levels = panels)
lines$panel <- factor(lines$panel, levels = panels)

fig5 <- ggplot(pts, aes(x, y)) +
  geom_hline(yintercept = 0, colour = "grey85") +
  geom_line(data = lines, colour = "black") +
  geom_point(aes(colour = panel), size = 2) +
  scale_colour_manual(values = c("navy", "darkgreen", "darkred"), guide = "none") +
  facet_wrap(~ panel, nrow = 1) +
  scale_x_continuous(breaks = seq(0, 100, 20)) +
  coord_cartesian(ylim = c(-0.2, 0.2)) +
  labs(x = "Distance to highway under construction (km)",
       y = "Vote change (standardized)") +
  theme_bw(base_size = 11) +
  theme(panel.grid = element_blank(), strip.background = element_blank(),
        strip.text = element_text(face = "bold"))
ggsave("output/figure5.pdf", fig5, width = 10, height = 3.6)
ggsave("output/figure5.png", fig5, width = 10, height = 3.6, dpi = 300)

slopes <- data.frame(panel = names(bs), row.names = NULL,
                     slope_per_km = sapply(bs, `[[`, "slope"),
                     robust_se = sapply(bs, `[[`, "se"),
                     p_value = sapply(bs, `[[`, "p"),
                     N = sapply(bs, `[[`, "N"))
write.csv(slopes, "output/figure5_slopes.csv", row.names = FALSE)
print(slopes, digits = 3)
cat("Done: output/table3_panelA.tex, output/figure5.pdf\n")
