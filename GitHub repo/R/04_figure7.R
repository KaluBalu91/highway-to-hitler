# =============================================================================
# 04_figure7.R
# Replication of Voigtlaender & Voth (2026), "Highway to Hitler"
#   - Figure 7 (change in pro-Nazi votes, unemployment and highways)
#   - the regressions behind it (Supplemental Appendix Table A.4, cols 1, 3, 4)
#
# Run 01_build_dataset.R first. Working directory = "Problem Set 3 & 4".
# Packages: dplyr, ggplot2, sandwich, lmtest.
#
# Outputs (folder "output"):
#   figure7.pdf / .png       two binscatter panels
#   figure7_vs_paper.csv     our regressions next to Table A.4
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(sandwich)
  library(lmtest)
})

dir.create("output", showWarnings = FALSE)
d <- readRDS("data/H2H_analysis_R.rds")

# -----------------------------------------------------------------------------
# Variables
#   delta_u_June33_Feb35   change in the unemployment rate, June 1933 (census)
#                          to Feb 1935 (claims); a fraction, e.g. -0.12 = -12 pp.
#                          The paper calls it the "change in unemployment in 1934".
#                          Only available for the cities in the statistical
#                          yearbooks: 256 towns in the authors' code (text: 253).
#   diff_ja_Nov33Aug34_std change in standardised pro-Nazi votes, Nov 33 -> Aug 34
#   distroad1              distance (km) to nearest highway under construction
# Controls: the BASELINE controls only (no district FE, no census shares),
# as in the note to Figure 7 and in Table A.4.
# -----------------------------------------------------------------------------
baseline <- c("lnpop33", "pcunemp33", "pc33ja_broad_std")
ctrl_f   <- paste(baseline, collapse = " + ")

# ---- regressions behind the figure (Table A.4) --------------------------------
reg <- function(y, x) {
  m  <- lm(as.formula(paste(y, "~", x, "+", ctrl_f)), data = d)
  ct <- coeftest(m, vcov = vcovHC(m, type = "HC1"))
  data.frame(beta = ct[x, 1], se = ct[x, 2], p = ct[x, 4],
             N = nobs(m), adjR2 = summary(m)$adj.r.squared)
}
ours <- bind_rows(
  reg("diff_ja_Nov33Aug34_std", "delta_u_June33_Feb35"),   # A.4 col 1 (left panel)
  reg("delta_u_June33_Feb35", "ln_distroad1"),             # A.4 col 3 (right panel)
  reg("delta_u_June33_Feb35", "cutroad1_km20"))            # A.4 col 4
comparison <- data.frame(
  regression = c("A.4 col 1: votes on change in unemployment",
                 "A.4 col 3: change in unemployment on log(distance HW)",
                 "A.4 col 4: change in unemployment on HW within 20 km"),
  paper_beta = c(-2.464, -0.00182, 0.00183),
  paper_se   = c(0.834, 0.00246, 0.00639),
  paper_N    = c(256, 256, 256),
  paper_adjR2 = c(0.228, 0.341, 0.339)) %>%
  bind_cols(setNames(ours, paste0("our_", names(ours))))
write.csv(comparison, "output/figure7_vs_paper.csv", row.names = FALSE)
print(comparison, digits = 4)

# ---- binscatters, same method as Figure 5 in 02_table3_figure5.R --------------
#   1. regress y and x on the controls, keep the residuals (Frisch-Waugh-Lovell)
#   2. add back the sample means so the axes keep their units
#   3. 25 equal-sized bins of residualised x; plot the mean of each bin
#   4. fitted line: its slope equals the regression coefficient on x
binscatter_data <- function(y, x, nbins = 25) {
  s  <- d[complete.cases(d[, c(y, x, baseline)]), ]
  ry <- resid(lm(as.formula(paste(y, "~", ctrl_f)), data = s)) + mean(s[[y]])
  rx <- resid(lm(as.formula(paste(x, "~", ctrl_f)), data = s)) + mean(s[[x]])
  bin <- cut(rank(rx, ties.method = "first"), breaks = nbins, labels = FALSE)
  pts <- data.frame(x = tapply(rx, bin, mean), y = tapply(ry, bin, mean))
  line <- lm(ry ~ rx)
  list(points = pts, intercept = coef(line)[1], slope = coef(line)[2], N = nrow(s))
}

panel <- function(bs, xlab, ylab, colour) {
  ln <- data.frame(x = range(bs$points$x)) %>% mutate(y = bs$intercept + bs$slope * x)
  ggplot(bs$points, aes(x, y)) +
    geom_line(data = ln, colour = "black") +
    geom_point(colour = colour, size = 2) +
    labs(x = xlab, y = ylab) +
    theme_bw(base_size = 11) +
    theme(panel.grid = element_blank())
}

left  <- binscatter_data("diff_ja_Nov33Aug34_std", "delta_u_June33_Feb35")
right <- binscatter_data("delta_u_June33_Feb35", "distroad1")

p_left  <- panel(left,  "Change in unemployment in 1934", "Change in pro-Nazi votes", "navy")
p_right <- panel(right, "Distance to highway under construction (km)",
                 "Change in unemployment in 1934", "darkred") +
  scale_x_continuous(breaks = seq(0, 100, 20))

# put the two panels side by side without extra packages
fig7 <- function() {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 2)))
  print(p_left,  vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p_right, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
}
pdf("output/figure7.pdf", width = 10, height = 3.6); fig7(); invisible(dev.off())
png("output/figure7.png", width = 10, height = 3.6, units = "in", res = 300); fig7(); invisible(dev.off())

cat("Binscatter slopes: left", round(left$slope, 3), "(N =", left$N, "); right",
    signif(right$slope, 3), "per km (N =", right$N, ")\n")
cat("Done: output/figure7.pdf, output/figure7_vs_paper.csv\n")
