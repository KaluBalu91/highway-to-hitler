# =============================================================================
# 03_table5_iv.R
# Replication of Voigtlaender & Voth (2026), "Highway to Hitler"
#   - Table 5 (IV regressions with least-cost paths), columns 1-7
#
# Run 01_build_dataset.R first. Working directory = "Problem Set 3 & 4".
# Packages: dplyr, sandwich, lmtest, AER (install once with install.packages()).
#
# Outputs (folder "output"):
#   table5_iv.tex            LaTeX table for the report
#   table5_vs_paper.csv      our numbers next to the paper's
#   table5_key_numbers.csv   numbers used in the interpretation (IV vs OLS)
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(sandwich)
  library(lmtest)
  library(AER)      # ivreg() for two-stage least squares
})

dir.create("output", showWarnings = FALSE)

# IV sample: drop the terminal cities of the least-cost paths. Their location
# was chosen by the regime, so distance to the LCP is not "as good as random"
# for them. The authors' code flags 31 towns (the paper's text says 27).
d <- readRDS("data/H2H_analysis_R.rds") %>%
  filter(TerminalCity == 0) %>%
  mutate(district = factor(Regierungsbezirk))

# -----------------------------------------------------------------------------
# Variables
#   y  : diff_ja_Nov33Aug34_std  change in standardised pro-Nazi votes, Nov 33 -> Aug 34
#   x  : ln_distroad1            log distance to nearest highway under construction
#   z  : ln_distlcpx             log distance to nearest least-cost path (instrument)
# -----------------------------------------------------------------------------
baseline   <- "lnpop33 + pcunemp33 + pc33ja_broad_std"
additional <- "share_jews25 + share_cath25 + bcollar33 + ind33"
full       <- paste(baseline, "+", additional, "+ district")

# Placebo (column 3): vote change Mar -> Nov 1933, BEFORE construction started.
# As in the authors' code, the outcome is the unstandardised change and the
# vote control is the (standardised) March 1933 NSDAP share instead of Nov 1933.
# This is why the coefficient is so small and the R2 so high (0.914).
placebo_ctrl <- paste("lnpop33 + pcunemp33 + pcNSDAP333_std +", additional, "+ district")

# Column 7: Stata's ivreghdfe drops "singleton" districts (districts with only
# one town in the sample), because a district dummy fits such a town perfectly.
# Dropping it does not change the coefficient, but it gives the paper's N
# (3,181) and its standard error. Columns 2, 3 and 5 were run with areg in the
# authors' code, which keeps singletons, so we keep them there too.
drop_singletons <- function(data, vars) {
  s <- data[complete.cases(data[, vars]), ]
  n <- table(s$district)
  s[s$district %in% names(n)[n > 1], ]
}
vars7 <- c("diff_ja_Nov33Aug34_std", "ln_distroad1", "ln_distlcpx", "lnpop33", "pcunemp33",
           "pc33ja_broad_std", "share_jews25", "share_cath25", "bcollar33", "ind33", "district")
d7 <- drop_singletons(d, vars7)

# ---- estimate the seven columns ---------------------------------------------
m <- list(
  # Reduced form: outcome on the instrument
  "(1)" = lm(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distlcpx +", baseline)), data = d),
  "(2)" = lm(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distlcpx +", full)), data = d),
  # Placebo: instrument should NOT predict vote changes before construction
  "(3)" = lm(as.formula(paste("diff_ja_MarNov33 ~ ln_distlcpx +", placebo_ctrl)), data = d),
  # First stage: treatment on the instrument
  "(4)" = lm(as.formula(paste("ln_distroad1 ~ ln_distlcpx +", baseline)), data = d),
  "(5)" = lm(as.formula(paste("ln_distroad1 ~ ln_distlcpx +", full)), data = d),
  # Second stage (2SLS): after "|" come the instrument and all exogenous controls
  "(6)" = ivreg(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", baseline,
                                 "| ln_distlcpx +", baseline)), data = d),
  "(7)" = ivreg(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", full,
                                 "| ln_distlcpx +", full)), data = d7))

# Robust standard errors: HC1 = Stata's ", r" (works for lm and ivreg alike)
robust <- lapply(m, function(x) coeftest(x, vcov = vcovHC(x, type = "HC1")))
get <- function(col, v, what) {
  ct <- robust[[col]]
  if (!v %in% rownames(ct)) return(NA)
  ct[v, what]
}
cols <- names(m)

# First-stage F: with one instrument, F = (robust t-statistic)^2 on the instrument
fs_F <- sapply(cols, function(k) if (k %in% c("(4)", "(5)")) get(k, "ln_distlcpx", 3)^2 else NA)

# Partial R2 of the instrument: share of the variation in distance-to-highway
# that the instrument explains after the controls are taken out (Frisch-Waugh-Lovell)
partial_r2 <- function(fs) {
  f_wo <- update(formula(fs), . ~ . - ln_distlcpx)
  mf <- model.frame(fs)
  rx <- resid(lm(f_wo, data = mf))
  rz <- resid(lm(update(f_wo, ln_distlcpx ~ .), data = cbind(mf, ln_distlcpx = mf$ln_distlcpx)))
  cor(rx, rz)^2
}
pr2 <- sapply(cols, function(k) if (k %in% c("(4)", "(5)")) partial_r2(m[[k]]) else NA)

# Weak-IV robust (Anderson-Rubin) p-value: with one instrument it equals the
# p-value on the instrument in the reduced form with the same controls and sample
rf6 <- m[["(1)"]]
rf7 <- lm(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distlcpx +", full)), data = d7)
ar_p <- c(rep(NA, 5),
          coeftest(rf6, vcov = vcovHC(rf6, type = "HC1"))["ln_distlcpx", 4],
          coeftest(rf7, vcov = vcovHC(rf7, type = "HC1"))["ln_distlcpx", 4])

adjr2 <- sapply(cols, function(k) if (inherits(m[[k]], "ivreg")) NA else summary(m[[k]])$adj.r.squared)
N <- sapply(m, nobs)

# ---- comparison with the paper (for worksheet A.3) ---------------------------
paper <- data.frame(column = cols,
  paper_beta  = c(-0.0464, -0.0269, 0.000172, 0.405, 0.333, -0.115, -0.0807),
  paper_se    = c(0.0103, 0.00923, 0.000610, 0.0156, 0.0152, 0.0255, 0.0281),
  paper_N     = c(3200, 3182, 3179, 3200, 3182, 3200, 3181),
  paper_adjR2 = c(0.186, 0.552, 0.914, 0.333, 0.526, NA, NA),
  paper_F     = c(NA, NA, NA, 676.0, 478.7, NA, NA),
  paper_partialR2 = c(NA, NA, NA, 0.253, 0.200, NA, NA))
coef_var <- ifelse(cols %in% c("(6)", "(7)"), "ln_distroad1", "ln_distlcpx")
ours <- data.frame(column = cols,
  our_beta = mapply(get, cols, coef_var, 1),
  our_se   = mapply(get, cols, coef_var, 2),
  our_N = N, our_adjR2 = adjr2, our_F = fs_F, our_partialR2 = pr2, our_AR_p = ar_p)
comparison <- left_join(paper, ours, by = "column")
write.csv(comparison, "output/table5_vs_paper.csv", row.names = FALSE)
print(comparison, digits = 4)

# ---- LaTeX table for the report ----------------------------------------------
stars <- function(p) ifelse(p < 0.01, "^{***}", ifelse(p < 0.05, "^{**}", ifelse(p < 0.10, "^{*}", "")))
num <- function(x) ifelse(abs(x) < 0.001, sprintf("%.6f", x), sprintf("%.4f", x))
coef_row <- function(v, label) {
  b <- sapply(cols, get, v = v, what = 1); se <- sapply(cols, get, v = v, what = 2)
  p <- sapply(cols, get, v = v, what = 4)
  c(paste0(label, " & ", paste(ifelse(is.na(b), "", paste0("$", num(b), stars(p), "$")), collapse = " & "), " \\\\"),
    paste0(" & ", paste(ifelse(is.na(se), "", paste0("(", num(se), ")")), collapse = " & "), " \\\\"))
}
row <- function(label, x, fmt) paste0(label, " & ", paste(ifelse(is.na(x), "", sprintf(fmt, x)), collapse = " & "), " \\\\")
tick <- function(label, which) paste0(label, " & ", paste(ifelse(cols %in% which, "\\checkmark", ""), collapse = " & "), " \\\\")
ar_txt <- ifelse(is.na(ar_p), "", ifelse(ar_p < 0.001, "[$<$0.001]", sprintf("[%.3f]", ar_p)))

tex <- c(
  "\\begin{tabular}{lccccccc}",
  "\\toprule",
  " & \\multicolumn{2}{c}{Reduced form} & Placebo & \\multicolumn{2}{c}{First stage} & \\multicolumn{2}{c}{Second stage} \\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-4}\\cmidrule(lr){5-6}\\cmidrule(lr){7-8}",
  "Dep. variable & \\multicolumn{2}{c}{$\\Delta$ votes Nov'33--Aug'34} & $\\Delta$ Mar--Nov'33 & \\multicolumn{2}{c}{log(dist. HW)} & \\multicolumn{2}{c}{$\\Delta$ votes Nov'33--Aug'34} \\\\",
  " & (1) & (2) & (3) & (4) & (5) & (6) & (7) \\\\",
  "\\midrule",
  coef_row("ln_distlcpx", "log(distance LCP)"),
  coef_row("ln_distroad1", "log(distance HW)"),
  paste0("Weak-IV robust $p$-value & ", paste(ar_txt, collapse = " & "), " \\\\"),
  "\\midrule",
  tick("Baseline controls", cols),
  tick("Additional controls", c("(2)", "(3)", "(5)", "(7)")),
  tick("District FE", c("(2)", "(3)", "(5)", "(7)")),
  row("First-stage $F$-statistic", fs_F, "%.1f"),
  row("Instrument partial $R^2$", pr2, "%.3f"),
  paste0("Observations & ", paste(format(N, big.mark = ","), collapse = " & "), " \\\\"),
  row("Adjusted $R^2$", adjr2, "%.3f"),
  "\\bottomrule",
  "\\end{tabular}")
writeLines(tex, "output/table5_iv.tex")

# ---- numbers for the interpretation ------------------------------------------
# OLS on exactly the same samples as the IV columns, so IV and OLS are comparable
ols6 <- lm(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", baseline)), data = d)
ols7 <- lm(as.formula(paste("diff_ja_Nov33Aug34_std ~ ln_distroad1 +", full)), data = d7)
# "Vote change 1-100 km" in percentage points, same formula as Table 3 / tab3_mainregs.do
pp <- function(b, s) b * log(100) / sd(s$diff_ja_Nov33Aug34_std) * sd(s$diff_ja_Nov33Aug34) * 100
s6 <- d[as.numeric(rownames(model.frame(ols6))), ]
key <- data.frame(
  spec = c("baseline controls (col 6)", "all controls + district FE (col 7)"),
  ols_beta = c(coef(ols6)["ln_distroad1"], coef(ols7)["ln_distroad1"]),
  iv_beta  = c(coef(m[["(6)"]])["ln_distroad1"], coef(m[["(7)"]])["ln_distroad1"]),
  iv_over_ols = NA, ols_pp_1_100km = NA, iv_pp_1_100km = NA)
key$iv_over_ols    <- key$iv_beta / key$ols_beta
key$ols_pp_1_100km <- c(pp(key$ols_beta[1], s6), pp(key$ols_beta[2], d7))
key$iv_pp_1_100km  <- c(pp(key$iv_beta[1], s6), pp(key$iv_beta[2], d7))
# Wald check: 2SLS = reduced form / first stage (only exact when samples match)
key$rf_over_fs <- c(coef(m[["(1)"]])["ln_distlcpx"] / coef(m[["(4)"]])["ln_distlcpx"], NA)
write.csv(key, "output/table5_key_numbers.csv", row.names = FALSE)
print(key, digits = 3)
cat("Done: output/table5_iv.tex, output/table5_vs_paper.csv\n")
