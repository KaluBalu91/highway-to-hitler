# =============================================================================
# 05_extension_loo.R
# Extension (Section 5.1): leave-one-district-out estimates of Table 1, column 4
#
# Re-estimates the fully controlled OLS specification (Table 1, column 4) 71
# times, each time dropping all towns of one administrative district
# (Regierungsbezirk), and reports how the coefficient on log distance changes.
#
# Run after 01_build_dataset.R. Working directory = "Problem Set 3 & 4".
# Packages: sandwich.
# Outputs: output/table_extension_loo.tex (Table 3 of the report)
#          output/extension_loo_all.csv  (all 71 estimates)
# =============================================================================

suppressPackageStartupMessages(library(sandwich))
dir.create("output", showWarnings = FALSE)

h2h <- readRDS("data/H2H_analysis_R.rds")

baseline <- lm(
  diff_ja_Nov33Aug34_std ~ ln_distroad1 + pc33ja_broad_std +
    lnpop33 + pcunemp33 + bcollar33 + ind33 + share_cath25 +
    share_jews25 + factor(Regierungsbezirk),
  data = h2h
)

# Confirm that the baseline matches Table 1, column (4)
stopifnot(nobs(baseline) == 3213, round(coef(baseline)[["ln_distroad1"]], 4) == -0.0385)

# Coefficient, robust (HC1) standard error and p-value for a given sample.
# Three districts contain a single town (Berlin, Luebeck, Steinhude): their hat
# value is 1, which makes sandwich warn. HC1 is still well defined (their
# residual is zero) and identical to Stata's areg, so the warning is suppressed.
robust_fit <- function(data) {
  m  <- lm(formula(baseline), data = data)
  b  <- coef(m)[["ln_distroad1"]]
  se <- sqrt(suppressWarnings(vcovHC(m, type = "HC1"))["ln_distroad1", "ln_distroad1"])
  c(beta = b, se = se, p = 2 * pt(-abs(b / se), df.residual(m)), N = nobs(m))
}

full <- robust_fit(h2h)

districts <- sort(unique(as.character(model.frame(baseline)[["factor(Regierungsbezirk)"]])))
loo <- t(sapply(districts, function(omitted)
  robust_fit(h2h[which(as.character(h2h$Regierungsbezirk) != omitted), ])))

write.csv(data.frame(district_omitted = rownames(loo), loo, row.names = NULL),
          "output/extension_loo_all.csv", row.names = FALSE)

most_neg <- rownames(loo)[which.min(loo[, "beta"])]
closest0 <- rownames(loo)[which.max(loo[, "beta"])]

# The two extreme districts, named after their administrative seat:
# 49 = district of Chemnitz (Chemnitz, Glauchau, Meerane; 91 towns)
# 22 = Regierungsbezirk Muenster (Muenster, Gelsenkirchen, Recklinghausen; 118 towns)
stopifnot(most_neg == "49", closest0 == "22")

cat("Negative:", sum(loo[, "beta"] < 0), "| significant at 5%:", sum(loo[, "p"] < 0.05),
    "| at 1%:", sum(loo[, "p"] < 0.01), "| out of", nrow(loo), "districts\n")
print(round(rbind(full = full, loo[c(most_neg, closest0), ]), 4))

# ---- LaTeX table (Table 3 of the report) -------------------------------------
fmt_p <- function(p) if (p < 0.001) "$<0.001$" else sprintf("%.3f", p)
row <- function(label, r) sprintf("%s & $%.4f$ & (%.4f) & %s & %s \\\\", label,
                                  r["beta"], r["se"], fmt_p(r["p"]), format(r["N"], big.mark = ","))
n <- nrow(loo)
tex <- c(
  "\\begin{tabular}{lcccc}",
  "\\toprule",
  " & Coefficient & Robust SE & $p$-value & Observations \\\\",
  "\\midrule",
  row("Full sample (Table 1, column 4)", full),
  "\\addlinespace",
  sprintf("\\multicolumn{5}{l}{\\textit{Leaving out one district at a time (%d estimates)}} \\\\", n),
  sprintf("Median estimate & $%.4f$ & & & \\\\", median(loo[, "beta"])),
  row("Most negative: without Chemnitz", loo[most_neg, ]),
  row("Closest to zero: without M\\\"unster", loo[closest0, ]),
  "\\addlinespace",
  sprintf("Estimates that remain negative & %d of %d & & & \\\\", sum(loo[, "beta"] < 0), n),
  sprintf("Significant at the 5\\%% level & %d of %d & & & \\\\", sum(loo[, "p"] < 0.05), n),
  sprintf("Significant at the 1\\%% level & %d of %d & & & \\\\", sum(loo[, "p"] < 0.01), n),
  "\\bottomrule",
  "\\end{tabular}")
writeLines(tex, "output/table_extension_loo.tex")
cat("Done: output/table_extension_loo.tex, output/extension_loo_all.csv\n")
