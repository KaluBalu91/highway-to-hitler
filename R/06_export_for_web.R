# =============================================================================
# 06_export_for_web.R
# Exports three small files for the website. This is not part of the
# replication itself, it only repackages data the other scripts already use.
#
#   output/web/towns.csv           one row per town: position, distance to the
#                                  nearest highway under construction, vote changes
#   output/web/highways.json       the highway sections under construction by Aug 1934
#   output/web/figure5_points.csv  the 25 binscatter points of each Figure 5 panel
#
# Run 01_build_dataset.R first (it creates data/H2H_analysis_R.rds).
# Working directory = the repository folder (the one containing RepPackage/ and R/).
# Packages: dplyr, sf (both already used by 01_build_dataset.R).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
})

dir.create("output/web", recursive = TRUE, showWarnings = FALSE)
d <- readRDS("data/H2H_analysis_R.rds") %>%
  mutate(district = factor(Regierungsbezirk))

# ---- 1. towns -----------------------------------------------------------------
towns <- d %>%
  filter(!is.na(city_lat), !is.na(city_long), !is.na(distroad1)) %>%
  transmute(
    id           = observation,
    name         = iconv(name, "UTF-8", "UTF-8", sub = ""),
    lon          = round(city_long, 3),
    lat          = round(city_lat, 3),
    dist_km      = round(distroad1, 1),               # km to nearest highway under construction
    pop          = n33_pop,                           # population 1933
    vote_change  = round(diff_ja_Nov33Aug34_std, 3),  # main outcome, Nov 1933 -> Aug 1934
    pre_change   = round(diff_ja_MarNov33_std, 3),    # Mar 1933 -> Nov 1933
    early_change = round(diff_ja_Sep30Mar33_std, 3),  # Sep 1930 -> Mar 1933
    district     = Regierungsbezirk,
    terminal     = as.integer(TerminalCity))
write.csv(towns, "output/web/towns.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat("towns.csv:", nrow(towns), "towns\n")

# ---- 2. highways under construction (lines, longitude/latitude) -----------------
# Done in small steps, each reports its own error, so a failure here never loses
# the other two files. The lines are already "stylized" (few vertices), so no
# simplification is needed.
raw <- "RepPackage/rawdata"
shp <- file.path(raw, "maps/Highways/Construction/stylized_construction.shp")
step <- function(label, expr) {
  tryCatch(expr, error = function(e) { cat("highways.json failed at:", label, "->", conditionMessage(e), "\n"); NULL })
}

hw <- step("read shapefile", {
  g <- st_geometry(st_read(shp, quiet = TRUE))
  g <- g[!st_is_empty(g)]
  st_transform(g, 4326)
})

if (!is.null(hw)) {
  cat("highway features:", length(hw), "| geometry type(s):",
      paste(unique(as.character(st_geometry_type(hw))), collapse = ", "), "\n")
  parts <- list()
  failed <- 0
  for (i in seq_along(hw)) {
    ok <- tryCatch({
      one <- st_cast(hw[i], "LINESTRING")            # a MULTILINESTRING becomes several lines
      m <- unclass(st_coordinates(one))
      grp <- m[, ncol(m)]                            # last column = which line
      for (idx in split(seq_len(nrow(m)), grp)) {
        parts[[length(parts) + 1]] <- round(m[idx, 1:2, drop = FALSE], 3)
      }
      TRUE
    }, error = function(e) FALSE)
    if (!ok) failed <- failed + 1
  }
  cat("line parts:", length(parts), "| features skipped:", failed, "\n")
  if (length(parts) > 0) {
    json <- vapply(parts, function(m) {
      paste0("[", paste0("[", m[, 1], ",", m[, 2], "]", collapse = ","), "]")
    }, character(1))
    writeLines(paste0("[", paste(json, collapse = ",\n"), "]"), "output/web/highways.json")
    cat("highways.json written\n")
  }
}

# ---- 3. Figure 5 binscatter points (same recipe as 02_table3_figure5.R) -------------
controls_f5 <- "lnpop33 + pcunemp33 + share_jews25 + share_cath25 + bcollar33 + ind33 + district"

binscatter_points <- function(y, label, x = "distroad1", nbins = 25) {
  vars <- c(y, x, "lnpop33", "pcunemp33", "share_jews25", "share_cath25", "bcollar33", "ind33", "district")
  s <- d[complete.cases(d[, vars]), ]
  ry <- resid(lm(as.formula(paste(y, "~", controls_f5)), data = s)) + mean(s[[y]])
  rx <- resid(lm(as.formula(paste(x, "~", controls_f5)), data = s)) + mean(s[[x]])
  bin <- cut(rank(rx, ties.method = "first"), breaks = nbins, labels = FALSE)
  data.frame(panel = label, bin = seq_len(nbins),
             x = round(as.numeric(tapply(rx, bin, mean)), 4),
             y = round(as.numeric(tapply(ry, bin, mean)), 4))
}

fig5 <- bind_rows(
  binscatter_points("diff_ja_Sep30Mar33_std", "Sep 1930 - Mar 1933"),
  binscatter_points("diff_ja_MarNov33_std",   "Mar 1933 - Nov 1933"),
  binscatter_points("diff_ja_Nov33Aug34_std", "Nov 1933 - Aug 1934"))
write.csv(fig5, "output/web/figure5_points.csv", row.names = FALSE)
cat("figure5_points.csv:", nrow(fig5), "points\n")

cat("\nDone. Send me the three files in output/web/ (together they are well under 1 MB).\n")
