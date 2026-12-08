# =============================================================================
# 01_build_dataset.R
# Replication of Voigtlaender & Voth (2026), "Highway to Hitler", AEJ: Applied
#
# Builds the analysis dataset from the authors' RAW data, translating their
# Stata build code (code/code-build/*.do and 5b_calc_distances.R) into R.
#
# HOW TO RUN: set the working directory to the "repository folder
# (the one that contains "RepPackage" and "R"), then run this script.
#   setwd("path/to/this/repository")
#   source("R/01_build_dataset.R")
#
# OUTPUT: data/H2H_analysis_R.rds (and .dta / .csv copies for the group)
#
# Packages: readxl, haven, dplyr, sf (install once with install.packages()).
#
# Only the parts needed for our results are translated (Tables 3 and 5,
# Figures 5 and 7). Skipped: vehicles (2_Vehicles.do, only the county
# centroids are kept), radio (3_Radio.do), Weimar state stability, and the
# distance to rivers/railways/large cities. None of these affect the sample.
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(haven)
  library(dplyr)
  library(sf)
})

raw <- "RepPackage/rawdata"
dir.create("data", showWarnings = FALSE)

# ---- helper functions that mimic Stata behaviour --------------------------

# Stata strlower(): lower-cases ASCII letters only
ascii_lower <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ",
                                  "abcdefghijklmnopqrstuvwxyz", x)

# Stata proper(): capitalise a letter that follows a non-letter, lower the rest
stata_proper <- function(x) {
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    ch <- strsplit(s, "")[[1]]
    prev_letter <- FALSE
    for (i in seq_along(ch)) {
      is_letter <- grepl("^[A-Za-z]$", ch[i])
      if (is_letter) ch[i] <- if (prev_letter) ascii_lower(ch[i]) else toupper(ch[i])
      prev_letter <- is_letter
    }
    paste(ch, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

is_miss <- function(v) if (is.character(v)) is.na(v) | v == "" else is.na(v)

# Stata "joinby key using X, unmatched(master) update": left join on key and
# fill only the master values that are missing (master values have priority)
join_update <- function(master, using, key_master, key_using = "LFNR") {
  using <- using[!is.na(using[[key_using]]), , drop = FALSE]
  idx <- match(master[[key_master]], using[[key_using]])
  for (v in setdiff(names(using), key_using)) {
    uv <- using[[v]][idx]
    if (v %in% names(master)) {
      fill <- is_miss(master[[v]]) & !is_miss(uv)
      master[[v]][fill] <- uv[fill]
    } else {
      master[[v]] <- uv
    }
  }
  master
}

# Stata returns missing (not Inf/NaN) for ln(0) and for division by zero
stata_ln  <- function(x) ifelse(!is.na(x) & x > 0, log(x), NA_real_)
stata_div <- function(a, b) ifelse(!is.na(b) & b != 0, a / b, NA_real_)

# Stata egen std(): (x - mean) / sd over all non-missing values
stata_std <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

# Bigram similarity used for the fuzzy name match (Stata's reclink)
bigrams <- function(s) {
  n <- nchar(s)
  if (n < 2) return(character(0))
  substring(s, 1:(n - 1), 2:n)
}
bigram_sim <- function(a, b) {
  A <- bigrams(a); B <- bigrams(b)
  if (length(A) + length(B) == 0) return(0)
  common <- sum(pmin(table(factor(A, levels = union(A, B))),
                     table(factor(B, levels = union(A, B)))))
  2 * common / (length(A) + length(B))
}

# =============================================================================
# STEP 1  (1_Falter_Plebscite.do): votes 1933/34 + Falter census and elections
# =============================================================================

# ---- 1a. Correspondence between plebiscite towns and Falter units ----------
corr <- read_excel(file.path(raw, "Falter_Plebiscite/Correspondance_falter_plebiscite.xlsx"))
corr <- corr %>%
  mutate(observation = suppressWarnings(as.numeric(observation))) %>%
  filter(!is.na(observation)) %>%
  select(-observation2) %>%
  mutate(AGGLVL_label = AGGLVL,
         AGGLVL = case_when(AGGLVL_label == "GEMEINDE" ~ 8,
                            AGGLVL_label == "KREISE M" ~ 5,
                            AGGLVL_label == "RESTKREI" ~ 9,
                            AGGLVL_label == "STADTKRE" ~ 4))

kreisnames <- corr %>%
  filter(AGGLVL %in% c(4, 5)) %>%
  mutate(KREIS = trimws(sub("/(.)+/", "", stata_proper(NAME)))) %>%
  select(LFNR, KRNR, KREIS, WKR)

restkreis <- corr %>% filter(AGGLVL == 9) %>% select(LFNR, KRNR, WKR)

# ---- 1b. Plebiscite data (Nov 1933 election, Aug 1934 referendum) ----------
pleb_all <- read_excel(file.path(raw, "Falter_Plebiscite/Plebiscites_All.xlsx"))

# Strings below are copied byte-for-byte from the authors' do-files so that
# the comparisons behave exactly as in their Stata run (some contain
# mis-encoded umlauts that never match, exactly as in the original).
p <- pleb_all %>% mutate(name = ifelse(is.na(name), "", name)) %>%
  filter(!((name == "Gesamtsumme" & observation != 129) | name == "Gasamtsumme" |
           grepl("Reg.", name, fixed = TRUE) | grepl("Kreish.", name, fixed = TRUE) |
           name == "Th\u00c3\u00bcringen" | name == "W\u00c3\u00bcrttemberg")) %>%
  filter(!(name %in% c("Braunsehweig", "Anhalt", "Bremen", "L\u00c3\u00bcbeck")))

# identify rows that are counties (Kreise) rather than towns
last5 <- function(s) substr(s, pmax(nchar(s) - 4, 1), nchar(s))
p <- p %>% mutate(
  kreis = ifelse(substr(name, 1, 3) == "Kr." |
                 grepl("Stkr.", name, fixed = TRUE) |
                 substr(name, 1, 4) == "Lkr." |
                 substr(name, 1, 7) == "Landkr." |
                 (nchar(name) >= 5 & last5(name) %in% c("kreis", "Kreis", "krels", "lande")) |
                 grepl("B. A.", name, fixed = TRUE) |
                 grepl("Ob.Amt.", name, fixed = TRUE) |
                 grepl("Amt ", name, fixed = TRUE) |
                 grepl("Amtsh.", name, fixed = TRUE) |
                 grepl("A.-Bez.", name, fixed = TRUE), name, ""))

# name_kreise.do: towns that are their own county (name + page number)
nk <- trimws(sub("\r$", "", readLines("RepPackage/code/code-build/name_kreise.do", encoding = "UTF-8")))
nk <- nk[grepl("^replace kreis = name if name == ", nk)]
nk_name <- sub('^replace kreis = name if name == "(.*)" & pagenumber == .*$', "\\1",
               sub('^replace kreis = name if name == "(.*)"$', "\\1", nk))
nk_page <- suppressWarnings(as.numeric(sub("^.*& pagenumber == ([0-9]+)$", "\\1", nk)))
for (j in seq_along(nk)) {
  hit <- p$name == nk_name[j] & (is.na(nk_page[j]) | p$pagenumber == nk_page[j])
  p$kreis[hit] <- p$name[hit]
}
p$kreis[p$name == "Gesamtsumme" & p$observation == 129] <- "Stadt Berlin (Teil)"

p$is_kreis <- p$kreis != ""
p$kreis[p$name == "Ahrensb\u00c3\u00bck"] <- "Landest. L\u00c3\u00bcbeck"  # no-op, as in original
for (i in seq_len(nrow(p))) if (p$kreis[i] == "" && i > 1) p$kreis[i] <- p$kreis[i - 1]

p$kreis2 <- p$kreis
for (pre in c("Kr. ", "Stkr. ", "Lkr. ", "B. A. ", "Ob.-Amt ", "Amt ", "-Amt", "Amtsh. ", "A.-Bez. "))
  p$kreis2 <- gsub(pre, "", p$kreis2, fixed = TRUE)

keep_obs <- c(179, 1442, 4422, 1367, 2820, 2828, 3007, 3011, 3016, 3021, 3110, 3186,
              3281, 135, 139, 140, 147, 148, 174, 175, 176, 177, 178, 180)
p <- p %>%
  group_by(kreis) %>% mutate(count = n()) %>% ungroup() %>%
  filter((!is_kreis & kreis != "Stadt Berlin (Teil)") | (is_kreis & count == 1) |
         (is_kreis & kreis == "Stadt Berlin (Teil)") | observation %in% keep_obs) %>%
  mutate(name = ascii_lower(gsub("[()]", "", name))) %>%
  select(observation, name, kreis, kreis2, wahlkreis, n33_pop)
plebiscite <- p

# ---- 1c. Falter election data ----------------------------------------------
wahl <- zap_labels(read_dta(file.path(raw, "Falter_Plebiscite/ZA8013_Wahldaten.dta")))
el_cols <- grep("206|245|24D|285|309|327|32N|333", names(wahl), value = TRUE)
for (v in el_cols) wahl[[v]][wahl[[v]] %in% -9] <- NA

# Rodheim-Bieber moved Kreis in 1932: give KRNR 673's REST-WETZLAR the max
rng <- names(wahl)[which(names(wahl) == "N206POP"):which(names(wahl) == "AGG3233")]
rw <- wahl %>% filter(NAME == "REST-WETZLAR")
rw_fix <- rw %>% filter(KRNR == 673)
for (v in rng) rw_fix[[v]] <- suppressWarnings(max(rw[[v]], na.rm = TRUE))
for (v in rng) if (is.infinite(rw_fix[[v]])) rw_fix[[v]] <- NA
wahl <- wahl %>% filter(!(KRNR == 673 & NAME == "REST-WETZLAR")) %>%
  bind_rows(rw_fix) %>% arrange(KRNR, LFNR)

# fill missing values with the value of the Kreis' "Restkreis" (AGGLVL 9)
for (v in rng) {
  rest <- ave(ifelse(wahl$AGGLVL == 9, wahl[[v]], NA), wahl$KRNR,
              FUN = function(z) if (all(is.na(z))) NA else max(z, na.rm = TRUE))
  wahl[[v]] <- ifelse(is.na(wahl[[v]]), rest, wahl[[v]])
}

id_cols <- c("LFNR", "KRNR", "AGGLVL", "NAME", "WKR", "REGBEZ")
agg_of <- list("206" = character(0), "245" = "AGG2024", "24D" = "AGG2424",
               "285" = "AGG2428", "309" = "AGG2830",
               "333" = c("AGG3033", "AGG2833", "AGG3233"))
wahl_by_el <- lapply(names(agg_of), function(e)
  wahl[, unique(c(id_cols, grep(e, names(wahl), value = TRUE), agg_of[[e]]))])
names(wahl_by_el) <- names(agg_of)

# ---- 1d. Falter census data (1925, 1933) -------------------------------------
soz <- zap_labels(read_dta(file.path(raw, "Falter_Plebiscite/ZA8013_Sozialdaten.dta")))
fill_restkreis_soz <- function(d, vars) {
  for (v in vars) {
    d[[v]][d[[v]] %in% -9] <- NA
    rest <- ave(ifelse(d$AGGLVL == 9, d[[v]], NA), d$KRNR,
                FUN = function(z) if (all(is.na(z))) NA else max(z, na.rm = TRUE))
    rest[d$AGGLVL == 5] <- NA
    d[[v]] <- ifelse(is.na(d[[v]]), rest, d[[v]])
  }
  d
}
pop_vars <- c("C25POP", "C25PROT", "C25KATH", "C25JUDEN", "C33POP2", "C33LV")
soz_pop <- soz[, c(id_cols, "AGG2833K", "AGG2833V", "KRNRV", pop_vars)]
for (v in c("AGG2833K", "AGG2833V", "KRNRV")) soz_pop[[v]][soz_pop[[v]] %in% -9] <- NA
soz_pop <- fill_restkreis_soz(soz_pop, pop_vars)
oth_vars <- setdiff(grep("^C2[5]|^C33", names(soz), value = TRUE), pop_vars)
soz_oth <- fill_restkreis_soz(soz[, c(id_cols, "AGG2833K", "AGG2833V", "KRNRV", oth_vars)], oth_vars)

# ---- 1e. Match plebiscite towns to Falter units -------------------------------
# a) exact match through the correspondence table
cm <- corr %>% filter(!AGGLVL %in% c(5, 7), !observation %in% c(437, 797, 1575, 2099))
exact <- cm %>% inner_join(plebiscite %>% select(observation, name), by = "observation") %>%
  select(observation, LFNR, KRNR, WKR, name, NAME) %>% arrange(observation, LFNR)

# b) fuzzy match (name within Wahlkreis) for correspondence rows whose
#    plebiscite id was not found; replicates Stata's reclink
to_fuzzy <- cm %>% filter(!observation %in% plebiscite$observation) %>%
  mutate(mname = ascii_lower(gsub("[()]", "", NAME))) %>% select(LFNR, KRNR, WKR, NAME, mname)
fz <- lapply(seq_len(nrow(to_fuzzy)), function(i) {
  cand <- plebiscite[!is.na(plebiscite$wahlkreis) & plebiscite$wahlkreis == to_fuzzy$WKR[i], ]
  if (nrow(cand) == 0) return(NULL)
  s <- vapply(cand$name, bigram_sim, numeric(1), a = to_fuzzy$mname[i])
  if (max(s) < 0.6) return(NULL)
  b <- which.max(s)
  data.frame(LFNR = to_fuzzy$LFNR[i], observation = cand$observation[b],
             score = s[b], name = cand$name[b])
})
fz <- bind_rows(fz)
wrong <- c(156, 51, 176, 183, 494, 838, 841, 958, 1241, 1649, 1772, 3223, 3283, 3206, 3221,
           3604, 3672, 4037, 4183, 4553, 4653, 4714, 4772, 4756, 4704, 4700, 4688, 4728,
           4775, 5038, 5308, 5223, 5224, 5236, 5447, 5514, 5810)  # hand-checked by authors
fuzzy <- fz %>% filter(!LFNR %in% wrong) %>%
  left_join(to_fuzzy %>% select(LFNR, KRNR, WKR, NAME), by = "LFNR") %>%
  select(observation, LFNR, KRNR, WKR, name, NAME)

# put each town's matched units side by side: slots 1,3,5,7 = town units,
# slots 2,4,6,8 = the Restkreis of the corresponding Kreis
widen <- function(d) {
  d %>% group_by(observation) %>% mutate(n = row_number()) %>% ungroup() %>%
    mutate(slot = c(1, 3, 5, 7)[n]) %>% select(observation, slot, LFNR, KRNR)
}
matched <- bind_rows(widen(exact) %>% mutate(match = 0),
                     widen(fuzzy) %>% mutate(match = 1)) %>%
  group_by(observation) %>% filter(n_distinct(match) == 1 | match == 0) %>% ungroup()
matched <- matched %>% left_join(restkreis %>% select(KRNR, LFNR_rest = LFNR), by = "KRNR")
slots <- data.frame(observation = sort(unique(matched$observation)))
for (k in c(1, 3, 5, 7)) {
  m <- matched %>% filter(slot == k)
  slots[[paste0("LFNR", k)]] <- m$LFNR[match(slots$observation, m$observation)]
  slots[[paste0("LFNR", k + 1)]] <- m$LFNR_rest[match(slots$observation, m$observation)]
}

# c) towns without a match: use the data of their whole Kreis (slot 2)
nm <- plebiscite %>% filter(!observation %in% slots$observation) %>%
  mutate(KREIS = gsub("\u00fc", "ue", fixed = TRUE,
                      gsub("\u00df", "ss", fixed = TRUE, gsub("\u00f6", "oe", kreis2, fixed = TRUE))),
         WKR = wahlkreis)
fixes <- list(c("Duesseeldorf- Mettmann", 22, "Duesseldorf-Mettmann"), c("Esehwege", 19, "Eschwege"),
  c("Friedeberg Nm", 5, "Friedeberg"), c("Geilenkirchen-Heinsberg", 20, "Geilenkirchen /Geilenk.-Heinsbe"),
  c("Grafsch. Hohenstein", 12, "Grafschaft Hohenstein"), c("Grafsch. Schaumburg", 17, "Grafschaft Schaumburg"),
  c("Gross-Gerau", 33, "Gross Gerau"), c("Gruenberg", 8, "Gruenberg L"), c("Halle i. W", 17, "Halle"),
  c("Jerichow II", 10, "Jerichow Ii"), c("Juelieh", 20, "Juelich"), c("Koenigsberg Nm", 5, "Koenigsberg"),
  c("Mesehede", 18, "Meschede"), c("Neustadt O. S", 9, "Neustadt"), c("Rosenberg O. S.", 9, "Rosenberg"),
  c("Rotenburg (Hann.)", 15, "Rotenburg"), c("Saukt Goarshausen", 19, "Sankt Goarshausen"),
  c("Wismar", 35, "Wismar L"))
for (f in fixes) nm$KREIS[nm$KREIS == f[1] & nm$WKR == as.numeric(f[2])] <- f[3]
kn <- kreisnames %>% group_by(KREIS, WKR) %>% slice(1) %>% ungroup()
nm$LFNR2 <- kn$LFNR[match(paste(nm$KREIS, nm$WKR), paste(kn$KREIS, kn$WKR))]
# (the authors' second attempt with " L"/" S" suffixes never changes LFNR2)

plebiscite_lfnr <- bind_rows(slots, nm %>% select(observation, LFNR2))
for (k in 1:8) if (!paste0("LFNR", k) %in% names(plebiscite_lfnr)) plebiscite_lfnr[[paste0("LFNR", k)]] <- NA
plebiscite_lfnr <- plebiscite_lfnr %>% arrange(observation)

# ---- 1f. Attach census data: town first, then Restkreis, then other units --
fp <- plebiscite_lfnr
for (k in 1:8) fp <- join_update(fp, soz_pop, paste0("LFNR", k))
for (k in 1:8) fp <- join_update(fp, soz_oth, paste0("LFNR", k))

# ---- 1g. Attach plebiscite votes and earlier elections ----------------------
fp <- fp %>% inner_join(pleb_all, by = "observation") %>%
  mutate(n34gs = n34as - n34us, pc34nein = stata_div(n34nein, n34gs))
for (e in names(wahl_by_el)) for (k in 1:8) fp <- join_update(fp, wahl_by_el[[e]], paste0("LFNR", k))

fp <- fp %>% filter(observation != 129)
fp$lfnr_all <- ifelse(is.na(fp$LFNR2), fp$LFNR1, fp$LFNR2)
idmap <- corr %>% select(lfnr_all = LFNR, ID) %>% filter(!duplicated(lfnr_all))
fp <- fp %>% left_join(idmap, by = "lfnr_all")
falter_plebiscite <- fp

# =============================================================================
# STEP 2  (4_Unemployment.do): unemployment Feb 1934 / Feb 1935 (253 cities)
# =============================================================================
un <- read_excel(file.path(raw, "Unemployment/jahrbuecher_unemployment.xlsx")) %>%
  select(-absolute_unemp_numbers1932, -absolute_unemp_numbers1935, -any_of(c("name", "town"))) %>%
  rename(unemp_feb_1934 = absolute_unemp_numbers1933, unemp_feb_1935 = absolute_unemp_numbers1934) %>%
  filter(!(is.na(unemp_feb_1934) & is.na(unemp_feb_1935)))

# =============================================================================
# STEP 3  (5b_calc_distances.R + 5_Distances.do): distances in km
# =============================================================================
cities_csv <- read.csv(file.path(raw, "maps/Cities/CityCoordinates.csv"), fileEncoding = "UTF-8-BOM")
names(cities_csv)[1] <- "observation"
cities <- st_transform(st_as_sf(cities_csv, coords = c("city_long", "city_lat"), crs = 4326,
                                remove = FALSE), 31467)

read_lines <- function(path) {
  l <- st_read(path, quiet = TRUE)["geometry"]
  l <- l[st_is_valid(l), ]      # same two steps, same order as 5b_calc_distances.R
  l <- l[!st_is_empty(l), ]
  st_transform(l, st_crs(cities))
}
nearest_km <- function(lines) apply(st_distance(cities, lines), 1, min) / 1000

hw <- file.path(raw, "maps/Highways")
cities$distroad1 <- nearest_km(read_lines(file.path(hw, "Construction/stylized_construction.shp")))
cities$distroad2 <- nearest_km(read_lines(file.path(hw, "Approved/stylized_approved.shp")))
cities$distroad0 <- nearest_km(read_lines(file.path(hw, "Planned/planned_route.shp")))
cities$distroadx <- nearest_km(read_lines(file.path(hw, "Overall/All_HW.shp")))
lcp_files <- list.files(file.path(raw, "maps/LeastCostPath/LCPs"), pattern = "\\.shp$", full.names = TRUE)
cities$distlcpx <- nearest_km(do.call(rbind, lapply(lcp_files, read_lines)))
distances <- st_drop_geometry(cities) %>%
  select(observation, city_lat, city_long, starts_with("dist"))

# 5_Distances.do keeps only towns whose county ID is in the county map
county_ids <- unique(st_read(file.path(raw, "maps/Counties/county_prov.shp"), quiet = TRUE)$ID)
dist_index <- falter_plebiscite %>% filter(ID %in% county_ids) %>%
  distinct(observation) %>% left_join(distances, by = "observation")

# =============================================================================
# STEP 4  (6_Replication_dataset.do): combine and create analysis variables
# =============================================================================
d <- falter_plebiscite %>%
  left_join(un, by = "observation") %>%
  left_join(dist_index, by = "observation")

# Berlin: the census districts of Berlin are added up into one observation (179)
berlin_krnr <- c(57, 61, 65, 49, 55, 78, 79, 80, 81, 82, 83, 84)
d$Berlin <- as.integer(d$KRNR %in% berlin_krnr)
d$city_lat[d$Berlin == 1] <- 52.5200
d$city_long[d$Berlin == 1] <- 13.4050
sum_vars <- grep("^(N2|N3|C2|C3|n3)", names(d), value = TRUE)
for (v in sum_vars) d[[v]][d$observation == 179] <- sum(d[[v]][d$Berlin == 1], na.rm = TRUE)
d$name[d$observation == 179] <- "Berlin (districts with data)"
d <- d %>% filter(!(Berlin == 1 & observation != 179))

d <- d %>% mutate(
  # socio-economic controls
  bcollar33 = stata_div(C33ARBEI, C33ERWP),
  pcunemp33 = stata_div(C33ERLOS, C33ERWP),
  ind33 = stata_div(C33INDU, C33ERWP),
  lnpop33 = stata_ln(n33_pop),
  share_cath25 = stata_div(C25KATH, C25POP),
  share_jews25 = stata_div(C25JUDEN, C25POP),
  # votes: "broad" = yes votes / eligible voters (non-voters count as opposition)
  pc33nein_narrow = stata_div(n33_election_us, n33_election_as),
  pc34nein_narrow = stata_div(n34us + n34nein, n34as),
  pc33ja_narrow = 1 - pc33nein_narrow,
  pc34ja_narrow = 1 - pc34nein_narrow,
  pc33nein_broad = stata_div(n33_wb - n33_election_ja, n33_wb),
  pc34nein_broad = stata_div(n34wb - n34ja, n34wb),
  pc33ja_broad = 1 - pc33nein_broad,
  pc34ja_broad = 1 - pc34nein_broad,
  turnout_Nov33 = stata_div(n33_election_as, n33_wb) * 100,
  turnout_Aug34 = stata_div(n34as, n34wb) * 100,
  # earlier (free) elections: NSDAP share of VALID votes
  pcN245DVFP = stata_div(N245DVFP, N245GS),
  pcModerate333 = stata_div(N333SPD + N333ZX + N333DBPX, N333GS),
  pcNSDAP333 = stata_div(N333NSDA, N333GS),
  pcNSDAP309 = stata_div(N309NSDA, N309GS),
  pcNSDAP285 = stata_div(N285NSDA, N285GS),
  pcKPD333 = stata_div(N333KPD, N333GS))

# standardised vote shares (computed BEFORE the final sample restriction,
# exactly as in the authors' code)
for (v in c("pcN245DVFP", "pcNSDAP285", "pcNSDAP309", "pcNSDAP333", "pc33nein_broad",
            "pc34nein_broad", "pc33ja_broad", "pc34ja_broad", "pc33ja_narrow", "pc34ja_narrow"))
  d[[paste0(v, "_std")]] <- stata_std(d[[v]])

d <- d %>% mutate(
  diff_ja_MarNov33 = pc33ja_broad - pcNSDAP333,
  diff_ja_Nov33Aug34 = pc34ja_broad - pc33ja_broad,
  diff_ja_MarNov33_std = pc33ja_broad_std - pcNSDAP333_std,
  diff_ja_Nov33Aug34_std = pc34ja_broad_std - pc33ja_broad_std,
  diff_ja_Nov33Aug34_narr_std = pc34ja_narrow_std - pc33ja_narrow_std,
  diff_ja_Sep30Mar33_std = pcNSDAP333_std - pcNSDAP309_std,
  # distance to highways: dummies and logs
  cutroad0_km20 = as.integer(distroad0 <= 20),
  cutroad1_km20 = as.integer(distroad1 <= 20),
  cutroad2_km20 = as.integer(distroad2 <= 20),
  cutroadx_km20 = as.integer(pmin(distroad0, distroad1, distroad2) <= 20),
  cutlcpx_km20 = as.integer(distlcpx <= 20),
  ln_distroad0 = stata_ln(distroad0),
  ln_distroad1 = stata_ln(distroad1),
  ln_distroad2 = stata_ln(distroad2),
  ln_distroadx = stata_ln(distroadx),
  ln_distlcpx = stata_ln(distlcpx))

# terminal cities of the least-cost paths (excluded in the IV); names copied
# byte-for-byte from the authors' code (the data store umlauts as U+FFFD)
terminal <- c("Stkr. Aachen", "Berlin (districts with data)", "Stkr. Beuthen", "Stadt Bremen",
  "Stkr. Breslau", "Chemnitz", "Stkr. Dortmund", "Dresden", "Stkr. Duisburg-Hamborn", "Emmerich",
  "Stkr. Erfurt", "Stkr. Frankfurt a. M.", "Stkr. Frankfurt (Oder)", "Stkr. Gleiwitz",
  "Stkr. G\ufffdttingen", "Stadt Hamburg (mit Hafen)", "Stkr. Hannover", "Hof", "Karlsruhe",
  "Stkr. Kassel", "Stkr. K\ufffdln", "Stkr. K\ufffdnigsberg i. Pr.", "Leipzig", "Stkr. L\ufffdbeck",
  "M\ufffdnchen", "N\ufffdrnberg", "Passau", "Stkr. Stettin", "Stuttgart", "Ulm", "Stkr. Eisenach")
d$TerminalCity <- as.integer(d$name %in% terminal)

# change in unemployment, June 1933 (census) to Feb 1935 (Figure 7)
d <- d %>% mutate(
  pc_unemp_feb_1934 = ifelse(observation %in% c(259, 1457, 4246, 4041, 2024), NA, stata_div(unemp_feb_1934, C33ERWP)),
  pc_unemp_feb_1935 = ifelse(observation %in% c(259, 1457, 4246, 2024), NA, stata_div(unemp_feb_1935, C33ERWP)),
  delta_u_Feb34_Feb35 = pc_unemp_feb_1935 - pc_unemp_feb_1934,
  delta_u_June33_Feb35 = pc_unemp_feb_1935 - pcunemp33)

# district fixed effects: 77 Regierungsbezirke (Wahlkreis x RegBez)
d <- d %>% mutate(Regierungsbezirk = ifelse(is.na(WKR) | is.na(REGBEZ), NA,
                                            as.integer(factor(paste(WKR, REGBEZ)))))

# final sample, as in the authors' code
H2H <- d %>%
  filter(!is.na(diff_ja_Nov33Aug34_std), !is.na(cutroad1_km20), !is.na(lnpop33),
         !is.na(pcunemp33), !is.na(pc33ja_broad_std)) %>%
  arrange(observation) %>%
  select(observation, name, ID, KRNR, WKR, REGBEZ, Regierungsbezirk, TerminalCity,
         city_lat, city_long,
         distroad0, distroad1, distroad2, distroadx, distlcpx,
         ln_distroad0, ln_distroad1, ln_distroad2, ln_distroadx, ln_distlcpx,
         cutroad0_km20, cutroad1_km20, cutroad2_km20, cutroadx_km20, cutlcpx_km20,
         diff_ja_Nov33Aug34_std, diff_ja_Nov33Aug34, diff_ja_MarNov33_std, diff_ja_MarNov33,
         diff_ja_Sep30Mar33_std, diff_ja_Nov33Aug34_narr_std,
         pc33ja_broad, pc34ja_broad, pc33ja_broad_std, pc34ja_broad_std,
         pcNSDAP309, pcNSDAP333, pcNSDAP309_std, pcNSDAP333_std, pcNSDAP285, pcN245DVFP,
         pcModerate333, pcKPD333, turnout_Nov33, turnout_Aug34,
         n33_pop, lnpop33, pcunemp33, bcollar33, ind33, share_cath25, share_jews25,
         unemp_feb_1934, unemp_feb_1935, delta_u_June33_Feb35, delta_u_Feb34_Feb35)

saveRDS(H2H, "data/H2H_analysis_R.rds")
write_dta(H2H %>% mutate(name = iconv(name, "UTF-8", "UTF-8", sub = "?")), "data/H2H_analysis_R.dta")
write.csv(H2H, "data/H2H_analysis_R.csv", row.names = FALSE)

cat("Analysis dataset built:", nrow(H2H), "towns (paper: 3,231)\n")
