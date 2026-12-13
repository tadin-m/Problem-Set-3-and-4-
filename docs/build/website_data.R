# =============================================================================
# Website data for the PS4 site: creates docs/data.js
#
# Separate from the replication code: it does not change anything in R/ or output/.
# It re-uses the replication's functions and the soybean extension (R/14_extension.R)
# and collects every number shown on the website:
#   - yearly coefficients 2012-2021 for three exposure indices (all industries,
#     excluding soybeans, soybeans only)
#   - Table 1 (2021) of the paper
#   - exposure by microregion for the map: China's tariffs (all industries, excluding
#     soybeans, soybeans only) and US tariffs; standardized, plus a flag for raw zero
#   - the replication check: every Table 1 coefficient of the paper next to ours
#
# How to run (from the repository root, after R/00_master.R has run once):
#   source("docs/build/website_data.R")
# Output: docs/data.js and docs/build/munic_to_microreg.csv (used by build_map_shapes.py)
# =============================================================================

suppressPackageStartupMessages({
  library(haven); library(readxl); library(readr); library(dplyr); library(tidyr)
  library(sandwich); library(lmtest); library(jsonlite)
})
source("R/functions.R")
source("R/14_extension.R")   # rebuilds the three exposure versions (objects: versions, terms_base, w, SOY)

df  <- load_proc("analysis_dataset")
us  <- load_proc("RTW") %>% select(microreg, US = RTR_TW_US_Total)
ctrl <- "fem + hs_comp + young + GDP + share_agric + factor(uf)"
cluster_test <- function(fit, d, term) {
  G <- length(unique(d$mesoreg))
  coeftest(fit, vcov. = vcovCL(fit, cluster = ~ mesoreg, type = "HC1"), df = G - 1)[term, , drop = FALSE]
}

# ---- 1) Exposure by microregion: standardized values and raw zeros ---------------------
exp <- versions[["(1) Baseline"]] %>% select(microreg, all_industries = CH) %>%
  left_join(versions[["(4) Without soybeans"]] %>% select(microreg, without_soybeans = CH), by = "microreg") %>%
  left_join(versions[["(5) Soybeans only"]]    %>% select(microreg, soybeans_only = CH),    by = "microreg")
raw_rtw <- function(keep) terms_base %>% filter(keep(CNAE20)) %>% group_by(microreg) %>%
  summarise(CH = sum0(CH), .groups = "drop") %>% right_join(distinct(w, microreg), by = "microreg") %>%
  mutate(CH = replace_na(CH, 0))
exp <- exp %>%
  left_join(raw_rtw(function(i) TRUE)     %>% rename(raw_all = CH),         by = "microreg") %>%
  left_join(raw_rtw(function(i) i != SOY) %>% rename(raw_without_soy = CH), by = "microreg") %>%
  left_join(raw_rtw(function(i) i == SOY) %>% rename(raw_soy_only = CH),    by = "microreg")

# ---- 2) Yearly coefficients for the three exposure versions -------------------------------
vers <- c(all = "all_industries", without_soy = "without_soybeans", soy_only = "soybeans_only")
yearly <- bind_rows(lapply(names(vers), function(v) {
  rtw <- exp %>% select(microreg, CH = all_of(vers[[v]])) %>% left_join(us, by = "microreg")
  bind_rows(lapply(sort(setdiff(unique(df$year), 2016)), function(y) {
    bind_rows(lapply(c(employment = "d_employ", wage = "d_remdezr"), function(o) {
      d   <- df %>% filter(year == y) %>% select(-RTR_TW_CH_Total, -RTR_TW_US_Total) %>% inner_join(rtw, by = "microreg")
      ct  <- cluster_test(lm(as.formula(paste(o, "~ CH + US +", ctrl)), data = d), d, c("CH", "US"))
      tibble(term = c("CH", "US"), b = ct[, 1], se = ct[, 2], p = ct[, 4])
    }), .id = "outcome") %>% mutate(year = y)
  })) %>% mutate(version = v)
}))

# checks: "all industries" equals Table 1 (panels A2/B2) and 2021 equals Table 2
t1 <- read_csv(file.path(TABLES, "table1_long.csv"), show_col_types = FALSE)
chk <- yearly %>% filter(version == "all", term == "CH") %>%
  inner_join(t1 %>% filter(panel %in% c("A2", "B2"), term == "RTR_TW_CH_Total") %>%
               mutate(outcome = ifelse(panel == "A2", "employment", "wage")), by = c("outcome", "year"))
stopifnot(nrow(chk) == 18, max(abs(chk$b - chk$estimate)) < 1e-10)

# ---- 3) Table 1 (2021), columns (1)-(4) -------------------------------------------------
table1 <- t1 %>% filter(year == 2021, panel %in% c("A1", "A2", "B1", "B2")) %>%
  transmute(panel, term = ifelse(term == "RTR_TW_CH_Total", "CH", "US"), b = estimate, se, p)

# ---- 5) Map values with names -------------------------------------------------------------
dtb <- read_excel_safe(file.path(CORR, "RELATORIO_DTB_BRASIL_MUNICIPIO.xls"))
names_mr <- dtb %>% transmute(microreg = as.numeric(paste0(UF, `Microrregião Geográfica`)),
                              name = `Nome_Microrregião`, state = Nome_UF) %>% distinct()
map <- exp %>% left_join(names_mr, by = "microreg") %>%
  transmute(id = microreg, name, state,
            all = round(all_industries, 3), without_soy = round(without_soybeans, 3), soy_only = round(soybeans_only, 3),
            zero_all = raw_all == 0, zero_without_soy = raw_without_soy == 0, zero_soy_only = raw_soy_only == 0) %>%
  left_join(us %>% transmute(id = microreg, us = round(US, 3)), by = "id") %>%
  left_join(terms_base %>% group_by(microreg) %>% summarise(raw_us = sum0(US), .groups = "drop") %>%
              right_join(distinct(w, microreg), by = "microreg") %>%
              transmute(id = microreg, zero_us = replace_na(raw_us, 0) == 0), by = "id")
stopifnot(nrow(map) == 558, !anyNA(map$name), !anyNA(map$us))
# the US measure is the authors' (08_rtw.R); the paper reports a correlation of -0.35 with China's
message("Correlation of China and US exposure across microregions: ", round(cor(map$all, map$us), 3))
write_csv(load_proc("munic") %>% select(munic, microreg), file.path("docs", "build", "munic_to_microreg.csv"))

# ---- 6b) Replication check: paper's published Table 1 vs our replication ------------------
# Paper values typed in from the published article (JIE 161, 104249, Table 1),
# columns t = 2021, 2020, 2019, 2018, 2017, 2015, 2014, 2013, 2012.
paper_years <- c(2021, 2020, 2019, 2018, 2017, 2015, 2014, 2013, 2012)
paper <- list(
  A1_CH = list(b = c(.021, .023, .020, .018, .008, .012, .004, -.000, .004), se = c(.009, .008, .008, .012, .005, .009, .009, .010, .016), st = c("*", "**", "*", "", "", "", "", "", "")),
  A2_CH = list(b = c(.021, .023, .019, .016, .008, .011, .005, .001, .008), se = c(.009, .008, .008, .012, .006, .010, .009, .011, .016), st = c("*", "**", "*", "", "", "", "", "", "")),
  A2_US = list(b = c(.001, -.002, -.006, -.006, -.002, -.006, .005, .005, .018), se = c(.006, .007, .006, .006, .004, .004, .007, .009, .010), st = rep("", 9)),
  A3_CH = list(b = c(.021, .023, .020, .018, .009, .010, .002, -.002, .004), se = c(.009, .008, .008, .012, .005, .009, .009, .010, .016), st = c("*", "**", "**", "", "", "", "", "", "")),
  B1_CH = list(b = c(.023, .025, .028, .020, .013, .014, .001, -.006, .008), se = c(.011, .011, .010, .012, .008, .011, .011, .011, .018), st = c("*", "*", "**", "", "", "", "", "", "")),
  B2_CH = list(b = c(.023, .023, .026, .019, .012, .012, .001, -.006, .009), se = c(.011, .011, .011, .012, .008, .012, .012, .012, .019), st = c("*", "*", "*", "", "", "", "", "", "")),
  B2_US = list(b = c(-.001, -.006, -.010, -.006, -.003, -.007, .002, -.004, .005), se = c(.009, .009, .008, .006, .005, .005, .008, .010, .011), st = rep("", 9)),
  B3_CH = list(b = c(.023, .024, .028, .020, .013, .012, -.001, -.008, .007), se = c(.011, .011, .010, .012, .008, .011, .011, .011, .018), st = c("*", "*", "**", "", "", "", "", "", ""))
)
star <- function(p) ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))
replication <- bind_rows(lapply(names(paper), function(k) {
  pn <- sub("_.*", "", k); tm <- sub(".*_", "", k)
  ours <- t1 %>% filter(panel == pn, term == paste0("RTR_TW_", tm, "_Total")) %>% select(year, estimate, se, p)
  tibble(panel = pn, term = tm, year = paper_years, paper_b = paper[[k]]$b, paper_se = paper[[k]]$se, paper_st = paper[[k]]$st) %>%
    left_join(ours, by = "year") %>%
    transmute(panel, term, year, paper_b, paper_se, paper_st, ours_b = round(estimate, 6), ours_se = round(se, 6), ours_st = star(p))
}))
stopifnot(nrow(replication) == 72, !anyNA(replication$ours_b))

# ---- 7) Write docs/data.js ------------------------------------------------------------------
r4 <- function(x) x %>% mutate(across(c(b, se), ~ round(.x, 6)), p = signif(p, 4))   # full precision: the page does the rounding once
site <- list(yearly = r4(yearly), table1 = r4(table1), map = map, replication = replication)
writeLines(c("// Created by docs/build/website_data.R - do not edit by hand.",
             paste0("window.SITE_DATA = ", toJSON(site, dataframe = "rows", digits = NA), ";")),
           file.path("docs", "data.js"), useBytes = TRUE)
message("Website data written to docs/data.js")
