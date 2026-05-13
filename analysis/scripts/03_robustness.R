## ============================================================
## 03_robustness.R
## Robustness checks required for Q1 journal submission
## ============================================================

pacman::p_load(tidyverse, fixest, did, here, modelsummary)

panel     <- read_csv(here("data/processed/panel_merged.csv"), show_col_types = FALSE)
panel_did <- read_csv(here("data/processed/panel_did.csv"),   show_col_types = FALSE)

## ── R1: Sun-Abraham stacked DiD ──────────────────────────────
sa_unemp <- feols(
  unemp_rate ~ sunab(cohort_year, year) + log_gdppc + log_min_wage + covid |
               iso3c + year,
  data    = panel_did,
  cluster = ~iso3c
)
iplot(sa_unemp, main = "Sun-Abraham: Robot Threshold and Unemployment")

## ── R2: Drop Brazil (outlier in S&T) ─────────────────────────
no_bra <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + log_gdppc + log_min_wage + covid |
               iso3c + year,
  data    = filter(panel, iso3c != "BRA"),
  cluster = c("iso3c", "year")
)

## ── R3: Alternative thresholds for treatment (P25 and P75) ───
for (pctile in c(0.25, 0.75)) {
  threshold_name <- paste0("p", pctile * 100)
  robot_threshold <- panel |>
    filter(year >= 2004) |>
    group_by(year) |>
    summarise(thresh = quantile(robot_density, pctile, na.rm = TRUE), .groups = "drop")

  cohort_alt <- panel |>
    filter(year >= 2004) |>
    left_join(robot_threshold, by = "year") |>
    filter(robot_density > thresh) |>
    group_by(iso3c) |>
    summarise(cohort_year = min(year), .groups = "drop")

  panel_alt <- panel |>
    left_join(cohort_alt, by = "iso3c") |>
    mutate(cohort_year = replace_na(cohort_year, 0),
           iso3c_int   = as.integer(factor(iso3c)))

  cs_alt <- att_gt(
    yname         = "unemp_rate",
    tname         = "year",
    idname        = "iso3c_int",
    gname         = "cohort_year",
    data          = panel_alt,
    control_group = "nevertreated",
    allow_unbalanced_panel = TRUE
  )
  cat("\nRobustness", threshold_name, "threshold:\n")
  print(summary(aggte(cs_alt, type = "simple")))
}

## ── R4: Placebo treatment date (t* - 5 years) ────────────────
panel_placebo <- panel_did |>
  mutate(cohort_year_placebo = if_else(cohort_year > 0, cohort_year - 5L, 0L))

cs_placebo <- att_gt(
  yname         = "unemp_rate",
  tname         = "year",
  idname        = "iso3c_int",
  gname         = "cohort_year_placebo",
  data          = panel_placebo |> mutate(iso3c_int = as.integer(factor(iso3c))),
  control_group = "nevertreated",
  allow_unbalanced_panel = TRUE
)
cat("\n=== Placebo (t* - 5) ATT ===\n")
summary(aggte(cs_placebo, type = "simple"))

## ── R5: Wild cluster bootstrap (few-cluster inference) ───────
# Use boot_type = "wild" in feols for 9-cluster setting
wbs_unemp <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + ai_index +
               log_gdppc + log_min_wage + trade_open + covid |
               iso3c + year,
  data      = panel,
  cluster   = ~iso3c,
  boot_type = "wild",
  reps      = 999,
  seed      = 42
)
summary(wbs_unemp)

msummary(
  list("No Brazil"       = no_bra,
       "Wild Bootstrap"  = wbs_unemp),
  output = here("tables/tabA1_robustness.tex"),
  stars  = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  title  = "Robustness Checks",
  notes  = "See text for details of each robustness specification."
)
cat("Robustness table saved.\n")
