## ============================================================
## 01_data_collection.R
## Technological Unemployment in Latin America Revisited
## Aguilera & Ramos Barrera (2026)
##
## Purpose: Download and assemble the panel dataset from
##   - ILO ILOSTAT (unemployment, wages, LFPR, formality)
##   - UNESCO UIS  (S&T / R&D spending, education spending)
##   - World Bank WDI (GDPpc, trade, FDI)
##   - ECLAC CEPALSTAT (minimum wages)
##   - IFR (robot density — must be purchased separately)
##   - OECD AI Policy Observatory (AI index component)
##
## Output: data/processed/panel_merged.csv
## ============================================================

## ── Dependencies ─────────────────────────────────────────────
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  tidyverse,    # data wrangling
  WDI,          # World Bank API
  ilostat,      # ILO ILOSTAT API (package: Rilostat)
  readxl,       # Excel files (IFR, ECLAC)
  janitor,      # clean_names()
  countrycode,  # ISO codes
  here          # relative paths
)

## ── Country list (extending Aguilera & Ramos 2016) ───────────
COUNTRIES <- c(
  "ARG", "BRA", "COL", "CRI", "MEX", "PAN", "URY",  # original 7
  "CHL", "PER"                                         # added 2
)

YEARS <- 1996:2024

## ── 1. ILO ILOSTAT ──────────────────────────────────────────
# Requires package: Rilostat  (install.packages("Rilostat"))
# install.packages("Rilostat")

get_ilo_data <- function() {
  message("Downloading ILO data...")

  # Unemployment rate (harmonised)
  une <- get_ilostat(
    id    = "UNE_TUNE_NOC_RT_A",
    time_format = "num",
    filters = list(ref_area = COUNTRIES, time = YEARS)
  ) |>
    select(ref_area, time, obs_value) |>
    rename(iso3c = ref_area, year = time, unemp_rate = obs_value)

  # Labour force participation rate
  lfpr <- get_ilostat(
    id    = "EAP_TEAP_SEX_AGE_RT_A",
    filters = list(ref_area = COUNTRIES, sex = "SEX_T", classif1 = "AGE_AGGREGATE_TOTAL")
  ) |>
    select(ref_area, time, obs_value) |>
    rename(iso3c = ref_area, year = time, lfpr = obs_value)

  # Real monthly wage (all employees)
  wage <- get_ilostat(
    id    = "EAR_XTJB_SEX_ECO_CUR_NB_A",
    filters = list(ref_area = COUNTRIES, sex = "SEX_T")
  ) |>
    select(ref_area, time, obs_value) |>
    rename(iso3c = ref_area, year = time, real_wage = obs_value)

  # Formal employment share (employees as % total employment)
  formal <- get_ilostat(
    id    = "EMP_TEMP_SEX_STE_NB_A",
    filters = list(ref_area = COUNTRIES, sex = "SEX_T",
                   classif1 = "STE_AGGREGATE_EES")
  ) |>
    select(ref_area, time, obs_value) |>
    rename(iso3c = ref_area, year = time, formal_emp_share = obs_value)

  list(une = une, lfpr = lfpr, wage = wage, formal = formal)
}

## ── 2. World Bank WDI ────────────────────────────────────────
get_wdi_data <- function() {
  message("Downloading World Bank WDI data...")

  wdi_raw <- WDI(
    country   = COUNTRIES,
    indicator = c(
      gdppc         = "NY.GDP.PCAP.KD",   # GDPpc constant 2015 USD
      trade_open    = "NE.TRD.GNFS.ZS",   # Trade (% GDP)
      fdi_pct       = "BX.KLT.DINV.WD.GD.ZS", # FDI inflows (% GDP)
      edu_pct_gdp   = "SE.XPD.TOTL.GD.ZS" # Education spending (% GDP)
    ),
    start = min(YEARS),
    end   = max(YEARS),
    extra = FALSE
  ) |>
    clean_names() |>
    mutate(iso3c = countrycode(country, "country.name", "iso3c")) |>
    select(iso3c, year, gdppc, trade_open, fdi_pct, edu_pct_gdp)

  wdi_raw
}

## ── 3. UNESCO UIS — R&D Spending ────────────────────────────
## Manual download required from:
## https://uis.unesco.org/en/bulk-data-download
## File: SDG_DATA_NATIONAL.csv — indicator GERD_GDP
##
get_unesco_data <- function(path = here("data/raw/UNESCO_GERD.csv")) {
  if (!file.exists(path)) {
    stop(paste(
      "UNESCO data not found at", path,
      "\nDownload from: https://uis.unesco.org/en/bulk-data-download",
      "\nFilter for indicator GERD_GDP and save as", path
    ))
  }

  read_csv(path, show_col_types = FALSE) |>
    clean_names() |>
    filter(indicator_id == "GERD_GDP") |>
    mutate(iso3c = countrycode(country_id, "iso3c", "iso3c")) |>
    filter(iso3c %in% COUNTRIES, year %in% YEARS) |>
    select(iso3c, year, st_pct_gdp = value)
}

## ── 4. ECLAC — Minimum Wages ─────────────────────────────────
## Download from CEPALSTAT:
## https://statistics.cepal.org/portal/cepalstat/
## Table: "Salario Mínimo Real" (Real minimum wage index, 2010=100)
##
get_eclac_wages <- function(path = here("data/raw/ECLAC_minwage.xlsx")) {
  if (!file.exists(path)) {
    stop(paste(
      "ECLAC minimum wage data not found at", path,
      "\nDownload from CEPALSTAT (Real Minimum Wage, base 2010=100)"
    ))
  }

  read_excel(path) |>
    pivot_longer(-country, names_to = "year", values_to = "min_wage_idx") |>
    mutate(
      year  = as.integer(year),
      iso3c = countrycode(country, "country.name", "iso3c")
    ) |>
    filter(iso3c %in% COUNTRIES, year %in% YEARS) |>
    select(iso3c, year, min_wage_idx)
}

## ── 5. IFR — Robot Density ───────────────────────────────────
## The IFR Statistical Yearbook is a commercial publication.
## Access via institutional subscription:
## https://ifr.org/ifr-statistical-yearbook
##
## Expected format after manual extraction:
## columns: iso3c, year, robots_total, manuf_employment
## robot_density = robots_total / (manuf_employment / 10000)
##
get_ifr_data <- function(path = here("data/raw/IFR_robots.xlsx")) {
  if (!file.exists(path)) {
    warning(paste(
      "IFR robot data not found at", path,
      "\nCreate a placeholder with zeros. For actual data see",
      "https://ifr.org/ifr-statistical-yearbook"
    ))
    # Return zero-filled placeholder
    return(
      expand_grid(iso3c = COUNTRIES, year = 2004:2024) |>
        mutate(robot_density = 0, pre2004_flag = 1)
    )
  }

  read_excel(path) |>
    clean_names() |>
    mutate(
      iso3c          = countrycode(country, "country.name", "iso3c"),
      robot_density  = robots_total / (manuf_employment / 10000),
      pre2004_flag   = 0L
    ) |>
    filter(iso3c %in% COUNTRIES, year %in% YEARS) |>
    select(iso3c, year, robot_density, pre2004_flag) |>
    bind_rows(
      expand_grid(iso3c = COUNTRIES, year = 1996:2003) |>
        mutate(robot_density = 0, pre2004_flag = 1L)
    )
}

## ── 6. AI Adoption Index ─────────────────────────────────────
## Component 1: OECD AI Policy Observatory — AI strategy score
## https://oecd.ai/en/dashboards/policy-areas/National-AI-strategies-and-programmes
##
## Component 2: LinkedIn Workforce Insights (limited availability)
##   AI skills penetration (% workers with AI skill, by country)
##
## Component 3: World Bank GovTech Radar (government AI investment)
##
## For now: construct from OECD component only (0-4 scale per country-year)
## Manual data entry or scrape from OECD website
##
get_ai_index <- function(path = here("data/raw/OECD_AI_strategy.csv")) {
  if (!file.exists(path)) {
    warning("OECD AI strategy data not found. Generating zero placeholder.")
    return(
      expand_grid(iso3c = COUNTRIES, year = YEARS) |>
        mutate(ai_strategy_score = NA_real_, ai_index = NA_real_)
    )
  }

  ai_raw <- read_csv(path, show_col_types = FALSE) |>
    clean_names() |>
    mutate(iso3c = countrycode(country, "country.name", "iso3c")) |>
    filter(iso3c %in% COUNTRIES, year %in% YEARS)

  # Standardize to mean 0, SD 1
  ai_raw |>
    mutate(ai_index = as.numeric(scale(ai_strategy_score))) |>
    select(iso3c, year, ai_strategy_score, ai_index)
}

## ── 7. Merge all datasets ────────────────────────────────────
build_panel <- function() {
  message("Building merged panel...")

  ilo   <- get_ilo_data()
  wdi   <- get_wdi_data()
  une   <- ilo$une
  lfpr  <- ilo$lfpr
  wage  <- ilo$wage
  formal <- ilo$formal
  un_st <- get_unesco_data()
  eclac <- get_eclac_wages()
  ifr   <- get_ifr_data()
  ai    <- get_ai_index()

  panel <- expand_grid(iso3c = COUNTRIES, year = YEARS) |>
    left_join(une,    by = c("iso3c", "year")) |>
    left_join(lfpr,   by = c("iso3c", "year")) |>
    left_join(wage,   by = c("iso3c", "year")) |>
    left_join(formal, by = c("iso3c", "year")) |>
    left_join(wdi,    by = c("iso3c", "year")) |>
    left_join(un_st,  by = c("iso3c", "year")) |>
    left_join(eclac,  by = c("iso3c", "year")) |>
    left_join(ifr,    by = c("iso3c", "year")) |>
    left_join(ai,     by = c("iso3c", "year")) |>
    mutate(
      # Log transformations (matching 2016 paper convention)
      log_gdppc      = log(gdppc),
      log_min_wage   = log(min_wage_idx + 1),
      log_real_wage  = log(real_wage + 1),
      # COVID dummy
      covid          = as.integer(year == 2020),
      # Sub-era indicators
      era            = case_when(
        year <= 2011  ~ "Era1_pre2012",
        year <= 2021  ~ "Era2_robot",
        TRUE          ~ "Era3_genAI"
      ),
      # Country groups (matching 2016 paper's GDPpc split)
      high_gdppc     = as.integer(iso3c %in% c("ARG", "BRA", "MEX", "URY", "CHL"))
    )

  # Write to processed
  output_path <- here("data/processed/panel_merged.csv")
  write_csv(panel, output_path)
  message("Panel saved to ", output_path)
  message("Dimensions: ", nrow(panel), " rows x ", ncol(panel), " cols")
  message("Missing values per key variable:")
  panel |>
    select(unemp_rate, robot_density, st_pct_gdp, gdppc, min_wage_idx) |>
    summarise(across(everything(), ~sum(is.na(.)))) |>
    print()

  invisible(panel)
}

## ── Run ──────────────────────────────────────────────────────
if (!interactive()) {
  panel <- build_panel()
}
