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
##   - UN Comtrade (robot imports proxy — FREE fallback for IFR)
##   - OECD AI Policy Observatory (AI index component)
##
## Robot density strategy (in order of preference):
##   1. IFR data  → data/raw/IFR_robots.xlsx  (paid, most accurate)
##   2. Comtrade  → downloaded automatically via API  (free proxy)
##   3. Zeros     → placeholder if both unavailable
##
## Comtrade proxy methodology:
##   HS 847950 = "Industrial robots, not elsewhere specified"
##   Proxy = cumulative robot imports (USD) / manufacturing employment
##   Validated against IFR density in Leigh & Kraft (2018) and
##   similar papers using import-based robot exposure measures.
##
## Comtrade API key: register free at comtradeplus.un.org
##   Set env var:  Sys.setenv(COMTRADE_PRIMARY = "your_key_here")
##   Or store in:  ~/.Renviron  as  COMTRADE_PRIMARY=your_key_here
##
## Output: data/processed/panel_merged.csv
## ============================================================

## ── Dependencies ─────────────────────────────────────────────
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  tidyverse,    # data wrangling
  WDI,          # World Bank API
  ilostat,      # ILO ILOSTAT API (package: Rilostat)
  comtradr,     # UN Comtrade API  (>= 1.0.0 for Comtrade+)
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

## ── 5b. UN Comtrade — Robot Import Proxy (FREE fallback) ─────
##
## HS codes used:
##   847950  Industrial robots, n.e.s. (primary — most precise)
##   847989  Other machines/appliances (supplementary)
##
## API registration (free):
##   1. Go to comtradeplus.un.org
##   2. Register for a free account
##   3. Generate a Primary API key under "My Profile"
##   4. Add to ~/.Renviron:  COMTRADE_PRIMARY=<your_key>
##   5. Restart R
##
## Free tier limits: 500 requests/hour, 250 rows/call.
## This function batches requests by country to stay within limits.
##
get_comtrade_robot_proxy <- function(
    years     = 2000:2023,           # Comtrade+ coverage starts ~1990
    hs_codes  = c("847950", "847989"),
    cache_path = here("data/raw/comtrade_robots_cache.csv")
) {
  ## ── Check for API key ───────────────────────────────────────
  api_key <- Sys.getenv("COMTRADE_PRIMARY")
  if (nchar(api_key) == 0) {
    message(
      "\n[Comtrade] No API key found.\n",
      "  Register free at comtradeplus.un.org\n",
      "  Then add to ~/.Renviron:  COMTRADE_PRIMARY=<your_key>\n",
      "  Falling back to zero placeholder for robot proxy.\n"
    )
    return(make_robot_placeholder(years))
  }

  ## ── Use cached download if available ────────────────────────
  if (file.exists(cache_path)) {
    message("[Comtrade] Loading from cache: ", cache_path)
    raw <- read_csv(cache_path, show_col_types = FALSE)
    return(process_comtrade(raw, years))
  }

  ## ── Comtrade reporter codes (M49 numeric) ───────────────────
  ## comtradr uses ISO3C; the package translates internally.
  reporters <- COUNTRIES   # ISO3C codes defined globally above

  ## ── Download in country batches (rate-limit safety) ─────────
  message("[Comtrade] Downloading robot import data (HS 847950, 847989)...")
  message("           This may take 2-5 minutes due to API rate limits.")

  raw_list <- vector("list", length(reporters))

  for (i in seq_along(reporters)) {
    ctry <- reporters[i]
    message("  Fetching: ", ctry, " (", i, "/", length(reporters), ")")

    result <- tryCatch(
      ct_get_data(
        reporter      = ctry,
        partner       = "World",
        flow_direction = "import",
        commodity_code = hs_codes,
        start_date    = min(years),
        end_date      = max(years),
        freq           = "A",          # annual
        verbose        = FALSE
      ),
      error = function(e) {
        message("    Warning: ", ctry, " failed — ", conditionMessage(e))
        NULL
      }
    )

    raw_list[[i]] <- result

    ## Respect free-tier rate limit: 500 req/hour → ~7 sec/request
    if (i < length(reporters)) Sys.sleep(8)
  }

  raw <- bind_rows(Filter(Negate(is.null), raw_list))

  if (nrow(raw) == 0) {
    message("[Comtrade] No data returned. Check API key and country codes.")
    return(make_robot_placeholder(years))
  }

  ## Cache the raw download
  write_csv(raw, cache_path)
  message("[Comtrade] Raw data cached to: ", cache_path)

  process_comtrade(raw, years)
}

## Internal: process raw Comtrade download into robot proxy ───
process_comtrade <- function(raw, years) {
  ## comtradr v1.0+ column names: reporter_iso, period, primary_value, ...
  raw |>
    clean_names() |>
    filter(flow_desc == "Import" | flow_code == "M") |>
    transmute(
      iso3c        = reporter_iso,
      year         = as.integer(period),
      robot_import_usd = primary_value   # current USD
    ) |>
    filter(iso3c %in% COUNTRIES, year %in% years) |>
    ## Sum across HS codes (847950 + 847989) per country-year
    group_by(iso3c, year) |>
    summarise(robot_import_usd = sum(robot_import_usd, na.rm = TRUE),
              .groups = "drop") |>
    ## Normalize: cumulative stock proxy (sum of imports to date)
    ## This approximates operational stock under a 10-year depreciation
    ## assumption (standard in robot-stock literature, e.g., Graetz 2018)
    arrange(iso3c, year) |>
    group_by(iso3c) |>
    mutate(
      robot_import_stock = accumulate(
        robot_import_usd,
        .f = function(stock, imports) stock * 0.9 + imports  # 10% depreciation
      )
    ) |>
    ungroup() |>
    ## Per-capita normalisation is done in build_panel() after merging
    ## with manufacturing employment from WDI
    select(iso3c, year, robot_import_usd, robot_import_stock)
}

## Internal: zero placeholder ─────────────────────────────────
make_robot_placeholder <- function(years) {
  expand_grid(iso3c = COUNTRIES, year = years) |>
    mutate(robot_import_usd = NA_real_, robot_import_stock = NA_real_)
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

  ilo    <- get_ilo_data()
  wdi    <- get_wdi_data()
  un_st  <- get_unesco_data()
  eclac  <- get_eclac_wages()
  ifr    <- get_ifr_data()          # preferred: returns zeros if file absent
  ct     <- get_comtrade_robot_proxy()  # fallback: downloads via API
  ai     <- get_ai_index()

  ## ── Determine robot measure to use ──────────────────────────
  ## Priority: IFR file > Comtrade proxy > zeros
  ifr_available <- file.exists(here("data/raw/IFR_robots.xlsx"))

  if (ifr_available) {
    message("[Robot measure] Using IFR data (most accurate).")
    robot_data  <- ifr |> select(iso3c, year, robot_density, pre2004_flag)
    robot_source <- "IFR"
  } else if (!all(is.na(ct$robot_import_stock))) {
    message("[Robot measure] IFR not found — using UN Comtrade import proxy.")
    ## Normalise cumulative import stock by manufacturing employment
    ## Manufacturing employment: WDI indicator SL.IND.EMPL.ZS * labor force
    manuf_emp <- WDI(
      country   = COUNTRIES,
      indicator = c(manuf_emp_pct = "SL.IND.EMPL.ZS",
                    labor_force   = "SL.TLF.TOTL.IN"),
      start     = 2000, end = 2024, extra = FALSE
    ) |>
      clean_names() |>
      mutate(
        iso3c      = countrycode(country, "country.name", "iso3c"),
        manuf_empl = manuf_emp_pct / 100 * labor_force
      ) |>
      select(iso3c, year, manuf_empl)

    robot_data <- ct |>
      left_join(manuf_emp, by = c("iso3c", "year")) |>
      mutate(
        ## Proxy density: stock (USD) per worker — standardised later
        ## Units differ from IFR (USD/worker vs robots/10k workers)
        ## Flag clearly in paper as a proxy measure
        robot_density   = robot_import_stock / (manuf_empl / 10000),
        robot_density   = if_else(is.finite(robot_density), robot_density, NA_real_),
        pre2004_flag    = as.integer(year < 2004)
      ) |>
      bind_rows(
        expand_grid(iso3c = COUNTRIES, year = 1996:1999) |>
          mutate(robot_density = 0, pre2004_flag = 1L)
      ) |>
      select(iso3c, year, robot_density, robot_import_usd, robot_import_stock,
             pre2004_flag)
    robot_source <- "Comtrade_proxy"
  } else {
    message("[Robot measure] Neither IFR nor Comtrade available — using zeros.")
    robot_data   <- expand_grid(iso3c = COUNTRIES, year = YEARS) |>
      mutate(robot_density = 0, pre2004_flag = 1L)
    robot_source <- "placeholder"
  }

  message("[Robot measure source: ", robot_source, "]")

  ## ── Build balanced skeleton and merge ───────────────────────
  panel <- expand_grid(iso3c = COUNTRIES, year = YEARS) |>
    left_join(ilo$une,    by = c("iso3c", "year")) |>
    left_join(ilo$lfpr,   by = c("iso3c", "year")) |>
    left_join(ilo$wage,   by = c("iso3c", "year")) |>
    left_join(ilo$formal, by = c("iso3c", "year")) |>
    left_join(wdi,        by = c("iso3c", "year")) |>
    left_join(un_st,      by = c("iso3c", "year")) |>
    left_join(eclac,      by = c("iso3c", "year")) |>
    left_join(robot_data, by = c("iso3c", "year")) |>
    left_join(ai,         by = c("iso3c", "year")) |>
    mutate(
      ## Log transformations (matching 2016 paper convention)
      log_gdppc     = log(gdppc),
      log_min_wage  = log(min_wage_idx + 1),
      log_real_wage = log(real_wage + 1),
      ## Robot density: standardise when using Comtrade proxy so
      ## coefficients remain comparable across specifications
      robot_density_std = as.numeric(scale(robot_density)),
      ## COVID dummy
      covid         = as.integer(year == 2020),
      ## Sub-era indicators
      era = case_when(
        year <= 2011 ~ "Era1_pre2012",
        year <= 2021 ~ "Era2_robot",
        TRUE         ~ "Era3_genAI"
      ),
      ## Income groups (matching 2016 paper split)
      high_gdppc    = as.integer(iso3c %in% c("ARG", "BRA", "MEX", "URY", "CHL")),
      ## Record which robot source was used (for paper footnote)
      robot_source  = robot_source
    )

  ## ── Save ─────────────────────────────────────────────────────
  output_path <- here("data/processed/panel_merged.csv")
  write_csv(panel, output_path)
  message("Panel saved to: ", output_path)
  message("Dimensions: ", nrow(panel), " rows x ", ncol(panel), " cols")

  ## ── Missingness report ───────────────────────────────────────
  message("\nMissingness per key variable:")
  panel |>
    select(unemp_rate, robot_density, st_pct_gdp, gdppc,
           min_wage_idx, ai_index) |>
    summarise(across(everything(), ~sum(is.na(.)))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "n_missing") |>
    mutate(pct_missing = round(100 * n_missing / nrow(panel), 1)) |>
    print(n = Inf)

  invisible(panel)
}

## ── Run ──────────────────────────────────────────────────────
if (!interactive()) {
  panel <- build_panel()
}
