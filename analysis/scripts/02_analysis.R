## ============================================================
## 02_analysis.R
## Technological Unemployment in Latin America Revisited
## Aguilera & Ramos Barrera (2026)
##
## Purpose: Main empirical analysis
##   1. Replication of Aguilera & Ramos (2016) probit
##   2. Two-way FE baseline (TWFE)
##   3. Staggered DiD — Callaway-Sant'Anna (2021)
##   4. Instrumental Variable (Bartik shift-share)
##   5. Generative-AI era sub-period (2019-2024)
##   6. Event study plots
##   7. Heterogeneity analyses
##
## Input:  data/processed/panel_merged.csv
## Output: tables/*.tex, figures/*.pdf
## ============================================================

## ── Dependencies ─────────────────────────────────────────────
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  tidyverse,
  fixest,       # feols(), feglm(), ivreg — blazing fast FE
  did,          # Callaway-Sant'Anna att_gt()
  modelsummary, # regression tables → LaTeX
  kableExtra,
  ggplot2,
  patchwork,
  here
)

## ── Load data ────────────────────────────────────────────────
panel <- read_csv(here("data/processed/panel_merged.csv"), show_col_types = FALSE) |>
  mutate(
    iso3c  = factor(iso3c),
    year   = as.integer(year),
    era    = factor(era, levels = c("Era1_pre2012", "Era2_robot", "Era3_genAI"))
  )

cat("Panel loaded:", nrow(panel), "rows,", n_distinct(panel$iso3c), "countries,",
    n_distinct(panel$year), "years\n")
cat("Countries:", levels(panel$iso3c), "\n")

## ── Helper: output directory ─────────────────────────────────
dir.create(here("tables"),  showWarnings = FALSE)
dir.create(here("figures"), showWarnings = FALSE)

## ═══════════════════════════════════════════════════════════════════════════
## 1. REPLICATION: Aguilera & Ramos (2016) — Random-Effects Probit
##    Original: 7 countries, 1996-2011, binary unemployment outcome
## ═══════════════════════════════════════════════════════════════════════════

panel_2016 <- panel |>
  filter(
    iso3c %in% c("ARG", "BRA", "COL", "CRI", "MEX", "PAN", "URY"),
    year %in% 1996:2011,
    !is.na(unemp_rate), !is.na(st_pct_gdp), !is.na(log_gdppc), !is.na(log_min_wage)
  ) |>
  group_by(iso3c) |>
  mutate(
    # Binary unemployment: 1 if above country mean (matching 2016 paper)
    unemp_binary = as.integer(unemp_rate > mean(unemp_rate, na.rm = TRUE))
  ) |>
  ungroup()

## Replicate Table 2, Model 1 (Latin America full)
repl_la_full <- feglm(
  unemp_binary ~ st_pct_gdp + log_gdppc + log_min_wage + edu_pct_gdp | iso3c,
  data   = panel_2016,
  family = binomial("probit"),
  cluster = ~iso3c
)

## Replicate Table 2, Model 2 (Latin America significant vars)
repl_la_sig <- feglm(
  unemp_binary ~ log_gdppc + log_min_wage | iso3c,
  data   = panel_2016,
  family = binomial("probit"),
  cluster = ~iso3c
)

## High GDPpc group
repl_hi <- feglm(
  unemp_binary ~ st_pct_gdp + log_gdppc + log_min_wage + edu_pct_gdp | iso3c,
  data   = filter(panel_2016, high_gdppc == 1),
  family = binomial("probit"),
  cluster = ~iso3c
)

## Low GDPpc group
repl_lo <- feglm(
  unemp_binary ~ st_pct_gdp + log_gdppc + log_min_wage + edu_pct_gdp | iso3c,
  data   = filter(panel_2016, high_gdppc == 0),
  family = binomial("probit"),
  cluster = ~iso3c
)

msummary(
  list("LA Full"  = repl_la_full,
       "LA Sig."  = repl_la_sig,
       "High GDP" = repl_hi,
       "Low GDP"  = repl_lo),
  output    = here("tables/tab1_replication_2016.tex"),
  stars     = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_omit  = "AIC|BIC|Pseudo",
  title     = "Replication of Aguilera \\& Ramos Barrera (2016) --- Random-Effects Probit",
  notes     = "Binary outcome: unemployment above country mean = 1. Clustered SE by country."
)
cat("Table 1 (replication) saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 2. BASELINE TWFE — Full Panel 1996-2024
## ═══════════════════════════════════════════════════════════════════════════

## Dependent variable: continuous unemployment rate
twfe_full <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + ai_index +
               log_gdppc + log_min_wage + edu_pct_gdp + trade_open + fdi_pct + covid |
               iso3c + year,
  data    = panel,
  cluster = c("iso3c", "year")
)

## Era 1: 1996-2011 (continuity/replication)
twfe_era1 <- feols(
  unemp_rate ~ st_pct_gdp + log_gdppc + log_min_wage + edu_pct_gdp |
               iso3c + year,
  data    = filter(panel, year <= 2011),
  cluster = c("iso3c", "year")
)

## Era 2+3: 2012-2024 (robot + AI era)
twfe_era23 <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + ai_index +
               log_gdppc + log_min_wage + edu_pct_gdp + trade_open + fdi_pct + covid |
               iso3c + year,
  data    = filter(panel, year >= 2012),
  cluster = c("iso3c", "year")
)

## Additional outcomes
twfe_wage <- feols(
  log_real_wage ~ robot_density + st_pct_gdp + ai_index +
                  log_gdppc + edu_pct_gdp + trade_open + covid |
                  iso3c + year,
  data    = panel,
  cluster = c("iso3c", "year")
)

twfe_formal <- feols(
  formal_emp_share ~ robot_density + st_pct_gdp + ai_index +
                     log_gdppc + log_min_wage + trade_open + covid |
                     iso3c + year,
  data    = panel,
  cluster = c("iso3c", "year")
)

msummary(
  list("Unemp (Full)"   = twfe_full,
       "Unemp (Era 1)"  = twfe_era1,
       "Unemp (2012+)"  = twfe_era23,
       "Log Wage"       = twfe_wage,
       "Formal Emp."    = twfe_formal),
  output   = here("tables/tab2_twfe_main.tex"),
  stars    = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  gof_omit = "AIC|BIC|RMSE",
  title    = "Two-Way Fixed-Effects Estimates: Automation and Labor Market Outcomes, 1996--2024",
  notes    = "Country + year FE. Two-way clustered SE (country $\\times$ year)."
)
cat("Table 2 (TWFE main) saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 3. ROBOT DENSITY THRESHOLD — Construct Treatment Indicator
##    Treatment: first year country crosses the regional MEDIAN robot density
## ═══════════════════════════════════════════════════════════════════════════

# Compute annual regional median robot density
robot_med <- panel |>
  filter(year >= 2004) |>
  group_by(year) |>
  summarise(median_robot = median(robot_density, na.rm = TRUE), .groups = "drop")

# Treatment cohort: first year above regional median
treat_cohort <- panel |>
  filter(year >= 2004) |>
  left_join(robot_med, by = "year") |>
  filter(robot_density > median_robot) |>
  group_by(iso3c) |>
  summarise(cohort_year = min(year), .groups = "drop")

panel_did <- panel |>
  left_join(treat_cohort, by = "iso3c") |>
  mutate(
    # For never-treated units, set cohort_year = 0 (CS convention)
    cohort_year = replace_na(cohort_year, 0),
    treated     = as.integer(cohort_year > 0)
  )

cat("Treatment cohorts:\n")
print(treat_cohort)

## ═══════════════════════════════════════════════════════════════════════════
## 4. CALLAWAY-SANT'ANNA STAGGERED DiD
## ═══════════════════════════════════════════════════════════════════════════

cs_unemp <- att_gt(
  yname         = "unemp_rate",
  tname         = "year",
  idname        = "iso3c",          # must be integer — convert below
  gname         = "cohort_year",
  data          = panel_did |> mutate(iso3c = as.integer(iso3c)),
  control_group = "nevertreated",
  allow_unbalanced_panel = TRUE,
  base_period   = "universal",
  clustervars   = "iso3c"
)

cs_agg_simple  <- aggte(cs_unemp, type = "simple")
cs_agg_dynamic <- aggte(cs_unemp, type = "dynamic", min_e = -5, max_e = 8)

cat("\n=== Callaway-Sant'Anna ATT (simple aggregation) ===\n")
summary(cs_agg_simple)

## ── Event Study Plot ─────────────────────────────────────────
ggdid(cs_agg_dynamic,
      title = "Event Study: Robot Density Threshold Crossing and Unemployment",
      xlab  = "Years Relative to Treatment",
      ylab  = "ATT (pp change in unemployment rate)") +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "gray40") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(size = 11))

ggsave(here("figures/event_study_unemp.pdf"), width = 8, height = 5, dpi = 300)
cat("Event study figure saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 5. INSTRUMENTAL VARIABLE — Bartik Shift-Share
##    Instrument: peer-country (excl. own) robot adoption, weighted by
##    own initial (1996) industry employment shares
##    (Acemoglu & Restrepo 2020 approach adapted for Latin America)
## ═══════════════════════════════════════════════════════════════════════════

## NOTE: Full Bartik construction requires industry-level robot and employment
## data (IFR by sector × country). The skeleton below shows the structure;
## fill in from IFR sectoral data (data/raw/IFR_robots_industry.xlsx).

## Placeholder: use lagged peer-average robot density as a simpler proxy
peer_robot <- panel |>
  group_by(year) |>
  mutate(
    n_countries    = n(),
    sum_robot      = sum(robot_density, na.rm = TRUE),
    peer_robot_avg = (sum_robot - robot_density) / (n_countries - 1)
  ) |>
  ungroup() |>
  select(iso3c, year, peer_robot_avg)

panel_iv <- panel |>
  left_join(peer_robot, by = c("iso3c", "year"))

## First stage
fs <- feols(
  robot_density ~ peer_robot_avg + st_pct_gdp +
                  log_gdppc + log_min_wage + edu_pct_gdp + trade_open + covid |
                  iso3c + year,
  data    = panel_iv,
  cluster = c("iso3c", "year")
)
cat("\n=== First Stage F-stat ===\n")
cat("F =", fitstat(fs, "ivf")[[1]]$stat, "\n")

## IV-2SLS via fixest
iv_unemp <- feols(
  unemp_rate ~ st_pct_gdp + log_gdppc + log_min_wage + edu_pct_gdp +
               trade_open + covid | iso3c + year |
               robot_density ~ peer_robot_avg,
  data    = panel_iv,
  cluster = c("iso3c", "year")
)

msummary(
  list("First Stage" = fs, "IV (2SLS)" = iv_unemp),
  output = here("tables/tab3_iv.tex"),
  stars  = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  title  = "Instrumental Variable Estimates",
  notes  = "Instrument: peer-country average robot density (excluding own). Two-way clustered SE."
)
cat("Table 3 (IV) saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 6. GENERATIVE AI ERA — 2019-2024 sub-panel
## ═══════════════════════════════════════════════════════════════════════════

panel_ai <- panel |>
  filter(year >= 2019) |>
  mutate(post_genAI = as.integer(year >= 2022))

ai_unemp <- feols(
  unemp_rate ~ ai_index * post_genAI + robot_density +
               log_gdppc + log_min_wage + trade_open + covid |
               iso3c + year,
  data    = panel_ai,
  cluster = c("iso3c", "year")
)

ai_formal <- feols(
  formal_emp_share ~ ai_index * post_genAI + robot_density +
                     log_gdppc + log_min_wage + trade_open + covid |
                     iso3c + year,
  data    = panel_ai,
  cluster = c("iso3c", "year")
)

msummary(
  list("Unemployment" = ai_unemp, "Formal Emp. Share" = ai_formal),
  output = here("tables/tab4_genai.tex"),
  stars  = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  title  = "Generative-AI Era Estimates: 2019--2024",
  notes  = "Post-GenAI = 1 for years 2022+. Country + year FE. Two-way clustered SE."
)
cat("Table 4 (GenAI era) saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 7. HETEROGENEITY
## ═══════════════════════════════════════════════════════════════════════════

## By income group (matching 2016 paper split)
het_high <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + ai_index +
               log_gdppc + log_min_wage + trade_open + covid |
               iso3c + year,
  data    = filter(panel, high_gdppc == 1),
  cluster = c("iso3c", "year")
)

het_low <- feols(
  unemp_rate ~ robot_density + st_pct_gdp + ai_index +
               log_gdppc + log_min_wage + trade_open + covid |
               iso3c + year,
  data    = filter(panel, high_gdppc == 0),
  cluster = c("iso3c", "year")
)

msummary(
  list("High GDPpc" = het_high, "Low GDPpc" = het_low),
  output = here("tables/tab5_heterogeneity.tex"),
  stars  = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  title  = "Heterogeneity by Income Group (Replicating 2016 Classification)",
  notes  = "High GDPpc: ARG, BRA, MEX, URY, CHL. Low GDPpc: COL, CRI, PAN, PER."
)
cat("Table 5 (heterogeneity) saved.\n")

## ═══════════════════════════════════════════════════════════════════════════
## 8. DESCRIPTIVE FIGURES
## ═══════════════════════════════════════════════════════════════════════════

# Fig 1: Unemployment rate trend — replicates Figure 4 of Aguilera 2016 extended
p1 <- panel |>
  group_by(year) |>
  summarise(mean_unemp = mean(unemp_rate, na.rm = TRUE),
            mean_st    = mean(st_pct_gdp, na.rm = TRUE),
            .groups = "drop") |>
  ggplot(aes(x = year)) +
  geom_line(aes(y = mean_unemp, color = "Unemployment (%)"), linewidth = 1) +
  geom_line(aes(y = mean_st * 10, color = "S&T (% GDP, ×10)"), linewidth = 1) +
  geom_vline(xintercept = c(2012, 2022), linetype = "dashed", color = "gray50") +
  annotate("text", x = 2012.3, y = 14, label = "Robot era", size = 3, hjust = 0) +
  annotate("text", x = 2022.3, y = 14, label = "GenAI era", size = 3, hjust = 0) +
  scale_color_manual(values = c("steelblue", "darkgreen")) +
  scale_y_continuous(
    name = "Unemployment rate (%)",
    sec.axis = sec_axis(~./10, name = "S&T expenditure (% GDP)")
  ) +
  labs(title = "Unemployment and S&T Expenditure, Latin America 1996–2024",
       x = NULL, color = NULL,
       caption = "Sources: ILO ILOSTAT, UNESCO UIS. Dashed lines: era boundaries.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(here("figures/fig1_trends.pdf"), p1, width = 8, height = 5, dpi = 300)

# Fig 2: Robot density by country
p2 <- panel |>
  filter(!is.na(robot_density), year >= 2004) |>
  ggplot(aes(x = year, y = robot_density, color = iso3c)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.2) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Industrial Robot Density by Country, 2004–2024",
       subtitle = "Robots per 10,000 manufacturing workers",
       x = NULL, y = "Robot density", color = "Country",
       caption = "Source: IFR Statistical Yearbook.") +
  theme_minimal(base_size = 11)

ggsave(here("figures/fig2_robot_density.pdf"), p2, width = 8, height = 5, dpi = 300)

cat("\n=== Analysis complete. Tables and figures saved. ===\n")
cat("Next steps:\n")
cat("  1. Fill in actual IFR robot data (data/raw/IFR_robots.xlsx)\n")
cat("  2. Verify AI index construction (data/raw/OECD_AI_strategy.csv)\n")
cat("  3. Run sensitivity checks in 03_robustness.R\n")
