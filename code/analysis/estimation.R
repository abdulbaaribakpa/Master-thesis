# ============================================================
# Chapter 4 estimation tables
#   1. Baseline + control-function PPML  -> tab_main.tex
#        Panel A: Baseline PPML
#        Panel B: Control-function PPML
#   2. First stage                       -> tab_first_stage.tex
# ============================================================

library(dplyr)
library(here)
library(fixest)
library(modelsummary)
library(kableExtra)

dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 1. Load data and build region variable
# ------------------------------------------------------------
outcome_panel <- read.csv(here("data", "final",
                               "panel_iv_nforestloss_fixed_pop2000_theta5.csv"))

distant_iv <- read.csv(here("data", "final",
                            "distant_market_access_iv_fixed_pop2000_theta5.csv"))

reg <- outcome_panel %>%
  left_join(
    distant_iv %>% select(district_id, year,
                          log_ma_actual_theta,
                          log_ma_distant_theta5_100km),
    by = c("district_id", "year")
  ) %>%
  mutate(region = as.character(as.integer(district_id) %/% 100),
         district_id = as.character(district_id))

# ------------------------------------------------------------
# 2. Baseline PPML (three specifications)
# ------------------------------------------------------------
m1 <- fepois(loss_ha ~ log_ma_actual_theta | district_id + year,
             data = reg, cluster = ~district_id)

m2 <- fepois(loss_ha ~ log_ma_actual_theta | district_id + year,
             data = reg, weights = ~baseline_forest_ha,
             cluster = ~district_id)

m3 <- fepois(loss_ha ~ log_ma_actual_theta | district_id + region^year,
             data = reg, weights = ~baseline_forest_ha,
             cluster = ~district_id)

# Store the exact estimation samples used by each PPML column. This keeps the
# linear first stage and control-function residual aligned with the second stage,
# including PPML drops from zero weights and all-zero fixed-effect cells.
reg_m1 <- reg[obs(m1), , drop = FALSE]
reg_m2 <- reg[obs(m2), , drop = FALSE]
reg_m3 <- reg[obs(m3), , drop = FALSE]

# ------------------------------------------------------------
# 3. First stage (OLS, same FE/weighting as each baseline column)
# ------------------------------------------------------------
fs1 <- feols(log_ma_actual_theta ~ log_ma_distant_theta5_100km |
               district_id + year,
             data = reg_m1, vcov = ~district_id)

fs2 <- feols(log_ma_actual_theta ~ log_ma_distant_theta5_100km |
               district_id + year,
             data = reg_m2, weights = ~baseline_forest_ha,
             vcov = ~district_id)

fs3 <- feols(log_ma_actual_theta ~ log_ma_distant_theta5_100km |
               district_id + region^year,
             data = reg_m3, weights = ~baseline_forest_ha,
             vcov = ~district_id)

# ------------------------------------------------------------
# 4. Control-function PPML
#    Each CF regression plugs in the residual v_hat from its
#    corresponding first stage. Each model uses the exact PPML
#    sample for that column.
# ------------------------------------------------------------
reg_m1$v_hat <- resid(fs1)
cf1 <- fepois(loss_ha ~ log_ma_actual_theta + v_hat | district_id + year,
              data = reg_m1, cluster = ~district_id)

reg_m2$v_hat <- resid(fs2)
cf2 <- fepois(loss_ha ~ log_ma_actual_theta + v_hat | district_id + year,
              data = reg_m2, weights = ~baseline_forest_ha,
              cluster = ~district_id)

reg_m3$v_hat <- resid(fs3)
cf3 <- fepois(loss_ha ~ log_ma_actual_theta + v_hat | district_id + region^year,
              data = reg_m3, weights = ~baseline_forest_ha,
              cluster = ~district_id)

# ------------------------------------------------------------
# 5. Export tables
# ------------------------------------------------------------
stars <- c("*" = 0.10, "**" = 0.05, "***" = 0.01)

fe_rows <- tibble::tribble(
  ~term,                        ~`(1)`, ~`(2)`, ~`(3)`,
  "District FE",                "Yes",  "Yes",  "Yes",
  "Year FE",                    "Yes",  "Yes",  "No",
  "Region x Year FE",           "No",   "No",   "Yes",
  "Baseline-forest weights",    "No",   "Yes",  "Yes"
)

fstat <- function(m) formatC(fitstat(m, "wf")$wf$stat, digits = 1, format = "f")

add_talltblr_label <- function(path, label) {
  tex <- readLines(path)
  label_line <- sprintf("label={%s},", label)

  if (any(grepl(label_line, tex, fixed = TRUE))) {
    return(invisible(NULL))
  }

  caption_idx <- grep("^\\s*caption=\\{", tex)[1]
  if (is.na(caption_idx)) {
    warning("Could not find table caption in ", path, call. = FALSE)
    return(invisible(NULL))
  }

  tex <- append(tex, label_line, after = caption_idx)
  writeLines(tex, path)
  invisible(NULL)
}

# --- Table 1: combined baseline + control-function PPML (two panels) ---
# Observations are identical in Panels A and B by construction (CF is
# fitted on the same sample as the baseline), so report them once at
# the bottom of the table together with the FE and weighting rows.
nobs_fmt <- function(m) formatC(nobs(m), format = "d", big.mark = ",")

main_rows <- dplyr::bind_rows(
  tibble::tibble(term = "Observations",
                 `(1)` = nobs_fmt(m1), `(2)` = nobs_fmt(m2), `(3)` = nobs_fmt(m3)),
  tibble::tibble(term = "First-stage F",
                 `(1)` = fstat(fs1), `(2)` = fstat(fs2), `(3)` = fstat(fs3)),
  fe_rows
)

tab_main_path <- here("output", "tables", "tab_main.tex")

modelsummary(
  list(
    "Panel A: Baseline PPML"         = list("(1)" = m1,  "(2)" = m2,  "(3)" = m3),
    "Panel B: Control-function PPML" = list("(1)" = cf1, "(2)" = cf2, "(3)" = cf3)
  ),
  shape = "rbind",
  coef_map = c("log_ma_actual_theta" = "Log market access",
               "v_hat"               = "$\\hat v_{it}$"),
  gof_map  = NA,   # suppress per-panel GOF; we report Observations once below
  add_rows = main_rows,
  stars = stars, escape = FALSE,
  output = tab_main_path,
  title = "Market access and annual forest loss(ha)",
  label = "tab:main_results",
  notes = paste(
    "Outcome is annual forest loss in hectares.",
    "All columns are estimated by PPML with district-clustered standard errors in parentheses; the reported market-access coefficient is for log market access.",
    "Panel A reports baseline estimates; Panel B adds the first-stage residual $\\hat v_{it}$ as a control function.",
    "Columns (2) and (3) weight observations by baseline forest cover in 2000.",
    "Column (3) replaces common year effects with region-by-year fixed effects.",
    "First-stage F reports the cluster-robust Wald statistic from the corresponding linear first stage.",
    "A statistically significant coefficient on $\\hat v_{it}$ in Panel B is evidence against exogeneity of market access.",
    "Each first stage is estimated on the exact PPML estimation sample used by the corresponding column."
  )
)

add_talltblr_label(tab_main_path, "tab:main_results")

# Inject horizontal rules into the written LaTeX.
#
# The table uses tabularray's `talltblr` environment, which does NOT accept
# inline `\midrule` (it would trigger "Misplaced \noalign"). Instead,
# horizontal rules are declared in the table spec via `hline{N}={...}`,
# where N is the row number (counting from the top of the tabular body,
# including the column-header row).
#
# The post-processing below:
#   1. Locates the spec-closing `}` of `\begin{talltblr}[opts]{spec}`.
#   2. Counts rows (lines terminated by `\\`) to find the row number of
#      the Panel B header and the Observations row.
#   3. Inserts an `hline{pb_row, obs_row}={...}` line into the spec.

tex <- readLines(tab_main_path)

# tinytable writes the talltblr header across several lines, e.g.
#   \begin{talltblr}[       %% tabularray outer open
#   ...options...
#   ]                       %% tabularray outer close
#   {                       %% tabularray inner open
#   ...spec...
#   }                       %% tabularray inner close
# so regexes must tolerate trailing whitespace/comments after the brackets.
opts_close <- grep("^\\s*\\]", tex)[1]
end_idx    <- grep("\\\\end\\{talltblr\\}", tex)[1]

if (!is.na(opts_close) && !is.na(end_idx)) {
  spec_open  <- opts_close +
    grep("^\\s*\\{", tex[(opts_close + 1):end_idx])[1]
  spec_close <- spec_open +
    grep("^\\s*\\}", tex[(spec_open + 1):end_idx])[1]

  body_range    <- seq(spec_close + 1, end_idx - 1)
  row_end_lines <- body_range[grepl("\\\\\\\\\\s*$", tex[body_range])]
  row_of <- function(target) which(row_end_lines >= target)[1]

  pb_line  <- body_range[grepl("Panel B",                tex[body_range])][1]
  obs_line <- body_range[grepl("^\\s*Observations\\s*&", tex[body_range])][1]
  pb_row   <- if (!is.na(pb_line))  row_of(pb_line)  else NA_integer_
  obs_row  <- if (!is.na(obs_line)) row_of(obs_line) else NA_integer_

  rows <- stats::na.omit(c(pb_row, obs_row))
  if (length(rows) > 0) {
    # Match tinytable's own hline style (see hline{2} in the emitted spec).
    rule_line <- sprintf("hline{%s}={1-4}{solid, black, 0.05em},",
                         paste(rows, collapse = ","))
    tex <- append(tex, rule_line, after = spec_close - 1)
    writeLines(tex, tab_main_path)
  }
}

# --- Table 2: first stage ---
fs_rows <- dplyr::bind_rows(
  tibble::tibble(term = "First-stage F",
                 `(1)` = fstat(fs1), `(2)` = fstat(fs2), `(3)` = fstat(fs3)),
  fe_rows
)

modelsummary(
  list("(1)" = fs1, "(2)" = fs2, "(3)" = fs3),
  coef_map = c("log_ma_distant_theta5_100km" = "Distant MA IV (100 km)"),
  gof_map  = tibble::tribble(
    ~raw,   ~clean,         ~fmt,
    "nobs", "Observations", 0),
  add_rows = fs_rows,
  stars = stars, escape = FALSE,
  output = here("output", "tables", "tab_first_stage.tex"),
  title = "First stage: distant-market-access instrument and market access",
  label = "tab:first_stage",
  notes = paste(
    "The dependent variable is log market access, $\\ln MA_{it}$.",
    "The excluded regressor is the 100 km distant-market-access instrument, defined as log market access to destinations more than 100 km from the district capital.",
    "Columns correspond to the same weighting and fixed-effects structure as the baseline and control-function specifications.",
    "Each first stage is estimated on the exact PPML estimation sample used by the corresponding column.",
    "District-clustered standard errors are in parentheses.",
    "First-stage F reports the cluster-robust Wald statistic on the excluded instrument."
  )
)

add_talltblr_label(here("output", "tables", "tab_first_stage.tex"), "tab:first_stage")
