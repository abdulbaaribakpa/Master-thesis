# ============================================================
# GSPS non-farm mechanism by ecological zone
#   Output: output/tables/tab_gsps_nonfarm_zone_mechanism.tex
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(fixest)
  library(here)
})

dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)

gsps_path <- here("data", "final", "gsps_analysis_panel.csv")
eco_path <- here("data", "final", "ecological_zones.csv")
table_path <- here("output", "tables", "tab_gsps_nonfarm_zone_mechanism.tex")

required_gsps <- c(
  "FPrimary",
  "district_id",
  "year",
  "hhweight3",
  "hh_has_nonfarm_enterprise",
  "log_ma_bilateral_5"
)

required_eco <- c("DIST2000", "eco_zone")

check_columns <- function(data, required, data_name) {
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    stop(
      data_name, " is missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

format_num <- function(x, digits = 3) {
  ifelse(
    is.na(x),
    "",
    sprintf(paste0("%.", digits, "f"), x)
  )
}

format_int <- function(x) {
  ifelse(is.na(x), "", formatC(x, digits = 0, format = "d", big.mark = ","))
}

stars <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "",
    p < 0.01 ~ "***",
    p < 0.05 ~ "**",
    p < 0.10 ~ "*",
    TRUE ~ ""
  )
}

coef_cell <- function(model, term) {
  ct <- coeftable(model)
  if (!term %in% rownames(ct)) {
    return("")
  }
  paste0(format_num(ct[term, "Estimate"]), stars(ct[term, "Pr(>|t|)"]))
}

se_cell <- function(model, term) {
  ct <- coeftable(model)
  if (!term %in% rownames(ct)) {
    return("")
  }
  paste0("(", format_num(ct[term, "Std. Error"]), ")")
}

tex_escape <- function(x) {
  x |>
    gsub("&", "\\\\&", x = _, fixed = TRUE) |>
    gsub("%", "\\\\%", x = _, fixed = TRUE)
}

zone_group <- function(eco_zone) {
  dplyr::case_when(
    grepl("Decid|evergreen|Forest|Rain", eco_zone, ignore.case = TRUE) ~ "Forest belt",
    grepl("Trans", eco_zone, ignore.case = TRUE) ~ "Transition",
    grepl("Coastal", eco_zone, ignore.case = TRUE) ~ "Coastal savanna",
    grepl("Guinea|Sudan", eco_zone, ignore.case = TRUE) ~ "Northern savanna",
    TRUE ~ eco_zone
  )
}

weighted_mean <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) {
    return(NA_real_)
  }
  weighted.mean(x[ok], w[ok])
}

gsps <- read_csv(gsps_path, show_col_types = FALSE)
eco <- read_csv(eco_path, show_col_types = FALSE)

check_columns(gsps, required_gsps, "GSPS analysis panel")
check_columns(eco, required_eco, "Ecological-zone crosswalk")

analysis_data <- gsps |>
  mutate(
    district_id = as.integer(district_id),
    year = as.integer(year),
    hhweight3 = as.numeric(hhweight3),
    hh_has_nonfarm_enterprise = as.numeric(hh_has_nonfarm_enterprise),
    log_ma_bilateral_5 = as.numeric(log_ma_bilateral_5)
  ) |>
  left_join(
    eco |>
      transmute(
        district_id = as.integer(DIST2000),
        eco_zone = eco_zone
      ),
    by = "district_id"
  ) |>
  mutate(
    zone4 = zone_group(eco_zone),
    zone4 = factor(
      zone4,
      levels = c("Forest belt", "Coastal savanna", "Northern savanna", "Transition")
    )
  ) |>
  filter(
    !is.na(zone4),
    is.finite(hh_has_nonfarm_enterprise),
    is.finite(log_ma_bilateral_5)
  )

if (nrow(analysis_data) == 0) {
  stop("No usable GSPS observations after joining ecological zones.", call. = FALSE)
}

# ------------------------------------------------------------
# Panel A: household-weighted non-farm participation levels
# ------------------------------------------------------------
levels_panel <- analysis_data |>
  group_by(zone4) |>
  summarise(
    weighted_nonfarm = weighted_mean(hh_has_nonfarm_enterprise, hhweight3),
    .groups = "drop"
  ) |>
  arrange(zone4)

# ------------------------------------------------------------
# Panel B: district-wave regression with zone interactions
# ------------------------------------------------------------
district_wave <- analysis_data |>
  group_by(district_id, year, zone4) |>
  summarise(
    nonfarm = mean(hh_has_nonfarm_enterprise, na.rm = TRUE),
    log_ma_bilateral_5 = first(log_ma_bilateral_5),
    household_wave_obs = n(),
    .groups = "drop"
  ) |>
  filter(is.finite(nonfarm), is.finite(log_ma_bilateral_5))

model <- feols(
  nonfarm ~ log_ma_bilateral_5 * zone4 | district_id + year,
  data = district_wave,
  vcov = ~district_id
)

coef_names <- names(coef(model))
expected_terms <- c(
  "log_ma_bilateral_5",
  "log_ma_bilateral_5:zone4Coastal savanna",
  "log_ma_bilateral_5:zone4Northern savanna",
  "log_ma_bilateral_5:zone4Transition"
)

missing_terms <- setdiff(expected_terms, coef_names)
if (length(missing_terms) > 0) {
  warning(
    "Some expected interaction terms were not estimated: ",
    paste(missing_terms, collapse = ", "),
    call. = FALSE
  )
}

implied_slope <- function(model, terms) {
  beta <- coef(model)
  vc <- vcov(model)
  terms <- terms[terms %in% names(beta)]
  weights <- rep(0, length(beta))
  names(weights) <- names(beta)
  weights[terms] <- 1
  estimate <- sum(weights * beta)
  se <- sqrt(drop(t(weights) %*% vc %*% weights))
  p_value <- 2 * pt(abs(estimate / se), df = df.residual(model), lower.tail = FALSE)
  tibble(
    estimate = estimate,
    std_error = se,
    p_value = p_value
  )
}

implied_slopes <- bind_rows(
  implied_slope(model, "log_ma_bilateral_5") |>
    mutate(zone = "Forest belt", .before = 1),
  implied_slope(
    model,
    c("log_ma_bilateral_5", "log_ma_bilateral_5:zone4Coastal savanna")
  ) |>
    mutate(zone = "Coastal savanna", .before = 1),
  implied_slope(
    model,
    c("log_ma_bilateral_5", "log_ma_bilateral_5:zone4Northern savanna")
  ) |>
    mutate(zone = "Northern savanna", .before = 1),
  implied_slope(
    model,
    c("log_ma_bilateral_5", "log_ma_bilateral_5:zone4Transition")
  ) |>
    mutate(zone = "Transition", .before = 1)
) |>
  mutate(
    estimate = round(estimate, 3),
    std_error = round(std_error, 3),
    p_value = signif(p_value, 3)
  )

print(implied_slopes)

# ------------------------------------------------------------
# Write one LaTeX table with two panels
# ------------------------------------------------------------
levels_rows <- levels_panel |>
  mutate(
    row = paste0(
      tex_escape(as.character(zone4)), " & ",
      format_num(weighted_nonfarm), " \\\\"
    )
  ) |>
  pull(row)

regression_rows <- c(
  paste0(
    "Log market access & ",
    coef_cell(model, "log_ma_bilateral_5"),
    " \\\\"
  ),
  paste0(
    " & ",
    se_cell(model, "log_ma_bilateral_5"),
    " \\\\"
  ),
  paste0(
    "Log market access $\\times$ Coastal savanna & ",
    coef_cell(model, "log_ma_bilateral_5:zone4Coastal savanna"),
    " \\\\"
  ),
  paste0(
    " & ",
    se_cell(model, "log_ma_bilateral_5:zone4Coastal savanna"),
    " \\\\"
  ),
  paste0(
    "Log market access $\\times$ Northern savanna & ",
    coef_cell(model, "log_ma_bilateral_5:zone4Northern savanna"),
    " \\\\"
  ),
  paste0(
    " & ",
    se_cell(model, "log_ma_bilateral_5:zone4Northern savanna"),
    " \\\\"
  ),
  paste0(
    "Log market access $\\times$ Transition & ",
    coef_cell(model, "log_ma_bilateral_5:zone4Transition"),
    " \\\\"
  ),
  paste0(
    " & ",
    se_cell(model, "log_ma_bilateral_5:zone4Transition"),
    " \\\\"
  ),
  paste0("Observations & ", format_int(nobs(model)), " \\\\"),
  paste0("R$^2$ & ", format_num(fitstat(model, "r2")$r2, 3), " \\\\"),
  "District FE & Yes \\\\",
  "Year FE & Yes \\\\"
)

table_lines <- c(
  "\\begin{table}",
  "\\centering",
  "\\scriptsize",
  "\\begin{talltblr}[",
  "caption={Non-farm participation by ecological zone},",
  "label={tab:gsps_nonfarm_zone_mechanism},",
  "note{}={* p \\num{< 0.1}, ** p \\num{< 0.05}, *** p \\num{< 0.01}},",
  paste0(
    "note{ }={Panel A reports household-weighted means of non-farm enterprise participation using GSPS household weights. ",
    "Panel B reports an OLS regression using district-wave means of non-farm enterprise participation. ",
    "District and year fixed effects are included. Standard errors are clustered by district and reported in parentheses. ",
    "Forest belt is the omitted ecological-zone group.},"
  ),
  "]",
  "{",
  "colspec={X[2.4,l]X[1,c]},",
  "hline{1}={1-2}{solid, black, 0.1em},",
  "hline{2}={1-2}{solid, black, 0.05em},",
  "hline{7}={1-2}{dashed, black, 0.04em},",
  "hline{9}={1-2}{solid, black, 0.05em},",
  "hline{21}={1-2}{solid, black, 0.1em},",
  "column{2}={}{halign=c},",
  "column{1}={}{halign=l},",
  "cell{1}{1}={c=2}{halign=l},",
  "cell{7}{1}={c=2}{halign=l},",
  "}",
  "Panel A: Non-farm participation levels & \\\\",
  "Ecological zone & Weighted mean \\\\",
  levels_rows,
  "Panel B: Market-access response & \\\\",
  "& Coefficient \\\\",
  regression_rows,
  "\\end{talltblr}",
  "\\end{table}"
)

writeLines(table_lines, table_path)

message("Saved LaTeX table: ", table_path)
