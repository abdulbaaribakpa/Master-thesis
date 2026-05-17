#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})

base_gsps <- file.path("data", "raw", "gsps")
docs_dir <- file.path(base_gsps, "docs")
crosswalk_path <- file.path("data", "intermediate", "crosswalks", "gss272_to_district2000_crosswalk.csv")
output_dir <- file.path("data", "intermediate", "gsps")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

codebook_pdf <- file.path(docs_dir, "Codebook.pdf")
wave1_geo_path <- file.path(base_gsps, "wave1", "key_hhld_info.dta")

region_lookup <- c(
  `1` = "Western",
  `2` = "Central",
  `3` = "Greater Accra",
  `4` = "Volta",
  `5` = "Eastern",
  `6` = "Ashanti",
  `7` = "Brong Ahafo",
  `8` = "Northern",
  `9` = "Upper East",
  `10` = "Upper West"
)

ascii_squish <- function(x) {
  x <- enc2utf8(x)
  x <- gsub("\f", " ", x, fixed = TRUE)
  x <- gsub("[\r\t]+", " ", x)
  x2 <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x[!is.na(x2)] <- x2[!is.na(x2)]
  x <- gsub("[[:cntrl:]]+", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

fix_codebook_name <- function(x) {
  x <- ascii_squish(x)
  x <- gsub("^Uper\\b", "Upper", x)
  x <- gsub("\\bAmansi e\\b", "Amansie", x)
  x <- gsub("\\bAtwima Kwanwoma\\b", "Atwima-Kwanwoma", x)
  x <- gsub("\\bEjisu Juabeng\\b", "Ejisu-Juabeng", x)
  x <- gsub("\\bPrestea Huni Valley\\b", "Prestea-Huni Valley", x)
  x <- gsub("\\bAbura Asebu Kwamankese\\b", "Abura-Asebu-Kwamankese", x)
  x <- gsub("\\bAjumako Enyan Essiam\\b", "Ajumako/Enyan/Esiam", x)
  x <- gsub("\\bAsikuma Odoben Brakwa\\b", "Asikuma/Odoben/Brakwa", x)
  x <- gsub("\\bTwifo Heman Lower Denkyira\\b", "Twifo/Heman/Lower Denkyira", x)
  x <- gsub("\\bSuhum Kraboa Coaltar\\b", "Suhum/Kraboa/Coaltar", x)
  x
}

normalize_name <- function(x) {
  x <- ascii_squish(x)
  x <- tolower(x)
  x <- gsub("\\bamansi e\\b", "amansie", x)
  x <- gsub("\\buper\\b", "upper", x)
  x <- gsub("\\bmetropolitan\\b|\\bmunicipal\\b|\\bdistrict\\b|\\bmetro\\b", " ", x, perl = TRUE)
  x <- gsub("\\(", " ", x, fixed = TRUE)
  x <- gsub("\\)", " ", x, fixed = TRUE)
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

token_sort_name <- function(x) {
  y <- normalize_name(x)
  vapply(
    strsplit(y, " ", fixed = TRUE),
    function(tokens) paste(sort(tokens[tokens != ""]), collapse = " "),
    character(1)
  )
}

extract_codebook_lookup <- function(pdf_path) {
  pdftotext <- Sys.which("pdftotext")
  if (pdftotext == "") {
    stop("pdftotext is required but not available on PATH.")
  }

  layout_txt <- tempfile(fileext = ".txt")
  status <- system2(pdftotext, c("-layout", pdf_path, layout_txt))
  if (!identical(status, 0L)) {
    stop("pdftotext -layout failed for ", pdf_path)
  }

  lines <- readLines(layout_txt, warn = FALSE, encoding = "UTF-8")
  start_idx <- which(grepl("CODES FOR MMDAs IN GHANA", lines, fixed = TRUE))[1]
  end_idx <- which(grepl("LIST OF HISTORICAL EVENTS", lines, fixed = TRUE))[1]

  if (is.na(start_idx) || is.na(end_idx) || end_idx <= start_idx) {
    stop("Could not locate MMDA codebook table in extracted text.")
  }

  mmda_lines <- lines[start_idx:(end_idx - 1)]

  fragments <- mmda_lines %>%
    strsplit("\\s{8,}") %>%
    unlist(use.names = FALSE) %>%
    ascii_squish()

  tokens <- fragments[fragments != ""]
  junk_tokens <- c(
    "CODES FOR MMDAs IN GHANA", "District", "Regional", "Code", "Name",
    "REGION", "GREATER", "ACCRA", "WESTERN", "CENTRAL", "VOLTA", "EASTERN",
    "ASHANTI", "BRONG", "A", "HAFO", "NORTHERN", "UPPER", "EAST", "WEST",
    "R", "EGION", "CONT'D"
  )

  records <- vector("list", 171L)
  rec_i <- 0L
  i <- 1L
  n_tokens <- length(tokens)

  while (i <= (n_tokens - 2L)) {
    if (grepl("^[0-9]{3}$", tokens[[i]]) && grepl("^[0-9]{2}$", tokens[[i + 1L]])) {
      j <- i + 2L
      name_parts <- character()

      while (j <= n_tokens && !grepl("^[0-9]{3}$", tokens[[j]])) {
        token <- tokens[[j]]
        if (!(token %in% junk_tokens) && !grepl("^[0-9]{1,2}$", token)) {
          name_parts <- c(name_parts, token)
        }
        j <- j + 1L
      }

      rec_i <- rec_i + 1L
      records[[rec_i]] <- tibble(
        districtcode = as.integer(tokens[[i]]),
        regioncode = as.integer(tokens[[i + 1L]]),
        gsps_district_name = fix_codebook_name(paste(name_parts, collapse = " "))
      )
      i <- j
    } else {
      i <- i + 1L
    }
  }

  records <- bind_rows(records[seq_len(rec_i)]) %>%
    filter(gsps_district_name != "") %>%
    distinct(districtcode, regioncode, .keep_all = TRUE) %>%
    arrange(districtcode)

  if (nrow(records) != 171L) {
    stop("Expected 171 MMDA rows from the GSPS codebook, found ", nrow(records), ".")
  }

  records %>%
    mutate(region_name = unname(region_lookup[as.character(regioncode)]))
}

crosswalk_exact_match <- function(gsps_df, crosswalk_df, key_col, basis_label) {
  gsps_df %>%
    left_join(
      crosswalk_df,
      by = setNames(key_col, key_col)
    ) %>%
    mutate(match_basis = if_else(!is.na(DIST2000), basis_label, NA_character_))
}

closest_candidates <- function(query_norm, choices_tbl, n_keep = 3L) {
  if (is.na(query_norm) || query_norm == "" || nrow(choices_tbl) == 0) {
    return(tibble())
  }

  query_key <- gsub(" ", "", query_norm)
  choices_filtered <- choices_tbl %>%
    mutate(name_key = gsub(" ", "", name_norm)) %>%
    filter(substr(name_key, 1, 1) == substr(query_key, 1, 1))

  if (nrow(choices_filtered) == 0) {
    return(tibble())
  }

  max_dist <- min(4L, max(1L, floor(nchar(query_key) / 3)))

  out <- choices_filtered %>%
    mutate(distance = as.integer(utils::adist(query_key, name_key))) %>%
    filter(distance <= max_dist) %>%
    arrange(distance, label) %>%
    distinct(label, .keep_all = TRUE) %>%
    slice_head(n = n_keep)

  out
}

codebook_lookup <- extract_codebook_lookup(codebook_pdf) %>%
  mutate(
    name_norm = normalize_name(gsps_district_name),
    token_norm = token_sort_name(gsps_district_name)
  )

wave1_observed <- read_dta(wave1_geo_path) %>%
  transmute(
    regioncode = as.integer(as.numeric(regioncode)),
    districtcode = as.integer(as.numeric(districtcode))
  ) %>%
  distinct()

gsps_observed <- wave1_observed %>%
  left_join(codebook_lookup, by = c("regioncode", "districtcode"))

crosswalk_raw <- read_csv(crosswalk_path, show_col_types = FALSE) %>%
  mutate(
    current_unit = ascii_squish(current_unit),
    current_region = ascii_squish(current_region),
    ADMIN_NAME_2000 = ascii_squish(ADMIN_NAME_2000),
    current_name_norm = normalize_name(current_unit),
    current_token_norm = token_sort_name(current_unit),
    admin_name_norm = normalize_name(ADMIN_NAME_2000),
    admin_token_norm = token_sort_name(ADMIN_NAME_2000)
  )

crosswalk_current_det <- crosswalk_raw %>%
  filter(method == "deterministic") %>%
  group_by(current_name_norm) %>%
  summarise(
    n_targets = n_distinct(DIST2000),
    DIST2000 = first(DIST2000),
    IPUM2000 = first(IPUM2000),
    ADMIN_NAME_2000 = first(ADMIN_NAME_2000),
    current_unit = first(current_unit),
    current_region = first(current_region),
    method = first(method),
    .groups = "drop"
  ) %>%
  filter(n_targets == 1L)

crosswalk_current_token_det <- crosswalk_raw %>%
  filter(method == "deterministic") %>%
  group_by(current_token_norm) %>%
  summarise(
    n_targets = n_distinct(DIST2000),
    DIST2000 = first(DIST2000),
    IPUM2000 = first(IPUM2000),
    ADMIN_NAME_2000 = first(ADMIN_NAME_2000),
    current_unit = first(current_unit),
    current_region = first(current_region),
    method = first(method),
    .groups = "drop"
  ) %>%
  filter(n_targets == 1L)

crosswalk_admin_det <- crosswalk_raw %>%
  distinct(DIST2000, IPUM2000, ADMIN_NAME_2000, admin_name_norm, admin_token_norm) %>%
  group_by(admin_name_norm) %>%
  summarise(
    n_targets = n_distinct(DIST2000),
    DIST2000 = first(DIST2000),
    IPUM2000 = first(IPUM2000),
    ADMIN_NAME_2000 = first(ADMIN_NAME_2000),
    .groups = "drop"
  ) %>%
  filter(n_targets == 1L)

crosswalk_admin_token_det <- crosswalk_raw %>%
  distinct(DIST2000, IPUM2000, ADMIN_NAME_2000, admin_name_norm, admin_token_norm) %>%
  group_by(admin_token_norm) %>%
  summarise(
    n_targets = n_distinct(DIST2000),
    DIST2000 = first(DIST2000),
    IPUM2000 = first(IPUM2000),
    ADMIN_NAME_2000 = first(ADMIN_NAME_2000),
    .groups = "drop"
  ) %>%
  filter(n_targets == 1L)

crosswalk_current_aw <- crosswalk_raw %>%
  filter(method == "area_weighted") %>%
  group_by(current_name_norm) %>%
  summarise(
    n_targets = n_distinct(DIST2000),
    candidate_targets = paste0(ADMIN_NAME_2000, " (w=", sprintf("%.3f", weight), ")", collapse = " | "),
    .groups = "drop"
  )

district2000_lookup <- crosswalk_raw %>%
  distinct(DIST2000, IPUM2000, ADMIN_NAME_2000)

manual_alias_map <- tribble(
  ~regioncode, ~districtcode, ~DIST2000_alias, ~manual_basis,
  1L,   3L,  109L, "manual_alias_bia_to_juabeso_bia",
  1L,   5L,  102L, "manual_alias_ellembele_to_nzema_east",
  1L,   7L,  109L, "manual_alias_juabeso_to_juabeso_bia",
  1L,  11L,  110L, "manual_alias_sefwi_akontobra_to_sefwi_wiawso",
  1L,  13L,  104L, "manual_alias_sekondi_takoradi_to_shama_ahanta_east",
  2L,  21L,  209L, "manual_alias_ajumako_enyan_esiam_to_ajumako_assin",
  2L,  34L,  212L, "manual_alias_upper_denkyira_east_to_upper_denkyira",
  3L,  36L,  303L, "manual_alias_adenta_to_tema",
  3L,  38L,  305L, "manual_alias_dangbe_east_to_dangme_east",
  3L,  39L,  304L, "manual_alias_dangbe_west_to_dangme_west",
  3L,  42L,  301L, "manual_alias_ledzekuku_krowor_to_accra",
  3L,  44L,  302L, "manual_alias_weija_to_ga",
  4L,  45L,  406L, "manual_alias_adaklu_anyigbe_to_ho",
  4L,  58L,  411L, "manual_alias_nkwanta_north_to_nkwanta",
  5L,  67L,  506L, "manual_alias_atiwa_to_east_akim",
  5L,  73L,  504L, "manual_alias_kwabibirem_to_birim_north",
  5L,  79L,  508L, "manual_alias_new_juaben_to_new_juaben_koforidua",
  6L,  86L,  612L, "manual_alias_afigya_kwabre_to_afigya_sekyere",
  6L,  95L,  601L, "manual_alias_atwima_nwabiagya_to_atwima",
  6L,  99L,  609L, "manual_alias_bosomtwe_to_bosomtwi_atwima_kwanwoma",
  6L, 100L,  608L, "manual_alias_ejisu_juabeng_to_ejisu_juaben",
  6L, 108L,  613L, "manual_alias_sekyere_afram_plain_to_sekyere_east",
  7L, 125L,  712L, "manual_alias_pru_to_atebubu",
  8L, 135L,  813L, "manual_alias_bunkprugu_yunyoo_to_east_mamprusi",
  8L, 140L,  808L, "manual_alias_gushiegu_to_gushiegu_karaga",
  9L, 159L,  906L, "manual_alias_garu_tempane_to_bawku_east",
  9L, 160L,  902L, "manual_alias_kassena_nankana_to_kassena_nankani",
  9L, 161L,  902L, "manual_alias_kassena_nankana_west_to_kassena_nankani",
  9L, 162L,  904L, "manual_alias_talensi_nabdam_to_bolgatanga",
  10L, 166L, 1002L, "manual_alias_nadowli_to_nadawli"
)

build_concordance_candidates <- function(gsps_df) {
  gsps_df %>%
  left_join(
    crosswalk_current_det %>%
      select(current_name_norm, DIST2000_cur = DIST2000, IPUM2000_cur = IPUM2000,
             ADMIN_NAME_2000_cur = ADMIN_NAME_2000, current_unit_cur = current_unit),
    by = c("name_norm" = "current_name_norm")
  ) %>%
  left_join(
    crosswalk_admin_det %>%
      select(admin_name_norm, DIST2000_adm = DIST2000, IPUM2000_adm = IPUM2000,
             ADMIN_NAME_2000_adm = ADMIN_NAME_2000),
    by = c("name_norm" = "admin_name_norm")
  ) %>%
  left_join(
    crosswalk_current_token_det %>%
      select(current_token_norm, DIST2000_cur_tok = DIST2000, IPUM2000_cur_tok = IPUM2000,
             ADMIN_NAME_2000_cur_tok = ADMIN_NAME_2000, current_unit_cur_tok = current_unit),
    by = c("token_norm" = "current_token_norm")
  ) %>%
  left_join(
    crosswalk_admin_token_det %>%
      select(admin_token_norm, DIST2000_adm_tok = DIST2000, IPUM2000_adm_tok = IPUM2000,
             ADMIN_NAME_2000_adm_tok = ADMIN_NAME_2000),
    by = c("token_norm" = "admin_token_norm")
  ) %>%
  left_join(
    crosswalk_current_aw,
    by = c("name_norm" = "current_name_norm")
  )
}

resolve_deterministic_concordance <- function(concordance_candidates) {
  concordance_candidates %>%
  rowwise() %>%
  mutate(
    DIST2000 = case_when(
      !is.na(DIST2000_cur) & is.na(DIST2000_adm) ~ DIST2000_cur,
      is.na(DIST2000_cur) & !is.na(DIST2000_adm) ~ DIST2000_adm,
      !is.na(DIST2000_cur) & !is.na(DIST2000_adm) & DIST2000_cur == DIST2000_adm ~ DIST2000_cur,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & is.na(DIST2000_adm_tok) ~ DIST2000_cur_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) ~ DIST2000_adm_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) &
        DIST2000_cur_tok == DIST2000_adm_tok ~ DIST2000_cur_tok,
      TRUE ~ NA_real_
    ),
    IPUM2000 = case_when(
      !is.na(DIST2000_cur) & is.na(DIST2000_adm) ~ IPUM2000_cur,
      is.na(DIST2000_cur) & !is.na(DIST2000_adm) ~ IPUM2000_adm,
      !is.na(DIST2000_cur) & !is.na(DIST2000_adm) & DIST2000_cur == DIST2000_adm ~ IPUM2000_cur,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & is.na(DIST2000_adm_tok) ~ IPUM2000_cur_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) ~ IPUM2000_adm_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) &
        DIST2000_cur_tok == DIST2000_adm_tok ~ IPUM2000_cur_tok,
      TRUE ~ NA_character_
    ),
    ADMIN_NAME_2000 = case_when(
      !is.na(DIST2000_cur) & is.na(DIST2000_adm) ~ ADMIN_NAME_2000_cur,
      is.na(DIST2000_cur) & !is.na(DIST2000_adm) ~ ADMIN_NAME_2000_adm,
      !is.na(DIST2000_cur) & !is.na(DIST2000_adm) & DIST2000_cur == DIST2000_adm ~ ADMIN_NAME_2000_cur,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & is.na(DIST2000_adm_tok) ~ ADMIN_NAME_2000_cur_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) ~ ADMIN_NAME_2000_adm_tok,
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) &
        DIST2000_cur_tok == DIST2000_adm_tok ~ ADMIN_NAME_2000_cur_tok,
      TRUE ~ NA_character_
    ),
    match_basis = case_when(
      !is.na(DIST2000_cur) & is.na(DIST2000_adm) ~ "current_unit_exact_name",
      is.na(DIST2000_cur) & !is.na(DIST2000_adm) ~ "district2000_exact_name",
      !is.na(DIST2000_cur) & !is.na(DIST2000_adm) & DIST2000_cur == DIST2000_adm ~ "current_and_district2000_exact_name",
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & is.na(DIST2000_adm_tok) ~ "current_unit_token_match",
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) ~ "district2000_token_match",
      is.na(DIST2000_cur) & is.na(DIST2000_adm) & !is.na(DIST2000_cur_tok) & !is.na(DIST2000_adm_tok) &
        DIST2000_cur_tok == DIST2000_adm_tok ~ "current_and_district2000_token_match",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup() %>%
  mutate(DIST2000 = as.integer(DIST2000))
}

full_concordance_candidates <- build_concordance_candidates(codebook_lookup)
full_deterministic_concordance <- resolve_deterministic_concordance(full_concordance_candidates) %>%
  left_join(manual_alias_map, by = c("regioncode", "districtcode")) %>%
  mutate(
    DIST2000 = coalesce(DIST2000, DIST2000_alias),
    match_basis = coalesce(match_basis, manual_basis)
  ) %>%
  select(-DIST2000_alias, -manual_basis) %>%
  left_join(
    district2000_lookup %>%
      rename(IPUM2000_lookup = IPUM2000, ADMIN_NAME_2000_lookup = ADMIN_NAME_2000),
    by = "DIST2000"
  ) %>%
  mutate(
    IPUM2000 = coalesce(IPUM2000, IPUM2000_lookup),
    ADMIN_NAME_2000 = coalesce(ADMIN_NAME_2000, ADMIN_NAME_2000_lookup)
  ) %>%
  select(-IPUM2000_lookup, -ADMIN_NAME_2000_lookup)

observed_exact_code_lookup <- gsps_observed %>%
  mutate(
    exact_codebook_match = !is.na(gsps_district_name),
    likely_reason = if_else(
      exact_codebook_match,
      "Exact regioncode + districtcode match to the GSPS MMDA codebook.",
      "Wave 1 districtcode does not equal the MMDA code in Codebook.pdf; likely a survey-specific or truncated district coding scheme."
    )
  )

candidate_names <- bind_rows(
  crosswalk_raw %>%
    filter(method == "deterministic") %>%
    distinct(label = current_unit, name_norm = current_name_norm) %>%
    mutate(source = "current_unit"),
  crosswalk_raw %>%
    distinct(label = ADMIN_NAME_2000, name_norm = admin_name_norm) %>%
    mutate(source = "district2000")
) %>%
  filter(name_norm != "")

unmatched_review <- full_deterministic_concordance %>%
  filter(is.na(DIST2000)) %>%
  mutate(
    closest = purrr::map(name_norm, ~ closest_candidates(.x, candidate_names, n_keep = 3L)),
    closest_1 = purrr::map_chr(closest, ~ if (nrow(.x) >= 1) .x$label[[1]] else NA_character_),
    closest_2 = purrr::map_chr(closest, ~ if (nrow(.x) >= 2) .x$label[[2]] else NA_character_),
    closest_3 = purrr::map_chr(closest, ~ if (nrow(.x) >= 3) .x$label[[3]] else NA_character_),
    likely_reason = case_when(
      !is.na(candidate_targets) ~ paste0(
        "Exact district name appears only in area-weighted crosswalk rows; no-weighting rule prevents automatic assignment. Candidate 2000 districts: ",
        candidate_targets
      ),
      grepl("sekondi|takoradi|accra|tema|kumasi", name_norm) ~
        "Likely metropolitan restructuring or renamed metro unit; no exact deterministic crosswalk match.",
      !is.na(closest_1) ~ paste0(
        "No exact deterministic crosswalk match. Closest candidate is '", closest_1,
        "', so this is likely a spelling, naming-order, or post-2000 rename/split issue."
      ),
      TRUE ~ "No exact deterministic crosswalk match; likely renamed or split after 2000."
    )
  ) %>%
  select(
    regioncode, region_name, districtcode, gsps_district_name,
    closest_1, closest_2, closest_3, candidate_targets, likely_reason
  ) %>%
  arrange(regioncode, districtcode)

deterministic_full <- full_deterministic_concordance %>%
  filter(!is.na(DIST2000)) %>%
  select(
    regioncode, region_name, districtcode, gsps_district_name,
    DIST2000, IPUM2000, ADMIN_NAME_2000, match_basis
  ) %>%
  arrange(regioncode, districtcode)

deterministic_observed_by_exact_code <- observed_exact_code_lookup %>%
  filter(exact_codebook_match) %>%
  select(regioncode, region_name, districtcode, gsps_district_name, name_norm, token_norm) %>%
  left_join(
    deterministic_full %>%
      select(regioncode, districtcode, DIST2000, IPUM2000, ADMIN_NAME_2000, match_basis),
    by = c("regioncode", "districtcode")
  ) %>%
  arrange(regioncode, districtcode)

wave1_household_geo <- read_dta(wave1_geo_path) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    regioncode = as.integer(as.numeric(regioncode)),
    districtcode_raw = as.integer(as.numeric(districtcode)),
    eacode = as.integer(as.numeric(eacode)),
    hhweight3 = as.numeric(hhweight3)
  ) %>%
  left_join(
    deterministic_full %>%
      select(
        regioncode, districtcode, gsps_district_name,
        DIST2000, IPUM2000, ADMIN_NAME_2000, match_basis
      ),
    by = c("regioncode", "districtcode_raw" = "districtcode")
  ) %>%
  mutate(
    fallback_dist2000 = if_else(
      is.na(DIST2000),
      as.integer(regioncode * 100L + districtcode_raw),
      NA_integer_
    ),
    fallback_basis = if_else(
      !is.na(fallback_dist2000),
      "fallback_regioncode_times_100_plus_districtcode",
      NA_character_
    ),
    fallback_dist2000 = if_else(
      regioncode == 8L & districtcode_raw == 109L,
      809L,
      fallback_dist2000
    ),
    fallback_basis = case_when(
      regioncode == 8L & districtcode_raw == 109L ~ "manual_override_region8_district109_to_809",
      TRUE ~ fallback_basis
    )
  ) %>%
  left_join(
    district2000_lookup %>%
      rename(
        fallback_dist2000 = DIST2000,
        fallback_IPUM2000 = IPUM2000,
        fallback_ADMIN_NAME_2000 = ADMIN_NAME_2000
      ),
    by = "fallback_dist2000"
  ) %>%
  mutate(
    district_id = coalesce(DIST2000, fallback_dist2000),
    IPUM2000 = coalesce(IPUM2000, fallback_IPUM2000),
    ADMIN_NAME_2000 = coalesce(ADMIN_NAME_2000, fallback_ADMIN_NAME_2000),
    district_match_basis = case_when(
      !is.na(DIST2000) ~ paste0("codebook_exact_", match_basis),
      !is.na(fallback_dist2000) ~ fallback_basis,
      TRUE ~ "unresolved"
    )
  ) %>%
  select(
    FPrimary, regioncode, districtcode_raw, eacode, hhweight3,
    gsps_district_name, district_id, IPUM2000, ADMIN_NAME_2000,
    district_match_basis
  )

wave1_household_geo_unresolved <- wave1_household_geo %>%
  filter(is.na(district_id)) %>%
  count(regioncode, districtcode_raw, name = "n_households") %>%
  arrange(regioncode, districtcode_raw)

wave1_hybrid_pairs <- wave1_household_geo %>%
  distinct(
    regioncode, districtcode_raw, gsps_district_name,
    district_id, IPUM2000, ADMIN_NAME_2000, district_match_basis
  ) %>%
  arrange(regioncode, districtcode_raw)

write_csv(codebook_lookup %>%
            select(regioncode, region_name, districtcode, gsps_district_name),
          file.path(output_dir, "gsps_mmda_lookup_from_codebook.csv"))

write_csv(deterministic_full,
          file.path(output_dir, "gsps_to_district2000_deterministic_full.csv"))

write_csv(unmatched_review,
          file.path(output_dir, "gsps_to_district2000_review_needed.csv"))

write_csv(
  deterministic_observed_by_exact_code %>%
    select(regioncode, region_name, districtcode, gsps_district_name,
           DIST2000, IPUM2000, ADMIN_NAME_2000, match_basis),
  file.path(output_dir, "gsps_wave1_exact_code_matches_to_district2000.csv")
)

write_csv(
  observed_exact_code_lookup %>%
    filter(!exact_codebook_match) %>%
    select(regioncode, districtcode, likely_reason),
  file.path(output_dir, "gsps_wave1_districtcode_diagnostic.csv")
)

write_csv(
  wave1_household_geo,
  file.path(output_dir, "gsps_wave1_household_geo_2010.csv")
)

write_csv(
  wave1_hybrid_pairs,
  file.path(output_dir, "gsps_wave1_hybrid_district_pairs.csv")
)

write_csv(
  wave1_household_geo_unresolved,
  file.path(output_dir, "gsps_wave1_household_geo_unresolved.csv")
)

cat("Saved codebook lookup:", file.path(output_dir, "gsps_mmda_lookup_from_codebook.csv"), "\n")
cat("Saved full deterministic concordance:", file.path(output_dir, "gsps_to_district2000_deterministic_full.csv"), "\n")
cat("Saved review file:", file.path(output_dir, "gsps_to_district2000_review_needed.csv"), "\n")
cat("Saved wave1 exact-code concordance:", file.path(output_dir, "gsps_wave1_exact_code_matches_to_district2000.csv"), "\n")
cat("Saved wave1 district diagnostic:", file.path(output_dir, "gsps_wave1_districtcode_diagnostic.csv"), "\n")
cat("Saved wave1 household geography:", file.path(output_dir, "gsps_wave1_household_geo_2010.csv"), "\n")
cat("Saved wave1 hybrid district pairs:", file.path(output_dir, "gsps_wave1_hybrid_district_pairs.csv"), "\n")
cat("Saved wave1 unresolved households:", file.path(output_dir, "gsps_wave1_household_geo_unresolved.csv"), "\n")
cat("Total MMDA rows in codebook:", nrow(codebook_lookup), "\n")
cat("Deterministically matched MMDA rows:", nrow(deterministic_full), "\n")
cat("MMDA rows needing review:", nrow(unmatched_review), "\n")
cat("Observed wave1 district pairs:", nrow(gsps_observed), "\n")
cat("Observed wave1 pairs with exact codebook code match:", sum(observed_exact_code_lookup$exact_codebook_match), "\n")
cat("Observed wave1 pairs without exact codebook code match:", sum(!observed_exact_code_lookup$exact_codebook_match), "\n")
cat("Wave1 households with mapped district_id:", sum(!is.na(wave1_household_geo$district_id)), "of", nrow(wave1_household_geo), "\n")
cat("Wave1 unresolved district pairs after hybrid rule:", nrow(wave1_household_geo_unresolved), "\n")
