#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(dplyr)
  library(jsonlite)
  library(purrr)
  library(readr)
  library(sf)
  library(stringr)
  library(tidyr)
})

district_path <- "data/raw/spatial/gh_admin2/geo2_gh2000.shp"
output_csv <- "data/raw/population/Ghana_2000_District_Population_GSS_final.csv"
candidate_csv <- "output/population_validation/ghana_2000_population_candidates.csv"
snippet_csv <- "output/population_validation/ghana_2000_google_books_snippets.csv"
cache_dir <- "output/population_validation/google_books_2000_cache"
query_plan_tsv <- "output/population_validation/ghana_2000_query_plan.tsv"

summary_book_id <- "9DWzAAAAIAAJ"
provisional_book_id <- "8DWzAAAAIAAJ"

regional_book_ids <- c(
  "001" = "ezqzAAAAIAAJ",  # Western
  "002" = "YTazAAAAIAAJ",  # Central
  "004" = "IjqzAAAAIAAJ",  # Volta
  "005" = "izazAAAAIAAJ",  # Eastern
  "006" = "KzazAAAAIAAJ",  # Ashanti
  "007" = "SDazAAAAIAAJ",  # Brong Ahafo
  "008" = "0TazAAAAIAAJ",  # Northern
  "009" = "_jazAAAAIAAJ",  # Upper East
  "010" = "2jmzAAAAIAAJ"   # Upper West
)

dir.create(dirname(output_csv), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(candidate_csv), recursive = TRUE, showWarnings = FALSE)
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(district_path)) {
  stop("Missing district shapefile: ", district_path, call. = FALSE)
}

normalize_text <- function(x) {
  x |>
    str_to_lower() |>
    str_replace_all("&", " and ") |>
    str_replace_all("[[:space:]]+", " ") |>
    str_replace_all("[–—−]", "-") |>
    str_replace_all("[^a-z0-9,./()\\- ]", " ") |>
    str_squish()
}

normalize_name <- function(x) {
  x |>
    normalize_text() |>
    str_replace_all("\\(.*?\\)", " ") |>
    str_replace_all("\\bmunicipality\\b", " ") |>
    str_replace_all("\\bmetropolitan\\b", " ") |>
    str_replace_all("\\bmetropolis\\b", " ") |>
    str_replace_all("\\bdistrict\\b", " ") |>
    str_replace_all("[./]", " ") |>
    str_replace_all("\\s*-\\s*", " ") |>
    str_squish()
}

alias_overrides <- list(
  "Accra" = c("Accra Metropolis", "Accra Metropolitan"),
  "Tema" = c("Tema Municipality"),
  "Cape Coast" = c("Cape Coast Municipality"),
  "Tamale" = c("Tamale Municipality"),
  "Mfantsiman" = c("Mfantsiman", "Mfantseman"),
  "Shama-Ahanta East" = c("Shama - Ahanta East"),
  "Mpohor-Wassa East" = c("Mpohor - Wassa East"),
  "Aowin-Suaman" = c("Aowin - Suaman"),
  "Juabeso-Bia" = c("Juabeso - Bia"),
  "Sefwi Wiawso" = c("Sefwi - Wiawso", "Sefwi - WiawsO"),
  "Bibiani-Anhwiaso-Bekwai" = c("Bibiani - Anhwiaso - Bekwai"),
  "Komenda-Edina-Eguafo-Abirem" = c("Komenda - Edina - Eguafo - Abirem"),
  "Abura-Asebu-Kwamankese" = c("Abura - Asebu - Kwamankese"),
  "Awutu-Efutu-Senya" = c("Awutu - Efutu - Senya"),
  "Asikuma-Odoben-Brakwa" = c("Asikuma - Odoben - Brakwa"),
  "Ajumako-Enyan-Essiam" = c("Ajumako - Enyan - Essiam", "Ajumako - Enyan - Esiam"),
  "Twifu-Heman-Lower Denkyira" = c("Twifo Hemang - Lower Denkyira"),
  "Jirapa-Lambussie" = c("Jirapa - Lambussie"),
  "New Juaben-Koforidua" = c("New Juaben", "New Juaben Municipality"),
  "Ashanti Akim South" = c("Ashanti Akim South", "Asante Akim South", "Asante - Akim South", "Akim South"),
  "Ashanti Akim North" = c("Ashanti Akim North", "Asante Akim North", "Asante - Akim North"),
  "Bosomtwi-Atwima-Kwawoma" = c(
    "Bosomtwi - Atwima - Kwawoma",
    "Bosomtwe - Atwima - Kwanwoma",
    "Bosomtwe - Kwanwoma",
    "Bosomtwe / Atwima / Kwanwoma"
  ),
  "Afigya Sekyere" = c("Afigya - Sekyere", "Afigya Sekyere"),
  "Chereponi-Saboba" = c("Chereponi - Saboba", "Saboba - Chereponi"),
  "Nadawli" = c("Nadowli"),
  "Bole" = c("Bole"),
  "East Gonja" = c("East Gonja"),
  "West Mamprusi" = c("West Mamprusi"),
  "East Mamprusi" = c("East Mamprusi"),
  "Bawku West" = c("Bawku West"),
  "Bawku East" = c("Bawku East"),
  "Dangme West" = c("Dangme West"),
  "Dangme East" = c("Dangme East")
)

build_alias_pattern <- function(name) {
  variants <- unique(c(name, alias_overrides[[name]]))
  variant_patterns <- map_chr(variants, function(variant) {
    words <- str_split(normalize_name(variant), "\\s+")[[1]]
    words <- words[words != ""]
    paste0("\\b", paste(words, collapse = "\\s*(?:-|/)?\\s*"), "\\b")
  })
  paste0(
    "(?:", paste(variant_patterns, collapse = "|"), ")",
    "(?:\\s+(?:district|municipality|metropolitan|metropolis))?"
  )
}

marker_regex <- regex(
  paste(
    c(
      "population by district by sex and locality",
      "population by district and sex",
      "district total sex population",
      "district total population sex",
      "total population 0-14 15-64",
      "share of total urban",
      "provisional results"
    ),
    collapse = "|"
  ),
  ignore_case = TRUE
)

districts <- st_read(district_path, quiet = TRUE) |>
  st_drop_geometry() |>
  transmute(
    ADMIN_NAME,
    IPUM2000 = as.character(IPUM2000),
    DIST2000 = as.character(DIST2000),
    PARENT = as.character(PARENT),
    region_book_id = unname(regional_book_ids[PARENT]),
    alias_pattern = map_chr(ADMIN_NAME, build_alias_pattern)
  ) |>
  arrange(PARENT, DIST2000)

query_plan <- bind_rows(
  districts |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = summary_book_id,
      query = paste(ADMIN_NAME, "Usual District"),
      query_method = "summary_usual"
    ),
  districts |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = summary_book_id,
      query = ADMIN_NAME,
      query_method = "summary_plain"
    ),
  districts |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = provisional_book_id,
      query = ADMIN_NAME,
      query_method = "provisional_plain"
    ),
  districts |>
    filter(!is.na(region_book_id)) |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = region_book_id,
      query = ADMIN_NAME,
      query_method = "regional_plain"
    ),
  districts |>
    filter(!is.na(region_book_id)) |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = region_book_id,
      query = paste(ADMIN_NAME, "district total male female"),
      query_method = "regional_total"
    ),
  districts |>
    filter(!is.na(region_book_id)) |>
    transmute(
      ADMIN_NAME,
      DIST2000,
      IPUM2000,
      PARENT,
      book_id = region_book_id,
      query = paste(ADMIN_NAME, "0-14 15-64 65+"),
      query_method = "regional_age"
    ),
  tibble::tribble(
    ~ADMIN_NAME, ~DIST2000, ~IPUM2000, ~PARENT, ~book_id, ~query, ~query_method,
    "Accra", "301", "003001", "003", summary_book_id,
    "Accra Metropolitan Share of Total Urban Population", "summary_special"
  )
) |>
  distinct(book_id, query, .keep_all = TRUE)

write_tsv(query_plan, query_plan_tsv)

fetch_query_result <- function(book_id, query) {
  safe_query <- query |>
    str_replace_all("[^A-Za-z0-9]+", "_") |>
    str_replace_all("^_+", "") |>
    str_replace_all("_+$", "")
  cache_file <- file.path(cache_dir, paste0(book_id, "__", safe_query, ".json"))

  if (!file.exists(cache_file)) {
    query_param <- URLencode(query, reserved = TRUE) |>
      str_replace_all("%20", "+")

    url <- paste0(
      "https://books.google.com/books?id=",
      book_id,
      "&jscmd=SearchWithinVolume2&q=",
      query_param
    )

    response <- system2("curl", c("-sL", url), stdout = TRUE, stderr = FALSE)
    writeLines(response, cache_file, useBytes = TRUE)
    Sys.sleep(0.25)
  }

  raw_text <- paste(readLines(cache_file, warn = FALSE), collapse = "\n")
  parsed <- tryCatch(fromJSON(raw_text), error = function(e) NULL)

  if (is.null(parsed)) {
    return(tibble(
      book_id = book_id,
      query = query,
      query_escaped = NA_character_,
      page_id = NA_character_,
      page_number = NA_character_,
      snippet_text = NA_character_
    ))
  }

  if (is.null(parsed$search_results) || parsed$number_of_results == 0) {
    return(tibble(
      book_id = book_id,
      query = query,
      query_escaped = parsed$search_query_escaped %||% NA_character_,
      page_id = NA_character_,
      page_number = NA_character_,
      snippet_text = NA_character_
    ))
  }

  search_results <- as_tibble(parsed$search_results)
  if (!"page_number" %in% names(search_results)) {
    search_results$page_number <- NA_character_
  }

  search_results |>
    transmute(
      book_id = book_id,
      query = query,
      query_escaped = parsed$search_query_escaped %||% NA_character_,
      page_id = page_id,
      page_number = as.character(page_number),
      snippet_text = snippet_text
    )
}

`%||%` <- function(x, y) if (is.null(x)) y else x

message("Fetching Google Books snippet cache...")
do_fetch <- Sys.getenv("GSS2000_FETCH", "1") != "0"

if (do_fetch) {
  snippet_results <- pmap_dfr(
    list(query_plan$book_id, query_plan$query),
    fetch_query_result
  )
} else {
  missing_cache <- query_plan |>
    mutate(
      cache_file = file.path(
        cache_dir,
        paste0(
          str_replace_all(book_id, "[^A-Za-z0-9]+", "_"),
          "__",
          query |>
            str_replace_all("[^A-Za-z0-9]+", "_") |>
            str_replace_all("^_+", "") |>
            str_replace_all("_+$", ""),
          ".json"
        )
      )
    ) |>
    filter(!file.exists(cache_file))

  if (nrow(missing_cache) > 0) {
    stop(
      "Cache is incomplete and GSS2000_FETCH=0. Missing cache files for ",
      nrow(missing_cache), " queries. Query plan written to ", query_plan_tsv,
      call. = FALSE
    )
  }

  snippet_results <- pmap_dfr(
    list(query_plan$book_id, query_plan$query),
    fetch_query_result
  )
}

snippet_results <- snippet_results |>
  distinct(book_id, query, page_id, snippet_text, .keep_all = TRUE) |>
  mutate(
    snippet_norm = normalize_text(snippet_text),
    has_population_marker =
      str_detect(snippet_norm, marker_regex) |
      (book_id == summary_book_id & page_number %in% as.character(c(19:26, 48))) |
      (book_id == provisional_book_id & str_detect(page_id, "^SA6-PA"))
  )

write_csv(snippet_results, snippet_csv)

extract_population <- function(snippet_norm, alias_pattern) {
  match <- str_match(
    snippet_norm,
    regex(
      paste0(alias_pattern, "\\s+([0-9][0-9,]*)"),
      ignore_case = TRUE
    )
  )

  if (nrow(match) == 0 || is.na(match[1, 2])) {
    return(NA_real_)
  }

  as.numeric(str_remove_all(match[1, 2], ","))
}

message("Extracting candidate district totals from snippets...")

candidate_rows <- pmap_dfr(
  list(
    snippet_results$book_id,
    snippet_results$query,
    snippet_results$page_id,
    snippet_results$page_number,
    snippet_results$snippet_text,
    snippet_results$snippet_norm,
    snippet_results$has_population_marker
  ),
  function(book_id, query, page_id, page_number, snippet_text, snippet_norm, has_population_marker) {
    if (is.na(snippet_text) || !has_population_marker) {
      return(tibble())
    }

    districts |>
      transmute(
        ADMIN_NAME,
        DIST2000,
        IPUM2000,
        PARENT,
        alias_pattern,
        population_2000 = map_dbl(alias_pattern, ~ extract_population(snippet_norm, .x)),
        source_book_id = book_id,
        source_query = query,
        source_page_id = page_id,
        source_page_number = page_number,
        snippet_text = snippet_text
      ) |>
      filter(!is.na(population_2000))
  }
)

manual_overrides <- tibble::tribble(
  ~ADMIN_NAME,                    ~population_2000, ~source_book_id, ~source_query,                              ~source_page_id, ~source_page_number, ~source_note,
  "Jomoro",                             111348,     "ezqzAAAAIAAJ", "Jomoro district total male female",         "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Nzema East",                         142871,     "ezqzAAAAIAAJ", "Jomoro district total male female",         "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Ahanta West",                         95140,     "ezqzAAAAIAAJ", "Jomoro district total male female",         "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Shama-Ahanta East",                  369166,     "ezqzAAAAIAAJ", "Jomoro district total male female",         "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Mpohor-Wassa East",                  122595,     "ezqzAAAAIAAJ", "Jomoro district total male female",         "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Wassa West",                         232699,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Wassa Amenfi",                       234384,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Aowin-Suaman",                       119133,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Juabeso-Bia",                        245035,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Sefwi Wiawso",                       148950,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Bibiani-Anhwiaso-Bekwai",            103256,     "ezqzAAAAIAAJ", "Wassa Amenfi 0-14 15-64 65+",               "PA19",          "19",               "Western regional report, Table 2.3 age characteristics",
  "Afigya Sekyere",                     119093,     "KzazAAAAIAAJ", "Afigya Sekyere 0-14 15-64 65",              "PA24",          "24",               "Ashanti regional report, derived from Table 2.7 age dependency counts: 53,839 (0-14) + 57,977 (15-64) + 7,277 (65+)"
) |>
  left_join(
    districts |> select(ADMIN_NAME, DIST2000, IPUM2000, PARENT),
    by = "ADMIN_NAME"
  )

candidate_rows <- bind_rows(
  candidate_rows |>
    mutate(source_note = "Google Books searchable snippet"),
  manual_overrides |>
    select(
      ADMIN_NAME, DIST2000, IPUM2000, PARENT, population_2000,
      source_book_id, source_query, source_page_id, source_page_number, source_note
    )
)

write_csv(
  candidate_rows |>
    arrange(DIST2000, population_2000, source_query),
  candidate_csv
)

resolved <- candidate_rows |>
  mutate(source_priority = if_else(source_book_id == provisional_book_id, 0L, 1L)) |>
  count(
    ADMIN_NAME, DIST2000, IPUM2000, PARENT, population_2000, source_priority,
    sort = TRUE, name = "hits"
  ) |>
  group_by(ADMIN_NAME, DIST2000, IPUM2000, PARENT) |>
  arrange(desc(source_priority), desc(hits), population_2000, .by_group = TRUE) |>
  slice(1) |>
  ungroup()

resolved_with_meta <- resolved |>
  left_join(
    candidate_rows |>
      group_by(ADMIN_NAME, DIST2000, IPUM2000, PARENT, population_2000) |>
      summarise(
        source_books = str_c(sort(unique(source_book_id)), collapse = "; "),
        source_queries = str_c(sort(unique(source_query)), collapse = " | "),
        source_pages = str_c(sort(unique(na.omit(source_page_number))), collapse = "; "),
        source_notes = str_c(sort(unique(source_note)), collapse = "; "),
        .groups = "drop"
      ),
    by = c("ADMIN_NAME", "DIST2000", "IPUM2000", "PARENT", "population_2000")
  ) |>
  rename(Population = population_2000) |>
  mutate(
    Year = 2000L,
    Source = "GSS 2000 PHC",
    Source_Book_Ids = source_books,
    Source_Pages = source_pages,
    Source_Queries = source_queries,
    Source_Note = source_notes
  ) |>
  select(
    ADMIN_NAME,
    IPUM2000,
    DIST2000,
    Year,
    Population,
    Source,
    Source_Book_Ids,
    Source_Pages,
    Source_Queries,
    Source_Note
  ) |>
  arrange(DIST2000)

missing_districts <- districts |>
  anti_join(resolved_with_meta, by = c("ADMIN_NAME", "IPUM2000", "DIST2000"))

if (nrow(missing_districts) > 0) {
  missing_path <- "output/population_validation/ghana_2000_missing_districts.csv"
  write_csv(missing_districts, missing_path)
  stop(
    "Could not resolve all 2000 districts from the final-report snippets. Missing list written to ",
    missing_path,
    call. = FALSE
  )
}

write_csv(resolved_with_meta, output_csv)

message("Wrote final 2000 district population file to ", output_csv)
