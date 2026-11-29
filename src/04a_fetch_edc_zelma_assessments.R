#!/usr/bin/env Rscript
# 04a_fetch_edc_zelma_assessments.R
# Fetches the most current district-level Grades 3, 5, 8 Math assessment data
# across all 50 states + DC from the Education Data Center (Zelma) v3.1 API.

suppressPackageStartupMessages({
  library(tidyverse)
  library(httr2)
})

args <- commandArgs(trailingOnly = TRUE)
cache_dir  <- if (length(args) >= 1 && args[1] != "") args[1] else "data_cache"
force_sync <- if (length(args) >= 2) as.logical(args[2]) else FALSE

dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

edc_version     <- "3.1"
candidate_years <- c(2025L, 2024L, 2023L)
states_51       <- c(state.abb, "DC")

out_cache_file <- file.path(cache_dir, sprintf("edc_zelma_v%s_math_g358_latest.rds", edc_version))

if (file.exists(out_cache_file) && !isTRUE(force_sync)) {
  message("EDC Zelma cache already exists: ", out_cache_file)
  quit(save = "no", status = 0)
}

parse_num_clean <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

fetch_state_year <- function(st, yr, version = "3.1") {
  url <- sprintf("https://eddatacenter.org/api/data/%s?state=%s&year=%d", version, st, yr)
  temp_csv <- tempfile(fileext = ".csv")
  on.exit(unlink(temp_csv), add = TRUE)
  
  resp <- tryCatch(
    request(url) |>
      req_timeout(300) |>
      req_retry(max_tries = 3, backoff = ~ 2) |>
      req_error(is_error = \(r) FALSE) |>
      req_perform(path = temp_csv),
    error = \(e) NULL
  )
  
  if (is.null(resp) || resp_status(resp) != 200L || !file.exists(temp_csv) || file.info(temp_csv)$size < 100) {
    return(NULL)
  }
  
  first_line <- readLines(temp_csv, n = 1, warn = FALSE)
  if (length(first_line) == 0 || str_detect(tolower(first_line), "^\\s*<(!doctype|html)")) {
    return(NULL)
  }
  
  raw_df <- readr::read_csv(
    temp_csv,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
  
  if (nrow(raw_df) == 0) return(NULL)
  
  filtered <- raw_df |>
    filter(
      DataLevel == "District",
      tolower(Subject) == "math",
      GradeLevel %in% c("G03", "G05", "G08"),
      StudentGroup == "All Students",
      StudentSubGroup == "All Students"
    )
  
  if ("AssmtType" %in% names(filtered)) {
    filtered <- filtered |>
      filter(is.na(AssmtType) | tolower(AssmtType) == "regular")
  }
  
  if (nrow(filtered) == 0) return(NULL)
  
  filtered |>
    transmute(
      GEOID           = str_pad(str_trim(NCESDistrictID), 7, pad = "0"),
      state_abbr      = StateAbbrev,
      dist_name       = DistName,
      sch_year        = SchYear,
      year            = yr,
      test_name       = AssmtName,
      prof_criteria   = ProficiencyCriteria,
      grade           = as.character(as.integer(str_extract(GradeLevel, "\\d+"))),
      n               = as.integer(round(parse_num_clean(StudentSubGroup_TotalTested))),
      lvl1_pct        = round(parse_num_clean(Lev1_percent) * 100, 1),
      lvl2_pct        = round(parse_num_clean(Lev2_percent) * 100, 1),
      lvl3_pct        = round(parse_num_clean(Lev3_percent) * 100, 1),
      lvl4_pct        = round(parse_num_clean(Lev4_percent) * 100, 1),
      lvl5_pct        = round(parse_num_clean(Lev5_percent) * 100, 1),
      prof_above_pct  = round(parse_num_clean(ProficientOrAbove_percent) * 100, 1),
      participation   = round(parse_num_clean(ParticipationRate) * 100, 1)
    ) |>
    filter(!is.na(GEOID), nchar(GEOID) == 7) |>
    distinct(GEOID, grade, .keep_all = TRUE)
}

message("Fetching Education Data Center (Zelma) v", edc_version, " district math assessments across ", length(states_51), " jurisdictions...")

all_states_df <- map(states_51, function(st) {
  res <- NULL
  used_yr <- NA_integer_
  for (yr in candidate_years) {
    attempt <- fetch_state_year(st, yr, version = edc_version)
    if (!is.null(attempt) && nrow(attempt) > 0) {
      res <- attempt
      used_yr <- yr
      break
    }
  }
  if (is.null(res) || nrow(res) == 0) {
    warning(sprintf("  [%s] No district math rows found across years %s", st, paste(candidate_years, collapse = "/")))
    return(tibble())
  }
  message(sprintf("  [%s] Retrieved %d district-grade math rows (Spring %d | %s)",
                  st, nrow(res), used_yr, res$test_name[1]))
  Sys.sleep(0.25)
  res
}) |>
  bind_rows()

if (nrow(all_states_df) == 0) {
  stop("Failed to retrieve any records from EDC API.")
}

saveRDS(all_states_df, out_cache_file)
message(sprintf(
  "Saved %d total district-grade math rows across %d states to: %s",
  nrow(all_states_df),
  n_distinct(all_states_df$state_abbr),
  out_cache_file
))


## PATCH MINNESOTA
library(tidyverse)
library(httr2)

parse_num_clean <- function(x) suppressWarnings(as.numeric(as.character(x)))

resp <- request("https://eddatacenter.org/api/data/3.1?state=MN&year=2025") |>
  req_perform()

mn_raw <- read_csv(
  I(resp_body_string(resp)),
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

mn_clean <- mn_raw |>
  filter(
    tolower(DataLevel) == "district",
    str_detect(tolower(Subject), "math"),
    GradeLevel %in% c("G03", "G05", "G08"),
    tolower(StudentGroup) == "all students",
    tolower(StudentSubGroup) == "all students"
  ) |>
  # Prefer "Regular" if both Regular and Combined exist, otherwise keep "Regular and alt"
  arrange(desc(tolower(coalesce(AssmtType, "")) == "regular")) |>
  transmute(
    GEOID           = str_pad(str_trim(NCESDistrictID), 7, pad = "0"),
    state_abbr      = StateAbbrev,
    dist_name       = DistName,
    sch_year        = SchYear,
    year            = 2025L,
    test_name       = AssmtName,
    prof_criteria   = ProficiencyCriteria,
    grade           = as.character(as.integer(str_extract(GradeLevel, "\\d+"))),
    n               = as.integer(round(parse_num_clean(StudentSubGroup_TotalTested))),
    lvl1_pct        = round(parse_num_clean(Lev1_percent) * 100, 1),
    lvl2_pct        = round(parse_num_clean(Lev2_percent) * 100, 1),
    lvl3_pct        = round(parse_num_clean(Lev3_percent) * 100, 1),
    lvl4_pct        = round(parse_num_clean(Lev4_percent) * 100, 1),
    lvl5_pct        = round(parse_num_clean(Lev5_percent) * 100, 1),
    prof_above_pct  = round(parse_num_clean(ProficientOrAbove_percent) * 100, 1),
    participation   = round(parse_num_clean(ParticipationRate) * 100, 1)
  ) |>
  filter(!is.na(GEOID), nchar(GEOID) == 7) |>
  distinct(GEOID, grade, .keep_all = TRUE)

existing <- readRDS("data_cache/edc_zelma_v3.1_math_g358_latest.rds") |>
  filter(state_abbr != "MN")

updated <- bind_rows(existing, mn_clean)
saveRDS(updated, "data_cache/edc_zelma_v3.1_math_g358_latest.rds")

message(sprintf("Added %d MN rows. Cache now has %d rows across %d jurisdictions.",
                nrow(mn_clean), nrow(updated), n_distinct(updated$state_abbr)))
