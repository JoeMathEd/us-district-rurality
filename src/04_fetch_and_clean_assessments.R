#!/usr/bin/env Rscript
# 04_fetch_and_clean_assessments.R
# Builds docs/data/math_assessments.json for Grades 3, 5, and 8 using:
#   Tier 1: Education Data Center (Zelma) v3.1 harmonized national state assessments
#   Tier 2: National EDFacts fallback (for any district missing in Zelma)
#   Tier 3: Optional local CSV overrides in data_raw/state_assessments/

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(jsonlite)
  library(educationdata)
})

args <- commandArgs(trailingOnly = TRUE)
cache_dir          <- if (length(args) >= 1 && args[1] != "") args[1] else "data_cache"
web_data_dir       <- if (length(args) >= 2 && args[2] != "") args[2] else "docs/data"
state_override_dir <- if (length(args) >= 3 && args[3] != "") args[3] else "data_raw/state_assessments"

dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(web_data_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Load cached CCD directory to validate 7-digit GEOIDs
ccd_files <- sort(list.files(cache_dir, pattern = "^nces_ccd_raw_\\d{4}\\.rds$", full.names = TRUE), decreasing = TRUE)
if (length(ccd_files) == 0) stop("No nces_ccd_raw_<year>.rds found in ", cache_dir)

ccd_df <- readRDS(ccd_files[1]) |>
  transmute(
    GEOID       = str_pad(as.character(leaid), 7, pad = "0"),
    state_fips  = str_pad(as.character(fips), 2, pad = "0"),
    state_leaid = as.character(state_leaid)
  ) |>
  distinct(GEOID, .keep_all = TRUE)

# 2. Tier 2 Baseline: EDFacts Fallback (only used for districts absent from Zelma)
probe_edfacts_year <- function(candidate_years = 2024:2018) {
  for (yr in candidate_years) {
    ok <- tryCatch({
      test <- suppressMessages(get_education_data(
        level = "school-districts",
        source = "edfacts",
        topic = "assessments",
        filters = list(year = yr, grade_edfacts = 3, fips = 11)
      ))
      nrow(test) > 0
    }, error = \(e) FALSE)
    if (isTRUE(ok)) return(yr)
  }
  NA_integer_
}

edfacts_cache_files <- sort(list.files(cache_dir, pattern = "^edfacts_math_g358_\\d{4}\\.rds$", full.names = TRUE), decreasing = TRUE)
if (length(edfacts_cache_files) > 0) {
  edfacts_year <- as.integer(str_extract(basename(edfacts_cache_files[1]), "\\d{4}"))
  message("Loading cached EDFacts fallback: ", edfacts_cache_files[1])
  edfacts_raw <- readRDS(edfacts_cache_files[1])
} else {
  edfacts_year <- probe_edfacts_year()
  edfacts_raw <- tibble()
  if (!is.na(edfacts_year)) {
    edfacts_cache_file <- file.path(cache_dir, sprintf("edfacts_math_g358_%d.rds", edfacts_year))
    message("Fetching EDFacts Grades 3, 5, 8 math fallback (", edfacts_year, ")...")
    all_fips <- sort(unique(as.integer(ccd_df$state_fips)))
    all_fips <- all_fips[!is.na(all_fips) & all_fips <= 56]
    edfacts_raw <- map_dfr(all_fips, function(st_fips) {
      Sys.sleep(0.2)
      tryCatch(
        suppressMessages(get_education_data(
          level = "school-districts",
          source = "edfacts",
          topic = "assessments",
          filters = list(year = edfacts_year, grade_edfacts = c(3, 5, 8), fips = st_fips)
        )),
        error = \(e) tibble()
      )
    })
    saveRDS(edfacts_raw, edfacts_cache_file)
  }
}

assessments_list <- list()

if (nrow(edfacts_raw) > 0) {
  edfacts_clean <- edfacts_raw |>
    mutate(
      GEOID = str_pad(as.character(leaid), 7, pad = "0"),
      grade = as.character(grade_edfacts)
    ) |>
    filter(grade %in% c("3", "5", "8"), GEOID %in% ccd_df$GEOID)
  
  for (col in intersect(c("race", "sex", "lep", "disability", "econ_disadvantaged", "homeless", "migrant", "foster_care"), names(edfacts_clean))) {
    edfacts_clean <- edfacts_clean |>
      filter(is.na(.data[[col]]) | .data[[col]] %in% c(99, "99", "All"))
  }
  
  prof_col <- intersect(c("math_test_pct_prof_midpt", "pct_prof_midpt"), names(edfacts_clean))[1]
  low_col  <- intersect(c("math_test_pct_prof_low", "pct_prof_low"), names(edfacts_clean))[1]
  high_col <- intersect(c("math_test_pct_prof_high", "pct_prof_high"), names(edfacts_clean))[1]
  num_col  <- intersect(c("math_test_num_valid", "num_valid"), names(edfacts_clean))[1]
  
  edfacts_grades <- edfacts_clean |>
    transmute(
      GEOID,
      grade,
      n = if (!is.na(num_col)) {
        val <- suppressWarnings(as.numeric(.data[[num_col]]))
        if_else(!is.na(val) & val >= 0, as.integer(round(val)), NA_integer_)
      } else NA_integer_,
      mid  = suppressWarnings(as.numeric(.data[[prof_col]])),
      low  = if (!is.na(low_col)) suppressWarnings(as.numeric(.data[[low_col]])) else NA_real_,
      high = if (!is.na(high_col)) suppressWarnings(as.numeric(.data[[high_col]])) else NA_real_
    ) |>
    distinct(GEOID, grade, .keep_all = TRUE) |>
    mutate(
      prof_pct = case_when(
        !is.na(mid) & mid >= 0 & mid <= 100 ~ round(mid, 1),
        !is.na(low) & !is.na(high) & low >= 0 & high <= 100 ~ round((low + high) / 2, 1),
        TRUE ~ NA_real_
      ),
      status = case_when(
        is.na(prof_pct) ~ "suppressed",
        !is.na(low) & !is.na(high) & low != high ~ "midpoint_estimate",
        TRUE ~ "exact"
      ),
      note = case_when(
        status == "midpoint_estimate" ~ sprintf("EDFacts interval: %g%%–%g%% proficient", low, high),
        status == "suppressed" ~ "Suppressed for small cohort privacy",
        TRUE ~ NA_character_
      )
    )
  
  assessments_list <- split(edfacts_grades, edfacts_grades$GEOID) |>
    map(function(df_g) {
      grades_out <- list()
      for (g in c("3", "5", "8")) {
        row <- df_g |> filter(grade == g)
        if (nrow(row) == 0 || is.na(row$prof_pct[1])) {
          grades_out[[g]] <- list(
            n = if (nrow(row) > 0) row$n[1] else NULL,
            pct = NULL,
            status = "suppressed",
            note = "Suppressed or unavailable"
          )
        } else {
          p_prof <- row$prof_pct[1]
          grades_out[[g]] <- list(
            n = row$n[1],
            pct = c(round(100 - p_prof, 1), p_prof),
            status = row$status[1],
            note = if (is.na(row$note[1])) NULL else row$note[1]
          )
        }
      }
      list(
        year = edfacts_year,
        test_name = "EDFacts Math",
        levels = c("Not Proficient", "Proficient or Above"),
        palette = c("#e07a5f", "#3d5a80"),
        grades = grades_out
      )
    })
}

# 3. Tier 1 Primary: Education Data Center (Zelma) v3.1 National State Assessments
edc_files <- sort(list.files(cache_dir, pattern = "^edc_zelma_v.*_math_g358_latest\\.rds$", full.names = TRUE), decreasing = TRUE)
if (length(edc_files) > 0) {
  message("Integrating Tier 1 EDC (Zelma) multi-level assessments from: ", edc_files[1])
  edc_df <- readRDS(edc_files[1]) |>
    mutate(
      GEOID = str_pad(str_trim(as.character(GEOID)), 7, pad = "0"),
      grade = as.character(grade)
    ) |>
    filter(grade %in% c("3", "5", "8"), GEOID %in% ccd_df$GEOID)
  
  edc_by_geoid <- split(edc_df, edc_df$GEOID)
  
  edc_list <- edc_by_geoid |>
    map(function(df_g) {
      r1 <- df_g[1, ]
      has_5_levels <- any(!is.na(df_g$lvl5_pct))
      has_4_levels <- any(!is.na(df_g$lvl1_pct) & !is.na(df_g$lvl2_pct) & !is.na(df_g$lvl3_pct) & !is.na(df_g$lvl4_pct))
      
      if (has_5_levels) {
        lvl_names <- c("Level 1", "Level 2", "Level 3", "Level 4", "Level 5")
        pal <- c("#d95f02", "#fc8d62", "#fee08b", "#66c2a5", "#1b9e77")
      } else if (has_4_levels) {
        lvl_names <- c("Level 1", "Level 2", "Level 3", "Level 4")
        pal <- c("#d95f02", "#fc8d62", "#66c2a5", "#1b9e77")
      } else {
        lvl_names <- c("Not Proficient", "Proficient or Above")
        pal <- c("#e07a5f", "#3d5a80")
      }
      
      prof_note_prefix <- if (!is.na(r1$prof_criteria) && r1$prof_criteria != "") {
        paste0("Proficient = ", r1$prof_criteria)
      } else {
        NULL
      }
      
      grades_out <- list()
      for (g in c("3", "5", "8")) {
        row <- df_g |> filter(grade == g)
        if (nrow(row) == 0) {
          grades_out[[g]] <- list(
            n = NULL,
            pct = NULL,
            status = "suppressed",
            note = "Unavailable for grade"
          )
          next
        }
        
        n_val <- if (!is.na(row$n[1])) as.integer(row$n[1]) else NULL
        l1 <- row$lvl1_pct[1]; l2 <- row$lvl2_pct[1]; l3 <- row$lvl3_pct[1]; l4 <- row$lvl4_pct[1]; l5 <- row$lvl5_pct[1]
        p_abv <- row$prof_above_pct[1]
        
        if (has_5_levels && !any(is.na(c(l1, l2, l3, l4, l5)))) {
          grades_out[[g]] <- list(
            n = n_val,
            pct = round(c(l1, l2, l3, l4, l5), 1),
            status = "exact",
            note = prof_note_prefix
          )
        } else if (!has_5_levels && has_4_levels && !any(is.na(c(l1, l2, l3, l4)))) {
          grades_out[[g]] <- list(
            n = n_val,
            pct = round(c(l1, l2, l3, l4), 1),
            status = "exact",
            note = prof_note_prefix
          )
        } else if (!is.na(p_abv)) {
          # District reported overall proficiency even though individual level buckets were suppressed
          pct_vec <- if (has_5_levels) {
            c(round(100 - p_abv, 1), 0, 0, round(p_abv, 1), 0)
          } else if (has_4_levels) {
            c(round(100 - p_abv, 1), 0, round(p_abv, 1), 0)
          } else {
            c(round(100 - p_abv, 1), round(p_abv, 1))
          }
          grades_out[[g]] <- list(
            n = n_val,
            pct = pct_vec,
            status = "proficiency_only",
            note = paste(c(prof_note_prefix, "Level breakdown suppressed; showing overall proficiency"), collapse = " | ")
          )
        } else {
          grades_out[[g]] <- list(
            n = n_val,
            pct = NULL,
            status = "suppressed",
            note = "Suppressed for small cohort privacy"
          )
        }
      }
      
      list(
        year = as.integer(r1$year),
        test_name = as.character(r1$test_name),
        levels = lvl_names,
        palette = pal,
        grades = grades_out
      )
    })
  
  assessments_list[names(edc_list)] <- edc_list
  message(sprintf("Applied EDC (Zelma) assessments across %d districts.", length(edc_list)))
}

# 4. Tier 3 Hook: Optional Local State DOE Overrides (CSV files in data_raw/state_assessments/)
override_files <- list.files(state_override_dir, pattern = "\\.csv$", full.names = TRUE)
if (length(override_files) > 0) {
  message("Applying Tier 3 local state assessment overrides from: ", state_override_dir)
  overrides_df <- map_dfr(override_files, ~ read.csv(.x, colClasses = c(GEOID = "character", grade = "character"))) |>
    mutate(GEOID = str_pad(GEOID, 7, pad = "0")) |>
    filter(grade %in% c("3", "5", "8"), GEOID %in% ccd_df$GEOID)
  
  overrides_by_geoid <- split(overrides_df, overrides_df$GEOID)
  
  tier3_list <- overrides_by_geoid |>
    map(function(df_g) {
      r1 <- df_g[1, ]
      lvl_names <- c(
        if ("lvl1_label" %in% names(r1) && !is.na(r1$lvl1_label)) r1$lvl1_label else "Level 1",
        if ("lvl2_label" %in% names(r1) && !is.na(r1$lvl2_label)) r1$lvl2_label else "Level 2",
        if ("lvl3_label" %in% names(r1) && !is.na(r1$lvl3_label)) r1$lvl3_label else "Level 3",
        if ("lvl4_label" %in% names(r1) && !is.na(r1$lvl4_label)) r1$lvl4_label else "Level 4"
      )
      grades_out <- list()
      for (g in c("3", "5", "8")) {
        row <- df_g |> filter(grade == g)
        if (nrow(row) == 0 || any(is.na(c(row$lvl1_pct[1], row$lvl2_pct[1], row$lvl3_pct[1], row$lvl4_pct[1])))) {
          grades_out[[g]] <- list(
            n = if (nrow(row) > 0 && !is.na(row$n[1])) as.integer(row$n[1]) else NULL,
            pct = NULL,
            status = "suppressed",
            note = if (nrow(row) > 0 && "note" %in% names(row) && !is.na(row$note[1])) row$note[1] else "Suppressed for small cohort privacy"
          )
        } else {
          grades_out[[g]] <- list(
            n = if (!is.na(row$n[1])) as.integer(row$n[1]) else NULL,
            pct = round(c(row$lvl1_pct[1], row$lvl2_pct[1], row$lvl3_pct[1], row$lvl4_pct[1]), 1),
            status = if ("status" %in% names(row) && !is.na(row$status[1])) row$status[1] else "exact",
            note = if ("note" %in% names(row) && !is.na(row$note[1])) row$note[1] else NULL
          )
        }
      }
      list(
        year = as.integer(r1$year),
        test_name = as.character(r1$test_name),
        levels = lvl_names,
        palette = c("#d95f02", "#fc8d62", "#66c2a5", "#1b9e77"),
        grades = grades_out
      )
    })
  
  assessments_list[names(tier3_list)] <- tier3_list
}

web_geojson <- file.path(web_data_dir, "districts_poc.geojson")
if (file.exists(web_geojson)) {
  map_geoids <- sf::read_sf(web_geojson, quiet = TRUE)$GEOID
  assessments_list <- assessments_list[intersect(names(assessments_list), map_geoids)]
}

out_json <- file.path(web_data_dir, "math_assessments.json")

write_json(assessments_list, out_json, auto_unbox = TRUE, null = "null")
message(sprintf("Exported math assessments for %d districts to %s (%.2f MB)",
                length(assessments_list), out_json, file.info(out_json)$size / 1e6))