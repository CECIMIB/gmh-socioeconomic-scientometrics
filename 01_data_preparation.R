# Script: 01_data_preparation.R
# Study: Socioeconomic development and knowledge generation in global mental health
# Purpose: Clean bibliographic records, link contextual indicators, deduplicate
#          corpus, and aggregate annual series by World Bank income group.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(readxl)
  library(stringr)
  library(tidyr)
  library(purrr)
  library(httr)
  library(jsonlite)
  library(wbstats)
})

# Directory paths (edit DATA_DIR and OUT_DIR to match local environment)
DATA_DIR <- "data"
OUT_DIR  <- "output"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Set FALSE to reproduce results from the frozen November 2024 indicator snapshot;
# set TRUE to rebuild indicator linkage from raw Scopus workbook and live APIs.
REBUILD_FROM_RAW_APIS <- FALSE


# --- Helper functions ---

normalize_journal <- function(x) {
  x %>%
    str_trim() %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9 ]", "")
}

weighted_mean_min <- function(x, w, min_obs = 3L) {
  ok <- !is.na(x) & !is.na(w)
  if (sum(ok) >= min_obs) weighted.mean(x[ok], w[ok]) else NA_real_
}

mean_min <- function(x, min_obs = 3L) {
  ok <- !is.na(x)
  if (sum(ok) >= min_obs) mean(x[ok]) else NA_real_
}

median_min <- function(x, min_obs = 3L) {
  ok <- !is.na(x)
  if (sum(ok) >= min_obs) median(x[ok]) else NA_real_
}

normalize_ratio_min <- function(num, den, min_obs = 3L) {
  ok <- !is.na(num) & !is.na(den)
  if (sum(ok) >= min_obs) {
    s_den <- sum(den[ok], na.rm = TRUE)
    if (!is.na(s_den) && s_den != 0) return(sum(num[ok], na.rm = TRUE) / s_den)
  }
  NA_real_
}

# Collapse OWID extreme poverty table to one national observation per country-year.
# Subnational urban/rural series (e.g., China, India) are dropped whenever a national
# series exists so left joins remain strictly one-to-one.
load_clean_extreme_poverty <- function(filepath) {
  read.csv(filepath, stringsAsFactors = FALSE) %>%
    rename(date = Year, country_raw = Country, ep_val = Share.below..2.15.a.day) %>%
    mutate(
      is_sub       = grepl("\\(rural\\)|\\(urban\\)", country_raw, ignore.case = TRUE),
      country_base = str_trim(gsub("\\(rural\\)|\\(urban\\)|\\(country\\)", "",
                                   country_raw, ignore.case = TRUE)),
      country      = recode(toupper(country_base),
                            "EGYPT"       = "EGYPT, ARAB REP.",
                            "RUSSIA"      = "RUSSIAN FEDERATION",
                            "IRAN"        = "IRAN, ISLAMIC REP.",
                            "TURKEY"      = "TURKIYE",
                            "VENEZUELA"   = "VENEZUELA, RB",
                            "SLOVAKIA"    = "SLOVAK REPUBLIC",
                            "SOUTH KOREA" = "KOREA, REP.",
                            "VIETNAM"     = "VIET NAM",
                            "SYRIA"       = "SYRIAN ARAB REPUBLIC",
                            "YEMEN"       = "YEMEN, REP.",
                            "PALESTINE"   = "WEST BANK AND GAZA"
      ),
      date = as.character(date)
    ) %>%
    group_by(country, date) %>%
    filter(!is_sub | all(is_sub)) %>%
    summarise(ep_clean_val = mean(as.numeric(ep_val), na.rm = TRUE), .groups = "drop")
}

# Three-step bibliographic deduplication and document eligibility filter:
# 1. Unique Scopus electronic identifier (UT), keeping best journal metrics.
# 2. Exclude ineligible document types (including BOOK) and ARTICLE IN PRESS stage.
# 3. Remove exact normalized DOI duplicates and strict title-year-journal-author
#    duplicates lacking distinct DOIs.
clean_and_deduplicate_records <- function(df) {
  excl_types <- c("ARTICLE IN PRESS", "BOOK", "BOOK CHAPTER",
                  "CONFERENCE PAPER", "CONFERENCE REVIEW",
                  "ERRATUM", "RETRACTED", "")
  
  df_ut <- df %>%
    mutate(
      q_rank = case_when(Cuartil == "Q1" ~ 1L, Cuartil == "Q2" ~ 2L,
                         Cuartil == "Q3" ~ 3L, Cuartil == "Q4" ~ 4L, TRUE ~ 5L),
      h_num  = suppressWarnings(as.numeric(`Índice H`)),
      tc_num = suppressWarnings(as.numeric(TC))
    ) %>%
    arrange(UT, q_rank, desc(h_num), desc(tc_num)) %>%
    distinct(UT, .keep_all = TRUE)
  
  df_elig <- df_ut %>%
    filter(!is.na(DT), !(str_trim(DT) %in% excl_types)) %>%
    filter(is.na(Publication.Stage) | str_trim(Publication.Stage) != "ARTICLE IN PRESS") %>%
    filter(!is.na(region), !(str_trim(region) %in% c("", "NA", "NO TIENE"))) %>%
    mutate(
      di_clean = str_to_lower(str_trim(DI)),
      has_di   = !is.na(di_clean) & di_clean != "" & di_clean != "na",
      ti_clean = str_replace_all(str_to_lower(str_trim(TI)), "[^a-z0-9]", ""),
      so_clean = str_replace_all(str_to_lower(str_trim(SO)), "[^a-z0-9]", ""),
      au1      = str_replace_all(str_to_lower(str_trim(str_extract(AU, "^[^;]+"))), "[^a-z0-9]", "")
    ) %>%
    arrange(q_rank, desc(h_num), desc(tc_num), UT)
  
  # Exact DOI deduplication
  df_d1 <- df_elig %>%
    filter(!has_di | !duplicated(di_clean))
  
  # Fallback deduplication for records without distinct DOIs
  strict_key <- paste0(df_d1$ti_clean, "_", df_d1$date, "_", df_d1$so_clean, "_", df_d1$au1)
  ok_strict  <- nchar(df_d1$ti_clean) >= 20 & df_d1$so_clean != "" &
    !is.na(df_d1$au1) & df_d1$au1 != ""
  
  df_d1 %>%
    mutate(s_key = ifelse(ok_strict, strict_key, NA_character_)) %>%
    group_by(s_key) %>%
    mutate(drop_strict = !is.na(s_key) & row_number() > 1L & (!has_di | !first(has_di))) %>%
    ungroup() %>%
    filter(!drop_strict) %>%
    select(-q_rank, -h_num, -tc_num, -di_clean, -has_di, -ti_clean,
           -so_clean, -au1, -s_key, -drop_strict)
}


# --- 1. Build or clean article-level dataset ---

ep_clean <- load_clean_extreme_poverty(
  file.path(DATA_DIR, "indicators/OWID/share-of-population-living-in-extreme-poverty.csv")
)

if (!REBUILD_FROM_RAW_APIS) {
  message("Loading frozen November 2024 merged dataset (data_filtered.csv)...")
  dat_raw <- read_csv(
    file.path(DATA_DIR, "data_filtered.csv"),
    col_types = cols(.default = "c"),
    show_col_types = FALSE
  )
  
  dat_clean <- clean_and_deduplicate_records(dat_raw) %>%
    select(-any_of("Share of population living in extreme poverty")) %>%
    left_join(ep_clean, by = c("country", "date")) %>%
    rename(`Share of population living in extreme poverty` = ep_clean_val) %>%
    rename_with(~ gsub("`", "", .x))
  
} else {
  message("Rebuilding dataset from raw Scopus export (data.xlsx) and external repositories...")
  raw_scopus <- read_xlsx(file.path(DATA_DIR, "data.xlsx"), col_types = "text", guess_max = 500000)
  ind_meta   <- read_xlsx(file.path(DATA_DIR, "column_names.xlsx"))
  sjr_2023   <- read_delim(file.path(DATA_DIR, "scimagojr2023.csv"), delim = ";", show_col_types = FALSE) %>%
    mutate(
      Title_clean = normalize_journal(Title),
      q_rank = case_when(`SJR Best Quartile` == "Q1" ~ 1L, `SJR Best Quartile` == "Q2" ~ 2L,
                         `SJR Best Quartile` == "Q3" ~ 3L, `SJR Best Quartile` == "Q4" ~ 4L, TRUE ~ 5L)
    ) %>%
    arrange(Title_clean, q_rank, desc(`H index`)) %>%
    distinct(Title_clean, .keep_all = TRUE)
  
  dat_base <- raw_scopus %>%
    rename(date = PY) %>%
    mutate(
      SO_clean = normalize_journal(SO),
      income   = ifelse(income %in% c("NO TIENE", "0"), NA_character_, income),
      region   = ifelse(region == "NO TIENE", NA_character_, region)
    ) %>%
    left_join(sjr_2023 %>% select(Title_clean, `SJR Best Quartile`, `H index`),
              by = c("SO_clean" = "Title_clean")) %>%
    mutate(
      Cuartil    = na_if(`SJR Best Quartile`, "-"),
      `Índice H` = as.character(`H index`)
    ) %>%
    select(-`SJR Best Quartile`, -`H index`)
  
  # Drop pre-existing indicator columns from raw workbook before clean joins
  dat_base <- dat_base[, -c(49:120, 122)]
  dat_clean <- clean_and_deduplicate_records(dat_base)
  
  # Harmonize country names for World Bank linkage
  wb_country_map <- c(
    "TAIWAN" = "CHINA", "CZECH REPUBLIC" = "CZECHIA", "YUGOSLAVIA" = "SERBIA",
    "EGYPT" = "EGYPT, ARAB REP.", "SUIZA" = "SWITZERLAND", "ENGLAND" = "UNITED KINGDOM",
    "BRASIL" = "BRAZIL", "RUSSIA" = "RUSSIAN FEDERATION", "ISLAND" = "ICELAND",
    "DINAMARK" = "DENMARK", "IRAN" = "IRAN, ISLAMIC REP.", "TURKEY" = "TURKIYE",
    "VENEZUELA" = "VENEZUELA, RB", "SLOVAKIA" = "SLOVAK REPUBLIC",
    "SOUTH KOREA" = "KOREA, REP.", "SYRIAN" = "SYRIAN ARAB REPUBLIC",
    "YEMEN" = "YEMEN, REP.", "PALESTINE" = "WEST BANK AND GAZA", "VIETNAM" = "VIET NAM"
  )
  dat_clean <- dat_clean %>%
    mutate(country = recode(toupper(country), !!!wb_country_map))
  
  wb_ids <- setdiff(na.omit(ind_meta$WB), c("MANUAL", "ALREADY IMPORTED"))
  wb_extra <- c("SP.POP.TOTL", "AG.LND.TOTL.K2", "SP.DYN.CBRT.IN",
                "SP.DYN.CDRT.IN", "SI.POV.MPWB", "SP.POP.1564.TO", "SP.POP.65UP.TO.ZS")
  wb_df <- wb_data(indicator = unique(c(wb_ids, wb_extra)))
  for (j in 5:ncol(wb_df)) {
    lbl <- attr(wb_df[[j]], "label")
    if (!is.null(lbl)) colnames(wb_df)[j] <- lbl
  }
  wb_df <- wb_df %>% mutate(country = toupper(country), date = as.character(date))
  
  wb_groups <- wb_cachelist$countries %>%
    transmute(country = toupper(country), wb_income = income_level) %>%
    distinct(country, .keep_all = TRUE)
  
  dat_clean <- dat_clean %>%
    rename(income_level = income) %>%
    left_join(wb_groups, by = "country") %>%
    mutate(income_level = coalesce(wb_income, income_level)) %>%
    select(-wb_income) %>%
    left_join(wb_df[, c("country", "date", colnames(wb_df)[5:ncol(wb_df)])],
              by = c("country", "date")) %>%
    left_join(ep_clean, by = c("country", "date")) %>%
    rename(`Share of population living in extreme poverty` = ep_clean_val) %>%
    rename_with(~ gsub("`", "", .x))
}

write_csv(dat_clean, file.path(OUT_DIR, "data_clean.csv"))
message(sprintf("Saved clean corpus: N = %d articles across %d countries (%s-%s).",
                nrow(dat_clean), n_distinct(dat_clean$country),
                min(as.numeric(dat_clean$date)), max(as.numeric(dat_clean$date))))


# --- 2. Aggregate country-year records to income-group-by-year panel ---

death_col <- intersect(c("Death rate, crude (per 1,000 people).x",
                         "Death rate, crude (per 1,000 people)"), names(dat_clean))[1]

indicators_weighted <- intersect(c(
  "Research and development expenditure (% of GDP)",
  "GDP per capita (current US$)",
  "Nurses and midwives (per 1,000 people)",
  "Physicians (per 1,000 people)",
  "Current health expenditure (% of GDP)",
  "Out-of-pocket expenditure (% of current health expenditure)",
  death_col,
  "Life expectancy at birth, total (years)",
  "Population ages 65 and above (% of total population)",
  "Government expenditures on mental health as a percentage of total government expenditures on health (%)",
  "Life expectancy of women", "Life expectancy of men", "Life expectancy both sexes",
  "Mental hospital admissions (per 100,000)",
  "Outpatient visits (per 100,000)",
  "Mental health outpatient facilities (per 100,000)",
  "Mental health day treatment facilities (per 100,000)",
  "Mental health units in general hospitals admissions (per 100,000)",
  "Psychiatrists working in mental health sector (per 100,000)",
  "Nurses working in mental health sector (per 100,000)",
  "Social workers working in mental health sector (per 100,000)",
  "Beds for mental health in general hospitals (per 100,000)",
  "Beds in mental hospitals (per 100,000)",
  "Mental health units in general hospitals (per 100,000)",
  "Psychologists working in mental health sector (per 100,000)",
  "Beds in community residential facilities (per 100,000)",
  "Share of population living in extreme poverty",
  "Share of people who say they are happy",
  "Average years of schooling",
  "Literacy rate, youth total (% of people ages 15-24)",
  "Literacy rate, adult total (% of people ages 15 and above)",
  "The Universal Health Coverage (UHC) Service Coverage Index",
  "Homicide rate",
  "Corruption Perception Index",
  "Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes",
  "Human Development Index",
  "Schizophrenia (DALYs)", "Bipolar disorder (DALYs)",
  "Anxiety disorders (DALYs)", "Eating disorders (DALYs)",
  "Schizophrenia (Prevalence)", "Anxiety disorders (Prevalence)",
  "Eating disorders (Prevalence)", "Bipolar disorder (Prevalence)"
), names(dat_clean))

indicators_summed <- intersect(c(
  "Charges for the use of intellectual property, payments (BoP, current US$)",
  "Population, total", "Deaths"
), names(dat_clean))

indicators_mean <- intersect(c(
  "Gini index", "Self-reported life satisfaction", "Income inequality: Atkinson index",
  "Human rights index", "Private civil liberties index", "LGBT+ legal equality index",
  "Rigorous and impartial public administration index", "State capacity index",
  "Functioning government index", "Political corruption index"
), names(dat_clean))

indicators_area <- intersect(
  "Percentage of territory effectively controlled by government", names(dat_clean)
)

num_cols <- unique(c(
  "date", "TC", "Índice H", "Population, total", "Land area (sq. km)",
  "Birth rate, crude (per 1,000 people)", death_col,
  "Multidimensional poverty headcount ratio (World Bank) (% of population)",
  "Population ages 15-64, total", "Child mortality rate",
  "Lifespan inequality: Gini coefficient in women",
  "Lifespan inequality: Gini coefficient in men",
  "Multidimensional Poverty Index (MPI)",
  "Share of population with no formal education",
  indicators_weighted, indicators_summed, indicators_mean, indicators_area
))

dat_num <- dat_clean %>%
  mutate(across(all_of(intersect(num_cols, names(dat_clean))),
                ~ suppressWarnings(as.numeric(.x))))

# Compute normalized ratio indicators prior to across() so rate denominators
# (e.g., crude death rate, working-age population) are not overwritten beforehand.
df_income_year <- dat_num %>%
  group_by(income_level, date) %>%
  summarise(
    publications   = n(),
    citations      = sum(TC, na.rm = TRUE),
    h_index_median = median_min(`Índice H`),
    `Child mortality rate` = normalize_ratio_min(
      `Child mortality rate`, `Birth rate, crude (per 1,000 people)`
    ) * 1000,
    `Lifespan inequality: Gini coefficient in women` = normalize_ratio_min(
      `Lifespan inequality: Gini coefficient in women`, .data[[death_col]]
    ),
    `Lifespan inequality: Gini coefficient in men` = normalize_ratio_min(
      `Lifespan inequality: Gini coefficient in men`, .data[[death_col]]
    ),
    `Multidimensional Poverty Index (MPI)` = normalize_ratio_min(
      `Multidimensional Poverty Index (MPI)`,
      `Multidimensional poverty headcount ratio (World Bank) (% of population)`
    ),
    `Share of population with no formal education` = normalize_ratio_min(
      `Share of population with no formal education`, `Population ages 15-64, total`
    ),
    across(all_of(indicators_weighted), ~ weighted_mean_min(.x, `Population, total`), .names = "{.col}"),
    across(all_of(indicators_area), ~ weighted_mean_min(.x, `Land area (sq. km)`), .names = "{.col}"),
    across(all_of(indicators_summed), ~ sum(.x, na.rm = TRUE), .names = "{.col}"),
    across(all_of(indicators_mean), ~ mean_min(.x), .names = "{.col}"),
    .groups = "drop"
  )


# --- 3. Build income-group moderator summary table for Stage 3 ---

oa_pattern <- "GOLD OPEN ACCESS|BRONZE OPEN ACCESS|GREEN OPEN ACCESS|HYBRID GOLD OPEN ACCESS"

mods_biblio <- dat_num %>%
  mutate(is_oa = grepl(oa_pattern, OA, ignore.case = TRUE)) %>%
  group_by(income_level) %>%
  summarise(
    avg_citations_per_paper = mean(TC, na.rm = TRUE),
    h_index_median          = median(`Índice H`, na.rm = TRUE),
    iqr_h_index             = IQR(`Índice H`, na.rm = TRUE),
    proportion_Q1           = mean(Cuartil == "Q1", na.rm = TRUE),
    proportion_Q2           = mean(Cuartil == "Q2", na.rm = TRUE),
    proportion_Q3           = mean(Cuartil == "Q3", na.rm = TRUE),
    proportion_Q4           = mean(Cuartil == "Q4", na.rm = TRUE),
    proportion_article      = mean(DT == "ARTICLE", na.rm = TRUE),
    proportion_review       = mean(DT == "REVIEW", na.rm = TRUE),
    proportion_editorial    = mean(DT == "EDITORIAL", na.rm = TRUE),
    proportion_letter       = mean(DT == "LETTER", na.rm = TRUE),
    proportion_note         = mean(DT == "NOTE", na.rm = TRUE),
    proportion_short_survey = mean(DT == "SHORT SURVEY", na.rm = TRUE),
    proportion_data_paper   = mean(DT == "DATA PAPER", na.rm = TRUE),
    proportion_open_access  = mean(is_oa, na.rm = TRUE),
    .groups = "drop"
  )

macro_mod_cols <- intersect(c(
  "Current health expenditure (% of GDP)", "GDP per capita (current US$)",
  "Human Development Index", "Out-of-pocket expenditure (% of current health expenditure)",
  "Research and development expenditure (% of GDP)",
  "Charges for the use of intellectual property, payments (BoP, current US$)",
  "Average years of schooling",
  "Literacy rate, adult total (% of people ages 15 and above)",
  "Literacy rate, youth total (% of people ages 15-24)",
  "Share of population with no formal education",
  "Share of population living in extreme poverty", "Gini index",
  "Income inequality: Atkinson index",
  "Lifespan inequality: Gini coefficient in men",
  "Lifespan inequality: Gini coefficient in women",
  "Multidimensional Poverty Index (MPI)",
  "Functioning government index", "Human rights index", "LGBT+ legal equality index",
  "Political corruption index", "Private civil liberties index",
  "Rigorous and impartial public administration index", "State capacity index",
  "Corruption Perception Index",
  "Percentage of territory effectively controlled by government"
), names(df_income_year))

mods_macro <- df_income_year %>%
  group_by(income_level) %>%
  summarise(across(all_of(macro_mod_cols), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

moderators_income <- left_join(mods_biblio, mods_macro, by = "income_level")

saveRDS(df_income_year, file.path(OUT_DIR, "df_income_year.rds"))
saveRDS(moderators_income, file.path(OUT_DIR, "moderators_income.rds"))
message("01_data_preparation.R completed.")