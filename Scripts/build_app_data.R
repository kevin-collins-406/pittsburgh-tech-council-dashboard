# =============================================================================
# build_app_data.R
# SW PA Tech Workforce — Shiny App Data Build
# Author: Kevin Collins | Pittsburgh Technology Council
# =============================================================================
# PURPOSE
#   Reads raw ACS microdata, BLS QCEW employment files, and geographic/
#   occupational crosswalks, then produces seven .rds files consumed by the
#   Shiny app in /App. Run this script whenever new data is released, then
#   republish the app from /App/app.R.
#
# HOW TO UPDATE THE DATA AND REPUBLISH
#   1. Drop new annual QCEW county CSVs into  Data/QCEW/
#   2. Replace the IPUMS ACS extract in       Data/ACS/   (keep the same name,
#      or update the filename on line ~50 below)
#   3. Open this project from the PTC_Tech_Workforce/ root and run this script
#      end-to-end (Source button in RStudio, or Ctrl+Shift+S / Cmd+Shift+S).
#   4. Open  App/app.R  and click "Publish" to push the refreshed app to
#      shinyapps.io.
#
# REQUIREMENTS
#   - R 4.2 or newer
#   - Packages: tidyverse, zoo, here  (install once with install.packages())
# =============================================================================


# ---- 1. Packages ------------------------------------------------------------

library(tidyverse)   # data wrangling (dplyr, tidyr, readr, ggplot2, etc.)
library(zoo)         # rollmean() for 3-year rolling averages
library(here)        # project-root-relative file paths (no setwd needed)


# ---- 2. Read raw data -------------------------------------------------------
# All paths are relative to the project root. `here()` resolves them
# automatically as long as the project is opened from PTC_Tech_Workforce/.

# IPUMS ACS person-level microdata extract (one row per surveyed person).
# Contains YEAR, STATEFIP, PUMA, OCCSOC, INDNAICS, INCWAGE, PERWT.
data <- read.csv(here("Data", "ACS", "usa_00005.csv"))

# Census 2020 PUMA-to-county allocation factors (skip first row of metadata).
puma_crosswalk <- read.csv(
  here("Data", "Crosswalks", "County_PUMA_Crosswalk.csv"),
  skip = 1
)

# 2010 PUMA -> 2020 PUMA crosswalk for harmonizing pre-2022 ACS geography.
puma_xwalk_10_20_raw <- read.csv(
  here("Data", "Crosswalks", "PUMA2010_PUMA2020_crosswalk.csv")
)

# BLS QCEW county-level annual employment files. Each CSV is one year; bind
# every file in /Data/QCEW into a single frame so adding next year's release
# requires no code change — just drop the new CSV in the folder.
qcew_files <- list.files(
  here("Data", "QCEW"),
  pattern = "\\.csv$",
  full.names = TRUE
)
qcew_raw <- bind_rows(lapply(qcew_files, read.csv))


# ---- 3. Tech-worker SOC code taxonomy ---------------------------------------
# OCCSOC uses 2010 SOC codes through ACS 2017 and 2018 SOC codes from ACS
# 2018 onward. We define tech workers in BOTH coding systems so the time
# series is continuous across the 2017-2018 boundary. Each code is grouped
# as core / adjacent / enabled following the project's three-tier taxonomy.

# --- Post-2018 (2018 SOC) ---------------------------------------------------
core_tech_post <- c(
  "151221",  # Computer & Information Research Scientists
  "151211",  # Computer Systems Analysts
  "151212",  # Information Security Analysts
  "151251",  # Computer Programmers
  "151252",  # Software Developers
  "151253",  # Software QA Analysts & Testers
  "151254",  # Web Developers
  "151255",  # Web & Digital Interface Designers
  "151230",  # Computer Network Architects / Support Specialists
  "15124X",  # Computer Occupations, All Other (partial aggregation)
  "151244",  # Network & Computer Systems Administrators
  "151241",  # Database Administrators & Architects
  "151299",  # Computer Occupations, All Other
  "113021",  # Computer & Information Systems Managers
  "172061",  # Computer Hardware Engineers
  "172070",  # Electrical & Electronics Engineers
  "152011",  # Actuaries
  "152031",  # Operations Research Analysts
  "1520XX"   # Misc. Mathematical Science Occupations
)

tech_adjacent_post <- c(
  "119041",  # Architectural & Engineering Managers
  "172011",  # Aerospace Engineers
  "1720XX",  # Engineers, All Other
  "172041",  # Chemical Engineers
  "172051",  # Civil Engineers
  "172081",  # Environmental Engineers
  "172110",  # Industrial Engineers
  "172121",  # Marine Engineers & Naval Architects
  "172131",  # Materials Engineers
  "172141",  # Mechanical Engineers
  "1721XX",  # Misc. Engineers
  "1721YY",  # Misc. Engineers (alt aggregation)
  "191020",  # Biological Scientists
  "1910XX",  # Misc. Life Scientists
  "192010",  # Astronomers & Physicists
  "192021",  # Atmospheric & Space Scientists
  "192030",  # Chemists & Materials Scientists
  "19204X",  # Environmental Scientists
  "192099",  # Misc. Physical Scientists
  "173023",  # Electrical & Electronic Engineering Technicians
  "17302X",  # Misc. Engineering Technicians
  "173031"   # Surveying & Mapping Technicians
)

tech_enabled_post <- c(
  "171011",  # Architects
  "171020",  # Surveyors
  "173011",  # Architectural & Civil Drafters
  "17301X",  # Misc. Drafters
  "194021",  # Biological Technicians
  "194031",  # Chemical Technicians
  "1940XX",  # Misc. Science Technicians
  "1940YY",  # Misc. Science Technicians (alt aggregation)
  "195010",  # Occupational Health & Safety Specialists
  "131111",  # Management Analysts
  "131161",  # Market Research Analysts
  "271024",  # Graphic Designers
  "273042",  # Technical Writers
  "2740XX",  # Misc. Media & Communication Workers
  "292072"   # Medical Records Specialists
)

all_post_2018 <- c(core_tech_post, tech_adjacent_post, tech_enabled_post)

# --- Pre-2018 (2010 SOC, mapped via IPUMS crosswalk) ------------------------
core_tech_pre <- c(
  "151111",  # -> 151221  Computer & Information Research Scientists
  "151121",  # -> 151211  Computer Systems Analysts
  "151122",  # -> 151212  Information Security Analysts
  "151131",  # -> 151251  Computer Programmers
  "15113X",  # -> 151252  Software Developers
  "151134",  # -> 151253  Software QA Analysts & Testers
  "151141",  # -> 151244  Database Administrators
  "151142",  # -> 151241  Network & Computer Systems Administrators
  "151143",  # -> 151230  Computer Network Architects
  "15114X",  # -> 15124X  Computer Occupations, All Other (partial)
  "151199",  # -> 151299  Computer Occupations, All Other
  "1510XX",  # -> broad pre-2013 computer scientists bucket
  "113021",  # -> 113021  Computer & Information Systems Managers
  "172061",  # -> 172061  Computer Hardware Engineers
  "172070",  # -> 172070  Electrical & Electronics Engineers
  "152011",  # -> 152011  Actuaries
  "152031",  # -> 152031  Operations Research Analysts
  "151150",  # -> 151230  Computer Support Specialists (combined pre-2018)
  "1520XX"   # -> 1520XX  Misc. Mathematical Science Occupations
)

tech_adjacent_pre <- c(
  "119041",  # Architectural & Engineering Managers
  "172011",  # Aerospace Engineers
  "1720XX",  # Engineers, All Other
  "172041",  # Chemical Engineers
  "172051",  # Civil Engineers
  "172081",  # Environmental Engineers
  "172110",  # Industrial Engineers
  "172121",  # Marine Engineers
  "172131",  # Materials Engineers
  "172141",  # Mechanical Engineers
  "1721XX",  # Misc. Engineers
  "1721YY",  # Misc. Engineers (alt aggregation)
  "191020",  # Biological Scientists
  "1910XX",  # Misc. Life Scientists
  "192010",  # Astronomers & Physicists
  "192021",  # Atmospheric & Space Scientists
  "192030",  # Chemists & Materials Scientists
  "19204X",  # Environmental Scientists
  "192099",  # Misc. Physical Scientists
  "173023",  # Electrical Engineering Technicians
  "17302X",  # Misc. Engineering Technicians
  "173020",  # -> 173023 + 17302X combined Engineering Technicians (pre-2018)
  "192040",  # -> 19204X combined Environmental Scientists (pre-2018)
  "173031"   # Surveying & Mapping Technicians
)

tech_enabled_pre <- c(
  "171011",  # Architects
  "171020",  # Surveyors
  "173011",  # Architectural & Civil Drafters
  "17301X",  # Misc. Drafters
  "194021",  # Biological Technicians
  "194031",  # Chemical Technicians
  "1940XX",  # Misc. Science Technicians
  "1940YY",  # Misc. Science Technicians (alt aggregation)
  "195010",  # Occupational Health & Safety Specialists
  "131111",  # Management Analysts
  "131161",  # Market Research Analysts
  "1311XX",  # Pre-2013 catch-all that included market research
  "271024",  # Graphic Designers
  "273042",  # Technical Writers
  "2740XX",  # Misc. Media Workers
  "271020",  # -> 271024 broader designers bucket (pre-2018)
  "292071"   # -> 292072 was carved from 292071 Medical Records Technicians in 2018
)

all_pre_2018 <- c(core_tech_pre, tech_adjacent_pre, tech_enabled_pre)


# ---- 4. Geographic filtering: 13-county SW PA region ------------------------
# County names exactly as written in County_PUMA_Crosswalk.csv. Edit this
# vector if the council ever expands or contracts the region of interest.

county_names <- c(
  "Allegheny PA", "Armstrong PA", "Beaver PA", "Bedford PA", "Butler PA",
  "Cambria PA", "Fayette PA", "Greene PA", "Indiana PA", "Lawrence PA",
  "Somerset PA", "Washington PA", "Westmoreland PA"
)

# Identify the 2020 PUMAs that overlap our 13 counties.
sw_pa_pumas_2020 <- puma_crosswalk %>%
  filter(County.name %in% county_names) %>%
  pull(PUMA..2022.) %>%
  unique()

# For each 2020 PUMA, compute the share of its population that falls in each
# of our counties. ACS person weights are multiplied by this allocation
# factor to split a PUMA's population across counties proportionally.
county_puma_weights_2020 <- puma_crosswalk %>%
  filter(PUMA..2022. %in% sw_pa_pumas_2020) %>%
  group_by(PUMA..2022., County.name) %>%
  summarise(county_pop_in_puma = sum(Total.population..2020.Census.),
            .groups = "drop") %>%
  group_by(PUMA..2022.) %>%
  mutate(allocation_factor = county_pop_in_puma / sum(county_pop_in_puma)) %>%
  ungroup() %>%
  filter(County.name %in% county_names) %>%
  group_by(PUMA..2022.) %>%
  mutate(allocation_factor = county_pop_in_puma / sum(county_pop_in_puma)) %>%
  ungroup()

# Build the 2010-to-2020 PUMA crosswalk for pre-2022 ACS records. The
# pPUMA10_Pop20 column comes in as "12.3%" strings; strip "%" and coerce.
# Drop overlaps under 1% as noise.
puma_xwalk_10_20 <- puma_xwalk_10_20_raw %>%
  filter(State10 == 42, PUMA20 %in% sw_pa_pumas_2020) %>%
  mutate(pPUMA10_Pop20 = as.numeric(gsub("%", "", pPUMA10_Pop20))) %>%
  filter(pPUMA10_Pop20 > 1) %>%
  select(PUMA10, PUMA20, pPUMA10_Pop20)

# 2010 PUMAs that map into our region.
sw_pa_pumas_2010 <- unique(puma_xwalk_10_20$PUMA10)


# ---- 5. Build region-level dataset (era-specific PUMA handling) -------------
# 2022+ ACS uses 2020 PUMAs natively, so map straight to counties.
# Pre-2022 ACS uses 2010 PUMAs, so map 2010 PUMA -> 2020 PUMA -> county.

data_post_2022 <- data %>%
  filter(STATEFIP == 42, YEAR >= 2022, PUMA %in% sw_pa_pumas_2020) %>%
  left_join(
    county_puma_weights_2020 %>%
      select(PUMA..2022., County.name, allocation_factor),
    by = c("PUMA" = "PUMA..2022."),
    relationship = "many-to-many"
  ) %>%
  mutate(adjusted_weight = PERWT * allocation_factor)

data_pre_2022 <- data %>%
  filter(STATEFIP == 42, YEAR < 2022, PUMA %in% sw_pa_pumas_2010) %>%
  left_join(puma_xwalk_10_20,
            by = c("PUMA" = "PUMA10"),
            relationship = "many-to-many") %>%
  mutate(puma_share = pPUMA10_Pop20 / 100) %>%
  left_join(
    county_puma_weights_2020 %>%
      select(PUMA..2022., County.name, allocation_factor),
    by = c("PUMA20" = "PUMA..2022."),
    relationship = "many-to-many"
  ) %>%
  # Final weight = person weight * 2010->2020 PUMA share * county allocation.
  mutate(adjusted_weight = PERWT * puma_share * allocation_factor) %>%
  filter(!is.na(County.name))

# Stack the two eras and restrict to 2015 onward (the analysis window).
data_sw_pa <- bind_rows(
  data_post_2022,
  data_pre_2022 %>% select(all_of(names(data_post_2022)))
) %>%
  filter(YEAR >= 2015)


# ---- 6. Industry sector + tech-worker flag ----------------------------------
# Map first NAICS digit to a broad sector matching QCEW industry groupings,
# and flag tech workers using the era-appropriate SOC code list.

data_sw_pa <- data_sw_pa %>%
  mutate(
    INDNAICS_clean = trimws(INDNAICS),
    naics_prefix   = substr(INDNAICS_clean, 1, 1),
    person         = 1,

    is_tech_worker = case_when(
      YEAR <= 2017 ~ OCCSOC %in% all_pre_2018,
      YEAR >= 2018 ~ OCCSOC %in% all_post_2018
    ),

    # NAICS prefix -> sector. NAICS sectors collapsed to match QCEW grouping.
    industry_sector = case_when(
      naics_prefix == "0"           ~ "Not in labor force",
      naics_prefix == "2"           ~ "Mining, Construction & Utilities",     # NAICS 21,22,23
      naics_prefix == "3"           ~ "Manufacturing",                        # NAICS 31-33
      naics_prefix == "4"           ~ "Trade, Transportation & Warehousing",  # NAICS 42,44-45,48-49
      naics_prefix == "5"           ~ "Information & Professional Services",  # NAICS 51-56
      naics_prefix == "6"           ~ "Education, Healthcare & Social Assistance", # NAICS 61,62
      naics_prefix == "7"           ~ "Leisure & Hospitality",                # NAICS 71,72
      naics_prefix %in% c("1", "8") ~ "Agriculture & Other Services",         # NAICS 11,81
      naics_prefix == "9"           ~ "Public Administration",                # NAICS 92
      TRUE                          ~ "Other"
    )
  )


# ---- 7. QCEW employment by county and sector --------------------------------
# Filter QCEW to our 13 counties at agglvl_code 74 (county-by-NAICS-sector
# totals, all ownership), 2015 onward. Map 2-digit NAICS codes to the same
# sector labels used in the ACS data so the two sources can be joined.

sw_pa_fips <- c(
  "42003",  # Allegheny
  "42005",  # Armstrong
  "42007",  # Beaver
  "42009",  # Bedford
  "42019",  # Butler
  "42021",  # Cambria
  "42051",  # Fayette
  "42059",  # Greene
  "42063",  # Indiana
  "42073",  # Lawrence
  "42111",  # Somerset
  "42125",  # Washington
  "42129"   # Westmoreland
)

# Lookup to attach readable county names to QCEW FIPS codes.
fips_to_county <- tibble(
  area_fips   = as.integer(sw_pa_fips),
  County.name = county_names
)

qcew_county <- qcew_raw %>%
  filter(area_fips %in% sw_pa_fips,
         agglvl_code == 74,
         year >= 2015) %>%
  left_join(fips_to_county, by = "area_fips") %>%
  mutate(
    industry_code_clean = trimws(industry_code),
    qcew_industry = case_when(
      industry_code_clean %in% c("21", "22", "23")            ~ "Mining, Construction & Utilities",
      industry_code_clean %in% c("31-33")                     ~ "Manufacturing",
      industry_code_clean %in% c("42", "44-45", "48-49")      ~ "Trade, Transportation & Warehousing",
      industry_code_clean %in% c("51", "52", "53", "54",
                                 "55", "56")                  ~ "Information & Professional Services",
      industry_code_clean %in% c("61", "62")                  ~ "Education, Healthcare & Social Assistance",
      industry_code_clean %in% c("71", "72")                  ~ "Leisure & Hospitality",
      industry_code_clean %in% c("81", "11")                  ~ "Agriculture & Other Services",
      industry_code_clean %in% c("92")                        ~ "Public Administration",
      TRUE                                                    ~ NA_character_
    )
  ) %>%
  filter(!is.na(qcew_industry)) %>%
  group_by(year, qcew_industry, County.name) %>%
  summarise(qcew_employment = sum(annual_avg_emplvl, na.rm = TRUE),
            .groups = "drop")

# Region-wide totals (sum across counties).
qcew_region <- qcew_county %>%
  group_by(year, qcew_industry) %>%
  summarise(qcew_employment = sum(qcew_employment), .groups = "drop")


# ---- 8. Tech density and 3-year rolling average -----------------------------
# % of workers in each industry classified as tech, by year. Smooth with a
# trailing 3-year mean to dampen ACS sampling noise.

tech_density <- data_sw_pa %>%
  filter(!industry_sector %in% c("Not in labor force", "Other")) %>%
  group_by(YEAR, industry_sector) %>%
  summarise(
    acs_total_workers = sum(adjusted_weight),
    acs_tech_workers  = sum(adjusted_weight[is_tech_worker]),
    .groups = "drop"
  ) %>%
  mutate(tech_pct = acs_tech_workers / acs_total_workers * 100) %>%
  arrange(industry_sector, YEAR) %>%
  group_by(industry_sector) %>%
  mutate(tech_pct_smooth = rollmean(tech_pct, k = 3, fill = NA, align = "right")) %>%
  ungroup()


# ---- 9. QCEW-scaled tech employment estimates -------------------------------
# Apply ACS-derived tech share to QCEW total employment to get an absolute
# headcount estimate. QCEW has full coverage; ACS has occupation detail.

tech_estimates <- tech_density %>%
  filter(!is.na(tech_pct_smooth)) %>%
  left_join(qcew_region,
            by = c("YEAR" = "year", "industry_sector" = "qcew_industry")) %>%
  mutate(
    est_tech_workers     = qcew_employment * (tech_pct_smooth / 100),
    est_non_tech_workers = qcew_employment - est_tech_workers,
    est_tech_workers_raw = qcew_employment * (tech_pct / 100)
  )


# ---- 10. Salary analysis ----------------------------------------------------
# Drop top-coded and zero earners. Compute weighted mean salaries overall and
# by industry, then derive the tech wage premium and smooth all three series.

salary_data <- data_sw_pa %>%
  filter(!industry_sector %in% c("Not in labor force", "Other"),
         INCWAGE > 0, INCWAGE < 999999)

# Single-row summary of overall, tech, and non-tech average salaries.
overall_salary <- salary_data %>%
  summarise(
    avg_salary_all      = weighted.mean(INCWAGE, adjusted_weight),
    avg_salary_tech     = weighted.mean(INCWAGE[is_tech_worker],
                                        adjusted_weight[is_tech_worker]),
    avg_salary_non_tech = weighted.mean(INCWAGE[!is_tech_worker],
                                        adjusted_weight[!is_tech_worker])
  )

salary_by_industry <- salary_data %>%
  group_by(YEAR, industry_sector) %>%
  summarise(
    avg_salary_industry = weighted.mean(INCWAGE, adjusted_weight),
    avg_salary_tech     = if (sum(is_tech_worker) > 0) {
      weighted.mean(INCWAGE[is_tech_worker], adjusted_weight[is_tech_worker])
    } else NA_real_,
    avg_salary_non_tech = if (sum(!is_tech_worker) > 0) {
      weighted.mean(INCWAGE[!is_tech_worker], adjusted_weight[!is_tech_worker])
    } else NA_real_,
    n_tech = sum(is_tech_worker),
    .groups = "drop"
  ) %>%
  mutate(
    tech_premium     = avg_salary_tech - avg_salary_industry,
    tech_premium_pct = (avg_salary_tech / avg_salary_industry - 1) * 100
  ) %>%
  arrange(industry_sector, YEAR) %>%
  group_by(industry_sector) %>%
  mutate(
    avg_salary_tech_smooth     = rollmean(avg_salary_tech, k = 3, fill = NA, align = "right"),
    avg_salary_industry_smooth = rollmean(avg_salary_industry, k = 3, fill = NA, align = "right"),
    tech_premium_pct_smooth    = (avg_salary_tech_smooth / avg_salary_industry_smooth - 1) * 100
  ) %>%
  ungroup()


# ---- 11. Pre-compute objects the Shiny app expects --------------------------
# Smoothed-only versions (drop NA leading rows) and the industry dropdown list.

tech_density_smooth <- tech_density %>%
  filter(!is.na(tech_pct_smooth))

salary_by_industry_smooth <- salary_by_industry %>%
  filter(!is.na(avg_salary_tech_smooth))

industry_list <- sort(unique(
  data_sw_pa %>%
    filter(!industry_sector %in% c("Not in labor force", "Other")) %>%
    pull(industry_sector)
))


# ---- 12. Save .rds files into /App ------------------------------------------
# These seven files are read by App/app.R on launch. Writing them directly
# into /App means republishing is one step: open app.R and click Publish.

app_dir <- here("App")

saveRDS(data_sw_pa,                file.path(app_dir, "data_sw_pa.rds"))
saveRDS(qcew_county,               file.path(app_dir, "qcew_county.rds"))
saveRDS(overall_salary,            file.path(app_dir, "overall_salary.rds"))
saveRDS(industry_list,             file.path(app_dir, "industry_list.rds"))
saveRDS(tech_density_smooth,       file.path(app_dir, "tech_density_smooth.rds"))
saveRDS(salary_by_industry_smooth, file.path(app_dir, "salary_by_industry_smooth.rds"))
saveRDS(tech_estimates,            file.path(app_dir, "tech_estimates.rds"))

message("Build complete. Open App/app.R and click Publish to refresh the dashboard.")
