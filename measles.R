library(tidyverse)
library(dplyr)
library(janitor)
library(lubridate)
library(data.table)
library(tidycensus)
library(readxl)
library(stringr)


#upload files
counties <- read.csv("county_pred_final.csv", colClasses = "character") %>% clean_names()

zips <- read.csv("zcta_pred_final.csv", colClasses = "character") %>% clean_names()

#clean up by removing rows where the "Risk Level" column is a numeric value, vestige from converting geojson to csv.
#remove x1 and geometry columns and rename risk level to be easier to look at in later data
counties <- counties %>% rename(risk_level_county = risk_level)
zips <- zips  %>% rename(risk_level_zcta = risk_level)

#fix CT fips
counties$county_fips <- gsub("09110","09003", counties$county_fips)
counties$county_fips <- gsub("09120","09001", counties$county_fips)
counties$county_fips <- gsub("09130","09009", counties$county_fips)
counties$county_fips <- gsub("09140","09013", counties$county_fips)
counties$county_fips <- gsub("09150","09015", counties$county_fips)
counties$county_fips <- gsub("09160","09005", counties$county_fips)
counties$county_fips <- gsub("09170","09007", counties$county_fips)
counties$county_fips <- gsub("09180","09011", counties$county_fips)
counties$county_fips <- gsub("09190","09001", counties$county_fips)

#fix SD fips
counties$county_fips <- gsub("46102","46113", counties$county_fips)

#now fix the double value for Fairfield County
#
#fairfield <- counties %>% filter(county_fips == "09001") %>% arrange(risk_level) %>%
#  group_by(county_fips) %>%
#  summarize(x1 = first(x1),
#            est_mean = mean(est_mean),
#            risk_level = first(risk_level),
#            local_i = mean(local_i),
#            p_value = mean(p_value),
#            highlow_cat = first(highlow_cat)) %>%
#relocate(x1, .before = county_fips)

#counties <- counties %>% filter(county_fips != "09001")
#counties <- rbind(counties, fairfield)

#bring in file that has county and state names associated with FIPS code
fips <- read.csv("State,_County_and_City_FIPS_Reference_Table_20251015.csv", colClasses = "character") %>% clean_names() %>% rename(county_fips = st_cnty_fips_code) %>%
  select(2,4,7) %>% distinct()

counties2 <- left_join(fips, counties, by = "county_fips")

#now switch CT back to planning regions for mapping and SD county back
counties2$county_fips <- gsub("09003","09110", counties2$county_fips)
counties2$county_fips <- gsub("09009","09130", counties2$county_fips)
counties2$county_fips <- gsub("09013","09140", counties2$county_fips)
counties2$county_fips <- gsub("09015","09150", counties2$county_fips)
counties2$county_fips <- gsub("09005","09160", counties2$county_fips)
counties2$county_fips <- gsub("09007","09170", counties2$county_fips)
counties2$county_fips <- gsub("09011","09180", counties2$county_fips)
counties2$county_fips <- gsub("46113","46102", counties2$county_fips)

counties2 <- counties2 %>% mutate(
  county_fips = case_when(
    county_fips == "09001" & x == "281" ~ "09120",
    county_fips == "09001" & x == "288" ~ "09190",
    TRUE ~ county_fips
  )) %>% mutate(county_name = case_when(
    county_fips == "09110" ~ "Capitol Planning Region",
    county_fips == "09120" ~ "Greater Bridgeport Planning Region",
    county_fips == "09130" ~ "Lower Connecticut River Valley Planning Region",
    county_fips == "09140" ~ "Naugatuck Valley Planning Region",
    county_fips == "09150" ~ "Northeastern Connecticut Planning Region",
    county_fips == "09160" ~ "Northwest Hills Planning Region",
    county_fips == "09170" ~ "South Central Connecticut Planning Region",
    county_fips == "09180" ~ "Southeastern Connecticut Planning Region",
    county_fips == "09190" ~ "Western Connecticut Planning Region",
    county_fips == "46102" ~ "Oglala Lakota",
    TRUE ~ county_name
  ))

#fix risk level
counties2 <- counties2 %>% mutate(risk_level_county = case_when(
  risk_level_county == "High Risk (60–69%)" ~ "Higher Risk (60–69%)",
  risk_level_county == "Low Risk (80–84%)" ~ "Lower Risk (80–84%)",
  TRUE ~ risk_level_county
))

counties2$risk_level_county <- gsub("%)", "% vaccinated)", counties2$risk_level_county)

#remove alaska and hawaii
counties2 <- counties2 %>% filter(state_code != "AK" & state_code != "HI")

#add in cases per state
#cdc <- read.csv("MeaslesCasesMap.csv") %>% clean_names() %>% rename(name = location) %>% select(3,5)
#states <- read.csv("data-map-state-abbreviations.csv") %>% clean_names()
#cdc <- left_join(cdc, states, by = "name") %>% select(-2) %>% rename(state_code = abbreviation)


#add in John's Hopkins file with county-level cases

download.file("https://raw.githubusercontent.com/CSSEGISandData/measles_data/main/measles_county_all_updates_detailed.csv", "measles_jhu.csv")

jhu <- read.csv("measles_jhu.csv", colClasses = "character") %>% clean_names()

jhu$value <- as.numeric(jhu$value)

jhu <- jhu %>% filter(outcome_type == "case_lab-confirmed")

jhu <- jhu %>%
  separate_wider_delim(
    cols = location_name,
    delim = ", ",
    names = c("location_name", "state"),
    too_few = "align_start",
    too_many = "merge"
  ) %>%
  select(1,2,3,5,7) %>% rename(county_fips = location_id) %>%
  mutate(county_fips = str_trim(county_fips),
         county_fips = if_else(nchar(county_fips) == 4,
                               paste0("0",county_fips), county_fips))


states <- read.csv("data-map-state-abbreviations.csv") %>% clean_names() %>% rename(state = name)

jhu <- left_join(jhu, states, by = "state") %>% select(-2)

jhu$date <- as.Date(jhu$date, format= "%Y-%m-%d")

jhu$year <- as.numeric(format(jhu$date, "%Y"))

jhu1 <- jhu %>%
  group_by(county_fips, abbreviation, year) %>%
  summarize(cases = sum(value)) %>%
  pivot_wider(names_from = year, values_from = cases) %>% clean_names() %>%
  rename(county_cases_2026 = x2026, county_cases_2025 = x2025, state_code = "abbreviation")

jhu2 <- jhu %>%
  group_by(abbreviation, year) %>%
  summarize(cases = sum(value)) %>%
  pivot_wider(names_from = year, values_from = cases) %>% clean_names() %>%
  rename(state_cases_2026 = x2026, state_cases_2025 = x2025, state_code = "abbreviation")

jhu2[is.na(jhu2)] <- 0

jhu3 <- left_join(jhu1, jhu2, by = "state_code")

#counties3 <- left_join(counties2, cdc, by = "state_code") %>% rename(cases = x2026)

counties_fips <- left_join(counties2, jhu3, by = c("county_fips", "state_code")) %>% select(-c(12,13))

counties_state <- left_join(counties2, jhu2, by = "state_code")

counties3 <- left_join(counties_state, counties_fips, by = c("county_name","state_code","county_fips","x","est_mean","risk_level_county","local_i","p_value",
                                                             "highlow_cat"))

counties3$county_cases_2026[is.na(counties3$county_cases_2026)] <- "No data"
counties3$county_cases_2025[is.na(counties3$county_cases_2025)] <- "No data"

#counties3 <- left_join(counties2, cdc, by = "state_code")

#refine est mean column to be easier to read as percent
counties3$est_mean <- as.numeric(counties3$est_mean)
counties3 <- counties3 %>% mutate(mean_vaccination_rate_county = round(est_mean*100,2))
counties3$county_name <- str_to_title(counties3$county_name)
counties3$county_state <- ifelse (
  !(grepl(" City", counties3$county_name) | grepl("Planning Region", counties3$county_name)),
  paste(counties3$county_name,"County,", counties3$state_code, sep = " "),
  paste(counties3$county_name,counties3$state_code, sep = ", "))

counties3 <- counties3 %>% select(1,2,3,6,11,10,12,13,14,15)

write.csv(counties3, "measles_counties_cases.csv")

#use census zcta2020 to county2020 crosswalk to find which zip codes are in which county
zipsx <- read.csv("tab20_zcta520_county20_natl.csv", colClasses = "character") %>% clean_names() %>% rename(zcta5 = geoid_zcta5_20, county_fips = geoid_county_20)
zipsct <- read.csv("ZIP-to-PlanningRegion.csv", colClasses = "character") %>% clean_names() %>% rename(zcta5 = zcta_5, county_fips = planning_region_geo_id, namelsad_county_20 = planning_region)
zipsct$county_fips <- paste("0", zipsct$county_fips, sep="")
zipsx <- rbind(zipsx, zipsct)
zips2 <- left_join(zips, zipsx, by = "zcta5")

#calculate est mean as percent
zips2$est_mean <- as.numeric(zips2$est_mean)
zips2 <- zips2 %>% mutate(mean_vaccination_rate_zips = round(est_mean*100,2))

#use zcta to zip code xwalk to find the approx city for zip solo file
zipsx2 <- read_excel("ZIP Code to ZCTA Crosswalk.xlsx") %>% clean_names() %>% filter(zip_type != "Post Office or large volume customer") %>% select(2,3,5) %>% rename(state_code = state, zcta5 = zcta)


#fix risk level

zips2 <- zips2 %>% mutate(risk_level_zcta = case_when(
  risk_level_zcta == "High Risk (60–69%)" ~ "Higher Risk (60–69%)",
  risk_level_zcta == "Low Risk (80–84%)" ~ "Lower Risk (80–84%)",
  TRUE ~ risk_level_zcta
))

zips2$risk_level_zcta <- gsub("%)", "% vaccinated)", zips2$risk_level_zcta)


zips3 <- left_join(zips, zipsx2, by = "zcta5")
zips3 <- left_join(zips3, jhu2, by = "state_code")
zips3$est_mean <- as.numeric(zips3$est_mean)
zips3 <- zips3 %>% mutate(mean_vaccination_rate_zips = round(est_mean*100,2))

#reorder columns so it's in the right order for table and rename them
zips3 <- zips3 %>% select(5,8,9,12,4,10,11) %>% rename(`Zip Code` = zcta5, Municipality = po_name, State = state_code, `Measles Risk Level` = risk_level_zcta, `Est. Mean Vaccination Rate` = mean_vaccination_rate_zips, `Statewide Measles Cases 2026` = state_cases_2026, `Statewide Measles Cases 2025` = state_cases_2025)


#remove "uninhabited" zip codes and duplicates
zips3 <- zips3 %>% filter(`Measles Risk Level` != "Uninhabited") %>% distinct()

write.csv(zips3, "measles_zips_cases.csv")

#combine counties and zips
data <- left_join(counties3, zips2, by = "county_fips")

#county_name, state_code, county_state, zcta5, county_fips, mean_vaccination_rate_county, risk_level_county, mean_vaccination_rate_zips, risk_level_zcta, cases
data2 <- data %>% select(1,2,10,15,3,9,4,19,14,5,6,7,8)


#collapse so each county is one line for mapping

data4 <- data2 %>%
  group_by(county_state, county_fips, county_cases_2026, state_cases_2026) %>%
  summarize(risk_level_county = first(risk_level_county),
            mean_vaccination_rate_county = first(mean_vaccination_rate_county),
            popup_info = paste0("<li><b>",zcta5,"</b>: ", risk_level_zcta,"</li>") %>% paste(collapse = "")) %>% ungroup() %>%
  mutate(popup_info = paste0("<ul>", popup_info, "</ul>"))

#zip_collapse <- data2 %>%
#  group_by(county_state) %>%
#  summarize(zip_codes = paste(unique(zcta5), collapse = ", ")) %>%
#  ungroup()
#zip_risk_collapse <- data2 %>%
#  group_by(county_state) %>%
#  summarize(risk_level_zcta = paste((risk_level_zcta), collapse = ", "))
#zip_mean_collapse <- data2 %>%
#  group_by(county_state) %>%
#  summarize(mean_vaccination_rate_zips = paste((mean_vaccination_rate_zips), collapse = ", "))

#data3 <- left_join(data3, zip_collapse, by = "county_state")
#data3 <- left_join(data3, zip_risk_collapse, by = "county_state")
#data3 <- left_join(data3, zip_mean_collapse, by = "county_state")


write.csv(data4, "measles_county_zips_cases.csv")

data5 <- data2 %>% select(1,2,3,4,5,7,6,9,8,10,12)
write_csv(data5, "measles_zips_cases_for_map.csv")

