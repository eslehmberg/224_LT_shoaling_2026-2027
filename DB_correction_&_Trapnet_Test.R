## Shoaling on 224
## author: ESL + AJC (and deepseek troubleshooting)
## date: V-XII, 2026
## notes: exploratory analyses of sexual dynamics of shoaling on 224 (IISD-ELA LTER lake) 

#### Load packages ####

library(dplyr)
library(tidyr)
library(janitor) # data cleaning
library(lubridate) # to put all dates in the same format
library(patchwork)
library(ggplot2)
library(stringr)
library(tibble)

# janitor, lubridate, stringr used for data cleaning; patchwork to stack plots 
# the rest are relatively self-explanatory
packages <- c("dplyr", "tidyr", "janitor", "lubridate", "patchwork",
              "ggplot2", "stringr", "tibble")

# if libraries not installed, install and then load
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}


#### set wd & load data ####
setwd("~/Desktop/postdoc_projects/IISD_ELA/data/")

# loading from new csv with whole data that Chris sent
df_new <- read.csv("CHay_ReUpped_Data/2026-12-10 extra data/RID#453 fish mmrcm L224 1973 to 2025 trout.csv")

# making sure I'm pulling the correct cols for analyses
colnames(df)
head(df)

# need the following columns to run o.g. code (leaving og dataframe intact but for reference)
#cols <- c("fish_individual_key", "monitoring_location", "year", "catch_date",
#          "capture_method_gear_type_code", "net", "weight", "total_length",
#          "fork_length", "fish_sex", "maturity", "age", "age_fin", "age_other")

# restrict years from 2000 - 2025, years of interest
df_21stC <- df_new[df_new$year >= 2000,] #4,352 obs

## filter out any capture method but gill netting
df_gillnet <- df_21stC[df_21stC$capture_method_gear_type_code == "F02",] # 2,511 obs

# get all set locations
# note: all North/South designations come from the senescence paper, if we took them all out, would be 49 obs
# left in below but will try removing further on
unique(df_gillnet$net) 

# set name vectors for designation
west_names <- c("West Side", "West", "South")
east_names <- c("East", "East Side", "North Net")

# make empty column to fill
df_gillnet$site_designation <- NA

# west fish
df_gillnet$site_designation[df_gillnet$net %in% west_names] <- "west"

# east fish
df_gillnet$site_designation[df_gillnet$net %in% east_names] <- "east"

# sum NAs to figure out how many are actually annotated in the database
sum(is.na(df_gillnet$site_designation)) # ugh, this is a full 1,863
sum(!is.na(df_gillnet$site_designation)) # 648 obs total

## I'm going to run this with the handful of records we have, but I think we're going to have to keep the merge
## those comment columns are too precious to lose (something we need to discuss for future data things?)

# filter out NAs, use only recorded sites
df_gillnet_noNA <- df_gillnet[!is.na(df_gillnet$site_designation),]

# also filter out any fish not recaptured
df_gillnet_noNA_R <- df_gillnet_noNA %>%
  group_by(fish_individual_key) %>%
  filter(n() > 1) %>%
  ungroup()

### woof, down to 395 observations

# check number of years
sort(unique(df_gillnet_noNA$year)) # 2014, 2015, 2016, 2017, 2022, 2023, 2025

## 14 NA values generated from this (and not in the 9 col); leaving in for now to make sure they're not just fish later assigned sex
df_gillnet_noNA$fish_sex[is.na(df_gillnet_noNA$fish_sex)] <- "9"

## number of unique males, females, and unknowns across dataset (i.e. total numbers)
pop_breakdown_df <- df_gillnet_noNA %>%
  group_by(fish_sex) %>%
  summarise(
    count = n_distinct(fish_individual_key)
  ) %>%
  pivot_wider(
    names_from = fish_sex,
    values_from = count)

#### run original code to determine homing vs. straying ####

# set designation by creating new column to filter by
df_gillnet_noNA_R <- df_gillnet_noNA_R %>%
  group_by(fish_individual_key, fish_sex) %>%
  mutate(
    site = case_when(
      all(site_designation == "west") ~ "West Only",
      all(site_designation == "east") ~ "East Only",
      TRUE ~ "Both Sites"  
    )
  )

site_sex_summary <- df_gillnet_noNA_R %>%
  group_by(fish_individual_key) %>%
  summarise(
    site = case_when(
      all(site_designation == "west") ~ "West Only",
      all(site_designation == "east") ~ "East Only",
      TRUE ~ "Both Sites"
    ),
    fish_sex = first(fish_sex),
    .groups = "drop"
  ) %>%
  group_by(site, fish_sex) %>%
  summarise(n_fish = n_distinct(fish_individual_key), .groups = "drop") %>%
  pivot_wider(
    names_from = fish_sex,
    values_from = n_fish,
    values_fill = 0
  )

# add col for total numbers for each designation
site_sex_summary$total_n <- rowSums(site_sex_summary[,2:4])

### hm, the sex ratio still mostly holds but males go from 60% in the analyses with more data to 80% here
### suggests we're introducing some stoachsticity by having these few obs in the analyses

#### merging the two databases for a more comprehensive approach ####

# data from old db will be tacked onto new

# 1. need to clean old db the same way we did before
# 2. need to merge based on fish_observation_key and FISH_KEY for years 2014-2017
    # a. slice out these years in both databases 
    # b. do the merge, remove superfluous cols
    # c. add back onto new db

# read in MDR database
df_old <- read.csv("223_224_fish_only_withZ.csv")

# restrict to 224
df_old <- df_old[df_old$LOCATION == "224",]

# first correct date format following AJC code
df_old <- df_old %>%
  mutate(
    DATE_nchar = nchar(DATE_CATCH_2),
  )

df2a <- df_old %>%
  filter(DATE_nchar == 9) %>%
  mutate(DATE_CATCH_ALL = format(dmy(DATE_CATCH_2), "%m/%d/%Y"))

df2b <- df_old %>%
  filter(DATE_nchar == 10) %>%
  mutate(DATE_CATCH_ALL = format(ymd(DATE_CATCH_2), "%m/%d/%Y"))

df2c <- df_old %>%
  filter(DATE_nchar == 0) %>%
  mutate(DATE_CATCH_ALL = DATE_CATCH)

df_old <- bind_rows(df2a, df2b, df2c)
rm(df2a, df2b, df2c)

# in the old data, there's also a time in the date column, so will need to remove that as well
df_old$DATE_CATCH_ALL <- str_remove(df_old$DATE_CATCH_ALL, " 0:00:00")

df_old <- df_old %>%
  mutate(
    Standardized_Date = as.Date(DATE_CATCH_ALL, format = "%m/%d/%Y"),
  )

### first rename cols to match new database
col.names <- c("fish_observation_key", "fish_individual_key", "monitoring_location",
               "year", "taxon_code", "weight","total_length", "fork_length", "fish_sex",
               "age", "age_fin", "dead", "general_comment", "catch_date")

colnames(df_old)[c(1,2,4:5, 11:19, 22)] <- col.names

head(df_old)

# slice out years of interest (2014-2017)
df_old.YOI <- df_old[df_old$year > 2014 & df_old$year <= 2017,]
df_new.YOI <- df_new[df_new$year > 2014 & df_new$year <= 2017,]

# merge two dataframes on fish_key col
df_YOI <- df_new.YOI %>%
  semi_join(df_old.YOI, by = "fish_observation_key") # removes additional cols in new

# need to remove the years fully from new db
yoi_exclude <- c(2014, 2015, 2016, 2017) 
df_new2 <- df_new |> filter_out(year %in% yoi_exclude) # 

# narrow new db down to only cols that exist in old
df_new3 <- df_new2 |> select(any_of(col.names))

#### START HERE sort old/clean col order to match new col order before binding rows (will prevent col duplication by binding) #####
df_new4 <- df_new3 |> 
  relocate(capture_recapture, .after = fish_tracked) |> 
  relocate(Year, .after = LOCATION) |>
  relocate(Standardized_Date, .after = last_col()) |> 
  relocate(AGE_FIN, .before = AGE) |>
  relocate(AGE_OTHER, .after = AGE)
  select(-c(capture_recapture, Month, Day, SESN, DATE_CATCH, ))

# need to fill all extra cols as NA when added back on
df_merge <- df_new2 %>%
  left_join(df_YOI, by = "fish_observation_key")



## try separating comments col for entire (new) database, if this work, no other old db manipulations needed

unique(df_merge$gene)
all_names <- c("West net", "East net", "W net", "E net", "north end", "south end", "north net", "southend", 
               "west net", "n. shore net", "n.shore net", "n.end", "main", "w net", "main site", "tree", 
               "rock face", "n.shore", "south net", "tree site", "c.l.net", "c.l. net", "inferredwest net",
               "c.l. main si", "c.l. main s", "c.l.main", "rock face ", "K's shore site", "n.shore(main)",
               "n.end(main)", "mainsite", "south", "north", "middle south", "ne site", "rock site", "north end site",
               "rockface site", "n.e.shore", "w.net", "sw shore", "NE site", "near tree site")

# create new column to denote a division of east or west end of the lake
# designations given by Sandy (via archived email) and cross-referencing with key black books and talking to LH^2
# for later years, come from the "net" col in the database

west_names <- c("West net", "W net", "south end", "southend", "west net", "w net", "inferredwest net",
                "rock face ", "K's shore site", "south", "middle south", "rock site", "rockface site", 
                "w.net", "sw shore","near tree site","tree","rock face", "south net", "tree site", "ne site", 
                "West net;", "west net;", "West End GN", "West Side", "South Net", "East")

east_names <- c("East net", "East Net", "E net", "north end", "north net",  
                "n. shore net", "n.shore net", "n.end", "main", "main site",  
                "n.shore", "c.l.net", "c.l. net", "CL Net", "East Side",
                "c.l. main si", "c.l. main s", "c.l.main",  "n.shore(main)",
                "n.end(main)", "mainsite", "north", "north end site", "West",
                "n.e.shore", "NE site", "Outflow Net", "Northshore Net", "North Net")

