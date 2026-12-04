## Shoaling on 224
## author: ESL + AJC (and deepseek troubleshooting)
## date: V-XII, 2026
## notes: exploratory analyses of sexual dynamics of shoaling on 224 (IISD-ELA LTER lake) 

#### README ####
### dataframes imported for analyses

### these are combined so that #1 is restricted from 1973-2013 and #2 is 2014-current
 #1. data 1973-2017 --> 223_224_fish_only_withZ.csv ## this is data from the main access database Mike has that he extracted for me
 #2. data 2014-2025 -->  RID#453 fish morpho mark recapture_224_updated.csv ## this was requested from Chris and is the updated database

### key dataframes for results
 #1. pop_breakdown_df --> M/F/NS included in paper with appearance counts
 #2. fidelity_summary_by_individual --> only homing individuals (M/F/NS with their shoals)
 #3. both_summary_by_individual --> straying individuals (M/F/NS, with entries duplicated bc it shows counts on both shoals)
 #4. z_count_homing and z_count_plastic are important for looking at single season recaps, but you need the additional lines of code to have it make sense (i.e. no specific dataframe for that section)
 #5. both_shoal_pref --> preference ratio calculated for each fish that strays; both_sex_pref breaks down by sex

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

#### load data ####

setwd("~/Desktop/postdoc_projects/IISD_ELA/data/")
#setwd("C:/Users/ajchapelsky/OneDrive - IISD/Documents/Analysis R/L224 shoaling/Input")

# read in raw data
df <- read.csv(file = "223_224_fish_only_withZ.csv")
recent_df <- read.csv(file = "historical_data/RID#453 fish morpho mark recapture_224_updated.csv")
#df <- read.csv(file = "Input/223_224_fish_only_withZ.csv") #for AJ
#recent_df <- read.csv(file = "Input/RID#453 fish morpho mark recapture_224.csv") #for AJ
recent_df <- read.csv(file = "Input/RID#453 fish morpho mark recapture_224_updated.csv") #for AJ
telemetry <- read.csv(file = "L224 telemetry fish info_2026-12-08.csv")

#### clean data ####

### 1973-2013
# df with Zs has different data types so quick conversion to make the rest of the code work
df <- df %>% mutate_if(is.factor, as.integer) #convert factors into integers, df reads in without factors for AJ 2026-Nov-27

# date conversions --> a chunk of the older data is in day-mo-year and another is in mo-day-year
# converting all to mo-day-year before merging columns  #AJ 2026-Nov-27: this is not properly correcting values like 30-May-16
# df <- df %>%
#   mutate(
#     DATE_CATCH_2_clean = format(ymd(DATE_CATCH_2), "%m/%d/%Y"),
#   )
##############  AJ Addition starts here                  #####################################################
df <- df %>%
    mutate(
      DATE_nchar = nchar(DATE_CATCH_2),
     )

df2a <- df %>%
  filter(DATE_nchar == 9) %>%
  mutate(DATE_CATCH_ALL = format(dmy(DATE_CATCH_2), "%m/%d/%Y"))

df2b <- df %>%
  filter(DATE_nchar == 10) %>%
  mutate(DATE_CATCH_ALL = format(ymd(DATE_CATCH_2), "%m/%d/%Y"))
  
df2c <- df %>%
  filter(DATE_nchar == 0) %>%
  mutate(DATE_CATCH_ALL = DATE_CATCH)

df <- bind_rows(df2a, df2b, df2c)
rm(df2a, df2b, df2c)
##############  AJ Addition ends here                    #####################################################
#   # added by AJ 2026-Nov-30
# df$DATE_CATCH_ALL2 <- as.Date(df$DATE_CATCH_ALL, format = "%d/%m/%Y") #not all dates in consistent format, should now be corrected above
 
# # date_catch & date_catch_2 columns need to be merged #now done above
# df <- df2 %>%
#   unite("DATE_CATCH_ALL", DATE_CATCH, DATE_CATCH_2a_clean, DATE_CATCH_2b_clean, sep = "", na.rm = TRUE, remove = FALSE)

# in the earlier data, there's also a time, so will need to remove that as well
df$DATE_CATCH_ALL <- str_remove(df$DATE_CATCH_ALL, " 0:00:00")

df<- df %>%
  mutate(
    Standardized_Date = as.Date(DATE_CATCH_ALL, format = "%m/%d/%Y"),
  )

# slice out years before 2013 (they will be tacked on with up-to-date records)
df <- df[df$Year <= 2013,] #12415 obs

### 2014-2025

# 2024/2025 is missing an entry in the year column, so using catch_date to fill 

# paste over already filled years
recent_df$year_updated <- recent_df$year

# loop to fill rest
recent_df$year_updated <- ifelse(
  is.na(recent_df$year_updated),
  year(dmy(recent_df$catch_date)),
  recent_df$year_updated
)

## keep only columns needed to merge with older data
recent_df2 <- recent_df[,c(5,6,8,11,13,18:21,23,24,25,44,47,48,65)] #AJ added 25 "AGE_OTHER"

# rename the cols in recent_df2, so there are no errors with appending
colnames(recent_df2)[c(1:4,6:16)] <-c("FISH_KEY", "fish_tracked", "LOCATION",
                                      "Standardized_Date", "WEIGHT",
                                      "TOTAL_LENGTH", "FORK_LENGTH", "SEX",
                                      "AGE", "AGE_FIN", "AGE_OTHER", "DEAD", "COMMENTS", 
                                      "capture_recapture", "Year")
# rearrange new df columns for concatenate
recent_df3 <- recent_df2 |> 
  relocate(capture_recapture, .after = fish_tracked) |> 
  relocate(Year, .after = LOCATION) |>
  relocate(Standardized_Date, .after = last_col()) |> 
  relocate(AGE_FIN, .before = AGE) |>
  relocate(AGE_OTHER, .after = AGE)

recent_df3$Standardized_Date <- format(ymd(recent_df3$Standardized_Date), "%Y-%m-%d")

### concatenate two dfs
# shorten df to match recent_df3
df2 <- df[,c(1:5,12:19,22)] #AJ updated 2026-Nov-30

# add col with shoal to old df (this will be something I need to deal with later because of the way I separated them)
df2 <- df2 %>%
  add_column(net = NA, .after = "Year") %>%
  add_column(AGE_OTHER = NA, .after = "AGE")

# bind them together
super_df <- rbind(df2, recent_df3)

### create 224 df from whole dataset
df_224.ALL <- super_df[super_df$LOCATION == 224,] #AJ 2026-Dec-11 7716 obs. of 16 variables

## important: 2018, 2020, 2022, and 2024 are "off" sampling years on L224
# a trapnet is only set in these years, impossible to determine where LT from
# these need to be excluded from the analyses because they bias the outcome

off_yrs <- c("2018", "2020", "2022", "2024")  #AJ 2026-Dec-04: include so we determine if TN caught fish should be included or not?

df_224.recap2 <- df_224.ALL |> filter_out(Year %in% off_yrs)

# make Year col numeric for easier use
df_224.recap2$Year <- as.numeric(df_224.recap2$Year)

# narrow to only fish_tracked numbers, removing any blank cells in that col (can't track it then don't know who it is)
df_224.recap3 <- df_224.recap2[(df_224.recap2$fish_tracked) != "",] 
row.names(df_224.recap3) <- 1:nrow(df_224.recap3) # rename row numbers for any future trouble-shooting

# convert any sex code "24" to 2, this is a data slip/error (pers. comm. MDR)
for (i in 1:length(df_224.recap3$SEX)){
  if (!is.na(df_224.recap3$SEX[i]) && df_224.recap3$SEX[i] == 24) {
    df_224.recap3$SEX[i] <- 2
  }
}

# convert any sex code "20" to 2, this is a data slip/error ##added by AJ 2026-Nov-30  ###############################################
for (i in 1:length(df_224.recap3$SEX)){
  if (!is.na(df_224.recap3$SEX[i]) && df_224.recap3$SEX[i] == 20) {
    df_224.recap3$SEX[i] <- 2
  }
}


### for any fish assigned more than one sex, count the number of times each has been assigned and choose the more common one
# this helps avoid some count issues later in the script
df_224.recap4 <- df_224.recap3 %>%
  ungroup() %>%
  # Count frequencies (NAs are counted as their own category if present)
  add_count(fish_tracked, SEX, name = "sex_count") %>%
  group_by(fish_tracked) %>%
  mutate(
    max_count = max(sex_count, na.rm = TRUE),
    # Which sex values have the max count (excluding NA from tie consideration)
    top_sexes = list(SEX[sex_count == max_count & !is.na(SEX)]),
    is_tie = length(unique(top_sexes[[1]])) > 1,
    standard_sex = case_when(
      all(is.na(SEX)) ~ "9",
      is_tie ~ "9",
      TRUE ~ as.character(first(top_sexes[[1]]))
    )
  ) %>%
  ungroup()

# separate fish_tracked to get PIT tags for Lee  #AJ: added 2026-12-04
df_224.recap4_PIT <- df_224.recap4 |>
  mutate(num_char = nchar(fish_tracked)) |>
  filter(num_char == 26) |>
  separate_wider_delim(fish_tracked, delim = "_", names = c("LAKE", "TAXON_CODE", "FULL_PIT"), cols_remove = FALSE) |>
  mutate(FULL_PIT = paste("P", FULL_PIT, sep=""))

df_224.recap4_NoPIT <- df_224.recap4 |>
  mutate(num_char = nchar(fish_tracked)) |>
  filter(num_char != 26) |>
  add_column(LAKE = NA, .after = "FISH_KEY") |>
  add_column(TAXON_CODE = NA, .after = "LAKE") |>
  add_column(FULL_PIT = NA, .after = "TAXON_CODE")

df_224.recap5 <- rbind(df_224.recap4_PIT, df_224.recap4_NoPIT)  #AJ: might not be needed once we have new data from Chris

# pull out PIT tags from telemetry fish
tel_PITs <- telemetry$PIT.

df_224.recap_telemetry <- df_224.recap5 |>
  filter(FULL_PIT %in% tel_PITs) |>
  arrange(FULL_PIT, Standardized_Date)
## AJ Dec 11: I get 21 observations of 10 unique fish, caught between 2021-2025
##   some of them have assigned 

## ****AJ Dec 11, 2026: something is not right - some fish have AGE < AGE_FIN (they should always be the same)
##   also, need to add in AGE_OTHER to include Craig Purchase Fish (2017)
##   see what happens with new data from Chris? 


# separate columns used to calc standard_sex as a dataframe for reference (optional, not needed for analyses)
sex_det_summary <- df_224.recap4 %>%
  distinct(fish_tracked, .keep_all = TRUE) %>%
  select(fish_tracked, sex_count, top_sexes, max_count, is_tie, standard_sex)


## AJ data exploration added 2026-Nov-30
df_check <- subset(df_224.recap5, df_224.recap5$fish_tracked == "224F08111045")
#shows dates are not correct for all entries


# remove those columns from the original dataframe to keep tidy
df_224.recap5 <- df_224.recap5 %>%
  select(-sex_count, -max_count, -is_tie, -top_sexes)


### add year born
# note that there a few (a few) fish that were never aged so the Year_Hatched col will have NAs
df_224.recap5$Year_Hatched <- (df_224.recap5$Year - df_224.recap5$AGE) - 1 # (subtract one extra year to get to year egg was laid and fish started growing)
#### AJ Dec 11: first need to verify AGE is >= AGE_FIN for all fish (see above ~20 lines)

###### ******AJ age columns meaning check added 2026-Nov-30   *************  #########################
# df_224.recap4b <- df_224.recap4 %>%
#   arrange(fish_tracked, Standardized_Date) %>%
#   filter(Year_Hatched !="NA") #shows Age is calculated age based on Year_Hatched


#### designate east/west where possible  ####

# find ways shoals are named
unique(df_224.recap5$COMMENTS)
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

# split comment column by ";" to ensure that all notations caught

df_224.recap5 <- df_224.recap5 %>%
  separate(COMMENTS, into = paste0("Comment", 1:4), sep = ";", 
           fill = "right", extra = "drop", remove = F)

# fill site designation col based on the comments
df_224.recap5$site_designation <- NA  # Initialize with NA

#west
df_224.recap5$site_designation[df_224.recap5$Comment1 %in% west_names] <- "west"
df_224.recap5$site_designation[df_224.recap5$Comment2 %in% west_names] <- "west"
df_224.recap5$site_designation[df_224.recap5$Comment3 %in% west_names] <- "west"
df_224.recap5$site_designation[df_224.recap5$Comment4 %in% west_names] <- "west"
df_224.recap5$site_designation[df_224.recap5$net %in% west_names] <- "west"

#east
df_224.recap5$site_designation[df_224.recap5$Comment1 %in% east_names] <- "east"
df_224.recap5$site_designation[df_224.recap5$Comment2 %in% east_names] <- "east"
df_224.recap5$site_designation[df_224.recap5$Comment3 %in% east_names] <- "east"
df_224.recap5$site_designation[df_224.recap5$Comment4 %in% east_names] <- "east"
df_224.recap5$site_designation[df_224.recap5$net %in% east_names] <- "east"

# post_2000, for shoal plotting 
df_224.recap_post2000 <- df_224.recap5[df_224.recap5$Year > 1999,]

# version with no SITE NAs
df_224.noNAs_post2000 <- df_224.recap_post2000 %>%
  drop_na(site_designation)

# ensure "standard_sex" col is numeric to prevent issues with following code
df_224.noNAs_post2000$standard_sex <- as.numeric(df_224.noNAs_post2000$standard_sex)  ############  AJ: complete to here then skip to flagged section unless using code from Emma

# finally, remove any fish that only appears once in the dataset (these are unlikely to contribute to any future generations)
### note: this DOES that but it ignores the shoal site (individual can appear > once but sometimes shoal isn't noted)
### result is that when you look at summary data, it will show that there are single appearances but these are multiples with only one noted shoal sighting

# recaps, just shoal wasn't noted sometimes
df_224.noNAs_post2000_R <- df_224.noNAs_post2000 %>%
  group_by(fish_tracked) %>%
  filter(n() > 1) %>%
  ungroup()

# filter again, for only multiple appearances on shoals  #AJ: 2026-Nov-30 this did not remove any rows
df_224.noNAs_post2000_R <- df_224.noNAs_post2000_R %>%
  group_by(fish_tracked) %>%
  filter(n() > 1) %>%
  ungroup()

# a handful of fish remain as "NA" sex for some reason, just filling with 9
df_224.noNAs_post2000_R$standard_sex[is.na(df_224.noNAs_post2000_R$standard_sex)] <- 9


# filter by PIT Tags from telemetry fish (emailed from Lee)

###### ******AJ age dataset for shoal preference across ages added 2026-Nov-30   *************  #########################
df_224.noNAs_post2000b <- df_224.noNAs_post2000 %>%
  arrange(fish_tracked, Standardized_Date)
# a handful of fish remain as "NA" sex for some reason, just filling with 9
df_224.noNAs_post2000b$standard_sex[is.na(df_224.noNAs_post2000b$standard_sex)] <- 9
df_224.noNAs_post2000b$site_designation[df_224.noNAs_post2000b$site_designation == "west"] <- 1
df_224.noNAs_post2000b$site_designation[df_224.noNAs_post2000b$site_designation == "east"] <- 20
df_224.noNAs_post2000b$site_designation <- as.numeric(df_224.noNAs_post2000b$site_designation)

# df_224.noNAs_post2000b2 <- df_224.noNAs_post2000b %>% #removed by AJ when recoded west=1 and east=2 above
#   group_by(fish_tracked, standard_sex) %>% 
#   mutate(
#     site = case_when(
#       all(site_designation == "west") ~ "West Only",
#       all(site_designation == "east") ~ "East Only",
#       TRUE ~ "Both Sites"  
#     )) %>%
#   ungroup() 



df_224.noNAs_post2000b2b <- df_224.noNAs_post2000b %>%
  group_by(fish_tracked, Year) %>%
  summarise(yearly_appearance = n(),
            site_score_raw = mean(site_designation),
            Age_mean = mean(AGE),
            Year_Hatched = mean(Year_Hatched)) %>%
  mutate(
    site_score = site_score_raw
    )
df_224.noNAs_post2000b2b$site_score <- "both"
df_224.noNAs_post2000b2b$site_score[df_224.noNAs_post2000b2b$site_score_raw == 20] <- "east"
df_224.noNAs_post2000b2b$site_score[df_224.noNAs_post2000b2b$site_score_raw == 1] <- "west"
 
## these fish_tracked ID's have more than one age associated with them: 224F08110458, 224F08111044, 224F08112053 
# sort(table(df_224.noNAs_post2000b_ages$fish_tracked))  ### run to check for duplicates
# correct those three so they are no discrepancies in age
#change 2003-10-10 obs. to AGE 17 and Year_Hatched to 1985 to match remaining obs. This one is strange since it was captured in 2003 but in 2007 the AGE_FIN is 14 and AGE is 21, which matches AGE for other years (2003, 2005, 2006, 2007)
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08110458" & df_224.noNAs_post2000b$Year == "2003", names(df_224.noNAs_post2000b) == "AGE"] <- 17
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08110458" & df_224.noNAs_post2000b$Year == "2003", names(df_224.noNAs_post2000b) == "Year_Hatched"] <- 1985

#one date 2013-10-23 has a different year and is the only west obs so changed to AGE to 15 and Year_Hatched to 1997
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08111044" & df_224.noNAs_post2000b$Year == "2013", names(df_224.noNAs_post2000b) == "AGE"] <- 15
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08111044" & df_224.noNAs_post2000b$Year == "2013", names(df_224.noNAs_post2000b) == "Year_Hatched"] <- 1997

#second capture (Z) 2013-10-17 has age one year younger but no AGE_FIN so changed to AGE 10 and Year_Hatched to 2002
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08112053" & df_224.noNAs_post2000b$Year == "2013", names(df_224.noNAs_post2000b) == "AGE"] <- 10
df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08112053" & df_224.noNAs_post2000b$Year == "2013", names(df_224.noNAs_post2000b) == "Year_Hatched"] <- 2002

#make dataframes to verify changes are correct, then delete since we don't need them.
aa <- df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08110458",] #changed 2003-10-10 to AGE 17 and Year_Hatched to 1985 to match remaining obs. This one is strange since it was captured in 2003 but in 2007 the AGE_FIN is 14 and AGE is 21, which matches AGE for other years (2003, 2005, 2006, 2007)
view(aa)
ab <- df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08111044",] #one date 2013-10-23 has a different year and is the only west obs so changed to AGE to 15 and Year_Hatched to 1997
view(ab)
ac <- df_224.noNAs_post2000b[df_224.noNAs_post2000b$fish_tracked == "224F08112053",] #second capture (Z) 2013-10-17 has age one year younger but no AGE_FIN so changed to AGE 10 and Year_Hatched to 2002
view(ac)
rm(aa, ab, ac)

#### need to create df of unique fish_tracked and Year_Hatched to merge back with datafile and then calculate ages for fish missing data
## create small dataframe with unique fish_tracked tags and Year_Hatched
df_224.noNAs_post2000b_ages <- df_224.noNAs_post2000b %>%
  group_by(fish_tracked, Year_Hatched) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  arrange(-count) %>%
  drop_na(Year_Hatched) #can't drop rows where Year_Hatched is NA because 

unique_aged_fishID <- unique(df_224.noNAs_post2000b_ages$fish_tracked)

dfbb <- df_224.noNAs_post2000b %>%
  filter(fish_tracked %in% unique_aged_fishID)

# sort(table(df_224.noNAs_post2000b_ages$fish_tracked), decreasing=T)
sort(table(dfbb$fish_tracked), decreasing=T)

######  now use dfbb to merge with df_224.noNAs_post2000b_ages to merge Year_Hatched onto _post2000b so that some records fill in missing AGE that is recorded in other years
######   then with AGE assigned to all, use those fish to build dataframe of AGE & site_designation (barplot) to look for trends
dfbb2 <- dfbb |> 
  left_join(df_224.noNAs_post2000b_ages, by = join_by(fish_tracked), suffix = c(".x", ".age")) |>
  arrange(fish_tracked) |>
  mutate(age_calc =  (Year - Year_Hatched.age - 1)) |>
  relocate(age_calc, .after = AGE)

age_des_annual <- dfbb2 %>%
  group_by(fish_tracked, Year) %>%
  summarise(yearly_appearance = n(),
            site_score_raw = mean(site_designation),
            Age_mean = mean(age_calc),
            Year_Hatched = mean(Year_Hatched.age)) %>%
  ungroup() %>%
  mutate(
    site_score = site_score_raw
  )
age_des_annual$site_score <- "both"
age_des_annual$site_score[age_des_annual$site_score_raw == 20] <- "east"
age_des_annual$site_score[age_des_annual$site_score_raw == 1] <- "west"

age_des_annual2 <- age_des_annual
age_des_annual2$site_score[age_des_annual2$site_score == "east"] <- "home"
age_des_annual2$site_score[age_des_annual2$site_score == "west"] <- "home"
age_des_annual2$site_score[age_des_annual2$site_score == "both"] <- "stray"


##### now stats and plots
# age histograms for each site_score
age_des.p <- age_des_annual |>
  ggplot(aes(x =Age_mean, fill = site_score)) +
  geom_histogram(position = "dodge", bins = 40)

age_des.p_facet <- age_des_annual |>
  ggplot(aes(x =Age_mean)) +
  geom_histogram(bins=40) +
  xlab("age") +
  facet_grid(site_score ~ .)

age_des.p2 <- age_des_annual2 |>
  ggplot(aes(x =Age_mean, fill = site_score)) +
  geom_histogram(position = "dodge", bins = 40)

age_des.p2_facet <- age_des_annual2 |>
  ggplot(aes(x =Age_mean)) +
  geom_histogram(bins = 40) +
  labs(x="age",
       title = "homing vs. straying with age",
       caption = "An individual fish is represented once each year (akin to age) but may be represented more than one year.") +
  facet_grid(site_score ~ .)

age_des.p2_density <- age_des_annual2 |>
  ggplot(aes(x = Age_mean, fill = site_score)) +
  geom_density(alpha = 0.5)


### plot of just ages to look at range
age_hist <- age_des_annual |>
  ggplot(aes(x = Age_mean)) +
  geom_histogram(bins=40) +
  labs(x="age",
       title = "age range of L224 fish",
       caption = "All fish with age and site values - does not represent the entire catch of LT years 2001-2025")

age_hist

#####  now look just at fish that stray (with age and location info)  ###########
age_des_stray_both <- age_des_annual |>
  filter(site_score == "both")

age_des_stray_unique <- unique(age_des_stray_both$fish_tracked)  

age_des_stray.p <- age_des_annual |>
  filter(fish_tracked %in% age_des_stray_unique,
         yearly_appearance >1) |>
  ggplot(aes(x= Age_mean, fill = site_score)) +
  geom_histogram(position = "dodge") +
  labs(x="age",
       title="straying fish only histogram",
       caption="Inlcudes only fish_tracked that stray (i.e. 'both') with an age and more than one appearance in a year. Suggests we likely miss fish straying when fish are only seen once in a year.") 
  

#####  now group by fish_tracker and site_score to count number of records of each in a year  ###########
dfbb3 <- dfbb2
dfbb3$site_designation[dfbb3$site_designation == 20] <- "east"
dfbb3$site_designation[dfbb3$site_designation == 1] <- "west"

fish_sites.df <- dfbb3 |>
  group_by(fish_tracked, Year, site_designation) |>
  summarise(count = n())



####### AJ: perhaps preference should be scaled by the total number of observations for each fish   ####
#     i.e., preference = (East - West) / (# of appearances for that fish in the entire dataset)
#                      = between  0 and 1 : prefers East -> 1 is all appearances are East
#                      = between -1 and 0 : prefers West -> -1 is all appearances are West





##########################  END AJ ADDITION ########################################################################



#### basic stats ####

## basic stats of observations (obs = sightings, not pop count)
# no of males (obs)
sum(df_224.noNAs_post2000_R$standard_sex == "1", na.rm = TRUE) # with conflicting males resolved (1793)
sum(df_224.noNAs_post2000_R$SEX == "1", na.rm = TRUE) # original count (1585)

# no of females (obs)
sum(df_224.noNAs_post2000_R$standard_sex == "2", na.rm = TRUE) #506
sum(df_224.noNAs_post2000_R$SEX == "2", na.rm = TRUE) # 458

# no undetermined or NA sex (obs)
sum(df_224.noNAs_post2000_R$standard_sex == "9", na.rm = TRUE) #103
sum(df_224.noNAs_post2000_R$SEX == "9", na.rm = TRUE) #58

sum(is.na(df_224.noNAs_post2000_R$SEX)) # 301
sum(is.na(df_224.noNAs_post2000_R$standard_sex)) # 0

## number of unique males, females, and unknowns across dataset (i.e. total numbers)
pop_breakdown_df <- df_224.noNAs_post2000_R %>%
  group_by(fish_tracked, standard_sex) %>%
  summarise(
    male = sum(standard_sex == "1"),
    female = sum(standard_sex == "2"),
    no_sex = sum(standard_sex == "9")
  )

#### shoal homing: shoal-homing fishes ####

### first, need to filter out any fish that is appearing on both shoals

# set designation by creating new column to filter by
df_224.noNAs_post2000_R <- df_224.noNAs_post2000_R %>%
  group_by(fish_tracked,standard_sex) %>%
  mutate(
    site = case_when(
      all(site_designation == "west") ~ "West Only",
      all(site_designation == "east") ~ "East Only",
      TRUE ~ "Both Sites"  
    )
  )

# filter out fish appearing on both  #
faithful_fish <- df_224.noNAs_post2000_R %>%
  filter(site != "Both Sites") %>%
  pull(fish_tracked)

# filter them out and create a data-frame of only the shoal-faithful
# this has all observations of each fish_tracked
faithful_df <- df_224.noNAs_post2000_R %>%
  filter(fish_tracked %in% faithful_fish)

# single entry for each fish_tracked with counts of observations
fidelity_summary_by_individual <- faithful_df %>%
  group_by(fish_tracked, standard_sex, site_designation) %>% 
  summarise(
    n_appearances = n(),
    years_observed = paste(sort(Year), collapse = ", "),
    first_year = min(Year),
    last_year = max(Year),
    duration_years = last_year - first_year + 1,
    .groups = 'drop'
  ) %>% 
  arrange(fish_tracked, desc(n_appearances))

homing_sum <- fidelity_summary_by_individual %>%
  group_by(fish_tracked, standard_sex, site_designation) %>%
  summarise(
        male = sum(standard_sex == "1"),
        female = sum(standard_sex == "2"),
        no_sex = sum(standard_sex == "9"))

#### shoal strays: shoal-plastic fish ####

# keep both sites only (see above for individual patterns formation)
both_fish <- df_224.noNAs_post2000_R %>%
  filter(site == "Both Sites") %>%
  pull(fish_tracked)

# this has all observations of each fish_tracked
both_df <- df_224.noNAs_post2000_R %>%
  filter(fish_tracked %in% both_fish)

# summarize the appearances on both shoals (two entries for each fish_tracked)
# the rows are doubled because each fish_tracked number appears for east AND west
both_summary_by_individual <- both_df %>%
  group_by(fish_tracked, standard_sex, site_designation) %>% 
  summarise(
    n_appearances = n(),
    years_observed = paste(sort(Year), collapse = ", "),
    first_year = min(Year),
    last_year = max(Year),
    duration_years = last_year - first_year + 1,
    .groups = 'drop'
  ) %>% 
  arrange(fish_tracked, desc(n_appearances))

# add a count for number of appearances by fish_tracked
both_summary_by_individual <- both_summary_by_individual %>%
  group_by(fish_tracked) %>% 
  mutate(total_appearances_by_site = n())

# summary df with E/W to single count for male/female/no sex appearances total
both_summary_total <- both_df %>%
  group_by(fish_tracked, standard_sex) %>% 
  summarise(
    n_appearances = n(),
    .groups = 'drop'
  ) %>% 
  arrange(fish_tracked, desc(n_appearances))

straying_sum <- both_summary_total %>%
  group_by(standard_sex) %>%
  summarise(
       male = sum(standard_sex == "1"),
       female = sum(standard_sex == "2"),
       no_sex = sum(standard_sex == "9"))

#### Z fish (multiple observations from a single season): homing and straying ####

## AJ look at data here [2026-Nov-26]

### homing fish
# filter by single-season repeat-catch code
z_homing <- faithful_df %>%
  group_by(fish_tracked, Year) %>%
  filter(any(capture_recapture == "Z") & any(capture_recapture == "R" | any(capture_recapture == "F"))) %>%
  ungroup()

# make a count of the fish that are showing up more than once
z_count_homing <- z_homing %>%
  group_by(fish_tracked, Year, standard_sex, site_designation) %>%
  summarise(count = n(), .groups = "drop") # add one because z is noted on second catch 

# count revisits: west
z_count_W <- z_count_homing[z_count_homing$site_designation == "west",]
sum(z_count_W$standard_sex == "1", na.rm = TRUE) 
sum(z_count_W$standard_sex == "2", na.rm = TRUE) 
sum(z_count_W$standard_sex == "9", na.rm = TRUE) 

# count revisits: east
z_count_E <- z_count_homing[z_count_homing$site_designation == "east",]
sum(z_count_E$standard_sex == "1", na.rm = TRUE) 
sum(z_count_E$standard_sex == "2", na.rm = TRUE) 
sum(z_count_E$standard_sex == "9", na.rm = TRUE) 

### plastic fish
# filter by single-season repeat-catch code
z_both <- both_df %>%
  group_by(fish_tracked, Year) %>%
  filter(any(capture_recapture == "Z") & any(capture_recapture == "R" | any(capture_recapture == "F"))) %>%
  ungroup()

# make a count of the fish that appear both
z_count_plastic <- z_both %>%
  group_by(Year, fish_tracked, site_designation, standard_sex) %>%
  summarise(count = n() + 1, .groups = "drop") # add one because z is noted on second catch 

# are there any plastic fish that show up on both shoals in a single season?
z_plastic_switching <- z_count_plastic %>%  
  group_by(fish_tracked, Year, standard_sex)%>%
  summarise(both_sites_one_year = n_distinct(site_designation) == 2, .groups = "drop") %>%
  filter(both_sites_one_year)

# summarize the number of individuals who switch in a single season
z_both_sexSum <- z_plastic_switching %>%
  distinct(fish_tracked, .keep_all = TRUE) %>%
  group_by(standard_sex) %>%
  summarise(count = n(), .groups = "drop")

#### Shoaling straying/homing by **visit count**, not number of individuals) ####

### (OBSERVATIONS, not count) number of fish that are east/west/both with filtered data
site_proportion_summary <- df_224.noNAs_post2000_R %>%
  group_by(site) %>%
  summarise(
    n_observations = n(),
    proportion = n() / nrow(df_224.noNAs_post2000_R),
    percentage = round(100 * n() / nrow(df_224.noNAs_post2000_R), 1)
  ) %>%
  arrange(desc(n_observations))

# with sex as added grouped var
site_proportion_summary2 <- df_224.noNAs_post2000_R %>%
  group_by(site, standard_sex) %>%
  summarise(n_observations = n(), .groups = "drop") %>%
  group_by(site) %>%
  mutate(proportion = round(n_observations / sum(n_observations),3),
         percentage = round(100 * proportion, 1)) %>%
  arrange(desc(site))



# Table 1 (some editing done in excel, post-export)
#write.csv(site_proportion_summary2, file = "~/Desktop/ms/224LT_shoaling/figures_tables/Table1_SiteProportions.csv", row.names = F)

#### shoal-faithful ###
### are males or females caught more on one shoal than another?

# compare visits by sex 2000-2025
# this is not individuals but rather how many observations exist
site_sex_comparison <- faithful_df %>%
  #filter(!is.na(SEX)) %>%  # Remove unknown sex --> don't want to do this because NAs also say something
  group_by(site_designation, standard_sex) %>%
  summarise(
    obs_count = n(),
    .groups = "drop"
  ) %>%
  group_by(site_designation) %>%
  mutate(
    total_obs_site = sum(obs_count),
    proportion = obs_count / total_obs_site
  ) %>%
  arrange(site_designation, desc(standard_sex))

#sex_count_shoals$proportion <- sex_count_shoals$counts/sex_count_shoals$total_visits
#f_diff <- sex_count_shoals$counts[1] - sex_count_shoals$counts[4] # 112 females visit east more
#m_diff <- sex_count_shoals$counts[2] - sex_count_shoals$counts[5] # 384 males visit east more
#ns_df  <- sex_count_shoals$counts[3] - sex_count_shoals$counts[6] # 88 NS visit east more

## visit breakdown
# again, not individual preference but shoal use by sex instead (counts are number observations)
both_sex_comparison <- both_df %>%
  group_by(site_designation, standard_sex) %>%
  summarise(
    obs_count = n(),
    .groups = "drop"
  ) %>%
  group_by(site_designation) %>%
  mutate(
    total_obs_site = sum(obs_count),
    proportion = obs_count / total_obs_site
  ) %>%
  arrange(site_designation, desc(standard_sex))

#### For straying fish, test shoal preference ####  ###AJ come back here  ###########################
# summarize these data so that each fish has their shoal appearances in a single row
both_shoal_pref <- both_summary_by_individual %>%
  group_by(fish_tracked, standard_sex) %>%
  summarize(west_caught = sum(n_appearances[site_designation == "west"]), 
            east_caught = first(n_appearances - west_caught),
            total_appearances = west_caught + east_caught,
            .groups = "drop")

# add a column to determine preference by using a ratio
# >1 --> prefer E; 1 -> no preference; <1 west preference
both_shoal_pref$ratio_EW <- round(both_shoal_pref$east_caught/both_shoal_pref$west_caught, 1)
both_shoal_pref <- both_shoal_pref %>%
  mutate(preference = case_when(ratio_EW > 1 ~ "east", 
                                ratio_EW == 1 ~ "none",
                                ratio_EW < 1 ~ "west"))

# summary counts of preference ratios
east_pref <- sum(both_shoal_pref$ratio_EW >1)
no_pref <- sum(both_shoal_pref$ratio_EW == 1)
west_pref <- sum(both_shoal_pref$ratio_EW < 1)

# bind everything into a table
pref_table <- as.data.frame(cbind(east_pref, west_pref, no_pref))

# summary table of preference by sex
both_sex_pref <- both_shoal_pref %>%
  group_by(standard_sex) %>%
  summarise(east_pref_count = sum(ratio_EW >1),
            west_pref_count = sum (ratio_EW<1),
            no_pref = sum (ratio_EW == 1))


#### age of straying fish (2000-2016) (REMAINING) ####
#### Plots ####
# make a summary count table for plotting
shoal_summary <- df_224.noNAs_post2000_R %>%
  group_by(Year, standard_sex, capture_recapture, site_designation) %>%
  summarise(count = n(), .groups = "drop")

shoal_summary <- shoal_summary %>%
  drop_na(site_designation)

### catch by site (without accounting for homing)
ggplot(shoal_summary, aes(factor(Year), count, fill = site_designation)) +
  geom_bar(position = position_dodge(preserve = 'single'), stat = 'identity') +
  #scale_x_discrete(drop = TRUE, breaks = (seq(2000, 2025, by = 5))) +
  scale_fill_grey(labels = c('East', 'West')) +
  labs(x = "Year", y = "Number of Observations") + 
  guides(fill = guide_legend(title = "")) +
  theme_bw() + 
  theme(text = element_text(size = 16),
        axis.text.x = element_text(size = 14, angle = 45, vjust = 0.95, hjust=1),
        axis.text.y = element_text(size = 16),
        legend.title = element_blank(),
        legend.position = "right",
        legend.direction = "vertical")

### homing fish
ggplot(shoal_summary, aes(Year, count, fill = standard_sex)) +
  geom_bar(aes(fill = as.factor(standard_sex)), position='stack', stat='identity') + 
  scale_fill_manual(values = c("#F2C46D", "#A65C1C", "#442517"), labels = c('Female', 'Male','Undetermined')) +
  facet_wrap(~site_designation, labeller = as_labeller(c(east = "East", west = "West")), 
             scales = "free_x") +
  scale_x_continuous(breaks = c(2000, 2005, 2010, 2015, 2020, 2025)) +
  labs(x = "Year", y = "Number of Observations") + 
  guides(fill=guide_legend(title=""),) +
  theme(text = element_text(size = 16),
        axis.text.x = element_text(size = 14, angle = 45, vjust = 0.95, hjust=1),
        axis.text.y = element_text(size = 16),
        legend.title = ,
        legend.position = "right",
        legend.direction = "vertical")

### shoal preference for straying fish

# need to set this for x-axis plotting
threshold <- c("East (>1)", "None (=1)", "West (<1)")

ggplot(both_shoal_pref, aes(preference)) + 
  geom_bar(aes(fill = as.factor(standard_sex))) +
  scale_fill_manual(values = c("#F2C46D", "#A65C1C", "#442517", "#73412F"), labels = c('Male', 'Female', 'Undetermined')) +
  guides(fill=guide_legend(title=""),) +
  scale_x_discrete(labels = threshold) +
  labs(x = "Shoal preference", y = "Number of Observations") + 
  theme(text = element_text(size = 16),
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        legend.position = "right",
        legend.direction = "vertical")


## supplemental Figure 1 (?) --> distribution of preference
hist(both_shoal_pref$ratio_EW, breaks = 100,xlab = "Ratio E/W", main = "Histogram of East/West Ratio", xaxt = "n")
axis(1, at = 0:20, labels = 0:20)


