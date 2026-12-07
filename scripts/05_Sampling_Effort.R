##########################################################################
# Point Reyes Beach Wildlife #############################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 05: Quantify Camera Trap Sampling Effort and CPUE Estimates #####
#-------------------------------------------------------------------------

################################################
# Import Data to Quantify Sampling Effort ######
################################################

deployments <- read.csv("data/processed/deployments.csv")

####################
# Process Data #####
####################

#Create dataframe for all sampling days, labeled by month and week of year
sampling_days <- deployments %>%
  rowwise() %>%
  mutate(date = list(seq.Date(as.Date(start_date), as.Date(end_date), by = "day"))) %>%
  unnest(date) %>%
  mutate(
    year_month = format(date, "%Y-%m"),
    year_week = paste0(isoyear(date), "-", sprintf("%02d", isoweek(date))))

# Count sampling days per site per month
monthly_effort <- sampling_days %>%
  select(placename, year_month, date) %>% 
  unique() %>% 
  group_by(placename, year_month) %>%
  summarise(sampling_days = n(), .groups = "drop")

# Count sampling days per site per week
weekly_effort <- sampling_days %>%
  select(placename, year_week, date) %>% 
  unique() %>% 
  group_by(placename, year_week) %>%
  summarise(sampling_days = n(), .groups = "drop")


####################
# Export Data ######
####################

#Export sampling effort datasets
write_csv(monthly_effort, 
          "data/processed/monthly_sampling_effort.csv")   
write_csv(weekly_effort, 
          "data/processed/weekly_sampling_effort.csv")   


#-------------------------------------------------------------------------------


###########################################################################
# Bring Together Detections with Effort and Estimate Detection Rates ######
###########################################################################

rm(list = ls()) #Clean console

#Import data
independent_mammal_detections <- read_csv("data/processed/independent_mammal_detections.csv")
monthly_sampling_effort <- read_csv("data/processed/monthly_sampling_effort.csv")
weekly_sampling_effort <- read_csv("data/processed/weekly_sampling_effort.csv")

####################
# Process Data #####
####################

# Monthly detection count summary

summarized_detection_count_monthly <- independent_mammal_detections %>% 
  group_by(placename,common_name,year_month) %>% 
  summarise(n_detections = n(), .groups = "drop") %>% 
  pivot_wider(names_from = common_name, values_from = n_detections, values_fill = 0) %>% 
  pivot_longer(cols = c(3:ncol(.)), names_to ="common_name", values_to = "n_detections") %>% 
  left_join(monthly_sampling_effort, by = join_by(placename, year_month)) |> 
  drop_na(sampling_days)

summarized_detection_count_monthly_wide <- summarized_detection_count_monthly %>% 
  pivot_wider(names_from = common_name, values_from = n_detections) %>% 
  clean_names()

# Weekly detection count summary

summarized_detection_count_weekly <- independent_mammal_detections %>% 
  group_by(placename,common_name,year_week) %>% 
  summarise(n_detections = n(), .groups = "drop") %>% 
  pivot_wider(names_from = common_name, values_from = n_detections, values_fill = 0) %>% 
  pivot_longer(cols = c(3:ncol(.)), names_to ="common_name", values_to = "n_detections") %>% 
  left_join(weekly_sampling_effort, by = join_by(placename, year_week)) |> 
  drop_na(sampling_days)

summarized_detection_count_weekly_wide <- summarized_detection_count_weekly %>% 
  pivot_wider(names_from = common_name, values_from = n_detections) %>% 
  clean_names()

# Monthly detection rate summary

summarized_detection_rate_monthly <- independent_mammal_detections %>% 
  group_by(placename,common_name,year_month) %>% 
  summarise(n_detections = n(), .groups = "drop") %>% 
  pivot_wider(names_from = common_name, values_from = n_detections, values_fill = 0) %>% 
  pivot_longer(cols = c(3:ncol(.)), names_to ="common_name", values_to = "n_detections") %>% 
  left_join(monthly_sampling_effort, by = join_by(placename, year_month)) %>% 
  mutate(detection_rate = n_detections/sampling_days) %>% 
  separate(year_month, into = c("year", "month"), sep = "-", remove = FALSE) |> 
  drop_na(sampling_days)

summarized_detection_rate_monthly_wide <- summarized_detection_rate_monthly %>% 
  select(-n_detections) %>% 
  pivot_wider(names_from = common_name, values_from = detection_rate) %>% 
  clean_names()

# Weekly detection rate summary

summarized_detection_rate_weekly <- independent_mammal_detections %>% 
  group_by(placename,common_name,year_week) %>% 
  summarise(n_detections = n(), .groups = "drop") %>% 
  pivot_wider(names_from = common_name, values_from = n_detections, values_fill = 0) %>% 
  pivot_longer(cols = c(3:ncol(.)), names_to ="common_name", values_to = "n_detections") %>% 
  left_join(weekly_sampling_effort, by = join_by(placename, year_week)) %>% 
  mutate(detection_rate = n_detections/sampling_days) %>% 
  separate(year_week, into = c("year", "week"), sep = "-", remove = FALSE) |> 
  drop_na(sampling_days)

summarized_detection_rate_weekly_wide <- summarized_detection_rate_weekly %>% 
  select(-n_detections) %>% 
  pivot_wider(names_from = common_name, values_from = detection_rate) %>% 
  clean_names()

####################
# Export Data ######
####################

#Export detection count datasets
write_csv(summarized_detection_count_monthly, 
          "data/processed/summarized_detection_count_monthly.csv")   
write_csv(summarized_detection_count_monthly_wide, 
          "data/processed/summarized_detection_count_monthly_wide.csv")   
write_csv(summarized_detection_count_weekly, 
          "data/processed/summarized_detection_count_weekly.csv")   
write_csv(summarized_detection_count_weekly_wide, 
          "data/processed/summarized_detection_count_weekly_wide.csv")   

#Export detection rate datasets
write_csv(summarized_detection_rate_monthly, 
          "data/processed/summarized_detection_rate_monthly.csv")   
write_csv(summarized_detection_rate_monthly_wide, 
          "data/processed/summarized_detection_rate_monthly_wide.csv")   
write_csv(summarized_detection_rate_weekly, 
          "data/processed/summarized_detection_rate_weekly.csv")   
write_csv(summarized_detection_rate_weekly_wide, 
          "data/processed/summarized_detection_rate_weekly_wide.csv")   


##########################################
# Calculate distances among cameras ######
##########################################

library(geosphere)
set.seed(999)  # for reproducibility

PORE_sites <- read_csv("data/raw/PORE_sites.csv")

sites <- read_csv("data/processed/summarized_detection_count_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 20m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  select(placename, latitude, longitude) |> 
  group_by(placename) %>%
  slice_sample(n = 1) %>%
  ungroup()

#Exclude nearby cameras not operated concurrently 
excluded_pairs <- tribble(
  ~placename_1, ~placename_2,
  "BCAM14",     "BCAM23"
) %>%
  mutate(pair_key = paste(pmin(placename_1, placename_2),
                          pmax(placename_1, placename_2)))

pts_a <- sites %>%
  rename(placename_1 = placename, lat_1 = latitude, lon_1 = longitude)

pts_b <- sites %>%
  rename(placename_2 = placename, lat_2 = latitude, lon_2 = longitude)

#Calculate nearest camera distances
nearest_dist <- pts_a %>%
  cross_join(pts_b) %>%
  filter(placename_1 != placename_2) %>%
  mutate(pair_key = paste(pmin(placename_1, placename_2),
                          pmax(placename_1, placename_2))) %>%
  anti_join(excluded_pairs, by = "pair_key") %>%
  mutate(dist_m = distHaversine(cbind(lon_1, lat_1), cbind(lon_2, lat_2))) %>%
  group_by(placename_1) %>%
  slice_min(dist_m, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(placename = placename_1,
         nearest_placename = placename_2,
         nearest_dist_m = dist_m)

nearest_dist

#Values of nearest camera distances to report in paper
mean(nearest_dist$nearest_dist_m)
sd(nearest_dist$nearest_dist_m)/sqrt(length(nearest_dist$nearest_dist_m))

##########################################
# Calculate overall sampling effort ######
##########################################

all_site_detection_summary <- read_csv("data/processed/summarized_detection_count_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 20m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
  summarise(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() 

filtered_detection_summary <- all_site_detection_summary |> 
  filter(site_level_sampling_days > 250)

sum(filtered_detection_summary$site_level_sampling_days)
  