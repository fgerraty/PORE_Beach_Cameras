##########################################################################
# Point Reyes Beach Wildlife #############################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 0X: Analyze seasonal activity patterns of coastal mammals #######
#-------------------------------------------------------------------------

# Import data ####
PORE_sites <- read_csv("data/raw/PORE_sites.csv")

monthly_detection_summary <- read_csv("data/processed/summarized_detection_count_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 20m to shared placename
  mutate(placename = shared_placename) |> 
  group_by(placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  #Append critical metadata
  mutate(year = year(ym(year_month)),
         month = month(ym(year_month)),
         time_num = as.numeric(factor(year_month, levels = sort(unique(year_month)))),
         season = case_when(
           month %in% c(1:3) ~ "Winter", 
           month %in% c(4:6) ~ "Spring", 
           month %in% c(7:9) ~ "Summer", 
           month %in% c(10:12) ~ "Fall"),
         season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
         seal_season = factor(if_else(season == "Winter", "seal_season", "non_seal_season")),
         log_sampling_days = log(sampling_days)) |> 

  mutate(placename = factor(placename))


#Fit models for each mammal species ####

# Coyote
coyote_mod <- glmmTMB(coyote ~  site_type * seal_season +
                        (1 | placename)+
                        offset(log_sampling_days),
                      family = nbinom2, 
                      data = monthly_detection_summary)
summary(coyote_mod)

#DHARMa checks
coyote_res = simulateResiduals(coyote_mod)
plot(coyote_res, rank = T)
testDispersion(coyote_res)
testZeroInflation(coyote_res)
plotResiduals(coyote_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)
plotResiduals(coyote_res, monthly_detection_summary$site_type)
plotResiduals(coyote_res, monthly_detection_summary$season)
res_time <- recalculateResiduals(coyote_res, group = monthly_detection_summary$time_num)
testTemporalAutocorrelation(res_time, time = unique(monthly_detection_summary$time_num))


emmeans(coyote_mod, ~ site_type | seal_season, offset = 0) %>%
  contrast("revpairwise") %>%
  summary(infer = TRUE, type = "response")


# Bobcat
bobcat_mod <- glmmTMB(bobcat ~  site_type * seal_season +
                        (1 | placename)+
                        offset(log_sampling_days),
                      family = nbinom2, 
                      data = monthly_detection_summary)
summary(bobcat_mod)

bobcat_res = simulateResiduals(bobcat_mod)
plot(bobcat_res, rank = T)
testDispersion(bobcat_res)
testZeroInflation(bobcat_res)
plotResiduals(bobcat_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)
plotResiduals(bobcat_res, monthly_detection_summary$site_type)
plotResiduals(bobcat_res, monthly_detection_summary$season)
res_time <- recalculateResiduals(bobcat_res, group = monthly_detection_summary$time_num)
testTemporalAutocorrelation(bobcat_res, time = unique(monthly_detection_summary$time_num))


