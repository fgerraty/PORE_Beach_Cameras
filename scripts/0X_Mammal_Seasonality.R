##########################################################################
# Point Reyes Beach Wildlife #############################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 0X: Analyze seasonal activity patterns of coastal mammals #######
#-------------------------------------------------------------------------

##################
# Import data ####
##################

PORE_sites <- read_csv("data/raw/PORE_sites.csv")

monthly_detection_summary <- read_csv("data/processed/summarized_detection_count_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 25m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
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

#####################################################################
# Fit seasonality models for each well-documented mammal species ####
#####################################################################

# Coyote ####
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


# Bobcat ####
bobcat_mod <- glmmTMB(bobcat ~  site_type * seal_season + human +
                        (1 | placename)+
                        offset(log_sampling_days),
                      family = nbinom2, 
                      data = monthly_detection_summary)
summary(bobcat_mod)

# DHARMa checks
bobcat_res = simulateResiduals(bobcat_mod)
plot(bobcat_res, rank = T)
testDispersion(bobcat_res)
testZeroInflation(bobcat_res)
plotResiduals(bobcat_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)
plotResiduals(bobcat_res, monthly_detection_summary$site_type)
plotResiduals(bobcat_res, monthly_detection_summary$season)
res_time <- recalculateResiduals(bobcat_res, group = monthly_detection_summary$time_num)
testTemporalAutocorrelation(bobcat_res, time = unique(monthly_detection_summary$time_num))


# Raccoon ####
raccoon_mod <- glmmTMB(northern_raccoon ~  site_type * seal_season + human +
                        (1 | placename)+
                        offset(log_sampling_days),
                      family = nbinom2, 
                      data = monthly_detection_summary)
summary(raccoon_mod)

raccoon_mod = simulateResiduals(raccoon_mod)
plot(raccoon_mod, rank = T)
testDispersion(raccoon_mod)
testZeroInflation(raccoon_mod)
plotResiduals(raccoon_mod, monthly_detection_summary$placename, xlab = "Site", main=NULL)
plotResiduals(raccoon_mod, monthly_detection_summary$site_type)
plotResiduals(raccoon_mod, monthly_detection_summary$season)
res_time <- recalculateResiduals(raccoon_mod, group = monthly_detection_summary$time_num)
testTemporalAutocorrelation(raccoon_mod, time = unique(monthly_detection_summary$time_num))


# Mule deer ####
deer_mod <- glmmTMB(mule_deer ~  site_type * seal_season +
                         (1 | placename)+ 
                         offset(log_sampling_days),
                       family = nbinom2, 
                       data = monthly_detection_summary)
summary(deer_mod)




#Plot

seasonality_plot_df <- monthly_detection_summary |> 
  select(placename, year_month, season, seal_season, site_type, sampling_days, bobcat, coyote, mule_deer, northern_raccoon) |> 
  pivot_longer(cols = c(bobcat, coyote, mule_deer, northern_raccoon), 
               names_to = "species", values_to = "n_detections") |> 
  mutate(detection_rate = n_detections/sampling_days) |> 
  group_by(season, species, site_type) |> 
  summarise(mean = mean(detection_rate),
            se = sd(detection_rate)/sqrt(n())) |> 
  mutate(species = factor(species, levels = c("coyote", "bobcat", "northern_raccoon", "mule_deer")),
         site_type = factor(site_type, levels = c("seal", "non-seal")) )

monthly_detection_summary |> 
  select(placename, year_month, season, seal_season, site_type, sampling_days, bobcat, coyote, mule_deer, northern_raccoon) |> 
  pivot_longer(cols = c(bobcat, coyote, mule_deer, northern_raccoon), 
               names_to = "species", values_to = "n_detections") |> 
  group_by(species) |> 
  summarise(n_detections = sum(n_detections))
  


custom.labels <- c(
  "coyote" = "Coyote\n(n = 3626)",
  "bobcat" = "Bobcat\n(n = 458)",
  "northern_raccoon" = "Northern raccoon\n(n = 1612)",
  "mule_deer" = "Mule deer\n(n = 1417)")

seasonality_plot <- ggplot(seasonality_plot_df, aes(x=season, y=mean, fill = site_type))+
  annotate("rect", xmin = 0.5, xmax = 1.5, ymin = -Inf, ymax = Inf,
           fill = "grey90") +
  geom_bar(stat="identity", position = position_dodge())+
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    position = position_dodge(width = 0.9),
    color = "grey40", width=0) +
  scale_fill_manual(labels = c("Rookery", "Non-rookery"), 
                    values = c("#e89a50","#608cf7"))+
  scale_x_discrete(labels = c("Winter\n(Jan-Mar)", "Spring\n(Apr-Jun)",
                              "Summer\n(Jul-Sep)", "Fall\n(Oct-Dec)")) +
  facet_wrap(facets = "species", ncol=2, scales = "free_y", 
             labeller = labeller(species = custom.labels))+
  
  labs(x = "", y = "Detection rate\n(# detections / day)",
       fill = "Site Type")+
  theme_custom()+
  theme(strip.text = element_text(face="bold"),
        legend.position="bottom")
seasonality_plot

#Export Plot
ggsave("output/extra_plots/seasonality_plot.png", seasonality_plot, 
       width = 7, height = 7, units = "in", dpi = 600)




######################################
# Weekly-scale coyote seasonality ####
######################################

weekly_detection_summary <- read_csv("data/processed/summarized_detection_count_weekly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 20m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  separate(year_week, into = c("year", "week"), sep = "-")

weekly_coyote_summary <- weekly_detection_summary |> 
  select(placename, year, week, sampling_days, coyote, site_type) |> 
  mutate(detection_rate = coyote/sampling_days) |> 
  group_by(site_type, week) |> 
  summarise(mean = mean(detection_rate), 
            se = sd(detection_rate)/sqrt(n())) |> 
  mutate(week = as.numeric(week),
         site_type = factor(site_type, levels = c("seal", "non-seal")) )

weekly_detection_summary |> 
  select(placename, year, week, sampling_days, coyote, site_type) |> 
  group_by(site_type) |> 
  summarise(coyote_detections = sum(coyote))


custom.labels <- c(
  "seal" = "Rookery beaches\n(n=2913)",
  "non-seal" = "Non-rookery beaches\n(n=683)")
  

ggplot(weekly_coyote_summary, aes(x=week, y=mean, fill = site_type))+
  geom_bar(stat="identity")+
  geom_errorbar(
    aes(ymin = mean - se, ymax = mean + se),
    color = "grey40", width=0) +
  facet_wrap(facets = "site_type", ncol=1, 
             labeller = labeller(site_type = custom.labels))+
  scale_x_continuous(breaks = seq(from = 1, to = 52, by = 4.33), 
                     labels = c("January", "February", "March", "April",
                                "May", "June", "July", "August", "September", 
                                "October", "November", "December"),
                     limits = c(0,53), 
                     expand = FALSE) +
  scale_fill_manual(labels = c("Rookery", "Non-rookery"), 
                    values = c("#e89a50","#608cf7"))+
  labs(x = "", y = "Coyote detection rate\n(# detections / day)",
       fill = "")+
  theme_custom()+
  theme(strip.text = element_text(face="bold"),
        legend.position="none")
