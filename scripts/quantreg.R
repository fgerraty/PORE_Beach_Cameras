##########################################################################
# Point Reyes Beach Wildlife #############################################
# Author: Frankie Gerraty (frankiegerraty@gmail.com; fgerraty@ucsc.edu) ##
##########################################################################
# Script 0X: Species interactions of coastal mammals (quantile regression)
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


season_summary <- monthly_detection_summary |> 
  group_by(placename, site_type) |> 
  summarise(human_mean = mean(human/sampling_days),
            human_se = sd(human/sampling_days)/sqrt(n()),
            dog_mean = mean(domestic_dog/sampling_days),
            dog_se = sd(domestic_dog/sampling_days)/sqrt(n()),
            coyote_mean = mean(coyote/sampling_days),
            coyote_se = sd(coyote/sampling_days)/sqrt(n()),
            bobcat_mean = mean(bobcat/sampling_days),
            bobcat_se = sd(bobcat/sampling_days)/sqrt(n()),
            raccoon_mean = mean(northern_raccoon/sampling_days),
            raccoon_se = sd(northern_raccoon/sampling_days)/sqrt(n()),
            deer_mean = mean(mule_deer/sampling_days),
            deer_se = sd(mule_deer/sampling_days)/sqrt(n()),
            .groups = "drop") #|> 
  mutate(pupping = if_else(site_type == "seal" & seal_season == "seal_season", "pupping", "not_pupping"))

ggplot(season_summary, aes(x=pup, y=bobcat/sampling_days, #color=pupping
                           ))+
  geom_point()
  
  

  geom_linerange(aes(ymin=bobcat_mean-bobcat_se, ymax=bobcat_mean+bobcat_se), 
                 color="grey80")+
  geom_linerange(aes(xmin=coyote_mean-coyote_se, xmax=coyote_mean+coyote_se),
                 color="grey80")+
#  stat_smooth(method = "glm")+
  geom_point()+
  theme_custom()
  

ggplot(season_summary, aes(x=coyote_mean, y=raccoon_mean, #color=pupping, group = placename)
                           ))+
  geom_linerange(aes(ymin=raccoon_mean-raccoon_se, ymax=raccoon_mean+raccoon_se), 
                 color="grey80")+
  geom_linerange(aes(xmin=coyote_mean-coyote_se, xmax=coyote_mean+coyote_se),
                 color="grey80")+
  geom_point()+
  theme_custom()

ggplot(season_summary, aes(x=coyote_mean, y=deer_mean, #color=pupping
                           ))+
  
  geom_linerange(aes(ymin=deer_mean-deer_se, ymax=deer_mean+deer_se), 
                 color="grey80")+
  geom_linerange(aes(xmin=coyote_mean-coyote_se, xmax=coyote_mean+coyote_se),
                 color="grey80")+
  geom_point()+
  theme_custom()
