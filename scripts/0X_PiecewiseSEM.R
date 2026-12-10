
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
         seal_season = as.integer(season == "Winter"),
         rookery = as.integer(site_type == "seal"),
         log_sampling_days = log(sampling_days),
         placename = factor(placename),
         human_rate = human/sampling_days,
         dog_rate = domestic_dog/sampling_days, 
         coyote_rate = coyote/sampling_days)


coyote <- glmmTMB(coyote ~ rookery*seal_season + human_rate + dog_rate + 
                    #offset(log_sampling_days)+
                    (1|placename),
                  family = nbinom2, 
                  offset = monthly_detection_summary$log_sampling_days,
                  data = monthly_detection_summary)
summary(coyote)

# DHARMa checks
coyote_res = simulateResiduals(coyote)
plot(coyote_res, rank = T)
testDispersion(coyote_res)
plotResiduals(coyote_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)




raccoon <- glmmTMB(northern_raccoon ~ rookery*seal_season +   
                     human_rate + dog_rate + coyote +
                     #  offset(log_sampling_days) +
                     (1|placename),
                   family = nbinom2, 
                   offset = monthly_detection_summary$log_sampling_days,
                   data = monthly_detection_summary)
summary(raccoon)

# DHARMa checks
raccoon_res = simulateResiduals(raccoon)
plot(raccoon_res, rank = T)
testDispersion(raccoon_res)
plotResiduals(raccoon_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)


raccoon2 <- glmmTMB(northern_raccoon ~ rookery*seal_season +   
                     human_rate + dog_rate + coyote +
                     #  offset(log_sampling_days) +
                     (1|placename),
                   family = nbinom1, 
                   offset = monthly_detection_summary$log_sampling_days,
                   data = monthly_detection_summary)
summary(raccoon2)

# DHARMa checks
raccoon2_res = simulateResiduals(raccoon2)
plot(raccoon2_res, rank = T)
testDispersion(raccoon2_res)
plotResiduals(raccoon2_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)




bobcat <- glmmTMB(bobcat ~ rookery*seal_season +
                    human_rate + dog_rate + coyote +
                    #  offset(log_sampling_days) +
                    (1|placename),
                  family = nbinom2(), 
                  offset = monthly_detection_summary$log_sampling_days,
                  data = monthly_detection_summary)
summary(bobcat)

# DHARMa checks
bobcat_res = simulateResiduals(bobcat)
plot(bobcat_res, rank = T)
testDispersion(bobcat_res)
plotResiduals(bobcat_res, monthly_detection_summary$placename, xlab = "Site", main=NULL)


deer <- glmmTMB(mule_deer ~ rookery*seal_season +
                  human_rate + dog_rate + coyote +
                  #    offset(log_sampling_days) +
                  (1|placename),
                family = nbinom2, 
                offset = monthly_detection_summary$log_sampling_days,
                data = monthly_detection_summary)
summary(deer)


#Structural equation model 

pSEM <- psem(coyote, bobcat, raccoon2, deer)

summary(pSEM)


est <- coefs(pSEM, standardize = "none") %>%
  as_tibble(.name_repair = "unique") %>%
  select(Response, Predictor, Estimate, Std.Error, P.Value) %>%
  mutate(sig = P.Value < 0.05,
         direction = if_else(Estimate > 0, "Positive", "Negative"))

# Coefficient plot
ggplot(est, aes(Estimate, Predictor, alpha = sig)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = Estimate - 1.96 * Std.Error,
                      xmax = Estimate + 1.96 * Std.Error)) +
  facet_wrap(~ Response) +
  scale_alpha_manual(values = c(`FALSE` = 0.3, `TRUE` = 1)) +
  theme_custom()

