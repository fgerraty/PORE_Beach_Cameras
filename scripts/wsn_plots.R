#####################################
# Seasonal Community Shifts #########
#####################################
set.seed(999)
PORE_sites <- read_csv("data/raw/PORE_sites.csv") 

summarized_detection_rate_monthly_wide <- read_csv("data/processed/summarized_detection_rate_monthly_wide.csv") 

# Data Prep

species_cols <- c(
  "american_badger", "bobcat", "coyote", "mule_deer",
  "north_american_river_otter", "northern_raccoon", "striped_skunk",
  "brush_rabbit", "black_tailed_jackrabbit", "elk")

###############################
# All sites togethger #########
###############################

all_data <- summarized_detection_rate_monthly_wide  |> 
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  filter(sampling_days > 10) |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  mutate(
    season = case_when(
      month %in% c("01", "02", "03") ~ "Winter",
      month %in% c("04", "05", "06") ~ "Spring",
      month %in% c("07", "08", "09") ~ "Summer",
      month %in% c("10", "11", "12") ~ "Fall"),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
    year = factor(year),
    placename = factor(placename)) |> 
  filter(rowSums(across(all_of(species_cols))) > 0) 

#Community dataset
comm <- all_data |> select(all_of(species_cols))
comm_bc <- vegdist(comm, method = "bray") 

perm_within <- how(blocks = all_data$placename, nperm = 9999)

adonis2(comm_bc ~ site_type * season, data = all_data,
        permutations = perm_within, by = "terms")

###############################
# Rookery sites only  #########
###############################

seal_data <- summarized_detection_rate_monthly_wide  |> 
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  filter(sampling_days > 10) |> 
  left_join(PORE_sites) |> 
  filter(site_type == "seal") |> 
  mutate(
    season = case_when(
      month %in% c("01", "02", "03") ~ "Winter",
      month %in% c("04", "05", "06") ~ "Spring",
      month %in% c("07", "08", "09") ~ "Summer",
      month %in% c("10", "11", "12") ~ "Fall"),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
    year = factor(year),
    placename = factor(placename)) |> 
  filter(rowSums(across(all_of(species_cols))) > 0) 

#Community dataset
seal_comm <- seal_data |> 
  select(all_of(species_cols))

seal_comm_bc <- vegdist(seal_comm, method = "bray") 

#PERMANOVA

perm <- how(nperm = 9999, blocks = seal_data$placename) 

adonis2(seal_comm_bc ~ season, data = seal_data,
        permutations = perm)

#Dispersion test

bd_seal <- betadisper(seal_comm_bc, seal_data$season)
permutest(bd_seal, permutations = perm)
boxplot(bd_seal)

#Simper 
sim_seal <- simper(seal_comm, seal_data$season, permutations = 0)
summary(sim_seal, ordered = TRUE)

#NMDS 

nmds_seal <- metaMDS(seal_comm_bc, k = 2, trymax = 100)
perm_ef <- how(nperm = 9999, blocks = seal_data$placename)
ef <- envfit(nmds_seal, seal_comm, permutations = perm_ef)
ef


keep <- c("coyote", "bobcat", "mule_deer", "northern_raccoon")

# Site scores with season
site_scores <- as_tibble(scores(nmds_seal, display = "sites")) |>
  bind_cols(seal_data |> select(placename, season))

# Season centroids +/- SE
centroids <- site_scores |>
  group_by(season) |>
  summarise(NMDS1_m = mean(NMDS1), NMDS2_m = mean(NMDS2),
            se1 = sd(NMDS1) / sqrt(n()),
            se2 = sd(NMDS2) / sqrt(n()),
            .groups = "drop")

# Vectors for kept species only, scaled by sqrt(r2) so arrow length reflects fit
arrow_scale <- 0.9 * max(abs(c(site_scores$NMDS1, site_scores$NMDS2)))

vec <- tibble(
  species = rownames(ef$vectors$arrows),
  NMDS1   = ef$vectors$arrows[, 1],
  NMDS2   = ef$vectors$arrows[, 2],
  r2      = ef$vectors$r,
  p       = ef$vectors$pvals) |>
  filter(species %in% keep) |>
  mutate(xend = NMDS1 * sqrt(r2) * arrow_scale,
         yend = NMDS2 * sqrt(r2) * arrow_scale,
         label = str_replace_all(str_to_title(species), "_", " "))

ggplot() +
  stat_ellipse(geom = "polygon", data = site_scores, aes(NMDS1, NMDS2, 
                                                        # color = season,
                                                         fill = season),
               alpha = .3,
               level = 0.68, linewidth = 0.6) +
  geom_point(data = site_scores, aes(NMDS1, NMDS2, color = season),
             alpha = 0.7, size = 1.5, shape=16) +
  geom_segment(data = vec, aes(x = 0, y = 0, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.2, "cm")), color = "grey40") +
  geom_text(data = vec, aes(xend * 1.1, yend * 1.1, label = label),
            size = 3.5, color = "grey20") +
  scale_colour_viridis_d(end = 0.95) +
  scale_fill_viridis_d(end = 0.95) +
  labs(color="Season",fill="Season")+
  theme_custom()


ggsave("output/temp/wsn_nmds/nmds3.png",
       width=7, height=5.5, units="in", dpi=600)



###############################
# Non-rookery sites   #########
###############################

non_seal_data <- summarized_detection_rate_monthly_wide  |> 
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  filter(sampling_days > 10) |> 
  left_join(PORE_sites) |> 
  filter(site_type == "non-seal") |> 
  mutate(
    season = case_when(
      month %in% c("01", "02", "03") ~ "Winter",
      month %in% c("04", "05", "06") ~ "Spring",
      month %in% c("07", "08", "09") ~ "Summer",
      month %in% c("10", "11", "12") ~ "Fall"),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
    year = factor(year),
    placename = factor(placename)) |> 
  filter(rowSums(across(all_of(species_cols))) > 0) 

#Community dataset
non_seal_comm <- non_seal_data |> 
  select(all_of(species_cols))

non_seal_comm_bc <- vegdist(non_seal_comm, method = "bray") 

#PERMANOVA

perm <- how(nperm = 9999, blocks = non_seal_data$placename) 

adonis2(non_seal_comm_bc ~ season, data = non_seal_data,
        permutations = perm)

#Dispersion test

bd_non_seal <- betadisper(non_seal_comm_bc, non_seal_data$season)
permutest(bd_non_seal, permutations = perm)
boxplot(bd_non_seal)

#Simper 
sim_non_seal <- simper(non_seal_comm, non_seal_data$season, permutations = 0)
summary(sim_non_seal, ordered = TRUE)

#NMDS 

nmds_non_seal <- metaMDS(non_seal_comm_bc, k = 2, trymax = 1000)
perm_ef <- how(nperm = 9999, blocks = non_seal_data$placename)
ef <- envfit(nmds_non_seal, non_seal_comm, permutations = perm_ef)
ef


keep <- c("coyote", "bobcat", "mule_deer", "northern_raccoon")

# Site scores with season
site_scores <- as_tibble(scores(nmds_non_seal, display = "sites")) |>
  bind_cols(non_seal_data |> select(placename, season))

# Season centroids +/- SE
centroids <- site_scores |>
  group_by(season) |>
  summarise(NMDS1_m = mean(NMDS1), NMDS2_m = mean(NMDS2),
            se1 = sd(NMDS1) / sqrt(n()),
            se2 = sd(NMDS2) / sqrt(n()),
            .groups = "drop")

# Vectors for kept species only, scaled by sqrt(r2) so arrow length reflects fit
arrow_scale <- 0.9 * max(abs(c(site_scores$NMDS1, site_scores$NMDS2)))

vec <- tibble(
  species = rownames(ef$vectors$arrows),
  NMDS1   = ef$vectors$arrows[, 1],
  NMDS2   = ef$vectors$arrows[, 2],
  r2      = ef$vectors$r,
  p       = ef$vectors$pvals) |>
  filter(species %in% keep) |>
  mutate(xend = NMDS1 * sqrt(r2) * arrow_scale,
         yend = NMDS2 * sqrt(r2) * arrow_scale,
         label = str_replace_all(str_to_title(species), "_", " "))

ggplot() +
#  stat_ellipse(geom = "polygon", data = site_scores, aes(NMDS1, NMDS2, 
                                                         # color = season,
#                                                         fill = season),
#               alpha = .3,
#               level = 0.68, linewidth = 0.6) +
  geom_point(data = site_scores, aes(NMDS1, NMDS2, color = season),
             alpha = 0.7, size = 1.5, shape=16) +
#  geom_segment(data = vec, aes(x = 0, y = 0, xend = xend, yend = yend),
#               arrow = arrow(length = unit(0.2, "cm")), color = "grey40") +
#  geom_text(data = vec, aes(xend * 1.1, yend * 1.1, label = label),
#            size = 3.5, color = "grey20") +
  scale_colour_viridis_d(end = 0.95) +
  scale_fill_viridis_d(end = 0.95) +
  labs(color="Season",fill="Season")+
  theme_custom()


ggsave("output/temp/wsn_nmds/nmds_nonseal2.png",
       width=7, height=5.5, units="in", dpi=600)
