
#####################################
# Seasonal Community Shifts #########
#####################################
set.seed(999)
PORE_sites <- read_csv("data/raw/PORE_sites.csv") 

# Data Prep for NMDS

species_cols <- c(
  "american_badger", "bobcat", "coyote", "mule_deer",
  "north_american_river_otter", "northern_raccoon", "striped_skunk",
  "brush_rabbit", "black_tailed_jackrabbit", "elk")


all_data_rate <- read_csv("data/processed/summarized_detection_rate_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 25m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  filter(sampling_days > 10) |> 
  #Append critical metadata
  mutate(year = factor(year(ym(year_month))),
         month = factor(month(ym(year_month))),
         time_num = as.numeric(factor(year_month, levels = sort(unique(year_month)))),
         season = case_when(
           month %in% c(1:3) ~ "Winter", 
           month %in% c(4:6) ~ "Spring", 
           month %in% c(7:9) ~ "Summer", 
           month %in% c(10:12) ~ "Fall"),
         season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
         seal_season = factor(if_else(season == "Winter", "seal_season", "non_seal_season")),
         placename = factor(placename)) |> 
  filter(rowSums(across(all_of(species_cols))) > 0) 


all_data_count <- read_csv("data/processed/summarized_detection_count_monthly_wide.csv") |> 
  left_join(PORE_sites, by = join_by(placename)) |> 
  #Merge relocated cameras within 25m to shared placename
  mutate(placename = shared_placename) |> 
  #Filter for only sites with >250 sampling days (i.e., long-term monitoring sites)
  group_by(placename) |> 
  mutate(site_level_sampling_days = sum(sampling_days)) |> 
  ungroup() |> 
  filter(site_level_sampling_days > 250) |> 
  filter(sampling_days > 10) |> 
  #Append critical metadata
  mutate(year = factor(year(ym(year_month))),
         month = factor(month(ym(year_month))),
         time_num = as.numeric(factor(year_month, levels = sort(unique(year_month)))),
         season = case_when(
           month %in% c(1:3) ~ "Winter", 
           month %in% c(4:6) ~ "Spring", 
           month %in% c(7:9) ~ "Summer", 
           month %in% c(10:12) ~ "Fall"),
         season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
         seal_season = factor(if_else(season == "Winter", "seal_season", "non_seal_season")),
         placename = factor(placename)) |> 
  filter(rowSums(across(all_of(species_cols))) > 0) 

#############################
# Approach 1: PERMANOVA #####
#############################

#Extract terrestrial wild mammal community data and key metadata

community <- all_data_rate %>%
  select(all_of(species_cols))

metadata <- all_data_rate |> 
  select(placename, year_month, site_type, season, seal_season)


#Bray-curtis dissimilarity matrix

comm_mat <- vegdist(community, method = "bray")

#PERMANOVA Analysis 1: Restricted within blocks

perm <- how(nperm = 999, blocks = metadata$placename) #Blocks for placename

adonis2(comm_mat ~ site_type * season, 
        data = metadata, 
        permutations = perm, 
        by = "terms")

# PERMANOVA Analysis 2: Unrestricted
adonis2(comm_mat ~ site_type * season, 
        data = metadata, 
        permutations = 999, 
        by = "terms")


#Check dispersion with betadisper

meta <- metadata %>% mutate(group = interaction(site_type, seal_season))
anova(betadisper(comm_mat, meta$group))

bd <- betadisper(comm_mat, meta$group)
TukeyHSD(bd)
boxplot(bd)
table(meta$group)


#########################
# Approach 3: MvGLM #####
#########################


library(mvabund)
mv <- mvabund(all_data_count %>% select(all_of(species_cols)))
fit <- manyglm(mv ~ site_type * seal_season + offset(log(sampling_days)),
               data = all_data_count, family = "negative.binomial")

anova(fit, nBoot = 999, test = "LR", resamp = "case", 
     block = all_data_count$placename, p.uni = "adjusted")

plot(fit)

#################
# NMDS Plot #####
#################
set.seed(1234)


nmds <- metaMDS(comm_mat, k = 2, trymax = 999)
nmds$stress


sp_fit <- envfit(nmds, community,
                 permutations = how(nperm = 999, blocks = meta$placename))

sp_scores <- tibble(
  species = names(sp_fit$vectors$r),
  r2      = sp_fit$vectors$r,
  p       = sp_fit$vectors$pvals
) %>%
  mutate(p_adj = p.adjust(p, method = "holm")) %>%
  arrange(desc(r2))

site_scores <- as_tibble(scores(nmds, display = "sites")) %>%
  bind_cols(meta) %>%
  mutate(group = interaction(site_type, seal_season, sep = " / "),
         site_type = factor(site_type, levels = c("seal", "non-seal")),
         seal_season = factor(seal_season, levels = c("seal_season", "non_seal_season")))


nudges <- tribble(
  ~species,                    ~dx,   ~dy,
  "coyote",                     0.05,  0.10,
  "mule_deer",                 -0.15,  0.12,
  "bobcat",                     0.10,  0.15,
  "northern_raccoon",          -0.17, -0.1
)

# Species vectors: r2 > .1
sp_vec <- as_tibble(scores(sp_fit, display = "vectors"), rownames = "species") |> 
  mutate(r2    = sp_fit$vectors$r[species],
         p     = sp_fit$vectors$pvals[species],
         p_adj = p.adjust(p, method = "holm")) |> 
  filter(p_adj < 0.05) |> 
  filter(r2 > .1) |> 
  mutate(x = NMDS1 * r2 * 4.5, y = NMDS2 * r2 * 4.5,
         label = str_replace_all(species, "_", " "),
         label = case_when(
           species == "mule_deer"        ~ "mule\ndeer",
           species == "northern_raccoon" ~ "northern\nraccoon",
           TRUE                          ~ label)) |> 
  left_join(nudges, by = "species")  |> 
  mutate(lab_x = x * 1.08 + dx,
         lab_y = y * 1.08 + dy)


arrow_len <- 2.5   # how far the longest possible arrow (r2 = 1) would reach, in NMDS units

sp_vec <- tibble(
  species = rownames(sp_fit$vectors$arrows),
  ux      = sp_fit$vectors$arrows[, 1],
  uy      = sp_fit$vectors$arrows[, 2],
  r2      = sp_fit$vectors$r,
  p       = sp_fit$vectors$pvals
) |>
  mutate(p_adj = p.adjust(p, method = "holm")) |>
  filter(p_adj < 0.05, r2 > 0.1) |>
  mutate(x = ux * sqrt(r2) * arrow_len,
         y = uy * sqrt(r2) * arrow_len,
         label = str_replace_all(species, "_", " "),
         label = case_when(
           species == "mule_deer"        ~ "mule\ndeer",
           species == "northern_raccoon" ~ "northern\nraccoon",
           TRUE                          ~ label)) |>
  left_join(nudges, by = "species") |>
  mutate(dx = replace_na(dx, 0), dy = replace_na(dy, 0),
         lab_x = x * 1.08 + dx,
         lab_y = y * 1.08 + dy)



all_data_rate |> 
  group_by(site_type) |> 
  summarise(n())

custom.labels <- c(
  "seal" = "Rookery beaches\n(n=223 camera-months)",
  "non-seal" = "Non-rookery beaches\n(n=155 camera-months)")

stress_lab <- tibble(site_type = factor("seal", levels = c("seal", "non-seal")),
                     x = 0.9, y = 1.6,
                     label = paste0("Stress = ", round(nmds$stress, 3)))  


# Plot
nmds_plots <- ggplot(site_scores, aes(NMDS1, NMDS2, colour = seal_season, 
                        )) +
  geom_point(alpha = 0.6, size = 2.5, shape=16) +
  stat_ellipse(geom = "polygon", data = site_scores, aes(NMDS1, NMDS2, 
                                                         fill = seal_season),
               alpha = .3,
               color="transparent",
               level = 0.68) +
  geom_segment(data = sp_vec, inherit.aes = FALSE,
               aes(x = 0, y = 0, xend = x, yend = y),
               arrow = arrow(length = unit(0.2, "cm")), colour = "grey30") +
#  geom_text(data = sp_vec, inherit.aes = FALSE,
#            aes(x = lab_x, y = lab_y, label = label),
#            size = 3.5, fontface = "italic", colour = "grey20",
#            lineheight = 0.9)+
  geom_text(data = stress_lab, aes(x = x, y = y, label = label),
            inherit.aes = FALSE, hjust = 0, size = 4)+    
  facet_wrap(facets = "site_type", nrow=2, scales = "free",
             labeller = labeller(site_type = custom.labels))+
  scale_color_manual(values = c("#440154", "#21918c"), labels = c("Seal pupping season\n(Jan-Mar)", 
                                                                  "Non-pupping season\n(Apr-Dec)"))+
  scale_fill_manual(values = c("#440154", "#21918c"),labels = c("Seal pupping season\n(Jan-Mar)", 
                                                                "Non-pupping season\n(Apr-Dec)"))+
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.1)))+
  labs(colour = "Season", fill = "Season", ) +
  theme_custom()+
  theme(strip.text = element_text(face="bold"),
        legend.position="bottom")
nmds_plots
#Export Plot
ggsave("output/extra_plots/nmds_plots.png", nmds_plots, 
       width = 5, height = 8, units = "in", dpi = 600)
