library(tidyr)
library(dplyr)
library(ggplot2)
library(terra)
library(GeoThinneR)
library(foreach)
library(stringr)

#### APPLY SPATIAL THINNING ALGORITHM TO SITES ####

#### Convert sites to spatial points ####
## these are the final sites from the literature review 
all = read.csv("_data/all_sites.csv")
colnames(all)[colnames(all) == "Longitude..E."] <- 'lon'
colnames(all)[colnames(all) == "Latitude..N."] <- 'lat'

all.points = vect(all, geom = c("lon", "lat"), crs = "EPSG:4326", keepgeom = T)

#### Run the thinning algorithm on 1000 trials ####
## Set the minimum distance between sites to 150 km
## Trials = 1000 to generate 1000 different subsamples
set.seed = 123
thin = thin_points(data = all,
                   lon_col = "lon",
                   lat_col = "lat",
                   method = "distance",
                   thin_dist = 150,
                   trials = 1000,
                   all_trials = T)

## This is a binary list for each trial indicating which points were retained 
keep = thin$retained

#### Summarise frequency of different behaviour types within each trial ####

## For each trial:
## subset all sites to just the sites that were retained in that trial
## create a frequency table counting the number of sites in each combination of context and behaviour type
## also keep track of the individual trial ids (id) and the number of sites retained in that trial (n)
x = foreach(i = 1:1000, .combine = rbind) %do% {
  all.thin = all[keep[[i]], c(9, 11)]
  n = ftable(all.thin)
  df = data.frame(n, id = i, size = sum(n))
  return(df)
}

#### SUMMARISE BEHAVIOUR PROPORTIONS ####

#### Function to calculate the median, 5th and 95th percentiles
summary_stats = function(x, probs = c(0.05, 0.5 ,0.95)) {
  stats = c(mean = mean(x, na.rm = T),
            quantile(x, probs = probs, na.rm = T))
  return(stats)
}

#### Global statistics ####
## within each trial get the proportion of each behaviour type and pivot to wide format 
behaviour_df = x %>% group_by(id, Behaviour2) %>% 
  summarise(n = sum(Freq), .groups = "drop_last") %>%
  mutate(proportion = n / sum(n))

behaviour_df = behaviour_df %>% select(!n) %>% pivot_wider(., names_from = Behaviour2, values_from = proportion)

## print the summary statistics for all sites
behaviour_results = data.frame(stat = c("mean", "5%", "50%", "95%"), 
                               sapply(behaviour_df[, 2:5], summary_stats))
## add a binary no advance category
behaviour_results$no.advance = 1 - behaviour_results$advance
behaviour_results

#### Plot the median, 5th and 95th percentiles for behaviour across all trials ####
behaviour_plot = behaviour_results %>% pivot_longer(cols = !stat, names_to = "Behaviour", values_to = "Value")

## rename the factor levels 
behaviour_plot$Behaviour = factor(behaviour_plot$Behaviour, levels = c("advance", "no.advance", "stationary", "infilling", "retreat"))
behaviour_plot$Behaviour = recode(behaviour_plot$Behaviour, advance = "Advance", infilling = "Infilling",
                                  no.advance = "No Advance", retreat = "Retreat", station = "Stationary")

## Finally end up with the behaviour type and the relevant summary stat in wide format 
## (there is probably a better way to do this rather than pivoting longer and then wider again?
## basically just need to flip the rows/columns from beavhiour_results ...)
behaviour_plot = behaviour_plot %>% pivot_wider(names_from = "stat", values_from = "Value")
behaviour_plot

#### Dot and line plot for the global proportion and range of behaviour types ####
ggplot(behaviour_plot, aes(x = Behaviour, y = `50%`, color = Behaviour))+
  geom_point(size = 5, alpha = 0.9)+
  scale_color_manual(values = c("#73B55C","darkgrey","#FFB90F", "dodgerblue3", "#CD2626"))+
  scale_y_continuous(breaks = seq(0, 0.7, 0.1))+
  ylim(0, 0.7)+
  geom_linerange(aes(ymin = `5%`, ymax = `95%`), linewidth = 1.1, show.legend = F)+
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey")+
  ylab("Proportion of Treeline Sites")+
  xlab("")+
  theme_classic()+
  theme(legend.position = "bottom", legend.title = element_blank(),
        legend.text = element_text(size = 12),
        axis.title = element_text(size = 12),
        axis.text = element_text(size = 12))

#### Context specific behaviour (latitudinal vs altitudinal) ####

## simplify to advance vs not advance because not all behaviour types are present in both treeline types
context_df = x %>% group_by(id, Context, Behaviour2) %>% 
  summarise(n = sum(Freq), .groups = "drop_last") %>%
  mutate(proportion = n / sum(n)) %>% 
  filter(Behaviour2 == "advance")

## within each trial and treeline type (nested) get the proprotion of sites showing 
## advancing vs not advancing behaviour
context_df = context_df %>% select(!n) %>% pivot_wider(., names_from = Context, values_from = proportion)

names(context_df) <- c("id,", "behaviour", "advance.altitude", "advance.latitude")
context_df$noadvance.altitude = 1 - context_df$advance.altitude
context_df$noadvance.latitude = 1 - context_df$advance.latitude

## summary statistics across all trials
context_results = data.frame(stat = c("mean", "5%", "50%", "95%"), 
                             sapply(context_df[, 3:6], summary_stats))

context_results

#### Dot and line plot for the proportion of lat & alt sites showing advance vs non-advance ####
## rename some of the factor levels for the plot and pivot to wide format
## we can safely ignore the warning message i think
context_plot = context_results %>% pivot_longer(., cols = !stat, names_to = c(".behaviour", "group"), names_sep = "\\.") %>%
  mutate(across('.behaviour', str_replace, 'noadvance', 'No advance')) %>%
  mutate(across('.behaviour', str_replace, 'advance', 'Advance')) %>%
  mutate(across('group', str_replace, 'altitude', 'Altitude')) %>%
  mutate(across('group', str_replace, 'latitude', 'Latitude')) %>%
  pivot_wider(names_from = "stat", values_from = "value")

context_plot

ggplot(context_plot, aes(x = .behaviour, y = `50%`, color = .behaviour))+
  facet_wrap(~group)+
  geom_point(size = 5, alpha = 0.9)+
  scale_color_manual(values = c("#73B55C","darkgrey"))+
  scale_y_continuous(breaks = seq(0, 0.8, 0.1))+
  geom_linerange(aes(ymin = `5%`, ymax = `95%`), linewidth = 1.1, show.legend = F)+
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey")+
  ylab("Proportion of Treeline Sites")+
  xlab("")+
  theme_classic()+
  theme(legend.position = "none",
        legend.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14),
        strip.text = element_text(size = 14))
