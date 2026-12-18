library(tidyr)
library(dplyr)
library(data.table)
library(ggplot2)
library(stringr)
library(forcats)
library(ggsankey)
library(paletteer)
library(performance)

#### MERGE ALL SITES FROM STUDIES PUBLISHED 1985-2026 #####

## Rees (2020) dataset of circumpolar treeline sites
## Filter sites where context is latitude OR zone is Treeline
rees = fread("_data/rees_2020.csv", encoding = "Latin-1") %>% 
  filter(Context == 'latitude' | Zone == "TL")

## New sites in studies published since 2014
tl_2014 = data.table::fread("_data/tl_sites_2014_present.csv", encoding = "Latin-1")

## Combine all sites 1985-present
## Combine Rees latitudinal treelines with 2014-present
all = merge(rees, tl_2014, all = T) %>% 
  select(Author, Year, `Latitude (N)`, `Longitude (E)`, Parameter, Behaviour, `Advance rate, m/year`, Region, Context, Period)

## If multiple behaviour types are listed, assign a single one based on heirarchy: advance > stationary > retreat > infilling
## i.e. if behaviour is "advance, infilling" = advance 
all$Behaviour2 = ifelse(grepl("advance", all$Behaviour), "advance",
                 ifelse(grepl("stationary", all$Behaviour), "stationary",
                 ifelse(grepl("retreat", all$Behaviour), "retreat", "infilling")))

## Add a row identifier
all$rowID = 1:nrow(all)

## Manually remove sites > 200 km below the CAVM forest-tundra boundary
## (this would be less tedious if I could find a good polyline shapefile for CAVM boundary)
all = all[!all$rowID %in% c(6,7,8, 40, 41, 37, 2, 76, 77, 78),]

#### SUMMARY STATISTICS FOR SITE BEHAVIOUR & TYPE ####

#### Overall behaviour types by region and globally ####
table(all$Behaviour2, all$Region)
table(all$Behaviour2)

table(all$Context, all$Behaviour2)

# proportion of sites showin advance by context and region
all %>% group_by(Context, Region) %>% mutate(response = ifelse(Behaviour2 == "advance", 1 , 0)) %>%
  summarise(prop_advance = sum(response) / n(),
            n = n())

#### Study period length by method type ####
all$Period = gsub("s", "", all$Period) # remove the extra "s" in 1930s etc. 
matches = c("remote sensing", "photographs", "photography", "mapped") # keywrods for remote sensing method types

## Calculate the study period length using the start and end years 
## classify remote sensing based studies using matched keywords 
periods = all %>% select(Author, Year, Region, Period, Parameter, Behaviour2) %>%
  separate_rows(Period, sep = ",\\s*") %>%
  separate_wider_delim(., cols = Period, delim = "-", names = c("start", "end")) %>%
  mutate(duration = as.numeric(end) - as.numeric(start),
         type = ifelse(str_detect(Parameter, str_c(matches, collapse = "|")), "image", "other"))

## summarise study period length
periods %>% group_by(type) %>% summarise(mean = mean(duration),
                                         se = sd(duration)/ sqrt(n()))

## logistic regression between end of study year, study duration and probability of advance
periods$response = ifelse(periods$Behaviour2 == "advance", 1, 0)
periods$end = as.numeric(periods$end)

periods %>% group_by(response) %>% summarise(duration = mean(duration),
                                             end_year = mean(end))

p1 = ggplot(aes(x = as.factor(response), y = duration), data = periods)+
  geom_boxplot()+
  theme_classic()+
  xlab("No Advance vs Advance")+
  ylab("Study duration")+
  theme(legend.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14))

p2 = ggplot(aes(x = as.factor(response), y = end), data = periods)+
  geom_boxplot()+
  theme_classic()+
  xlab("No Advance vs Advance")+
  ylab("End Year")+
  theme(legend.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14))

grid.arrange(p1, p2, ncol = 2)  

log_model = glm(response ~ duration + end, data = periods, family = binomial)

summary(log_model)
model_performance(log_model)
check_model(log_model)

#### PLOTS FOR SITE BEHAVIOUR & TYPE ####

#### Barchart of behaviour types by region ####
all$Region = factor(all$Region, levels = c("Eastern Canada", "Central Canada","Western Canada", "Alaska",
                                           "Eastern Siberia","Western Siberia",  "Kola Peninsula", "Fennoscandia"))

ggplot(all, aes(x = Region, fill = Behaviour2))+
  geom_bar(color = "black")+
  coord_flip()+
  ylab("Count")+
  xlab("")+
  scale_fill_manual(values = c("#73B55C", "dodgerblue3", "#CD2626", "#FFB90F"))+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 10))+
  theme_classic()+
  theme(legend.position = c(0.7,0.75), legend.title = element_blank(),
        legend.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14))

#### Barchart for proportion of altituindal vs latitudinal sites by region ####
ggplot(all, aes(x = Region, fill = Context))+
  geom_bar(color = "black")+
  coord_flip()+
  ylab("Number of sites")+
  xlab("")+
  scale_fill_manual(values = c("#B3E0A6", "#256D3D"))+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 10))+
  theme_classic()+
  theme(legend.position = c(0.85,0.93), legend.title = element_blank(),
        legend.text = element_text(size = 14),
        axis.title = element_text(size = 14),
        axis.text = element_text(size = 14))

#### ADVANCE RATES BY SITE & REGION ####

## Filter to sites with a non-zero advance rate reported 
rates = all %>% filter(`Advance rate, m/year` > 0) %>% 
                filter(`Advance rate, m/year` != "nd")
## Make advance rate a numeric variable
rates$`Advance rate, m/year` = as.numeric(rates$`Advance rate, m/year`)

#### Summarise by  treeline type and region ####
rates %>% group_by(Context, Region) %>% summarise(mean = mean(`Advance rate, m/year`),
                                                  median = median(`Advance rate, m/year`),
                                                  min = min(`Advance rate, m/year`),
                                                  max = max(`Advance rate, m/year`),
                                                  n = n())

#### SUMMARY OF ALL PUBLISHED PAPERS ####

#### Indivudal studies and the year they were published ####
## The field "RS" indicates whether that paper used satellite imagery (NOT aerial photographs or drones) 
all_studies = fread("_data/all_papers_merged.csv", encoding = "Latin-1")

#### Barplot of the number of studies per year ####
ggplot(all_studies, aes(x = Year, fill = factor(RS)))+
  geom_bar(color = "black", width = 0.6)+
  scale_fill_manual(values = c("white", "#B3B3B3"), labels = c("No satellite RS", "Satellite RS"))+
  scale_x_continuous(breaks = seq(1984, 2026, by = 4))+
  scale_y_continuous(expand = c(0, 0), limits = c(0, 8))+ 
  ylab("Number of studies published")+
  xlab("Year")+
  theme_classic()+
  theme(legend.position = c(0.2,0.93), legend.title = element_blank(),
        legend.text = element_text(size = 18),
        axis.title = element_text(size = 18),
        axis.text = element_text(size = 20))

#### REVIEW OF THE SATELLITE REMOTE SENSING PAPERS ####
rs = data.table::fread("_data/rs_treeline_papers.csv", encoding = "Latin-1")

#### Piechart for sensor & image types ####
sensor_counts = rs %>%
  separate_rows(Sensor, sep = ",\\s*") %>%
  count(Sensor, sort = TRUE)

ggplot(sensor_counts, aes(x = "", y = n, fill = Sensor)) +
  geom_col(color = "black", linewidth = 0.8) +
  coord_polar(theta = "y")+
  scale_fill_manual(values = c("#B5CF6B", "#0D47A1", "#E7BA52", "#2196F3", "#9C9EDE", "#7B4173","#637939" ))+
  theme_void()+
  theme(legend.position = "left",
        legend.text = element_text(size = 16),
        legend.title = element_blank())

#### Sankey diagram for relationships between extent and parameters ####
library(ggsankey)

## Make spatial extent a factor and define the labels for the plot
rs$`Extent class (km2)` = factor(rs$`Extent class (km2)`, levels = c("< 1000", "1000-1 million", "> 1 million"))
rs$`Extent class (km2)` = recode(rs$`Extent class (km2)`, "< 1000" = "0-1000", "1000-1 million" = "1000-1 million", "> 1 million" = "> 1 million")

rs %>% make_long(`Extent class (km2)`, `Spatial resolution`, Measurement) %>%
  ggplot(., aes(x = x, next_x = next_x, node = node, next_node = next_node, fill = factor(node), label = node)) +
  geom_sankey(flow.alpha = .6,
              node.color = "black") +
  geom_sankey_label(size = 4, color = "black", fill = "white") +
  scale_fill_paletteer_d("ggthemes::stata_s2color")+
  theme_sankey(base_size = 18) +
  labs(x = NULL) +
  theme(legend.position = "none",
        plot.title = element_text(hjust = .5))

#### Timeline for different sensor lifespans ####
dt = read.csv("_data/sensors.csv") %>%
  pivot_longer(., cols = Start.Year:End.Year, names_to = "Period", values_to = "Year") 

## define the sensor groups
dt$Sensor = factor(dt$Sensor, levels = c("IKONOS","Quickbird","WorldView 1-3","PlanetScope",
                                         "Sentinel-2", "Landsat 1-3","Landsat 4-9","MODIS Aqua","MODIS Terra",
                                         "AVHRR","SeaWiFS", "ICESat-2","ICESat-1"))

## make spatial resolution a factor and define the labels for the plot
dt$Resolution = factor(dt$Resolution, levels = c("< 5m", "10-30m", "30-1000m", "> 1km", "lidar"))
dt$Resolution = recode(dt$Resolution, "< 5m" = "Very High (< 5m)", "10-30m" = "Medium (10-30m)", "30-1000m" = "Moderate (30m-1km)",
                       "> 1km" = "Coarse (> 1km)", "lidar" = "lidar")

ggplot(dt, aes(y = factor(Sensor), x = Year, color = Resolution))+
  geom_line(linewidth = 1.1)+
  geom_point(size = 4)+
  ylab("")+
  xlab("Year")+
  scale_color_manual(values = c("#A5D6A7", "#689F38", "#2196F3", "#0D47A1","#FFCA28" ))+
  scale_x_continuous(breaks = seq(1970, 2030, by = 5))+
  theme_classic()+
  theme(axis.title = element_text(size = 18),
        axis.text = element_text(size = 16),
        strip.text = element_text(size = 14),
        legend.position = "bottom",
        legend.text = element_text(size = 16),
        legend.title = element_text(size = 16))
