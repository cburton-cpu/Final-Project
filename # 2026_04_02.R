# 2026-04-02
# CCB
# Exploring Tara Oceans Data

#| include: false
knitr::opts_chunk$set(fig.width=6, fig.asp = 0.618, collapse=TRUE) 

# load in stuffs 
library(dplyr)
library(stringr)
library(ggplot2)
library(maps)
library(tidyverse)
library(marmap)
library(raster)
library(mapdata)
library(scales)

# data notes -- 210 total stations from 2009-2013

# load in tara oceans data and view the dimensions
tara_stations = read.delim("data/TARA_reg_stations.tab", header = TRUE, skip = 272)
tara_sample_env = read.delim("data/TARA_sample_enviro.tab", header = TRUE, skip = 2509)
tara_campaign = read.delim("data/TARA_campaign_registries.tab", header = TRUE, skip = 87)
glimpse(tara_stations)
glimpse(tara_sample_env)
tara_sample_env$Depth.max.O2..m...in.the.selected.environmental....

# load in raster oxygen data
oxy_woa_raster = raster("data/woa23_decav71A0_o00_01.nc") # from world ocean atlas noaa 
class(oxy_woa_raster)
oxy_woa_raster

# changed the name from Objectively.analyzed.mean.fields.for.moles_of_oxygen_per_unit_mass_in_sea_water.at.standard.depth.levels. 
names(oxy_woa_raster) = "mean_oxy" # changed really long $names 

# convert to a df
oxy_pts = raster::rasterToPoints(oxy_woa_raster, spatial = T)
class(oxy_pts)
oxy_df = data.frame(oxy_pts)
class(oxy_df)
head(oxy_df)

# plot (only the first layer surface or avg of all 102 layers from 0-5500m)
cols = rainbow(n = 7, rev = T)[-1]
hist(log10(oxy_df$mean_oxy))
hist(oxy_df$mean_oxy)

global_oxy_map =  ggplot(data = oxy_df) +
    geom_raster(aes(x = x, y = y, fill = log10(mean_oxy))) +
    scale_fill_gradientn(colors = cols, limits = c(2.3, 2.6), 
                          oob = scales::squish, name = "log_10(mean_oxy)") +
    theme_classic() 

ggsave(global_oxy_map, filename = "figures/my_oxy_map.png", height = 5, width = 9)

###### MAKE OMZ MAP ######
# per Peng et al. 2013, ~100-300m OMZ 


# I want ALL the oxy depths !!!
install.packages("ncdf4")
library(ncdf4)
install.packages("terra")
library(terra)

nc =  nc_open("data/woa23_decav71A0_o00_01.nc")
depths = nc$dim$depth$vals # 102 raster layers going from surface to 5500m depths for the oxygen conc.
idx =  which(depths >= 100 & depths <= 300) # layer numbers 21-29
nc_close(nc)
# 2mg/l hypoxic = 60–63umol/kg (units of the .nc and the graph) based on Kuss et. al 2025
oxy_r = rast("data/woa23_decav71A0_o00_01.nc")
oxy_r_mean = mean(oxy_r[[idx]], na.rm = TRUE)
# μmol kg⁻¹ / units: micromoles of O₂ per kilogram of seawater
# convert to data frame for ggplot
df_omz = as.data.frame(oxy_r_mean, xy = TRUE)
names(df_omz) = c("x", "y", "o2")

# set values >= 65 to NA so only <65 shows
df_omz$o2_plot = ifelse(df_omz$o2 < 65, df_omz$o2, NA)

DO_worlmap = ggplot(df_omz, aes(x = x, y = y)) +
  geom_raster(aes(fill = o2_plot)) +
  scale_fill_viridis_c(
    na.value = "gray",        # color for >=65 (or NA)
    guide = "colorbar",
    name = "DO (μmol kg⁻¹)") +
  coord_fixed() +
  # labs(title = "Hypoxic Regions (< 65 μmol kg⁻¹), 100–300 m") +
  xlab("longitude") +
  ylab("latitude") +
  theme_minimal()
ggsave("figures/DO_worlmap.png", plot = DO_worlmap, height = 3, width = 5, device = "png") 

### 2026-04-03 ###

# load in scheff_spartinae data (.8-5um)
ss_.8_5_mr = read.delim("scheff_spartinae/0.8_to_5/map_rate.txt")
dim(ss_.8_5_mr)
ss_.8_5_md = read.delim("scheff_spartinae/0.8_to_5/metadata_DCM.txt")
head(ss_.8_5_md)

# adding two columns to the metadata file (1) collection depth (avg/midpt) and (2) station
ss_.8_5_metadata = ss_.8_5_md %>%
      mutate(tara_station = str_extract(sample_description, "TARA_\\d+")) %>%
      mutate(depth_range_m = str_extract(sample_description, "\\d+-\\d+ ")) %>%
      separate_wider_delim(
    col = depth_range_m, delim = "-",
    names = c("min_depth_m", "max_depth_m")) %>%
        rowwise() %>%
  mutate(depth_m = mean(as.numeric(c(min_depth_m, max_depth_m)))) %>%
  ungroup()

glimpse(ss_.8_5_metadata)

# joining the tara_reg_stations coordinates (long and lat) to the metadata
# (1) subset
subset_tara_stations = tara_stations %>%
        select(Latitude, Longitude, Station..TARA_station.., Date.Time)
glimpse(subset_tara_stations)
# (2) join by columns using Tara_stations
subset_tara_stations = subset_tara_stations %>% rename(tara_station = Station..TARA_station..)
glimpse(subset_tara_stations)
class(subset_tara_stations$tara_station)
class(ss_.8_5_metadata_j$tara_station)

ss_.8_5_metadata_full = ss_.8_5_metadata %>% 
  left_join(subset_tara_stations, by = "tara_station") %>%
  left_join(ss_.8_5_mr, by = "run_accession")
glimpse(ss_.8_5_metadata_full) # rows: 65, columns: 12

# check (it didn't add rows YAY!!!, im a GENIUS)
glimpse(ss_.8_5_metadata) # rows: 65, columns: 8
glimpse(ss_.8_5_metadata_full) # rows: 65, columns: 12

# CHECK THE CLASS OF YOUR FUCKING VARIABLES BOO SHYTTTTT ITS NOT PLOTTING BC ITS A CHARACTERRRRRRRRRRRR 
# FYACKKKKKKK
# changing the map_rate column name and to be read as.numeric (UGHHHH)
ss_.8_5_metadata_full = ss_.8_5_metadata_full %>%
  rename(map_rate_percentage = map_rate)

ss_.8_5_metadata_full = ss_.8_5_metadata_full %>%
  mutate(map_rate_percentage = as.numeric(gsub("%", "", map_rate_percentage)))
glimpse(ss_.8_5_metadata_full)
class(ss_.8_5_metadata_full$map_rate_percentage)

# depth profile for .8-5um pore size

ss_.8_5_metadata_full_a = ss_.8_5_metadata_full %>%
  arrange(depth_m)
glimpse(ss_.8_5_metadata_full_a)

depth_.8_5 = ggplot(data = ss_.8_5_metadata_full_a, aes(x = map_rate_percentage, y = depth_m, 
  color = tara_station)) +
     geom_point() +
      scale_y_reverse() +
      xlab("Percentage of Scheffersomyces Spartinae") +
      ylab("Depth (m)") +
      ggtitle("Mapped Scheff. Spartinae % by Depth (.8-5um)") +
     theme(legend.position = "none")
    # scale_x_continuous(breaks = scales::pretty_breaks(n = 5))
ggsave("figures/.8_5.png", plot = depth_.8_5, height = 3, width = 5, device = "png") 

#### 2026-04-05 ####

# load in scheff_spartinae data (5-20um)
ss_5_20_mr = read.delim("scheff_spartinae/5_to_20/map_rate.txt")
tail(ss_5_20_mr)
ss_5_20_md = read.delim("scheff_spartinae/5_to_20/metadata_DCM.txt")
dim(ss_5_20_md)
# these datasets are dif lengths idk y ewwie

# adding two columns to the metadata file (1) collection depth (avg/midpt) and (2) station
ss_5_20_metadata = ss_5_20_md %>%
      mutate(tara_station = str_extract(sample_description, "TARA_\\d+")) %>%
      mutate(depth_range_m = str_extract(sample_description, "\\d+-\\d+ ")) %>%
      separate_wider_delim(
    col = depth_range_m, delim = "-",
    names = c("min_depth_m", "max_depth_m")) %>%
        rowwise() %>%
  mutate(depth_m = mean(as.numeric(c(min_depth_m, max_depth_m)))) %>%
  ungroup()
glimpse(ss_5_20_metadata)

# joining the datasets as above (tara station and coordinates)
ss_5_20_metadata_full = ss_5_20_metadata %>% 
  left_join(subset_tara_stations, by = "tara_station") %>%
  left_join(ss_5_20_mr, by = "run_accession")
dim(ss_5_20_metadata_full) # 61 rows, 13 columns
dim(ss_5_20_metadata) # 61 rows, 9 columns

# change the map_rate name and class()
ss_5_20_metadata_full = ss_5_20_metadata_full %>%
  rename(map_rate_percentage = map_rate)
glimpse(ss_5_20_metadata_full)
ss_5_20_metadata_full = ss_5_20_metadata_full %>%
  filter(!is.na(map_rate_percentage)) %>%
  mutate(map_rate_percentage = as.numeric(gsub("%", "", map_rate_percentage)))
glimpse(ss_5_20_metadata_full)
class(ss_5_20_metadata_full$map_rate_percentage)

# depth profile for 5-20um pore size
ss_5_20_metadata_full_a = ss_5_20_metadata_full %>%
  arrange(depth_m)
dim(ss_5_20_metadata_full_a)

depth_5_20 = ggplot(data = ss_5_20_metadata_full_a, aes(x = map_rate_percentage, y = depth_m, 
  color = tara_station)) +
     geom_point() +
      scale_y_reverse() +
      xlab("Percentage of Scheffersomyces Spartinae") +
      ylab("Depth (m)") +
       ggtitle("Mapped Scheff. Spartinae % by Depth (5-20um)") +
     theme(legend.position = "none")
ggsave("figures/5_20.png", plot = depth_5_20, height = 3, width = 5, device = "png") 

# load in scheff_spartinae data (180-2000um)
ss_180_2000_mr = read.delim("scheff_spartinae/180_to_2000/map_rate.txt")
dim(ss_180_2000_mr)
ss_180_2000_md = read.delim("scheff_spartinae/180_to_2000/metadata_DCM.txt")
dim(ss_180_2000_md)

# adding two columns to the metadata file (1) collection depth (avg/midpt) and (2) station
ss_180_2000_metadata = ss_180_2000_md %>%
      mutate(tara_station = str_extract(sample_description, "TARA_\\d+")) %>%
      mutate(depth_range_m = str_extract(sample_description, "\\d+-\\d+ ")) %>%
      separate_wider_delim(
    col = depth_range_m, delim = "-",
    names = c("min_depth_m", "max_depth_m")) %>%
        rowwise() %>%
  mutate(depth_m = mean(as.numeric(c(min_depth_m, max_depth_m)))) %>%
  ungroup()
dim(ss_180_2000_metadata)
ss_180_2000_metadata_full$map_rate
# joining the datasets as above (tara station and coordinates)
ss_180_2000_metadata_full = ss_180_2000_metadata %>% 
  left_join(subset_tara_stations, by = "tara_station") %>%
  left_join(ss_180_2000_mr, by = "run_accession")
dim(ss_180_2000_metadata_full) # 60 rows, 13 columns
dim(ss_180_2000_metadata) # 60 rows, 9 columns

# change the map_rate name and class()
ss_180_2000_metadata_full = ss_180_2000_metadata_full %>%
  rename(map_rate_percentage = map_rate)
ss_180_2000_metadata_full$map_rate_percentage

ss_180_2000_metadata_full = ss_180_2000_metadata_full %>%
  filter(!is.na(map_rate_percentage)) %>%
  mutate(map_rate_percentage = as.numeric(gsub("%", "", map_rate_percentage)))
dim(ss_180_2000_metadata_full)
class(ss_180_2000_metadata_full$map_rate_percentage)

# depth profiles for 180-2000um pore size
ss_180_2000_metadata_full_a = ss_180_2000_metadata_full %>%
  arrange(depth_m)
 glimpse(ss_180_2000_metadata_full_a$map_rate_percentage)

depth_180_2000 = ggplot(data = ss_180_2000_metadata_full_a, aes(x = map_rate_percentage, y = depth_m, 
  color = tara_station)) +
     geom_point() +
      scale_y_reverse() +
      xlab("Percentage of Scheffersomyces Spartinae") +
      ylab("Depth (m)") +
      ggtitle("Mapped Scheff. Spartinae % by Depth (180-2000um)") +
     theme(legend.position = "none")

ggsave("figures/180_2000.png", plot = depth_180_2000, height = 3, width = 5, device = "png") 
