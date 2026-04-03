# 2026-04-02
# CCB
# Exploring Tara Oceans Data

# load in stuffs 
library(dplyr)
# library(stringr)
library(ggplot2)
library(maps)
library(tidyverse)
library(marmap)
library(raster)
library(mapdata)

# data notes -- 210 total stations from 2009-2013

# load in tara oceans data and view the dimensions
tara_stations = read.delim("data/TARA_reg_stations.tab", header = TRUE, skip = 272)
tara_sample_env = read.delim("data/TARA_sample_enviro.tab", header = TRUE, skip = 2509)
tara_campaign = read.delim("data/TARA_campaign_registries.tab", header = TRUE, skip = 87)
dim(tara_stations)
head(tara_sample_env)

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

# I want ALL the oxy depths !!!
install.packages("ncdf4")
library(ncdf4)

nc <- nc_open("data/woa23_decav71A0_o00_01.nc")
nc$dim$depth$vals # 102 raster layers going from surface to 5500m depths for the oxygen conc.

# after reviewing the scheff_spartinae data, all samples were taken above 200m which is (guess what) NOT deep enough to be any type of OMZ O_O
# SWITCH TO CHOROPHYLL

# Day 1 Summary: Workflow -- plot chlorophyll for 2009-2013?, plot the stations, left_join the scheff_spartinae metadata/mapping, depth profiles for SS abundance each pore size, play around with pi charts?, plot exact tara oceans cruise path
