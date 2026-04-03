# 2026-03-26 
# CCB

### Final Project Figure Making Playgrounddddddd ###

# packages (might be useful or useless IDFK)
# install.packages("terra")
# install.packages("sf")
install.packages("maps")
# install.packages("rnaturalearth")
install.packages("stringr")

library(dplyr)
library(stringr)
library(ggplot2)
library(maps)

# load in a base map using ggplot2
world = map_data("world")
glimpse(world)
ggplot() +
  geom_polygon(data = world, aes(x=long, y = lat, group = group)) + 
  coord_fixed(1.3) # aspect ratio --> every y unit is 1.3x longer than the x unit
  
?map_data
?theme_get

#EEEEEEEEEYUCK
world2 = map_data("world2")
ggplot() +
  geom_polygon(data = world2, aes(x=long, y = lat, group = group)) + 
  coord_fixed(1.3) # aspect ratio --> every y unit is 1.3x longer than the x unit
  

# rock go shakey shakey
