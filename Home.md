---
title: "Final Project Plans"
author: "Zane Smith"
date: "2023-04-22"
output: html_document
---
## 0. Load Fonts and Packages

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
# Load Libraries
library(tidyverse)
library(ggdark)
library(stringr)
library(patchwork)
library(extrafont)
library(sf)
library(rgdal)
library(terra)
library(tmap)
library(basemaps)
library(osmdata)
library(ggmap)
#devtools::install_github("katiejolly/nationalparkcolors")
library(nationalparkcolors)
library(tidyterra)

# Load Colors Palette from `nationalparkcolors`
pal <- park_palette("SmokyMountains")
pal

# Load Fonts
#font_import() # required on first use
loadfonts() # load in fonts
#fonts() #explore fonts
```

## 1. Dataset Information

#### This dataset consists of occurence data (location data) for ~600 green and white ash (Fraxinus pennsylvanica and F. americana, respectively) in the Great Smoky Mountains (GRSM) National Park. This data was originally used to create ecological niche models for each species in the GRSM, which I will use to guide my sampling efforts for a genomics study in the near future. 

## 2. Dataset Load-in & Exploration

```{r, include=FALSE}
# Load in ash occurrence data.
GRSM_ash <- read.csv("C:/Users/zaerr/Desktop/STEM591/Final Project/GRSM_ash_occurences_STEM591_finalproject - Sheet1.csv")
head(GRSM_ash, n = 5) # I have explored this data further using glimpse(), View(), etc. as well, but wanted to avoid printing walls of text in this rendered document. 
glimpse(GRSM_ash) 
nrow(GRSM_ash)
ncol(GRSM_ash)
```

## 3. Shapefile Load-in & Curation
```{r}
# Load in GRSM Shape Files:
## Park Border
GRSM_border <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_BOUNDARY/GRSM_BOUNDARY_POLYGON.shp")
plot(GRSM_border)


# The border file is larger than expected, so we need to trim it. 
ext(GRSM_border) # identify the spatial extent of the object
extent <- ext(226810.13, 320000, 3923746.87, 3980000) # assign the desired cropped spatial extent to a new extent object
ext(extent)
# The format of extent coordinates are (xmin, xmax, ymin, ymax)
# The extent we want is in the bottom lefthand corner of the map, so we will only alter the xmax and ymax coordinates. 
GRSM_border_cropped <- terra::crop(GRSM_border, extent, ext = FALSE) # crop the border shape file by the new extent
plot(GRSM_border_cropped) # check to make sure crop worked

## Park Trails
GRSM_trails <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_TRAILS/GRSM_TRAILS.shp")
plot(GRSM_trails)

## Park Roads
GRSM_roads <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_ROADS/NPS_Roads.shp")
plot(GRSM_roads)
  
## Park Trail Heads
GRSM_trailheads <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_TRAILHEADS/GRSM_TRAIL_HEADS.shp")
plot(GRSM_trailheads)

## Reprojections:
### All our other shape files are in the WGS84 (EPSG:4326) projection, but our border shape file is in NAD73, so we need to reproject it to the correct datum.
### For SpatVectors, use the following command: project(x, y) in `terra`. 
GRSM_border_cropped_WGS84 <- terra::project(GRSM_border_cropped, "EPSG:4326") # EPSG:4326 is the code for the WGS84 datum
plot(GRSM_border_cropped_WGS84) # check to make sure everything is reprojected.
print(GRSM_border_cropped_WGS84)

## Create a Bounding Box
```{r}
GRSM_ext <- ext(GRSM_border_cropped_WGS84)
GRSM_ext
x <- c(GRSM_ext[1], GRSM_ext[2], GRSM_ext[3], GRSM_ext[4])

#Add xmin/xmax/ymin/ymax
bounding_box <- data.frame(min = as.numeric(-84.0138923193672), max = as.numeric(-82.9980412677282)) %>% 
  add_row(min = as.numeric(35.4289631418227), max = as.numeric(35.8413927489732))

#Add rownames
rownames(bounding_box) <- c("x", "y")
bounding_box # check to see if it worked. Check!
plot(bounding_box) # plot it just to double check
View(bounding_box) # View to make sure the data frame row/col names are classified properly.
class(bounding_box) # Our data is currently a dataframe and must be made a matrix.
bounding_box <- as.matrix(bounding_box)

# TEST
bb <- osmdata(bbox = bounding_box)
bb

osmdata::available_features()
test_grsm <- bb %>%
  opq() %>% # build a query
  add_osm_feature(key = "highway", # get highways - use available_features() to see all features
                  value = c("motorway", "primary", "motorway_link", "primary_link")) %>% # highway type - use available_tags("highway") to see all values
  osmdata_sf() # return query as sf object

ggplot() +
  geom_sf(data = test_grsm$osm_lines)

```

## Map Base Layer
```{r}
## Get a basemap layer from the ggmap package using "get_stamenmap()". "get_googlemap" requires an API key, and a credit card...
GRSM_map <- get_stamenmap(bounding_box, maptype = "terrain-background") # Acquire a basemap

ggmap(GRSM_map) +
  labs(x = "\n Longitude \n",
       y = "Latitude \n",
       title = "\n Ash in the Great Smoky Mountains National Park \n") +
  theme(plot.title = element_text(size = 14, hjust = 0.5, face = "bold") +
  ggplot(GRSM_trailheads) + 
    geom_spatvector(aes())
        
```

## 4. Map-making
```{r}
GRSM_basemap %>% 
  ggplot() +
  
```

## 4. Data Wrangling
```{r}
# Curated Ash Dataset
GRSM_ash_curated <-
  GRSM_ash %>% 
    select(species, lat, lon, elevation, trail, county)

#Ash by Elevation
GRSM_ash_elevation <-
  GRSM_ash_curated %>% 
    select(species, elevation)

# Ash Coordinates
GRSM_ash_coords <- 
  GRSM_ash_curated %>% 
    select(species, lat, lon)

# Ash by County
GRSM_ash_counties <- 
  GRSM_ash_curated %>% 
    select(species, county)

# Trails with White Ash Presences
GRSM_white_ash_trails <- 
  GRSM_ash_curated %>% 
    select(species, trail, elevation) %>% 
    filter(species == "Fraxinus americana") %>% 
    count(trail) %>% 
    arrange(desc(n)) %>% 
    head(10)

# Trails with Green Ash Presences
GRSM_green_ash_trails <- 
  GRSM_ash_curated %>% 
    select(species, trail, elevation) %>% 
    filter(species == 'Fraxinus pennsylvanica') %>% 
    count(trail) %>% 
    arrange(desc(n)) %>% 
    head(10)

# White Ash Presences by Elevation
GRSM_white_ash_elevation <- 
  GRSM_ash_curated %>% 
    select(species, elevation) %>% 
    filter(species == "Fraxinus americana") %>% 
    count(elevation)

# Green Ash Presences by Elevation
GRSM_green_ash_elevation <- 
  GRSM_ash_curated %>% 
    select(species, elevation) %>% 
    filter(species == 'Fraxinus pennsylvanica') %>% 
    count(elevation)

```

## 5. Visualizations Plan

### This dataset includes species information, collector information, coordinate data, and much more. However, I will focus primarily on species, elevation, and coordinate data for my visualizations.

### My current visualizations plan include:
#### 1. A map of these species throughout this park, color-coded by species. If this map is too "busy," I will split each species into its own map.
#### 2. A small multiples boxplot (or a similar visualization) depicting the elevations at which each species has been found and the density of individuals found at those elevations.
```{r}
GRSM_ash_elevation %>% 
  ggplot(aes(x = species, y = elevation, fill = species)) +
  geom_boxplot(color = "gray90", size = 1.05, fatten = 1.05) +
  scale_fill_manual(values = c('Fraxinus pennsylvanica' = "darkgreen",
                               'Fraxinus americana' = "darkblue"),
                    "Species") +
  labs(title = "\n Elevational Distribution of Two Ash Species",
       subtitle = "in the Great Smoky Mountains National Park \n",
       x = "\n Species \n",
       y = "\n Elevation \n(Feet above \nSea Level) \n") +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  guides(fill = FALSE) +
  theme(plot.title = element_text(size = 18, hjust = 0.5),
        plot.subtitle = element_text(size = 16, hjust = 0.5),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 12, color = "gray80"),
        axis.text.x = element_text(face = "italic"),
        panel.background = element_rect(fill = "gray13"),
        plot.background = element_rect(fill = "gray13"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        axis.title.y = element_text(angle = 0, vjust = 0.5)) +
  ylim(0,6000)

ggsave("ash_elevation_boxplot.png", plot = last_plot(), width = 4500, height = 3000, dpi = 600, units = "px")

```

#### 6. A bar chart depicting the density of ash found along each trail. 

```{r}
green_ash_trail_plot <-
  GRSM_green_ash_trails %>% 
    ggplot(aes(x = n, y = reorder(trail, n), fill = n)) +
    geom_col() +
  labs(title = "\n Fraxinus pennsylvanica",
       y = "\n Trail \n",
       x = "\n Number of Trees \n") +
  scale_fill_gradient(low = "lightgreen", high = "darkgreen") +
  xlim(0,45) +
  guides(fill = FALSE) +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  theme(plot.title = element_text(size = 14, hjust = 0.5, face = "italic"),
        axis.title = element_text(size = 13),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 12, color = "gray80"),
        panel.background = element_rect(fill = "gray13"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        plot.background = element_blank())

white_ash_trail_plot <-
    GRSM_white_ash_trails %>% 
    ggplot(aes(x = n, y = reorder(trail, n), fill = n)) +
    geom_col() +
  labs(title = "\n Fraxinus americana",
       y = "\n Trail \n",
       x = "\n Number of Trees \n") +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  xlim(0,45) +
  guides(fill = FALSE) +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  theme(plot.title = element_text(size = 14, hjust = 0.5, face = "italic"),
        axis.title = element_text(size = 13),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 12, color = "gray80"),
        panel.background = element_rect(fill = "gray13"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        plot.background = element_blank())

patchwork_ash_trails <-
  green_ash_trail_plot + white_ash_trail_plot + 
    plot_layout(ncol = 1) +
    plot_annotation(title = "\n Top Ten Trails to Find Ash Trees",
                    subtitle = "in the Great Smoky Mountains National Park",
    theme = theme(plot.background = element_rect(fill = "gray13"),
                  plot.title = element_text(size = 18, color = "gray85", hjust = 0.5),
                  plot.subtitle = element_text(size = 18, color = "gray85", hjust = 0.5)))

ggsave("top10ashtrails.png", plot = last_plot(), width = 4000, height = 5000, dpi = 600, units = "px")
  
```


## 4. Anticipated Challenges and/or Questions

### My anticipated challenges are as follows:
#### 1. There are quite a lot of trails and other unique variables here, so I imagine data wrangling will be a bit tedious. 

### My current questions are:
#### 1. Do you recommend ggmap for creating high-quality maps? If not, what packages would you recommend?