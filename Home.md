---
title: "Final Project Plans"
author: "Zane Smith"
date: "2023-04-22"
output: html_document
---
## 0. Load Fonts and Packages

```{r}
knitr::opts_chunk$set(echo = TRUE)
knitr::opts_chunk$set(warning = FALSE, message = FALSE) 

# Load Libraries
library(tidyverse)
library(ggdark)
library(patchwork)
library(extrafont)
library(sf)
library(rgdal)
library(terra)
library(tmap)
library(basemaps)
# library(osmdata)
library(ggmap)
# devtools::install_github("katiejolly/nationalparkcolors")
library(nationalparkcolors)
library(tidyterra)
library(utils)
library(rgdal)
library(crayon)
library(viridis)
library(png)
library(ggimage)
library(cowplot)

# Load Colors Palette from `nationalparkcolors`
pal <- park_palette("SmokyMountains")
glimpse(pal) #view hexcodes for park colors here!

# Load Fonts
# font_import() # required on first use
# loadfonts() # load in fonts
# fonts() #explore fonts
```

## 1. Dataset Information

#### This dataset consists of occurence data (location data) for ~600 green and white ash (Fraxinus pennsylvanica and F. americana, respectively) in the Great Smoky Mountains (GRSM) National Park. This data was originally used to create ecological niche models for each species in the GRSM, which I will use to guide my sampling efforts for a genomics study in the near future. 

## 2. Dataset Load-in & Exploration

```{r, echo = FALSE}
# Load in ash occurrence data.
GRSM_ash <- read.csv("C:/Users/zaerr/Desktop/STEM591/Final Project/GRSM_ash_occurences_STEM591_finalproject - Sheet1.csv")
head(GRSM_ash, n = 5) # I have explored this data further using glimpse(), View(), etc. as well, but wanted to avoid printing walls of text in this rendered document. 
glimpse(GRSM_ash) 
nrow(GRSM_ash)
ncol(GRSM_ash)
```

## 3a. Data Wrangling: 
Some data elements may not be used, but they have been curated and retained to show the data exploration process. 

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

# White Ash Presences ONLY
white_ash_presences <- GRSM_ash_curated %>% 
  select(species, lat, lon) %>% 
  filter(species == "Fraxinus americana")
white_ash_presences <- terra::vect(white_ash_presences) # convert to a SpatVector for plotting
crs(white_ash_presences) <- "EPSG:4269" # Manually set the NATIVE coordinate reference system (CRS) projection. You must know this in advance to convert coordinates properly.
white_ash_presences <- project(white_ash_presences, "EPSG:3857") # Manually set the extent to the extent of the GRSM boundary SpatVector.
white_ash_presences # verify the CRS was applied

nrow(white_ash_presences) # 561 occurrences as expected

# Green Ash Presences ONLY
green_ash_presences <- GRSM_ash_curated %>% 
  select(species, lat, lon) %>% 
  filter(species == "Fraxinus pennsylvanica", )
green_ash_presences <- terra::vect(green_ash_presences) # convert to a SpatVector for plotting
crs(green_ash_presences) <- "EPSG:4269" # Manually set the NATIVE coordinate reference system (CRS) projection. You must know this in advance to convert coordinates properly.
green_ash_presences <- project(green_ash_presences, "EPSG:3857") # Manually set the extent to the extent of the GRSM boundary SpatVector.
green_ash_presences # verify the CRS was applied

nrow(green_ash_presences) # 67 occurrences as expected
```

## 3b. Shapefile Load-in & Curation
Some data elements may not be used, but they have been curated and retained to show the data exploration process. 

```{r}
## Load in GRSM Shape Files:
## Park Boundary
GRSM_border <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_BOUNDARY/GRSM_BOUNDARY_POLYGON.shp")
plot(GRSM_border)

## The boundary file is larger than expected, so we need to trim it. 
ext(GRSM_border) # identify the spatial extent of the object
extent <- ext(226810.13, 320000, 3923746.87, 3980000) # assign the desired cropped spatial extent to a new extent object
ext(extent)
## The format of extent coordinates are (xmin, xmax, ymin, ymax)
## The extent we want is in the bottom left-hand corner of the map, so we will only alter the xmax and ymax coordinates. 
GRSM_border_cropped <- terra::crop(GRSM_border, extent, ext = FALSE) # crop the border shape file by the new extent
plot(GRSM_border_cropped) # check to make sure crop worked

## Reprojecting the boundary file:
GRSM_border_cropped_reprojected <- terra::project(GRSM_border_cropped, "EPSG:3857") # "EPSG:3857" is the code for the Web Mercator CRS used by many online mapping services.
plot(GRSM_border_cropped_reprojected) # check to make sure everything is reprojected.
print(GRSM_border_cropped_reprojected) # SpatVector details print to the console.

## Park Trails - Read in & Reprojection to Web Mercator.
GRSM_trails <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_TRAILS/GRSM_TRAILS.shp")
plot(GRSM_trails)
GRSM_trails_reprojected <- terra::project(GRSM_trails, "EPSG:3857")

## Park Roads - Read in & Reprojection to Web Mercator.
GRSM_roads <- terra::vect("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_ROADS/NPS_Roads.shp")
plot(GRSM_roads)
GRSM_roads_reprojected <- terra::project(GRSM_roads, "EPSG:3857")

```

## DEPRECATED: Create a Bounding Box Manually for `osmdata`
This section is retained as evidence of troubleshooting and for future projects, but was ultimately not necessary.

```{r}
#Create an object with the boundary extent. First, view the desired extent.
ext(GRSM_border_cropped_reprojected) 

# The following code is DEPRECATED as it was produced under the WGS84 CRS, however, the same process would work if producing a new bounding box under our current extent (Web Mercator, "EPSG:3857")
#Add xmin/xmax/ymin/ymax
bounding_box <- data.frame(min = as.numeric(-84.0138923193672), max = as.numeric(-82.9980412677282)) %>% 
  add_row(min = as.numeric(35.4289631418227), max = as.numeric(35.8413927489732))

#Add rownames
rownames(bounding_box) <- c("x", "y")
bounding_box # check to see if it worked. Check!
#plot(bounding_box) # plot it just to double check
#View(bounding_box) # View to make sure the data frame row/col names are classified properly.
class(bounding_box) # Our data is currently a dataframe and must be made a matrix.
bounding_box <- as.matrix(bounding_box) # This object is ready to use with the osmdata package and is a manual replacement for the getbb() function for places other than cities.
```
## DEPRECATED: Creating a Map Base Layer

```{r}
## Get a basemap layer from the ggmap package using "get_stamenmap()". "get_googlemap" requires an API key, and a credit card...
GRSM_basemap <- get_stamenmap(bounding_box, maptype = "terrain-background") # Acquire a basemap

## Unfortunately, the datum is difficult to fix in ggmap objects, thus, we can reproject this in terra to a new coordinate system to avoid ggmap altogether. We can plot the new SpatRaster file using tidyterra's `geom_spatraster` function.
GRSM_map_reprojected <- terra::project(rast(GRSM_basemap), "EPSG:3857")
ext(GRSM_map_reprojected) # check the CRS to ensure the datum changed properly
```

## 3c. Preparing Miscellaneous Plotting Elements

```{r}
# Check available map types for plotting.
get_maptypes()

#Read png function (Function Credit: https://www.markhw.com/blog/logos).
get_png <- function(filename) {
  grid::rasterGrob(png::readPNG(filename), interpolate = TRUE)
}

# Download NPS Logo from: https://en.wikipedia.org/wiki/File:Logo_of_the_United_States_National_Park_Service.svg
NPS_logo <- png::readPNG("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/NPS_logo.png")
class(NPS_logo) #check that it is indeed an image.

# Read in Legend Images:
GRSM_ash_map_legend <- png::readPNG("H:/My Drive/Graduate Classes/Spring 2023/STEM591 - Visualizations in R/STEM591/Final Project/GRSM_ash_map_legend.png")

# Create an italic and bold 'crayon' object for the map title.
bolditalic <- bold $ italic

View(green_ash_presences)

```


# Visualizations

## 4. Plotting the Map

```{r}
GRSM_ash_map <-
ggplot() +
  basemap_gglayer(GRSM_border_cropped_reprojected, map_service = "osm_stamen", map_type = "terrain_bg") +
  scale_fill_identity() +
  coord_sf() +
  geom_sf(data = GRSM_border_cropped_reprojected, fill = "#CFA3EE", alpha = 0.15) +
  geom_sf(data = GRSM_roads, color = "black", alpha = 1, linewidth = 0.6) + # create a line background. Order matters!
  geom_sf(data = GRSM_roads, color = "gray85", alpha = 1, linewidth = 0.3) + #creates an overlaid line to improve contrast
  geom_sf(data = GRSM_trails_reprojected, color = "black", alpha = 0.8, linewidth = 0.6) + # create a line background. Order matters!
  geom_sf(data = GRSM_trails_reprojected, aes(fill =, color = COUNTY), show.legend = "line", color = "#D58A60", alpha = 0.8, linewidth = 0.3) + #creates an overlaid line for 3D effect
  geom_sf(data = white_ash_presences, color = "black", shape = 22, size = 0.7) +
  geom_spatvector(data = white_ash_presences, color = "#197391", shape = 15, size = 0.4) +
  geom_sf(data = green_ash_presences, color = "black", shape = 22, size = 0.8) +
  geom_sf(data = green_ash_presences, color = "#548F01", shape = 15, size = 0.4) +
  labs(title = expression(paste("\n", bold("Regional Distribution of Ash ("), bolditalic("Fraxinus"), bold(" spp.)"))),
       subtitle = "in the Great Smoky Mountains National Park",
       caption = c("\n \n Data Source: NPS DataStore          \n")) +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) + #when using a dark theme, theming MUST come after the ggdark command.
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold", color = "white"),
        plot.subtitle = element_text(hjust = 0.5, size = 14, color = "white"),
        plot.caption = element_text(color = "white", size = 10, hjust = 1),
        plot.background = element_rect(fill = "#151515"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "#151515"),
        panel.border = element_blank(),
        panel.grid = element_blank(),
        axis.title = element_blank(),
        axis.ticks = element_blank(),
        axis.text = element_blank())

ggdraw(GRSM_ash_map) +
  draw_image(NPS_logo, x = 0.885, y = 0.315, hjust = 1, vjust = 1, width = 0.05, height = 0.1) +
  draw_image(GRSM_ash_map_legend, x = 0.403, y = 0.195, hjust = 1, vjust = 1, width = 0.41, height = 0.215) 


ggsave("GRSM_ash_map.png", plot = last_plot(), width = 4500, height = 2800, dpi = 600, units = "px")
```

## 5. Plot of Ash Across Elevation in the Great Smoky Mountains National Park

```{r}
GRSM_ash_elevation %>% 
  ggplot(aes(x = species, y = elevation, fill = species)) +
  geom_boxplot(color = "gray90", size = 1.05, fatten = 1.05, alpha = 1) +
  scale_fill_manual(values = c('Fraxinus pennsylvanica' = "#548F01",
                               'Fraxinus americana' = "#197391"),
                    "Species") +
  labs(title = "\n Elevational Distribution of Two Ash Species",
       subtitle = "in the Great Smoky Mountains National Park \n",
       x = "\n Species \n",
       y = "\n Elevation \n(Feet above \nSea Level) \n") +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  guides(fill = FALSE) +
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(size = 16, hjust = 0.5),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 12, color = "gray80"),
        axis.text.x = element_text(face = "italic"),
        panel.background = element_rect(fill = "#151515"),
        plot.background = element_rect(fill = "#151515"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        axis.title.y = element_text(angle = 0, vjust = 0.5)) +
  ylim(0,6000)

ggsave("ash_elevation_boxplot.png", plot = last_plot(), width = 4500, height = 3000, dpi = 600, units = "px")

```

## 6. Plotting a bar chart depicting the top 10 most ash-dense trails in the Great Smoky Mountains National Park. 

```{r}
# Create a plot for green ash.
green_ash_trail_plot <-
  GRSM_green_ash_trails %>% 
    ggplot(aes(x = n, y = reorder(trail, n), fill = n)) +
    geom_col() +
  labs(title = "\n Fraxinus pennsylvanica",
       y = "\n Trail \n",
       x = "\n Number of Trees \n") +
  scale_fill_gradient(low = "#40663F", high = "#548F01") +
  xlim(0,45) + 
  guides(fill = FALSE) +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  theme(plot.title = element_text(size = 14, hjust = 0.5, face = "italic"),
        axis.title = element_text(size = 13),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 12, color = "gray80"),
        panel.background = element_rect(fill = "#151515"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        plot.background = element_blank())

# Create a plot for white ash.
white_ash_trail_plot <-
    GRSM_white_ash_trails %>% 
    ggplot(aes(x = n, y = reorder(trail, n), fill = n)) +
    geom_col() +
  labs(title = "\n Fraxinus americana",
       y = "\n Trail \n",
       x = "\n Number of Trees \n") +
  scale_fill_gradient(low = "#597391", high = "#197391") +
  xlim(0,45) +
  guides(fill = FALSE) +
  dark_theme_gray(base_family = "Bahnschrift", base_size = 12) +
  theme(plot.title = element_text(size = 14, hjust = 0.5, face = "italic"),
        axis.title = element_text(size = 13),
        axis.title.y = element_blank(),
        axis.text = element_text(size = 12, color = "gray80"),
        panel.background = element_rect(fill = "#151515"),
        axis.ticks = element_blank(),
        panel.grid.major = element_line(color = "gray60", size = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_line(color = "gray60", size = 0.5),
        plot.background = element_blank())

# Create the combined plot using patchwork. 
combined_ash_trail_plot <-
green_ash_trail_plot + white_ash_trail_plot + 
    plot_layout(ncol = 1) +
    plot_annotation(title = "\n Top Ten Trails to Find Ash Trees",
                    subtitle = "in the Great Smoky Mountains National Park",
    theme = theme(plot.background = element_rect(fill = "#151515"),
                  plot.title = element_text(size = 18, color = "gray85", hjust = 0.5, face = "bold"),
                  plot.subtitle = element_text(size = 18, color = "gray85", hjust = 0.5)))

combined_ash_trail_plot # ggsave will correct the dimensions of this plot

ggsave("top10_ash_trails.png", plot = last_plot(), width = 4000, height = 5000, dpi = 600, units = "px")
  
```