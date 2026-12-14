# Dentistry Access
#  - Percentage of population within 1km

library(dplyr)
library(tmap)
library(BSol.mapR)
library(wmSpatial)
source("R/functions.R")
library(geosphere)
library(bcctheme)

ref_long <- -1.90295
ref_lat <- 52.48018

data <- read.csv("data/09_December_2026_CQC_directory.csv", skip = 4) %>%
  janitor::clean_names() %>%
  filter(
    grepl("dentist|Dentist", service_types),
    region == "West Midlands",
    postcode != "B5 6EE"
  ) %>%
  join_postcode_info() %>%
  rename(
    LONG = longitude,
    LAT = latitude
  ) 

postcode_shape <- sf::st_as_sf(get_points_shape(data))

lsoa_access <- get_lsoa_access_sf(
  data, 1
) %>%
  mutate(
    pop_perc = 100 * pop_prop
  )

brum_shape <- sf::st_union(lsoa_access)

brum_const_shape <- sf::st_as_sf(Constituency) %>%
  filter(
    Area == "Birmingham"
  )

tm_shape(lsoa_access) +
  tm_fill(
    "pop_perc",
    fill.scale = tm_scale_continuous(
      values = bcc_pal("orange", reverse = T)(10)[1:8],
      label.na = NA
    ),
    fill.legend = tmap::tm_legend(
      title = "Estimated Percentage of Population\nwithin 1km of a Dentist",
    )
          ) +
  tm_shape(brum_const_shape) +
  tm_borders(lwd=1) +
  tm_text(
    "Cnsttnc", 
    col = bcc_cols("black")
      ) +
  tm_shape(brum_shape) +
  tm_borders(lwd=2) +
  tm_shape(postcode_shape) +
  tm_dots(bcc_cols("purple")) + 
  tm_layout(
    legend.position = c(0.08, 0.95),
    scale = 1.2,
    legend.height = 12,
    legend.frame.alpha = 0,
    legend.frame.lwd = 0,
    legend.bg.alpha = 0.0,
    inner.margins = 0.08,
    frame = FALSE) +
  tm_compass(
    type = "8star",
    size = 5,
    position = c(0.7, 0.2),
    color.light = "white"
  ) #+
  # tmap::tm_title(
  #   text = "",
  #   size = 1
  # ) 

tmap_save(filename = "output/dentist-basic-access.png")