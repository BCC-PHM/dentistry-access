# Dentistry Access
#  - Percentage of population within 1km

library(dplyr)
library(tmap)
library(BSol.mapR)
library(wmSpatial)
source("R/functions.R")
library(geosphere)
library(bcctheme)
library(ggplot2)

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

################################################################################
#                                  Map                                         #
################################################################################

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

################################################################################
#                                  IMD                                         #
################################################################################

imd_access <- lsoa_access %>%
  left_join(
    readxl::read_excel(
      "data/File_1_IoD2025 Index of Multiple Deprivation.xlsx",
      sheet = "IMD25"
    ) %>%
      janitor::clean_names() %>%
      rename(
        LSOA21 = lsoa_code_2021,
        imd_decile = index_of_multiple_deprivation_imd_decile_where_1_is_most_deprived_10_percent_of_lso_as
      ) %>%
      select(
        LSOA21, imd_decile
      ),
    by = join_by(LSOA21)
  ) %>%
  mutate(
    imd_quintile = floor((imd_decile+1)/2)
    ) %>%
  group_by(imd_quintile) %>%
  summarise(
    population = sum(lsoa_pop),
    pop_inside = sum(pop_inside)
  ) %>%
  mutate(
    access_prop = pop_inside / population
  )

imd_plot <- ggplot(imd_access, aes(x = imd_quintile, y = access_prop)) +
  geom_col(
    fill = bcc_cols("purple")
  ) +
  theme_bcc() +
  scale_y_continuous(
    expand = c(0,0), 
    labels = scales::percent, 
    limits = c(0,1)
    ) +
  labs(
    title = "Birmingham Population within 1km of a Dentisty Surgery",
    y = "Percentage of Population",
    x = "Index of Multiple Deprivation (2025)",
    caption = "Source: CQC Directory - December 2026 "
  ) +
  theme(
    plot.title = element_text(size = 16)
  ) +
  scale_x_continuous(
    breaks = 1:5,
    labels = c("1\n(Most deprived)", "2", "3", "4", "5\n(Least deprived)")
  ) 
imd_plot

ggsave("output/dentist-imd-access.png", plot = imd_plot,
       width = 9, height = 6)
