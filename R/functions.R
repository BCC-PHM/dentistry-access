library(wmSpatial)

get_lsoa_access_sf <- function(
    postcode_df,
    radius_km
) {
  
  access_lsoa <- prop_in_radius(postcode_df, radius_km)
  
  sf::st_as_sf(BSol.mapR::LSOA21) %>%
    left_join(
      access_lsoa,
      by = join_by("LSOA21" == "lsoa21_code")
    ) %>%
    filter(Area == "Birmingham") %>%
    sf::st_transform(4326) %>%
    mutate(
      pop_perc = pop_prop*100
    )
}