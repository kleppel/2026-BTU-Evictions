
setwd("C:/Users/jessi/Documents/myapp")

library(sf)
library(dplyr)
library(tigris)
library(rmapshaper)

options(tigris_use_cache = TRUE)

counties <- counties(cb = TRUE, year = 2023, class = "sf") %>% st_transform(4326)
st_crs(counties) <- 4326
broome <- counties %>% filter(STATE_NAME == "New York" & NAMELSAD == "Broome County")

places <- places(state = "NY", cb = TRUE, year = 2023, class = "sf") %>%
  st_transform(4326)
st_crs(places) <- 4326
bing <- places %>% filter(NAME == "Binghamton")

broome_streets <- st_read("files/broome_streets/broome_streets.shp") %>%
  st_transform(4326)
broome_streets <- st_filter(broome_streets, broome)
bing_streets   <- st_intersection(broome_streets, bing)

broome_streets <- rmapshaper::ms_simplify(broome_streets, keep = 0.2)
bing_streets   <- rmapshaper::ms_simplify(bing_streets, keep = 0.3)

saveRDS(
  list(
    broome = broome,
    bing = bing,
    broome_streets = broome_streets,
    bing_streets = bing_streets
  ),
  "files/geo.rds"
)