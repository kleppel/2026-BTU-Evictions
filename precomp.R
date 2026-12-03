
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

clean_lines <- function(x) {
  x <- st_zm(x, drop = TRUE)   # drop any Z/M coordinates
  x[!st_is_empty(x), ]         # drop empty geometries
}

broome_streets <- clean_lines(broome_streets)
bing_streets   <- clean_lines(bing_streets)

fix_lines <- function(x) {
  x <- st_collection_extract(x, "LINESTRING")   # keep only line pieces
  x <- st_cast(x, "LINESTRING")                 # split multi-lines into single lines
  ok <- vapply(st_geometry(x), function(g) {
    m <- unclass(g)
    is.matrix(m) && nrow(m) >= 2 && ncol(m) >= 2
  }, logical(1))
  cat("dropping", sum(!ok), "bad lines\n")
  x[ok, ]
}

broome_streets <- fix_lines(broome_streets)
bing_streets   <- fix_lines(bing_streets)


saveRDS(
  list(
    broome = broome,
    bing = bing,
    broome_streets = broome_streets,
    bing_streets = bing_streets
  ),
  "files/geo.rds"
)