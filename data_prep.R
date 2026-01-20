# data_prep.R
# Load packages and read project-local data files from data
library(readr)
library(dplyr)
library(sf)
library(lubridate)
library(leaflet)

# helper to build project-relative paths
data_file <- function(...) 
  file.path("data", paste(..., sep = ""))

# Read datasets (project-local paths)
listings       <- read_csv(data_file("listings.csv"))
london_poly    <- st_read(data_file("London_Borough_Excluding_MHW.shp"))
london_loop    <- st_read(data_file("London-Loop-SWC-Walk-L24-trk.gpx"), layer = "tracks")
london_capital <- st_read(data_file("Capital-Ring-SWC-Walk-L23.gpx"), layer = "routes")

# Use only main route
london_capital <- london_capital[1, ]

# Check missing values in listings
colSums(is.na(listings))

# price variable is very important, lets remove NA values in price from the dataset
listings_2 <- listings %>%
  filter(!is.na(price))

# Glimpselistings_2
glimpse(listings_2)

# Clean values in price column
listings_2 <- listings_2 %>%
  mutate(price = parse_number(price))



# Convert listings to simple feature object to get the coordinates of the  AirBnB listings data
listings_geo <- st_as_sf(listings_2,
                         coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)



# View the different types of sf objects in our datasets
listings_geo$geometry

london_poly$geometry

london_loop$geometry

london_capital$geometry


# Set a common CRS (use the polygon CRS)
common_crs <- st_crs(london_poly)

# Transform everything to the common CRS
london_loop   <- st_transform(london_loop, common_crs)
london_capital<- st_transform(london_capital, common_crs)
listings_geo   <- st_transform(listings_geo, common_crs)

# Plot: polygons first, then add routes and points
plot(st_geometry(london_poly),
     col = sf.colors(n = nrow(london_poly), categorical = TRUE),
     axes = TRUE, border = gray(0.2), main = "Greater London with Routes and Listings")
plot(st_geometry(london_loop), add = TRUE, col = "purple", lwd = 2)
plot(st_geometry(london_capital), add = TRUE, col = "green", lwd = 2)
plot(st_geometry(listings_geo), add = TRUE, col = "red", pch = 20, cex = 0.5)

# Extract longitude and latitude of polylines
loop_geo <- london_loop$geometry[[1]]
capital_geo <- london_capital$geometry[[1]]

## transformations on sf objects before using leaflet on them
#  transform to WGS84 (EPSG:4326)
london_loop_ll <- st_transform(london_loop, 4326)
london_capital_ll <- st_transform(london_capital, 4326)
london_poly_ll <- st_transform(london_poly, 4326)
listings_geo_ll <- st_transform(listings_geo, 4326)

#  cast MULTILINESTRING to individual LINESTRING features
loop_lines <- st_cast(london_loop_ll, "LINESTRING")
capital_lines <- st_cast(london_capital_ll, "LINESTRING")

#  helper to extract list of lng/lat vectors from an sf LINESTRING geometry column
coords_list_from_lines <- function(lines_sf) {
  lapply(st_geometry(lines_sf), function(g) {
    coords <- st_coordinates(g)
    list(lng = coords[,1], lat = coords[,2])
  })
}


loop_coords_list <- coords_list_from_lines(loop_lines)
capital_coords_list <- coords_list_from_lines(capital_lines)


## build the leaflet map and add each linestring as a polyline
map_london <- leaflet() %>%
  addTiles(group = "Default") %>%
  addProviderTiles(providers$Stadia.StamenToner, group = "Toner") %>%
  addProviderTiles(providers$Esri.NatGeoWorldMap, group = "Nat Geo") %>%
  addPolygons(data = london_poly_ll, color = "red", label = ~NAME, group = "Boroughs")

# Add london loop polylines
for (i in seq_along(loop_coords_list)) {
  map_london <- map_london %>% addPolylines(lng = loop_coords_list[[i]]$lng,
                                            lat = loop_coords_list[[i]]$lat,
                                            group = "london loop")
}

# Add Capital ring polylines
for (i in seq_along(capital_coords_list)) {
  map_london <- map_london %>% addPolylines(lng = capital_coords_list[[i]]$lng,
                                            lat = capital_coords_list[[i]]$lat,
                                            color = "orange",
                                            labelOptions = labelOptions(noHide = TRUE),
                                            group = "Capital ring")
}

# Add cluster listing markers and layer controls
map_london <- map_london %>%
  addMarkers(data = listings_geo_ll, clusterOptions = markerClusterOptions(), group = "listings",
             popup = ~paste(name, "<br>Price: £", price)) %>%
  addLayersControl(baseGroups = c("Default", "Toner", "Nat Geo"),
                   overlayGroups = c("Boroughs", "london loop", "Capital ring", "listings"))

map_london

