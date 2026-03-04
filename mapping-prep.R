library(tidyverse)
library(sf)
library(tidygeocoder)
library(googlesheets4)
library(leaflet)
library(htmltools)

# read data from google sheets
df = read_sheet("https://docs.google.com/spreadsheets/d/1cXOCOaCTEfYidbeu6gEA1-Gq9Eed48kLTbwKSnDpgkM/edit?gid=0#gid=0") %>% 
  mutate(ID = row_number())

# geocode streets
geocoded_df <- df %>% 
  mutate(state = "CA") %>% 
  geocode(street = street,
          city = city,
          state = state,
          method = "census",
          full_results = TRUE,
          api_options = list(census_return_type = 'geographies'))

manual_geocode = geocoded_df_2 %>% 
  filter(is.na(long))

geocoded_df_2 = geocoded_df %>% 
  mutate(lat = if_else(id == "3", 34.174730199779276, lat),
         long = if_else(id == "3", -118.30302809929967, long)) %>% 
  mutate(lat = if_else(id == "16", 34.201233770144526, lat),
         long = if_else(id == "16", -118.2096681463489, long)) %>% 
  mutate(lat = if_else(id == "30", 34.13702147808148, lat),
         long = if_else(id == "30", -118.12521056528881, long)) %>% 
  mutate(lat = if_else(id == "50", 34.06422429328503, lat),
         long = if_else(id == "50", -118.35643774369267, long)) %>% 
  mutate(lat = if_else(id == "24", 34.06441410345611, lat),
         long = if_else(id == "24", -118.35922526137107, long)) %>% 
  mutate(lat = if_else(id == "35", 34.08064182398521, lat),
         long = if_else(id == "35", -118.41231546181345, long)) %>% 
  mutate(lat = if_else(id == "37", 33.74202218059194, lat),
         long = if_else(id == "37", -118.41074505189974, long)) %>% 
  mutate(lat = if_else(id == "55", 33.785857434994405, lat),
         long = if_else(id == "55", -117.85107663402147, long)) %>% 
  mutate(lat = if_else(id == "58", 34.22562289494758, lat),
         long = if_else(id == "58", -118.05734894646334, long)) %>% 
  mutate(lat = if_else(id == "60", 33.82937942201092, lat),
         long = if_else(id == "60", -118.14498294648055, long))
  
st_geocoded = st_as_sf(geocoded_df_2, coords = c("lat", "long"), crs=4326)
 
map <- leaflet() %>%
  addProviderTiles("CartoDB") %>%
  setView(lng=-118.24269116882176, lat=34.05397137787274 , zoom = 10) %>% 
  addCircleMarkers(
    data = geocoded_df_2,
    lat = ~lat,
    lng = ~long,
    radius = 6,
    color = "purple",
    stroke= FALSE,
    fillOpacity = 0.5,
    label = ~htmlEscape(place)
  )


map

