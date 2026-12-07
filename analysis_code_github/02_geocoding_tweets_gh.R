# Load packages
library(sf)
library(tidyverse)
library(lubridate)
library(tidytext)
library(progress)

# Read VADER tweets dataset and separate the bounding box column into four
vader_tweets <-
  read_csv("all_vader_tweets_cleaned.csv") %>%
  separate(bbox, c("xmin", "ymin", "xmax", "ymax"), " ")

# Read in shape data for local authority districts (LADs)
lad_boundaries <-
  read_sf(
    "LAD_boundaries.shp"
  ) %>%
  rename(long_boundaries = LONG,
         lat_boundaries = LAT) # rename long and lat so not confused with tweet dataset's long and lat

#### Point Data ####

# Filter tweet data to include only point data, convert to spatial object based on coordinates of points convert to LAD CRS so they match
point_data <-
  vader_tweets %>% filter(exact_coords == TRUE |
                            (xmin == xmax &
                               ymin == ymax)) %>% # include also place data with bbox of a single point
  mutate(long2 = long, # add additional lat and long so as to preserve original lat and long columns in final dataset
         lat2 = lat) %>%
  st_as_sf(coords = c("long2", "lat2"), crs = 4326) %>%
  st_transform(crs = st_crs(lad_boundaries))

# Exclude any points outside LAD boundaries and join points to LADs - then put into dataset with no geometry, just LAD code and name
matched_data <-
  st_join(point_data, lad_boundaries) %>%  # spatial join to get intersection of points and poly
  filter(!is.na(LAD21NM)) %>%
  st_drop_geometry() %>%
  select(-c(LAD21NMW, BNG_E, BNG_N, long_boundaries, lat_boundaries, GlobalID)) # exclude columns related to shapefile of boundaries

#### Place Data ####

# Get list of places to exclude (as too high level, e.g. regions and countries)
exclude_list <- read_csv("place_exclude_list.csv")

# get non-point data from original tweet dataset
place_data <-
  anti_join((
    vader_tweets %>% filter(exact_coords == FALSE) %>%
      filter((xmin != xmax & ymin != ymax)) %>%
      filter(grepl('', place_name))
  ),
  exclude_list,
  by = c("place_name" = "Area")
  )

# get a list of unique place names
place_list <-
  place_data %>% select("place_name", "xmin", "ymin", "xmax", "ymax") %>%
  group_by(place_name) %>%
  count(place_name, xmin, ymin, xmax, ymax)

# match bboxes of place data to LADs using a loop to go through each bbox and join to LAD polygons

# define number of places to join
n <- length(place_list$place_name)

# define empty dataset for joined data to enter
matched_places = data.frame()

# use progress bar to see progress
pb <- progress_bar$new(
  format = "  loading [:bar] :percent eta: :eta",
  total = n,
  clear = FALSE,
  width = 60
)

# run loop matching bboxes to LAD polygons
for (i in 1:n) {
  pb$tick()
  x_place <- place_list[i, ]
  x_bbox <-
    st_bbox(
      c(
        xmin = as.numeric(x_place$xmin),
        xmax = as.numeric(x_place$xmax),
        ymax = as.numeric(x_place$ymin),
        ymin = as.numeric(x_place$ymax)
      ),
      crs = st_crs(4326)
    ) %>% st_as_sfc() %>%  st_as_sf %>% st_transform(crs = st_crs(lad_boundaries))
  x_lad <-
    st_join(x_bbox, lad_boundaries, join = st_intersects, largest = TRUE)
  matched_places <- rbind(matched_places, (cbind(x_place, x_lad)))
  Sys.sleep(1 / 100)
}

# remove temporary variables used above
rm(n, pb, x_place, x_bbox, x_lad, i)

# clean by removing NAs and keeping only a few columns
matched_places <- matched_places %>% 
  filter(!is.na(LAD21NM)) %>%
  select(place_name, xmin, ymin, xmax, ymax, LAD21CD, LAD21NM) %>%
  st_drop_geometry()

# need to re-coding where mis-codes by joining on names from lookup (e.g. large bbox for Liverpool coded as Cheshire West)

# get lad lookup and find areas where matched LAD != place name which may be mis-joins
lad_lookup <- read_csv("lad_lookup.csv")

poss_mis_joins <- left_join(matched_places, lad_lookup, by = c("place_name" = "Match_LAD21NM")) %>%
  rename(spatial_lad_match = LAD21NM.x, text_lad_match = LAD21NM.y) %>%
  filter(!is.na(text_lad_match)) %>%
  filter(spatial_lad_match != text_lad_match) %>%
  select("place_name", "xmin", "ymin", "xmax", "ymax", "spatial_lad_match", "text_lad_match")

# create loop to find if these places' bboxes overlap with their text join (likely mis-joins) or if not (likely correct joins)
# e.g. if bbox for Twitter place 'Liverpool' intersects with Liverpool, likely mistake has been made as bbox is large and so largest intersection is wrong measure

# define number of places to loop through and check
n <- length(poss_mis_joins$place_name)

# define empty dataset for data to enter
mis_joins = data.frame()

# use progress bar to see progress
pb <- progress_bar$new(
  format = "  loading [:bar] :percent eta: :eta",
  total = n,
  clear = FALSE,
  width = 60
)

# run loop finding mis-joins
for (i in 1:n) {
  pb$tick()
  x_place <- poss_mis_joins[i, ]
  x_bbox <-
    st_bbox(
      c(
        xmin = as.numeric(x_place$xmin),
        xmax = as.numeric(x_place$xmax),
        ymax = as.numeric(x_place$ymin),
        ymin = as.numeric(x_place$ymax)
      ),
      crs = st_crs(4326)
    ) %>% st_as_sfc() %>%  st_as_sf %>% st_transform(crs = st_crs(lad_boundaries))
  x_lad <-
    st_join(x_bbox, lad_boundaries, join = st_intersects)
  x_join <- 
    inner_join(x_lad, x_place, by = c("LAD21NM" = "text_lad_match"))
  mis_joins <- rbind(mis_joins, x_join)
  Sys.sleep(1 / 100)
}  

# clean final dataset by keeping only few columns
mis_joins <- mis_joins %>%
  select(place_name, xmin, ymin, xmax, ymax, LAD21CD, LAD21NM) %>%
  st_drop_geometry()

# remove temporary variables used above
rm(n, pb, x_place, x_bbox, x_lad, i, x_join, poss_mis_joins)

#### OPP TO CHANGE CODE FROM REPLACE TO DROP ####  

# replace mis joins in matched_places dataset with text based matches
matched_places <- anti_join(
  matched_places, mis_joins, by = c("place_name", "xmin", "ymin", "xmax", "ymax")
)

matched_places <- rbind(matched_places, mis_joins)

# join the individual tweet data to the matched places
matched_place_data <- left_join(
  place_data,
  matched_places,
  by = c("place_name", "xmin", "ymin", "xmax", "ymax")
) %>%
  drop_na(LAD21NM)

# add matched places data to the matched point data
all_matched_data <- rbind(matched_data, matched_place_data)

# filter out small areas (Isles of Scilly)
all_matched_data <- all_matched_data %>%
  filter(LAD21NM != "Isles of Scilly")

# write csv to folder
write_csv(all_matched_data, "matched_tweets.csv")
