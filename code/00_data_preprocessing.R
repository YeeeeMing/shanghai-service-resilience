library(dplyr)
library(tidyr)
library(sf)

# Preprocess POI data for an annual snapshot.
#
# Required input variables:
# ID, name, category, lng, lat, reviews
#
# POI coordinates are provided in WGS 84 (EPSG:4326).
# The study grid is clipped to the geographic extent of
# the study area.

preprocess_poi <- function(poi_data, study_grid) {
  
  # Step 1. Remove incomplete and duplicate records ----------------------------
  
  poi_clean <- poi_data %>%
    filter(
      !is.na(ID),
      !is.na(name),
      !is.na(category),
      !is.na(lng),
      !is.na(lat)
    ) %>%
    
    # Retain one record per establishment ID.
    # Records must be ordered according to the original
    # duplicate-resolution rule before deduplication.
    distinct(ID, .keep_all = TRUE) %>%
    
    # Replace missing review counts with zero
    mutate(reviews = replace_na(reviews, 0))
  
  # Check the uniqueness of establishment IDs
  stopifnot(!anyDuplicated(poi_clean$ID))
  
  
  # Step 2. Classify POIs into four service sectors ----------------------------
  
  poi_classified <- poi_clean %>%
    mutate(
      code = case_when(
        
        # Catering
        category == "美食" ~ 1L,
        
        # Shopping
        category == "购物" ~ 2L,
        
        # Entertainment and Recreation
        category %in% c(
          "K歌", "电影演出赛事", "休闲娱乐",
          "运动健身", "丽人"
        ) ~ 3L,
        
        # Accommodation
        category %in% c(
          "酒店", "榛果民宿", "民宿公寓"
        ) ~ 5L,
        
        TRUE ~ NA_integer_
      )
    ) %>%
    
    # Retain the four service sectors examined in this study
    filter(code %in% c(1, 2, 3, 5))
  
  
  # Step 3. Convert POIs into spatial features ---------------------------------
  
  poi_sf <- poi_classified %>%
    st_as_sf(
      coords = c("lng", "lat"),
      crs = 4326
    ) %>%
    
    # Transform from WGS 84 to CGCS2000
    st_transform(crs = 4490) %>%
    
    # Match the coordinate reference system of the study grid
    st_transform(crs = st_crs(study_grid))
  
  
  # Step 4. Spatial filtering --------------------------------------------------
  
  # Retain POIs intersecting the clipped study grid
  poi_filtered <- poi_sf %>%
    st_filter(
      study_grid,
      .predicate = st_intersects
    )
  
  return(poi_filtered)
}


# Example: Preprocess POI data for 2019

poi_2019_clean <- preprocess_poi(
  poi_data = poi_2019,
  study_grid = sh_grid
)