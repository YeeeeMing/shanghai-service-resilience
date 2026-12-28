library(dplyr)
library(tidyr)
library(sf)

# Calculate vitality based on annual review flows.
#
# Each POI must have a unique identifier (ID) that remains
# consistent across observation years.
#
# POI category codes used in this study:
# 1: Catering
# 2: Shopping
# 3: Entertainment and Recreation
# 5: Accommodation

calculate_vitality <- function(poi_reviews,
                               poi_geometry,
                               grid,
                               years = 2019:2023,
                               baseline_year = 2021,
                               comparison_years = c(2022, 2023),
                               tau = 1) {
  
  # Check input data and analysis years
  stopifnot(
    !anyNA(poi_reviews$ID),
    !anyDuplicated(poi_reviews$ID),
    all(diff(years) == 1),
    all(c(baseline_year, comparison_years) %in% years[-1]),
    tau > 0
  )
  
  # Generate column names
  review_cols <- paste0("reviews_", years)
  code_cols <- paste0("code_", years)
  
  
  # Step 1. Prepare POI review data --------------------------------------------
  
  poi_clean <- poi_reviews %>%
    ungroup() %>%
    
    # Assign the most recent available category code
    mutate(across(all_of(code_cols), as.character)) %>%
    mutate(
      code = coalesce(!!!rlang::syms(rev(code_cols)))
    ) %>%
    select(ID, code, all_of(review_cols))
  
  
  # Step 2. Calculate annual review flows --------------------------------------
  
  poi_flows <- poi_clean %>%
    pivot_longer(
      cols = all_of(review_cols),
      names_to = "year",
      values_to = "reviews",
      names_prefix = "reviews_"
    ) %>%
    mutate(
      year = as.integer(year),
      reviews = as.numeric(reviews)
    ) %>%
    group_by(ID) %>%
    arrange(year, .by_group = TRUE) %>%
    
    # Carry the last observed cumulative review count forward
    fill(reviews, .direction = "down") %>%
    
    # Replace remaining missing values with zero
    mutate(reviews = replace_na(reviews, 0)) %>%
    
    # Enforce monotonicity of cumulative review counts
    mutate(
      reviews_monotone = cummax(reviews),
      
      # Calculate annual review flows
      rev_flow = pmax(
        reviews_monotone - lag(reviews_monotone), 0
      )
    ) %>%
    ungroup() %>%
    
    # Exclude the first observation year because its annual
    # review flow cannot be calculated
    filter(year > min(years))
  
  
  # Step 3. Assign POIs to grids -----------------------------------------------
  
  # Retain the earliest available geometry for each POI.
  # Input geometries must be ordered chronologically.
  poi_locations <- poi_geometry %>%
    distinct(ID, .keep_all = TRUE) %>%
    select(ID)
  
  # Establish the spatial relationship between POIs and grids
  grid_lookup <- st_join(
    poi_locations,
    grid %>% select(FID),
    join = st_within,
    left = FALSE
  ) %>%
    st_drop_geometry() %>%
    select(ID, FID)
  
  # Check that each matched POI is assigned to one grid
  stopifnot(!anyDuplicated(grid_lookup$ID))
  
  poi_grid <- poi_flows %>%
    inner_join(grid_lookup, by = "ID")
  
  
  # Step 4. Aggregate review flows and calculate vitality ----------------------
  
  aggregate_vitality <- function(data, group_vars) {
    
    # Aggregate annual review flows
    summary_data <- data %>%
      group_by(across(all_of(c(group_vars, "year")))) %>%
      summarise(
        rev_flow = sum(rev_flow, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      pivot_wider(
        names_from = year,
        values_from = rev_flow,
        names_prefix = "rev_flow_"
      )
    
    baseline_col <- paste0("rev_flow_", baseline_year)
    
    # Calculate relative changes in annual review flows
    # compared with the baseline year
    for (year in comparison_years) {
      
      comparison_col <- paste0("rev_flow_", year)
      vitality_col <- paste0("vitality_", year)
      
      summary_data[[vitality_col]] <-
        (summary_data[[comparison_col]] -
           summary_data[[baseline_col]]) /
        (summary_data[[baseline_col]] + tau)
    }
    
    return(summary_data)
  }
  
  
  # Step 5. Calculate sector-level and grid-level vitality ---------------------
  
  # Sector-level vitality within each grid
  sector_vitality <- aggregate_vitality(
    poi_grid,
    group_vars = c("FID", "code")
  )
  
  # Overall vitality within each grid
  grid_vitality <- aggregate_vitality(
    poi_grid,
    group_vars = "FID"
  )
  
  return(list(
    sector_vitality = sector_vitality,
    grid_vitality = grid_vitality
  ))
}


# Example: Calculate vitality in 2022 and 2023
# using 2021 as the baseline year

vitality_results <- calculate_vitality(
  poi_reviews = poi_reviews,
  poi_geometry = poi_geometry,
  grid = sh_grid,
  years = 2019:2023,
  baseline_year = 2021,
  comparison_years = c(2022, 2023),
  tau = 1
)

# Extract results
sector_vitality <- vitality_results$sector_vitality
grid_vitality <- vitality_results$grid_vitality