library(dplyr)
library(tidyr)

# Calculate stability between a baseline year and a comparison year.
#
# Each input dataset contains grid-level POI counts for a given year,
# with one observation per grid.
#
# POI category codes used in this study:
# C1: Catering
# C2: Shopping
# C3: Entertainment and Recreation
# C5: Accommodation

calculate_stability <- function(baseline_counts,
                                comparison_counts,
                                baseline_year,
                                comparison_year,
                                category_codes = c(1, 2, 3, 5)) {
  
  # Generate column names for the two years
  baseline_cols <- paste0("C", category_codes, "_", baseline_year)
  comparison_cols <- paste0("C", category_codes, "_", comparison_year)
  
  baseline_total <- paste0("T_", baseline_year)
  comparison_total <- paste0("T_", comparison_year)
  
  count_cols <- c(baseline_cols, comparison_cols,
                  baseline_total, comparison_total)
  
  # Join POI counts by grid ID and replace missing counts with zero
  poi_counts <- full_join(
    baseline_counts %>%
      select(FID, all_of(c(baseline_cols, baseline_total))),
    comparison_counts %>%
      select(FID, all_of(c(comparison_cols, comparison_total))),
    by = "FID"
  ) %>%
    mutate(across(all_of(count_cols), ~ replace_na(.x, 0)))
  
  # Calculate stability for each grid
  poi_stability <- poi_counts %>%
    rowwise() %>%
    mutate(
      # Construct the POI count matrix:
      # rows represent years and columns represent POI categories
      poi_matrix = list(rbind(
        c_across(all_of(baseline_cols)),
        c_across(all_of(comparison_cols))
      )),
      
      # Calculate the mean total establishment abundance
      mu_T = mean(c(
        .data[[baseline_total]],
        .data[[comparison_total]]
      )),
      
      # Calculate the sum of category-level sample variances
      sum_variance = sum(apply(poi_matrix, 2, var)),
      
      # Calculate the covariance matrix across POI categories
      cov_matrix = list(cov(poi_matrix)),
      
      # Calculate the sum of all off-diagonal covariance terms
      sum_covariance = 2 * sum(cov_matrix[lower.tri(cov_matrix)]),
      
      # Calculate the denominator of the stability metric
      delta_T = sqrt(sum_variance + sum_covariance),
      
      # Calculate stability; assign NA when the denominator is zero
      ST = if_else(delta_T == 0, NA_real_, mu_T / delta_T)
    ) %>%
    ungroup() %>%
    select(-poi_matrix, -cov_matrix)
  
  return(poi_stability)
}


# Example: Calculate stability between 2019 and 2021

poi_stability <- calculate_stability(
  baseline_counts = poi_2019_counts,
  comparison_counts = poi_2021_counts,
  baseline_year = 2019,
  comparison_year = 2021
)