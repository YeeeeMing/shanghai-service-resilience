library(dplyr)
library(tidyr)
library(car)
library(lmtest)
library(sandwich)


# Step 1. Prepare regression data ----------------------------------------------

regression_data <- readRDS(
  "data/processed/regression_data.rds"
)

# Variables included in the regression models
model_vars <- c(
  "stability_log",
  "vitality_asinh",
  "chain_share",
  "sector_diversity",
  "road_density",
  "population_density"
)

model_data <- regression_data %>%
  as.data.frame() %>%
  select(
    FID, stability, vitality, chain_share,
    div, road_density, pop_density
  ) %>%
  
  # Rename explanatory variables
  rename(
    sector_diversity = div,
    population_density = pop_density
  ) %>%
  
  # Replace missing values and transform dependent variables
  mutate(
    sector_diversity = replace_na(sector_diversity, 0),
    chain_share = replace_na(chain_share, 0),
    stability_log = log1p(stability),
    vitality_asinh = asinh(vitality)
  ) %>%
  
  # Retain complete cases for both regression models
  drop_na(all_of(model_vars)) %>%
  
  # Standardize dependent and explanatory variables
  mutate(
    across(
      all_of(model_vars),
      ~ as.numeric(scale(.x)),
      .names = "z_{.col}"
    )
  )


# Step 2. Fit OLS regression models --------------------------------------------

model_stability <- lm(
  z_stability_log ~ z_chain_share +
    z_sector_diversity +
    z_road_density +
    z_population_density,
  data = model_data
)

model_vitality <- lm(
  z_vitality_asinh ~ z_chain_share +
    z_sector_diversity +
    z_road_density +
    z_population_density,
  data = model_data
)

# Model summaries
summary(model_stability)
summary(model_vitality)


# Step 3. Model diagnostics ----------------------------------------------------

# Multicollinearity: Variance Inflation Factor (VIF)
vif(model_stability)
vif(model_vitality)

# Heteroskedasticity: studentized Breusch-Pagan test
bptest(model_stability)
bptest(model_vitality)

# Step 4. Influential observations ---------------------------------------------

# Summarize Cook's distance for each regression model
cook_summary <- function(model) {
  
  cook <- cooks.distance(model)
  n <- nobs(model)
  
  tibble(
    n = n,
    mean_cook = mean(cook),
    median_cook = median(cook),
    max_cook = max(cook),
    threshold = 4 / n,
    n_above_threshold = sum(cook > 4 / n),
    pct_above_threshold = mean(cook > 4 / n) * 100,
    n_above_1 = sum(cook > 1)
  )
}

cook_results <- bind_rows(
  Stability = cook_summary(model_stability),
  Vitality = cook_summary(model_vitality),
  .id = "model"
)

cook_results


# Step 5. HC3 robust coefficient estimates -------------------------------------

# Calculate HC3 robust standard errors and 95% confidence
# intervals for an OLS regression model
robust_results <- function(model) {
  
  robust_vcov <- vcovHC(model, type = "HC3")
  
  coefficient_test <- coeftest(
    model,
    vcov. = robust_vcov
  )
  
  confidence_intervals <- coefci(
    model,
    vcov. = robust_vcov,
    level = 0.95
  )
  
  tibble(
    term = rownames(coefficient_test),
    estimate = coefficient_test[, 1],
    std.error = coefficient_test[, 2],
    statistic = coefficient_test[, 3],
    p.value = coefficient_test[, 4],
    conf.low = confidence_intervals[, 1],
    conf.high = confidence_intervals[, 2]
  )
}

regression_results <- bind_rows(
  Stability = robust_results(model_stability),
  Vitality = robust_results(model_vitality),
  .id = "model"
)

regression_results


# Step 6. Format regression results --------------------------------------------

regression_table <- regression_results %>%
  filter(term != "(Intercept)") %>%
  mutate(
    significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    ),
    result = sprintf(
      "%.3f%s (%.3f, %.3f)",
      estimate,
      significance,
      conf.low,
      conf.high
    )
  ) %>%
  select(term, model, result) %>%
  pivot_wider(
    names_from = model,
    values_from = result
  )

regression_table