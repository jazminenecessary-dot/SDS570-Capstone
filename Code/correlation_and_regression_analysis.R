# Look at the first 15 lines of selected BJS files

library(tidyverse)
library(readr)
library(stringr)

files_to_inspect <- c(
  "data/recidivism/rpr24s0810yfup0818at01.csv",
  "data/recidivism/rpr24s0810yfup0818at02.csv",
  "data/recidivism/rpr24s0810yfup0818at03.csv",
  "data/recidivism/rpr24s0810yfup0818at04.csv",
  "data/recidivism/rpr24s0810yfup0818t02.csv",
  "data/recidivism/rpr24s0810yfup0818t03.csv"
)

for (file in files_to_inspect) {
  cat("\n\n====================\n")
  cat(basename(file), "\n")
  cat("====================\n")
  
  print(readLines(file, n = 15))
}

bjs_table_17 <- read_csv(
  "data/recidivism/bjs_table_17.csv",
  col_names = FALSE,
  show_col_types = FALSE
)

# Inspect the titles and first rows of the original BJS tables
bjs_table_files <- list.files(
  "data/recidivism",
  pattern = "rpr24s0810yfup0818t[0-9]+\\.csv$",
  full.names = TRUE
)

cat("Number of original tables found:", length(bjs_table_files), "\n")

for (file in bjs_table_files) {
  
  cat("\n\n====================================\n")
  cat(basename(file), "\n")
  cat("====================================\n")
  
  file_contents <- readLines(file, n = 15, warn = FALSE)
  
  print(file_contents[c(3, 10:15)])
}

# Keep the actual Table 17 data and the ten annual arrest estimates
bjs_table_17_temp <- bjs_table_17 %>%
  slice(10:28) %>%
  select(1:3, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22)

# Give the columns readable names
names(bjs_table_17_temp) <- c(
  "Category",
  "Subgroup_1",
  "Subgroup_2",
  paste0("Year_", 1:10)
)

# Clean and reshape the data
# Identify the ten annual arrest-rate columns
rate_columns <- c(
  "X4", "X6", "X8", "X10", "X12",
  "X14", "X16", "X18", "X20", "X22"
)

# Extract and clean the original data
bjs_table_17_clean <- bjs_table_17 %>%
  mutate(
    Original_Row = row_number(),
    
    Subgroup = coalesce(
      na_if(str_trim(X2), ""),
      na_if(str_trim(X3), "")
    ),
    
    Category = case_when(
      Original_Row == 12 ~ "Overall",
      Original_Row %in% 14:15 ~ "Sex",
      Original_Row %in% 17:22 ~ "Race/ethnicity",
      Original_Row %in% 24:29 ~ "Age at release",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    !is.na(Category),
    !is.na(Subgroup)
  ) %>%
  select(
    Category,
    Subgroup,
    all_of(rate_columns)
  ) %>%
  mutate(
    across(
      all_of(rate_columns),
      ~ readr::parse_number(as.character(.x))
    )
  ) %>%
  rename_with(
    ~ paste0("Year_", 1:10),
    all_of(rate_columns)
  ) %>%
  pivot_longer(
    cols = starts_with("Year_"),
    names_to = "Year",
    values_to = "Annual_Arrest_Rate"
  ) %>%
  mutate(
    Year = as.integer(str_remove(Year, "Year_"))
  ) %>%
  arrange(Category, Subgroup, Year)


# View the cleaned results
print(bjs_table_17_clean, n = 30)

# Correcting categories to be properly identified 
bjs_table_17_clean <- bjs_table_17_temp %>%
  mutate(
    Original_Row = row_number(),
    Subgroup = coalesce(Subgroup_1, Subgroup_2),
    
    Category = case_when(
      Original_Row == 2 ~ "Overall",
      Original_Row %in% 4:5 ~ "Sex",
      Original_Row %in% 7:12 ~ "Race/ethnicity",
      Original_Row %in% 14:19 ~ "Age at release",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Category), !is.na(Subgroup)) %>%
  select(Category, Subgroup, starts_with("Year_")) %>%
  pivot_longer(
    cols = starts_with("Year_"),
    names_to = "Year",
    values_to = "Annual_Arrest_Rate"
  ) %>%
  mutate(
    Year = as.integer(str_remove(Year, "Year_")),
    Annual_Arrest_Rate = readr::parse_number(
      as.character(Annual_Arrest_Rate)
    )
  ) %>%
  arrange(Category, Subgroup, Year)

# Check the categories and subgroups
bjs_table_17_clean %>%
  distinct(Category, Subgroup)

# Check the number of observations
bjs_table_17_clean %>%
  count(Category)

# Find all CJARS annual files
cjars_files <- list.files(
  "data/employment",
  pattern = "^cjars_statistics_\\d{4}\\.csv$",
  full.names = TRUE
)

# Check that the files were found
length(cjars_files)

# Combine all annual files into one dataset
cjars <- purrr::map_dfr(
  cjars_files,
  readr::read_csv,
  show_col_types = FALSE
)

# Confirm that the data loaded
glimpse(cjars)

cjars %>%
  distinct(`Region Type`, FIPS)

cjars %>%
  distinct(Statistic, Population) %>%
  arrange(Statistic, Population)

# Combined original CJARS dataset
cjars_all <- cjars

# CJARS analysis dataset 
cjars_analysis <- cjars %>%
  filter(
    Sex == "All sexes",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups",
    `Outcome Period` == "One year"
  ) %>%
  filter(
    Statistic %in% c(
      "Annual employment rate",
      "Earnings above poverty rate",
      "New felony charge rate"
    )
  ) %>%
  mutate(
    Statistic = recode(
      Statistic,
      "Annual employment rate" = "Employment_Rate",
      "Earnings above poverty rate" = "Earnings_Above_Poverty",
      "New felony charge rate" = "New_Felony_Charge_Rate"
    )
  ) %>%
  select(
    Population,
    Year = `Cohort Year`,
    Statistic,
    Value
  ) %>%
  pivot_wider(
    names_from = Statistic,
    values_from = Value
  ) %>%
  arrange(Population, Year)

# Correlations for each population
cjars_correlations <- cjars_analysis %>%
  group_by(Population) %>%
  summarise(
    Employment_Charge_Correlation = cor(
      Employment_Rate,
      New_Felony_Charge_Rate,
      use = "complete.obs"
    ),
    Earnings_Charge_Correlation = cor(
      Earnings_Above_Poverty,
      New_Felony_Charge_Rate,
      use = "complete.obs"
    ),
    Observations = sum(
      complete.cases(
        Employment_Rate,
        Earnings_Above_Poverty,
        New_Felony_Charge_Rate
      )
    ),
    .groups = "drop"
  )

print(cjars_correlations)

# time adjusted correlations 
cjars_time_adjusted <- cjars_analysis %>%
  group_by(Population) %>%
  group_modify(~ {
    d <- .x %>%
      filter(
        complete.cases(
          Year,
          Employment_Rate,
          Earnings_Above_Poverty,
          New_Felony_Charge_Rate
        )
      )
    
    tibble(
      Observations = nrow(d),
      
      Employment_Charge_Correlation = cor(
        resid(lm(Employment_Rate ~ Year, data = d)),
        resid(lm(New_Felony_Charge_Rate ~ Year, data = d))
      ),
      
      Earnings_Charge_Correlation = cor(
        resid(lm(Earnings_Above_Poverty ~ Year, data = d)),
        resid(lm(New_Felony_Charge_Rate ~ Year, data = d))
      )
    )
  }) %>%
  ungroup()

print(cjars_time_adjusted)

# regression results 
cjars_regression_results <- cjars_analysis %>%
  group_by(Population) %>%
  group_modify(~ {
    
    d <- .x %>%
      filter(
        complete.cases(
          Employment_Rate,
          Earnings_Above_Poverty,
          New_Felony_Charge_Rate
        )
      )
    
    employment_model <- lm(
      New_Felony_Charge_Rate ~ Employment_Rate + Year,
      data = d
    )
    
    earnings_model <- lm(
      New_Felony_Charge_Rate ~ Earnings_Above_Poverty + Year,
      data = d
    )
    
    tibble(
      Employment_Coefficient =
        coef(employment_model)["Employment_Rate"],
      
      Employment_P_Value =
        summary(employment_model)$coefficients[
          "Employment_Rate", "Pr(>|t|)"
        ],
      
      Employment_R_Squared =
        summary(employment_model)$r.squared,
      
      Earnings_Coefficient =
        coef(earnings_model)["Earnings_Above_Poverty"],
      
      Earnings_P_Value =
        summary(earnings_model)$coefficients[
          "Earnings_Above_Poverty", "Pr(>|t|)"
        ],
      
      Earnings_R_Squared =
        summary(earnings_model)$r.squared
    )
  }) %>%
  ungroup()

print(cjars_regression_results)

# Full regression summaries for each population

for (population in unique(cjars_analysis$Population)) {
  
  cat("\n====================================\n")
  cat("POPULATION:", population, "\n")
  cat("====================================\n")
  
  d <- cjars_analysis %>%
    filter(
      Population == population,
      complete.cases(
        Employment_Rate,
        Earnings_Above_Poverty,
        New_Felony_Charge_Rate
      )
    )
  
  employment_model <- lm(
    New_Felony_Charge_Rate ~ Employment_Rate + Year,
    data = d
  )
  
  earnings_model <- lm(
    New_Felony_Charge_Rate ~ Earnings_Above_Poverty + Year,
    data = d
  )
  
  cat("\nEMPLOYMENT MODEL\n")
  print(summary(employment_model))
  
  cat("\nEARNINGS ABOVE POVERTY MODEL\n")
  print(summary(earnings_model))
}


# Examine geographic coverage
cjars_all %>%
  count(`Region Type`, FIPS, sort = TRUE) %>%
  print(n = 30)

# Examine new felony charge rates
felony_charge_data <- cjars_all %>%
  filter(
    Statistic == "New felony charge rate",
    Sex == "All sexes",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

# Show available populations
felony_charge_data %>%
  count(Population, `Region Type`, `Outcome Period`)

# Show actual observations
felony_charge_data %>%
  select(
    Population,
    `Cohort Year`,
    `Region Type`,
    FIPS,
    Value,
    Unit
  ) %>%
  print(n = 50)

# social service spedninga and poverty correlation and regression section 

# average spending dataset 
city_spending_average <- spending_100 %>%
  group_by(GEOID, city, state_fips) %>%
  summarise(
    avg_housing = mean(housing_2018, na.rm = TRUE),
    avg_health = mean(health_2018, na.rm = TRUE),
    avg_welfare = mean(welfare_2018, na.rm = TRUE),
    avg_total = mean(
      housing_2018 + health_2018 + welfare_2018,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# Compare the poverty rate in the eligibility file with the rate calculated from the ACS poverty counts

acs_matched_check <- acs_matched %>%
  mutate(
    poverty_rate_calculated =
      (below_povertyE / poverty_universeE) * 100
  )

poverty_comparison <- eligible_cities_acs %>%
  select(GEOID, NAME10, poverty_years, population_2008, poverty_rate) %>%
  left_join(
    acs_matched_check %>%
      select(GEOID, poverty_rate_calculated, populationE),
    by = "GEOID"
  ) %>%
  mutate(
    rate_difference = poverty_rate - poverty_rate_calculated
  )

poverty_comparison %>%
  select(
    GEOID, NAME10, poverty_years,
    poverty_rate, poverty_rate_calculated, rate_difference
  ) %>%
  slice_head(n = 10)

# Attach city-level poverty and population estimates
city_analysis <- city_spending_average %>%
  left_join(
    eligible_cities_acs %>%
      select(GEOID, poverty_rate, population_2008, poverty_years),
    by = "GEOID"
  ) %>%
  mutate(
    housing_per_capita = avg_housing / population_2008,
    health_per_capita = avg_health / population_2008,
    welfare_per_capita = avg_welfare / population_2008,
    total_per_capita = avg_total / population_2008
  )

# Create the two samples
analysis_46 <- city_analysis %>%
  filter(GEOID %in% strict_46$GEOID)

analysis_100 <- city_analysis %>%
  filter(GEOID %in% sample_100$GEOID)

# Check the number of cities and observations in the strict sample
analysis_46 %>%
  summarise(
    number_of_cities = n_distinct(GEOID),
    number_of_observations = n()
  )

# Check the number of cities and observations in the expanded sample
analysis_100 %>%
  summarise(
    number_of_cities = n_distinct(GEOID),
    number_of_observations = n()
  )

# Define a function to calculate descriptive statistics for each variable
get_descriptive_stats <- function(data, sample_name) {
  
  # Select the poverty and per-capita spending variables
  data %>%
    summarise(
      # Calculate the average city poverty rate
      Mean_Poverty = mean(poverty_rate, na.rm = TRUE),
      
      # Calculate the standard deviation of poverty rates
      SD_Poverty = sd(poverty_rate, na.rm = TRUE),
      
      # Calculate the minimum poverty rate
      Min_Poverty = min(poverty_rate, na.rm = TRUE),
      
      # Calculate the maximum poverty rate
      Max_Poverty = max(poverty_rate, na.rm = TRUE),
      
      # Calculate the average housing spending per resident
      Mean_Housing = mean(housing_per_capita, na.rm = TRUE),
      
      # Calculate the standard deviation of housing spending
      SD_Housing = sd(housing_per_capita, na.rm = TRUE),
      
      # Calculate the average health spending per resident
      Mean_Health = mean(health_per_capita, na.rm = TRUE),
      
      # Calculate the standard deviation of health spending
      SD_Health = sd(health_per_capita, na.rm = TRUE),
      
      # Calculate the average welfare spending per resident
      Mean_Welfare = mean(welfare_per_capita, na.rm = TRUE),
      
      # Calculate the standard deviation of welfare spending
      SD_Welfare = sd(welfare_per_capita, na.rm = TRUE),
      
      # Calculate the average total social-service spending per resident
      Mean_Total = mean(total_per_capita, na.rm = TRUE),
      
      # Calculate the standard deviation of total spending
      SD_Total = sd(total_per_capita, na.rm = TRUE)
    ) %>%
    
    # Add a column identifying which sample the statistics represent
    mutate(Sample = sample_name, .before = 1)
}

# Calculate descriptive statistics for the 46-city strict sample
descriptive_46 <- get_descriptive_stats(
  analysis_46,
  "46-City Strict Sample"
)

# Calculate descriptive statistics for the 100-city expanded sample
descriptive_100 <- get_descriptive_stats(
  analysis_100,
  "100-City Expanded Sample"
)

# Combine both sets of descriptive statistics into one table
descriptive_comparison <- bind_rows(
  descriptive_46,
  descriptive_100
)

# Display the descriptive statistics for both samples
print(descriptive_comparison)

# correlation analysis 
# Identify the four social-service spending variables we want to compare
spending_variables <- c(
  "housing_per_capita",
  "health_per_capita",
  "welfare_per_capita",
  "total_per_capita"
)

# Create a function to calculate the correlation between poverty and spending
get_poverty_correlations <- function(data, spending_variable) {
  
  # Keep only cities with complete poverty and spending information
  complete_data <- data %>%
    select(poverty_rate, all_of(spending_variable)) %>%
    drop_na()
  
  # Calculate the Pearson correlation test
  correlation_test <- cor.test(
    complete_data$poverty_rate,
    complete_data[[spending_variable]],
    method = "pearson"
  )
  
  # Return the correlation, p-value, and number of cities analyzed
  tibble(
    Spending_Category = spending_variable,
    Correlation = unname(correlation_test$estimate),
    P_Value = correlation_test$p.value,
    Number_of_Cities = nrow(complete_data)
  )
}

# Apply the correlation function to all four spending categories
poverty_correlations <- bind_rows(
  lapply(
    spending_variables,
    function(variable) get_poverty_correlations(
      analysis_100,
      variable
    )
  )
)

# Make the results easier to read
poverty_correlations <- poverty_correlations %>%
  mutate(
    # Round correlation coefficients to three decimal places
    Correlation = round(Correlation, 3),
    
    # Round p-values to four decimal places
    P_Value = round(P_Value, 4)
  )

# Display the completed correlation results
print(poverty_correlations, width = Inf)

# regression analysis 

# Identify the four spending outcomes for the regression analysis
spending_variables <- c(
  "housing_per_capita",
  "health_per_capita",
  "welfare_per_capita",
  "total_per_capita"
)

# Create a function to run a separate regression for each spending category
run_poverty_regression <- function(data, spending_variable) {
  
  # Keep only observations with complete poverty and spending information
  complete_data <- data %>%
    select(poverty_rate, all_of(spending_variable)) %>%
    drop_na()
  
  # Build a regression formula with spending as the outcome and poverty as the predictor
  regression_formula <- reformulate(
    "poverty_rate",
    response = spending_variable
  )
  
  # Run the linear regression model
  regression_model <- lm(
    regression_formula,
    data = complete_data
  )
  
  # Extract the regression results
  model_summary <- summary(regression_model)
  
  # Extract the coefficient information for poverty
  poverty_coefficient <- model_summary$coefficients[
    "poverty_rate", 
    "Estimate"
  ]
  
  # Extract the p-value for the poverty coefficient
  poverty_p_value <- model_summary$coefficients[
    "poverty_rate",
    "Pr(>|t|)"
  ]
  
  # Return the important results in a table
  tibble(
    Spending_Category = spending_variable,
    
    # Estimate the spending change for a one-percentage-point increase in poverty
    Poverty_Coefficient = poverty_coefficient,
    
    # Report the statistical significance of the poverty coefficient
    P_Value = poverty_p_value,
    
    # Report the proportion of spending variation explained by poverty
    R_Squared = model_summary$r.squared,
    
    # Report the adjusted R-squared
    Adjusted_R_Squared = model_summary$adj.r.squared,
    
    # Report the number of cities included in the model
    Number_of_Cities = nrow(complete_data)
  )
}

# Run the four regression models using the 100-city sample
poverty_regressions <- bind_rows(
  lapply(
    spending_variables,
    function(variable) {
      run_poverty_regression(analysis_100, variable)
    }
  )
)

# Round the results to make the table easier to read
poverty_regressions <- poverty_regressions %>%
  mutate(
    Poverty_Coefficient = round(Poverty_Coefficient, 3),
    P_Value = round(P_Value, 4),
    R_Squared = round(R_Squared, 3),
    Adjusted_R_Squared = round(Adjusted_R_Squared, 3)
  )

# Display the regression results
print(poverty_regressions, width = Inf)



# -----------------------------------------
# STEP 1: Prepare national poverty data
# -----------------------------------------

national_poverty <- map_dfr(2008:2018, function(year) {
  
  file <- paste0(
    "data/poverty/state_poverty_",
    year,
    ".csv"
  )
  
  read_csv(file, show_col_types = FALSE)
  
}) %>%
  filter(Location == "United States") %>%
  mutate(
    Poverty_Rate = parse_number(`Estimate (%)`)
  ) %>%
  select(
    Year,
    Poverty_Rate
  )

# -----------------------------------------
# STEP 2: Prepare CJARS recidivism data
# -----------------------------------------

national_recidivism <- cjars_all %>%
  filter(
    Statistic == "New felony charge rate",
    Sex == "All sexes",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups",
    `Outcome Period` == "One year",
    FIPS == "00000"
  ) %>%
  transmute(
    Population,
    Year = `Cohort Year`,
    New_Felony_Charge_Rate = Value
  )

# -----------------------------------------
# STEP 3: Merge by year
# -----------------------------------------

poverty_recidivism_data <- national_recidivism %>%
  inner_join(
    national_poverty,
    by = "Year"
  ) %>%
  arrange(Population, Year)

# -----------------------------------------
# STEP 4: Inspect the merged dataset
# -----------------------------------------

base::print(poverty_recidivism_data)

# Check observations by population
poverty_recidivism_data %>%
  count(Population) %>%
  base::print()

# Check missing values
poverty_recidivism_data %>%
  summarise(
    Observations = n(),
    Missing_Poverty = sum(is.na(Poverty_Rate)),
    Missing_Recidivism =
      sum(is.na(New_Felony_Charge_Rate))
  ) %>%
  base::print()

# Correlation between poverty and recidivism
correlation_results <- poverty_recidivism_data %>%
  group_by(Population) %>%
  summarise(
    Observations = n(),
    Correlation = cor(
      Poverty_Rate,
      New_Felony_Charge_Rate,
      use = "complete.obs"
    ),
    .groups = "drop"
  )

print(correlation_results)

regression_results <- poverty_recidivism_data %>%
  group_by(Population) %>%
  group_modify(~ {
    model <- lm(
      New_Felony_Charge_Rate ~ Poverty_Rate + Year,
      data = .x
    )
    
    broom::tidy(model)
  })

print(regression_results)




