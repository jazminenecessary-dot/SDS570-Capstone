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

# Find saved expenditure datasets
list.files(
  "data",
  pattern = "panel|spending|finance",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# Inspect the four city spending files


spending_files <- list.files(
  "data/social_services",
  pattern = "^city_spending_\\d{4}\\.csv$",
  full.names = TRUE
)

for (file in spending_files) {
  
  cat("\n====================================\n")
  cat("FILE:", basename(file), "\n")
  cat("====================================\n")
  
  spending_data <- read_csv(
    file,
    show_col_types = FALSE
  )
  
  base::print(dim(spending_data))
  base::print(names(spending_data))
  base::print(head(spending_data, 5))
}

# See what files are inside the Census finance ZIP

finance_files <- unzip(
  "data/social_services/census_finances.zip",
  list = TRUE
)

base::print(head(finance_files, 30))

# -----------------------------------------
# STEP 1: Read and standardize spending data
# -----------------------------------------

spending_2015 <- read_csv(
  "data/social_services/city_spending_2015.csv",
  show_col_types = FALSE
) %>%
  mutate(Year = 2015)

spending_2016 <- read_csv(
  "data/social_services/city_spending_2016.csv",
  show_col_types = FALSE
) %>%
  mutate(
    City = str_remove(City, " CITY$"),
    Year = 2016
  )

spending_2017 <- read_csv(
  "data/social_services/city_spending_2017.csv",
  show_col_types = FALSE
) %>%
  mutate(Year = 2017)

spending_2018 <- read_csv(
  "data/social_services/city_spending_2018.csv",
  show_col_types = FALSE
) %>%
  mutate(Year = 2018)

# -----------------------------------------
# STEP 2: Combine the spending files
# -----------------------------------------

spending_all <- bind_rows(
  spending_2015,
  spending_2016,
  spending_2017,
  spending_2018
) %>%
  mutate(
    City = str_to_upper(str_trim(City))
  )

# -----------------------------------------
# STEP 3: Add state information
# -----------------------------------------

city_states <- tibble(
  City = c(
    "LITTLE ROCK",
    "OAKLAND",
    "BALTIMORE",
    "DETROIT",
    "ST LOUIS",
    "MEMPHIS"
  ),
  State = c(
    "Arkansas",
    "California",
    "Maryland",
    "Michigan",
    "Missouri",
    "Tennessee"
  )
)

spending_all <- spending_all %>%
  left_join(city_states, by = "City")

# -----------------------------------------
# STEP 4: Prepare poverty data
# -----------------------------------------

poverty_all <- map_dfr(2008:2018, function(year) {
  
  file <- paste0(
    "data/poverty/state_poverty_",
    year,
    ".csv"
  )
  
  read_csv(file, show_col_types = FALSE)
  
}) %>%
  filter(Location != "United States") %>%
  mutate(
    Poverty_Rate = parse_number(`Estimate (%)`)
  ) %>%
  select(
    State = Location,
    Year,
    Poverty_Rate
  )

# -----------------------------------------
# STEP 5: Match poverty to city spending
# -----------------------------------------

social_poverty_data <- spending_all %>%
  left_join(
    poverty_all,
    by = c("State", "Year")
  )

# -----------------------------------------
# STEP 6: Inspect the merged dataset
# -----------------------------------------

base::print(dim(social_poverty_data))
base::print(names(social_poverty_data))
base::print(social_poverty_data)

# Check missing values
social_poverty_data %>%
  summarise(
    Total_Observations = n(),
    Missing_Poverty = sum(is.na(Poverty_Rate)),
    Missing_Housing = sum(is.na(City_Housing_Per_Capita)),
    Missing_Welfare = sum(is.na(County_Welfare_Per_Capita))
  ) %>%
  base::print()

# Check observations by city and year
social_poverty_data %>%
  count(City, Year) %>%
  base::print(n = 30)

# Descriptive statistics
social_poverty_data %>%
  summarise(
    Mean_Poverty = mean(Poverty_Rate, na.rm = TRUE),
    SD_Poverty = sd(Poverty_Rate, na.rm = TRUE),
    
    Mean_City_Housing = mean(
      City_Housing_Per_Capita,
      na.rm = TRUE
    ),
    
    Mean_Housing_Authority = mean(
      Housing_Authority_Per_Capita,
      na.rm = TRUE
    ),
    
    Mean_County_Welfare = mean(
      County_Welfare_Per_Capita,
      na.rm = TRUE
    )
  ) %>%
  base::print()

# Correlation: poverty and city housing
cor.test(
  social_poverty_data$Poverty_Rate,
  social_poverty_data$City_Housing_Per_Capita,
  method = "pearson"
)

# Correlation: poverty and housing authority spending
cor.test(
  social_poverty_data$Poverty_Rate,
  social_poverty_data$Housing_Authority_Per_Capita,
  method = "pearson"
)

# Correlation: poverty and county welfare spending
cor.test(
  social_poverty_data$Poverty_Rate,
  social_poverty_data$County_Welfare_Per_Capita,
  method = "pearson"
)

# ==========================================
# SOCIAL SERVICES AND POVERTY REGRESSION
# ==========================================

# MODEL 1: City housing spending

model_housing <- lm(
  Poverty_Rate ~ City_Housing_Per_Capita,
  data = social_poverty_data
)

cat("\nMODEL 1: CITY HOUSING SPENDING\n")
summary(model_housing)


# MODEL 2: Housing authority spending

model_authority <- lm(
  Poverty_Rate ~ Housing_Authority_Per_Capita,
  data = social_poverty_data
)

cat("\nMODEL 2: HOUSING AUTHORITY SPENDING\n")
summary(model_authority)


# MODEL 3: County welfare spending

model_welfare <- lm(
  Poverty_Rate ~ County_Welfare_Per_Capita,
  data = social_poverty_data
)

cat("\nMODEL 3: COUNTY WELFARE SPENDING\n")
summary(model_welfare)


# ==========================================
# COMBINED MODEL
# ==========================================

model_combined <- lm(
  Poverty_Rate ~
    City_Housing_Per_Capita +
    Housing_Authority_Per_Capita +
    County_Welfare_Per_Capita,
  data = social_poverty_data
)

cat("\nCOMBINED SOCIAL SERVICES MODEL\n")
summary(model_combined)


# ==========================================
# CHECK OBSERVATION COUNTS
# ==========================================

data.frame(
  Model = c(
    "City Housing",
    "Housing Authority",
    "County Welfare",
    "Combined"
  ),
  Observations = c(
    nobs(model_housing),
    nobs(model_authority),
    nobs(model_welfare),
    nobs(model_combined)
  ),
  R_Squared = c(
    summary(model_housing)$r.squared,
    summary(model_authority)$r.squared,
    summary(model_welfare)$r.squared,
    summary(model_combined)$r.squared
  )
) %>%
  base::print()

# Identify observations used in the combined model

combined_complete_cases <- social_poverty_data %>%
  filter(
    complete.cases(
      Poverty_Rate,
      City_Housing_Per_Capita,
      Housing_Authority_Per_Capita,
      County_Welfare_Per_Capita
    )
  ) %>%
  select(
    City,
    State,
    Year,
    Poverty_Rate,
    City_Housing_Per_Capita,
    Housing_Authority_Per_Capita,
    County_Welfare_Per_Capita
  )

base::print(combined_complete_cases)

# Check missing observations by expenditure category
social_poverty_data %>%
  group_by(Year) %>%
  summarise(
    Total = n(),
    Missing_City_Housing =
      sum(is.na(City_Housing_Per_Capita)),
    Missing_Authority =
      sum(is.na(Housing_Authority_Per_Capita)),
    Missing_Welfare =
      sum(is.na(County_Welfare_Per_Capita)),
    .groups = "drop"
  ) %>%
  base::print()

# Check whether spending variables are correlated
social_poverty_data %>%
  select(
    City_Housing_Per_Capita,
    Housing_Authority_Per_Capita,
    County_Welfare_Per_Capita
  ) %>%
  cor(use = "pairwise.complete.obs") %>%
  base::print()

# City and year adjusted housing model

model_housing_adjusted <- lm(
  Poverty_Rate ~
    City_Housing_Per_Capita +
    factor(City) +
    factor(Year),
  data = social_poverty_data
)

summary(model_housing_adjusted)


# City and year adjusted housing authority model

model_authority_adjusted <- lm(
  Poverty_Rate ~
    Housing_Authority_Per_Capita +
    factor(City) +
    factor(Year),
  data = social_poverty_data
)

summary(model_authority_adjusted)


# City and year adjusted welfare model

model_welfare_adjusted <- lm(
  Poverty_Rate ~
    County_Welfare_Per_Capita +
    factor(City) +
    factor(Year),
  data = social_poverty_data
)

summary(model_welfare_adjusted)


# Compare model sample sizes and R-squared

data.frame(
  Model = c(
    "Housing adjusted",
    "Authority adjusted",
    "Welfare adjusted"
  ),
  Observations = c(
    nobs(model_housing_adjusted),
    nobs(model_authority_adjusted),
    nobs(model_welfare_adjusted)
  ),
  R_Squared = c(
    summary(model_housing_adjusted)$r.squared,
    summary(model_authority_adjusted)$r.squared,
    summary(model_welfare_adjusted)$r.squared
  ),
  Adjusted_R_Squared = c(
    summary(model_housing_adjusted)$adj.r.squared,
    summary(model_authority_adjusted)$adj.r.squared,
    summary(model_welfare_adjusted)$adj.r.squared
  )
) %>%
  base::print()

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




