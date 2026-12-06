# poverty descriptive statistics 
poverty_descriptive <- national_poverty %>%
  summarise(
    Observations = n(),
    Mean = mean(Poverty_Rate, na.rm = TRUE),
    Median = median(Poverty_Rate, na.rm = TRUE),
    Standard_Deviation = sd(Poverty_Rate, na.rm = TRUE),
    Minimum = min(Poverty_Rate, na.rm = TRUE),
    Maximum = max(Poverty_Rate, na.rm = TRUE)
  )

print(poverty_descriptive)

# recidivism statistics 
recidivism_descriptive <- poverty_recidivism_data %>%
  group_by(Population) %>%
  summarise(
    Observations = n(),
    Mean = mean(New_Felony_Charge_Rate, na.rm = TRUE),
    Median = median(New_Felony_Charge_Rate, na.rm = TRUE),
    Standard_Deviation = sd(New_Felony_Charge_Rate, na.rm = TRUE),
    Minimum = min(New_Felony_Charge_Rate, na.rm = TRUE),
    Maximum = max(New_Felony_Charge_Rate, na.rm = TRUE),
    .groups = "drop"
  )

print(recidivism_descriptive)

# year-by-year poverty and recidivism 
poverty_recidivism_yearly <- poverty_recidivism_data %>%
  group_by(Year, Population) %>%
  summarise(
    Poverty_Rate = first(Poverty_Rate),
    New_Felony_Charge_Rate = first(New_Felony_Charge_Rate),
    .groups = "drop"
  )

print(poverty_recidivism_yearly)

# social services - overall spending 
social_services_descriptive <- social_poverty_data %>%
  summarise(
    Total_Observations = n(),
    
    Poverty_N = sum(!is.na(Poverty_Rate)),
    Mean_Poverty = mean(Poverty_Rate, na.rm = TRUE),
    SD_Poverty = sd(Poverty_Rate, na.rm = TRUE),
    
    City_Housing_N = sum(!is.na(City_Housing_Per_Capita)),
    Mean_City_Housing = mean(City_Housing_Per_Capita, na.rm = TRUE),
    SD_City_Housing = sd(City_Housing_Per_Capita, na.rm = TRUE),
    
    Housing_Authority_N = sum(!is.na(Housing_Authority_Per_Capita)),
    Mean_Housing_Authority = mean(Housing_Authority_Per_Capita, na.rm = TRUE),
    SD_Housing_Authority = sd(Housing_Authority_Per_Capita, na.rm = TRUE),
    
    County_Welfare_N = sum(!is.na(County_Welfare_Per_Capita)),
    Mean_County_Welfare = mean(County_Welfare_Per_Capita, na.rm = TRUE),
    SD_County_Welfare = sd(County_Welfare_Per_Capita, na.rm = TRUE)
  )

print(social_services_descriptive, width = Inf)

# spending by city 
spending_by_city <- social_poverty_data %>%
  group_by(City) %>%
  summarise(
    Years = n(),
    Mean_Poverty = mean(Poverty_Rate, na.rm = TRUE),
    Mean_City_Housing = mean(City_Housing_Per_Capita, na.rm = TRUE),
    Mean_Housing_Authority = mean(Housing_Authority_Per_Capita, na.rm = TRUE),
    Mean_County_Welfare = mean(County_Welfare_Per_Capita, na.rm = TRUE),
    .groups = "drop"
  )

print(spending_by_city)

# spending by year 
spending_by_year <- social_poverty_data %>%
  group_by(Year) %>%
  summarise(
    Cities = n(),
    Mean_Poverty = mean(Poverty_Rate, na.rm = TRUE),
    Mean_City_Housing = mean(City_Housing_Per_Capita, na.rm = TRUE),
    Mean_Housing_Authority = mean(Housing_Authority_Per_Capita, na.rm = TRUE),
    Mean_County_Welfare = mean(County_Welfare_Per_Capita, na.rm = TRUE),
    .groups = "drop"
  )

print(spending_by_year)

# BJS clean 
bjs_clean <- read_csv(
  "data/recidivism/bjs_figure_2.csv",
  skip = 11,
  n_max = 10,
  col_names = c(
    "Follow_Up_Year",
    "Arrest",
    "Arrest_Unit",
    "Conviction",
    "Conviction_Unit",
    "Return_to_Prison",
    "Return_Unit"
  ),
  show_col_types = FALSE
) %>%
  mutate(
    Follow_Up_Year = row_number()
  )

print(bjs_clean)

# BJS long-term recidivism 
bjs_recidivism <- read_csv(
  "data/recidivism/bjs_figure_2.csv",
  show_col_types = FALSE
)

names(bjs_recidivism)
head(bjs_recidivism)

bjs_descriptive <- bjs_clean %>%
  summarise(
    Observations = n(),
    
    Mean_Arrest = mean(Arrest),
    SD_Arrest = sd(Arrest),
    Minimum_Arrest = min(Arrest),
    Maximum_Arrest = max(Arrest),
    
    Mean_Conviction = mean(Conviction),
    SD_Conviction = sd(Conviction),
    Minimum_Conviction = min(Conviction),
    Maximum_Conviction = max(Conviction),
    
    Mean_Return = mean(Return_to_Prison),
    SD_Return = sd(Return_to_Prison),
    Minimum_Return = min(Return_to_Prison),
    Maximum_Return = max(Return_to_Prison)
  )

print(bjs_descriptive, width = Inf)

# data quality and missing observations (recidivism an poverty)
poverty_recidivism_missing <- poverty_recidivism_data %>%
  summarise(
    Observations = n(),
    Missing_Poverty = sum(is.na(Poverty_Rate)),
    Missing_Recidivism = sum(is.na(New_Felony_Charge_Rate))
  )

print(poverty_recidivism_missing)

# data quality (social services)
social_services_missing <- social_poverty_data %>%
  summarise(
    Observations = n(),
    Missing_Poverty = sum(is.na(Poverty_Rate)),
    Missing_City_Housing = sum(is.na(City_Housing_Per_Capita)),
    Missing_Housing_Authority = sum(is.na(Housing_Authority_Per_Capita)),
    Missing_County_Welfare = sum(is.na(County_Welfare_Per_Capita))
  )

print(social_services_missing)

# BJS and poverty comparison

bjs_poverty_comparison <- bjs_clean %>%
  mutate(
    Year = 2007 + Follow_Up_Year
  ) %>%
  left_join(
    national_poverty,
    by = "Year"
  ) %>%
  select(
    Year,
    Follow_Up_Year,
    Poverty_Rate,
    Arrest,
    Conviction,
    Return_to_Prison
  )

print(bjs_poverty_comparison, n = Inf)

bjs_poverty_descriptive <- bjs_poverty_comparison %>%
  summarise(
    Observations = n(),
    
    Mean_Poverty = mean(Poverty_Rate, na.rm = TRUE),
    SD_Poverty = sd(Poverty_Rate, na.rm = TRUE),
    Minimum_Poverty = min(Poverty_Rate, na.rm = TRUE),
    Maximum_Poverty = max(Poverty_Rate, na.rm = TRUE),
    
    Mean_Arrest = mean(Arrest, na.rm = TRUE),
    SD_Arrest = sd(Arrest, na.rm = TRUE),
    
    Mean_Conviction = mean(Conviction, na.rm = TRUE),
    SD_Conviction = sd(Conviction, na.rm = TRUE),
    
    Mean_Return = mean(Return_to_Prison, na.rm = TRUE),
    SD_Return = sd(Return_to_Prison, na.rm = TRUE)
  )

print(bjs_poverty_descriptive, width = Inf)