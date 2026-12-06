# 100 Cities Sampling for Social Service Data (AI was used to help with this section)

# registering my api key so I can access the census data 
tidycensus::census_api_key(
  "1d362a6fb67e9c5b66132a25401c1aa1a33beafa",
  install = TRUE,
  overwrite = TRUE
)

# Store downloaded Census geographic files
options(tigris_use_cache = TRUE)

# Check that Census API key is available
if (Sys.getenv("CENSUS_API_KEY") == "") {
  stop("Census API key not found. Register your key and restart R.")
}

# Create output folder
dir.create(
  "data/social_spending/raw",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/social_spending/cleaned",
  recursive = TRUE,
  showWarnings = FALSE
)


# ==========================================
# 1. DOWNLOAD 2008 ACS PLACE DATA
# ==========================================

acs_2008_places <- get_acs(
  
  geography = "place",
  
  variables = c(
    population = "B01003_001",
    poverty_universe = "B17001_001",
    below_poverty = "B17001_002"
  ),
  
  year = 2008,
  
  survey = "acs1",
  
  output = "wide",
  
  geometry = FALSE
)


# Cache downloaded geographic files
options(tigris_use_cache = TRUE)

# Create folders for geographic data
dir.create(
  "data/social_spending/raw/geography",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "data/social_spending/cleaned",
  recursive = TRUE,
  showWarnings = FALSE
)

# ==========================================
# 1. DOWNLOAD 2010 CENSUS PLACE BOUNDARIES
# ==========================================

# Get state abbreviations
states_2010 <- tigris::states(
  year = 2010,
  cb = FALSE
)

state_abbreviations <- states_2010$STUSPS

# Download places for each state
places_2010_list <- lapply(
  state_abbreviations,
  function(state_code) {
    
    message("Downloading: ", state_code)
    
    tigris::places(
      state = state_code,
      year = 2010,
      cb = FALSE
    )
  }
)

# Combine all states into one geographic dataset
places_2010 <- do.call(
  rbind,
  places_2010_list
)

# ==========================================
# 2. INSPECT THE GEOGRAPHIC DATA
# ==========================================

# See available geographic fields
names(places_2010)

# Examine the data without geographic shapes
places_attributes <- places_2010 %>%
  st_drop_geometry()

glimpse(places_attributes)

# ==========================================
# 3. SAVE THE ORIGINAL GEOGRAPHIC DATA
# ==========================================

# Save geographic boundaries
st_write(
  places_2010,
  "data/social_spending/raw/geography/places_2010_all.gpkg",
  delete_dsn = TRUE
)

# Save the corresponding city/place information
write_csv(
  places_attributes,
  "data/social_spending/raw/geography/places_2010_attributes.csv"
)

# ==========================================
# 4. CHECK THE PLACE CLASSIFICATIONS
# ==========================================

# Inspect classification and government status
table(
  places_attributes$CLASSFP10,
  places_attributes$FUNCSTAT10,
  useNA = "ifany"
)

places_attributes %>%
  select(
    GEOID10,
    NAME10,
    CLASSFP10,
    FUNCSTAT10
  ) %>%
  head(20)

places_attributes %>%
  summarise(
    total_places = n(),
    unique_geoids = n_distinct(GEOID10),
    missing_geoids = sum(is.na(GEOID10))
  )

# ==========================================
# 5. IDENTIFY INCORPORATED PLACES
# ==========================================

incorporated_places_2010 <- places_2010 %>%
  filter(
    MTFCC10 == "G4110",
    FUNCSTAT10 %in% c("A", "B")
  ) %>%
  select(
    GEOID10,
    NAME10,
    STATEFP10,
    PLACEFP10,
    CLASSFP10,
    FUNCSTAT10,
    ALAND10,
    AWATER10,
    geometry
  )

# ==========================================
# 6. CHECK THE RESULTS
# ==========================================

# Number of incorporated places
nrow(incorporated_places_2010)

# Check classifications
incorporated_places_2010 %>%
  st_drop_geometry() %>%
  count(CLASSFP10, FUNCSTAT10)

# Check for duplicate geographic identifiers
incorporated_places_2010 %>%
  st_drop_geometry() %>%
  count(GEOID10) %>%
  filter(n > 1)

# Inspect the first 20 places
incorporated_places_2010 %>%
  st_drop_geometry() %>%
  select(
    GEOID10,
    NAME10,
    CLASSFP10,
    FUNCSTAT10
  ) %>%
  head(20)

st_write(
  incorporated_places_2010,
  "data/social_spending/cleaned/incorporated_places_2010.gpkg",
  delete_dsn = TRUE
)

write_csv(
  incorporated_places_2010 %>%
    st_drop_geometry(),
  "data/social_spending/cleaned/incorporated_places_2010.csv"
)

incorporated_places_2010 %>%
  st_drop_geometry() %>%
  filter(FUNCSTAT10 == "B") %>%
  select(
    GEOID10,
    NAME10,
    STATEFP10,
    CLASSFP10,
    FUNCSTAT10
  )

# Check GEOID lengths
nchar(acs_2008_places$GEOID) %>%
  table()

nchar(
  incorporated_places_2010$GEOID10
) %>%
  table()

# Find matching geographic identifiers
geo_matches <- acs_2008_places %>%
  inner_join(
    incorporated_places_2010 %>%
      st_drop_geometry(),
    by = c("GEOID" = "GEOID10")
  )

# Count matched cities
nrow(geo_matches)

# Inspect matched cities
geo_matches %>%
  select(
    GEOID,
    NAME,
    NAME10,
    populationE,
    below_povertyE,
    poverty_universeE
  ) %>%
  head(20)

# Identify ACS places that did not match
unmatched_acs <- acs_2008_places %>%
  anti_join(
    incorporated_places_2010 %>%
      st_drop_geometry(),
    by = c("GEOID" = "GEOID10")
  )

# Count unmatched places
nrow(unmatched_acs)

# Display unmatched places
unmatched_acs %>%
  select(
    GEOID,
    NAME,
    populationE
  ) %>%
  arrange(desc(populationE)) %>%
  print(n = 50)

write_csv(
  geo_matches,
  "data/social_spending/cleaned/acs_2008_matched_2010_places.csv"
)

# Save unmatched places
write_csv(
  unmatched_acs,
  "data/social_spending/cleaned/acs_2008_unmatched_places.csv"
)

# Define study years
years <- 2008:2018

# ACS variables
acs_variables <- c(
  population = "B01003_001",
  poverty_universe = "B17001_001",
  below_poverty = "B17001_002"
)

# Download ACS 1-year estimates for each year
acs_annual_list <- map(years, function(year) {
  
  message("Downloading ACS data for ", year)
  
  get_acs(
    geography = "place",
    variables = acs_variables,
    year = year,
    survey = "acs1",
    output = "wide",
    geometry = FALSE
  )
})

# Combine all years into one dataset
acs_annual <- bind_rows(acs_annual_list, .id = "list_year")

# Add actual calendar year
acs_annual <- acs_annual %>%
  mutate(
    year = years[as.numeric(list_year)]
  )

# Check year coverage
table(acs_annual$year)

# Check missing values
colSums(is.na(acs_annual))

# Find records with missing poverty estimates
missing_poverty <- acs_annual %>%
  filter(
    is.na(poverty_universeE) |
      is.na(below_povertyE)
  ) %>%
  select(year, GEOID, NAME, populationE,
         poverty_universeE, below_povertyE)

# View missing records
missing_poverty

# Calculate annual poverty rates
acs_annual <- acs_annual %>%
  mutate(
    poverty_rate = if_else(
      !is.na(poverty_universeE) &
        poverty_universeE > 0 &
        !is.na(below_povertyE),
      (below_povertyE / poverty_universeE) * 100,
      NA_real_
    )
  )

# View poverty rates
acs_annual %>%
  select(year, GEOID, NAME, poverty_rate) %>%
  head(10)

# Count available poverty estimates by year
acs_annual %>%
  group_by(year) %>%
  summarise(
    total_cities = n(),
    available_poverty = sum(!is.na(poverty_rate)),
    missing_poverty = sum(is.na(poverty_rate))
  )

# Load 2010 incorporated-place geography
incorporated_places_2010 <- read_csv(
  "data/social_spending/cleaned/incorporated_places_2010.csv"
)

# Check the data
dim(incorporated_places_2010)

# View the first few rows
head(incorporated_places_2010)

# Match ACS records to 2010 incorporated places
acs_matched <- acs_annual %>%
  inner_join(
    incorporated_places_2010,
    by = c("GEOID" = "GEOID10")
  )

# Check the matched data
dim(acs_matched)

# Count unique cities
n_distinct(acs_matched$GEOID)

# Count observations by year
acs_matched %>%
  group_by(year) %>%
  summarise(
    total_cities = n_distinct(GEOID),
    available_poverty = sum(!is.na(poverty_rate))
  )

# Count the number of years available for each city
city_year_coverage <- acs_matched %>%
  group_by(GEOID, NAME10) %>%
  summarise(
    years_available = n_distinct(year),
    poverty_years = sum(!is.na(poverty_rate)),
    .groups = "drop"
  )

# Count cities by number of available years
table(city_year_coverage$years_available)

# Count cities with all 11 years
sum(city_year_coverage$years_available == 11)

# Get 2008 population for each city
city_population_2008 <- acs_matched %>%
  filter(year == 2008) %>%
  select(
    GEOID,
    NAME10,
    populationE
  ) %>%
  rename(population_2008 = populationE)

# Keep cities with complete poverty data
eligible_cities <- city_year_coverage %>%
  filter(poverty_years == 11) %>%
  inner_join(
    city_population_2008,
    by = c("GEOID", "NAME10")
  )

# Apply population threshold
eligible_cities <- eligible_cities %>%
  filter(population_2008 >= 65000)

# Check results
nrow(eligible_cities)

head(eligible_cities)

eligible_cities <- eligible_cities %>%
  left_join(
    incorporated_places_2010 %>%
      select(GEOID10, FUNCSTAT10, CLASSFP10),
    by = c("GEOID" = "GEOID10")
  )

# Check government classifications
eligible_cities %>%
  count(FUNCSTAT10, CLASSFP10)

# Identify partially consolidated governments
eligible_cities %>%
  filter(FUNCSTAT10 == "B") %>%
  select(GEOID, NAME10, FUNCSTAT10, CLASSFP10)

# Get 2008 poverty rates for eligible cities
poverty_baseline <- acs_matched %>%
  filter(year == 2008) %>%
  select(GEOID, poverty_rate)

# Join baseline poverty rates to eligible cities
eligible_cities <- eligible_cities %>%
  left_join(
    poverty_baseline,
    by = "GEOID"
  )

# Assign cities to five poverty quintiles
eligible_cities <- eligible_cities %>%
  mutate(
    poverty_quintile = ntile(poverty_rate, 5)
  )

# Check number of cities in each quintile
eligible_cities %>%
  count(poverty_quintile)

# View poverty rates by quintile
eligible_cities %>%
  group_by(poverty_quintile) %>%
  summarise(
    cities = n(),
    lowest_poverty = min(poverty_rate),
    highest_poverty = max(poverty_rate),
    average_poverty = mean(poverty_rate),
    .groups = "drop"
  )

# Save eligible cities with poverty quintiles
write_csv(
  eligible_cities,
  "data/social_spending/cleaned/eligible_cities_acs.csv"
)

# Verify the saved dataset
dim(eligible_cities)

# Check quintile distribution
eligible_cities %>%
  count(poverty_quintile)

# Create Census finance raw-data folder
dir.create(
  "data/social_services/raw/census_finances",
  recursive = TRUE,
  showWarnings = FALSE
)

# Historical finance database download
download.file(
  url = "https://www2.census.gov/programs-surveys/gov-finances/datasets/historical/_IndFin_1967-2012.zip",
  destfile = "data/social_services/raw/census_finances/IndFin_1967-2012.zip",
  mode = "wb"
)

# Check whether the file exists
file.exists(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip"
)

# Check file size
file.info(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip"
)$size

file.info(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip"
)$size

unzip(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip",
  list = TRUE
)

# Create a folder for the extracted files
dir.create(
  "data/social_services/raw/census_finances/extracted",
  recursive = TRUE,
  showWarnings = FALSE
)

# Identify the 2008–2012 finance files
archive_contents <- unzip(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip",
  list = TRUE
)

finance_files <- archive_contents$Name[
  grepl("^IndFin(08|09|10|11|12)[abc]\\.Txt$", archive_contents$Name)
]

# Identify supporting documentation and crosswalk files
support_files <- c(
  "UserGuide.xls",
  "GOVS_ID_to_FIPS_Place_Codes_2012.xls",
  "_ReadMe_First_IndFin.txt",
  "IDxWalk.Txt",
  "ALLids.csv"
)

# Extract the selected files
files_to_extract <- c(finance_files, support_files)

unzip(
  "data/social_services/raw/census_finances/IndFin_1967-2012.zip",
  files = files_to_extract,
  exdir = "data/social_services/raw/census_finances/extracted"
)

list.files(
  "data/social_services/raw/census_finances/extracted"
)

readme <- readLines(
  "data/social_services/raw/census_finances/extracted/_ReadMe_First_IndFin.txt"
)

cat(readme, sep = "\n")

finance_folder <- "data/social_services/raw/census_finances/extracted"

# Read the first 10 lines from each 2008 file
file_a <- readLines(file.path(finance_folder, "IndFin08a.Txt"), n = 10)
file_b <- readLines(file.path(finance_folder, "IndFin08b.Txt"), n = 10)
file_c <- readLines(file.path(finance_folder, "IndFin08c.Txt"), n = 10)

cat("===== 2008 A FILE =====\n")
cat(file_a, sep = "\n")

cat("\n===== 2008 B FILE =====\n")
cat(file_b, sep = "\n")

cat("\n===== 2008 C FILE =====\n")
cat(file_c, sep = "\n")

file.exists(
  file.path(finance_folder, "UserGuide.xls")
)

finance_folder <- "data/social_services/raw/census_finances/extracted"

# Read the 2008 government reference file
finance_2008_2012_a <- read_csv(
  file.path(finance_folder, "IndFin08a.Txt"),
  show_col_types = FALSE
)

# See which government type codes are present
finance_2008_2012_a %>%
  count(`Type Code`, sort = TRUE)

# Inspect government names and types
finance_2008_2012_a %>%
  select(
    ID,
    Name,
    `Type Code`,
    `State Code`,
    County,
    Population
  ) %>%
  distinct(`Type Code`, Name) %>%
  arrange(`Type Code`, Name) %>%
  print(n = 30)

excel_sheets(
  file.path(finance_folder, "UserGuide.xls")
)



guide_variable_text <- guide_variables %>%
  mutate(
    row_number = row_number(),
    row_text = pmap_chr(
      across(-row_number),
      function(...) {
        values <- c(...)
        values <- values[!is.na(values)]
        paste(values, collapse = " | ")
      }
    )
  )

guide_variable_text %>%
  filter(
    str_detect(
      row_text,
      regex(
        "municipal|county government|special district|school district|government type|type code|township",
        ignore_case = TRUE
      )
    )
  ) %>%
  select(row_number, row_text) %>%
  print(n = 50, width = Inf)

guide_notes <- read_excel(
  guide_file,
  sheet = "5. User Notes",
  col_names = FALSE
)

print(guide_notes, n = 80, width = Inf)

notes_text <- guide_notes %>%
  mutate(
    row_number = row_number(),
    text = coalesce(...2, ...1)
  )

# Find the beginning and end of Section 21
section21_start <- which(
  str_detect(notes_text$text, "21\\.\\s*Variable Coverage")
)[1]

section22_start <- which(
  str_detect(notes_text$text, "22\\.\\s*Data Notes")
)[1]

# Print the complete section
notes_text %>%
  filter(
    row_number >= section21_start,
    row_number < section22_start,
    !is.na(text)
  ) %>%
  select(row_number, text) %>%
  print(n = 100, width = Inf)

notes_text %>%
  filter(
    row_number >= 1112,
    row_number < 1146,
    !is.na(text)
  ) %>%
  select(row_number, text) %>%
  print(n = 50, width = Inf)

guide_variables %>%
  mutate(
    row_number = row_number(),
    row_text = pmap_chr(
      across(-row_number),
      function(...) {
        values <- c(...)
        values <- values[!is.na(values)]
        paste(values, collapse = " | ")
      }
    )
  ) %>%
  filter(
    str_detect(
      row_text,
      regex("Hous & Com|Welf|Health", ignore_case = TRUE)
    )
  ) %>%
  select(row_number, row_text) %>%
  print(n = 60, width = Inf)

guide_variables %>%
  mutate(
    row_number = row_number(),
    row_text = pmap_chr(
      across(-row_number),
      function(...) {
        values <- c(...)
        values <- values[!is.na(values)]
        paste(values, collapse = " | ")
      }
    )
  ) %>%
  filter(
    str_detect(
      row_text,
      regex("housing|community development", ignore_case = TRUE)
    )
  ) %>%
  select(row_number, row_text) %>%
  print(n = 40, width = Inf)


guide_variable_text %>%
  filter(
    row_number >= 270,
    row_number <= 300
  ) %>%
  pull(row_text) %>%
  cat(sep = "\n")

guide_variable_text %>%
  filter(
    str_detect(row_text, regex("HoCD", ignore_case = TRUE))
  ) %>%
  pull(row_text) %>%
  cat(sep = "\n")

guide_variable_text %>%
  filter(
    str_detect(
      row_text,
      "Health_Dir|Welf_Dir|HoCD_Dir"
    )
  ) %>%
  select(row_number, row_text) %>%
  print(n = 10, width = Inf)

guide_variables %>%
  slice(7:10) %>%
  print(width = Inf)

coverage_check <- guide_variables %>%
  mutate(
    row_number = row_number()
  ) %>%
  filter(
    ...4 %in% c(
      "Health_Dir",
      "HoCD_Dir",
      "Welf_Dir"
    )
  ) %>%
  select(
    row_number,
    variable = ...4,
    general_purpose_2005_onward = ...11
  )

print(coverage_check, width = Inf)

finance_2008_2012_a <- readr::read_csv(
  file.path(finance_folder, "IndFin08a.Txt"),
  show_col_types = FALSE
)

finance_2008_2012_b <- readr::read_csv(
  file.path(finance_folder, "IndFin08b.Txt"),
  show_col_types = FALSE
)

finance_2008_2012_c <- readr::read_csv(
  file.path(finance_folder, "IndFin08c.Txt"),
  show_col_types = FALSE
)

# Inspect dimensions
dim(finance_2008_2012_a)
dim(finance_2008_2012_b)
dim(finance_2008_2012_c)

# Inspect column names
names(finance_2008_2012_a)
names(finance_2008_2012_b)
names(finance_2008_2012_c)

# 1. Check whether IDs are duplicated
finance_2008_2012_a %>%
  count(ID) %>%
  filter(n > 1)

# 2. Check whether IDs match across all three files
identical(finance_2008_2012_a$ID, finance_2008_2012_b$ID)
identical(finance_2008_2012_a$ID, finance_2008_2012_c$ID)

# 3. Count governments by type
finance_2008_2012_a %>%
  count(`Type Code`, sort = TRUE)

# 4. Inspect reporting and data-quality fields
finance_2008_2012_a %>%
  count(`Data_Flag`, `JacketUnit`, `ZeroData`, `Imputed Record`)

# 5. Look at a sample of municipal governments
finance_2008_2012_a %>%
  filter(`Type Code` == "2") %>%
  select(
    ID,
    Name,
    Population,
    Weight,
    YearofData,
    `Data_Flag`,
    `JacketUnit`,
    `ZeroData`,
    `Imputed Record`
  ) %>%
  head(10)


# Count records by government type
finance_2008_2012_a %>%
  count(`Type Code`, sort = TRUE)

finance_2008_2012_a %>%
  filter(`Type Code` == 2) %>%
  select(
    ID,
    Name,
    `Type Code`,
    Population,
    YearofData,
    `Imputed Record`
  ) %>%
  head(15)


# Check whether municipal IDs are unique
finance_2008_2012_a %>%
  filter(`Type Code` == 2) %>%
  summarise(
    total_records = n(),
    unique_ids = n_distinct(ID),
    duplicate_ids = total_records - unique_ids
  )

# Read the ID crosswalk
id_crosswalk <- readr::read_table(
  file.path(finance_folder, "IDxWalk.Txt"),
  show_col_types = FALSE
)

# Inspect dimensions and column names
dim(id_crosswalk)
names(id_crosswalk)

# View first 10 rows
head(id_crosswalk, 10)

# Read the crosswalk as plain text
crosswalk_path <- file.path(
  finance_folder,
  "IDxWalk.Txt"
)

crosswalk_lines <- readLines(
  crosswalk_path,
  n = 25,
  warn = FALSE
)

# Print each line with its line number
cat(
  paste(
    seq_along(crosswalk_lines),
    crosswalk_lines,
    sep = ": "
  ),
  sep = "\n"
)

id_crosswalk <- readr::read_csv(
  file.path(finance_folder, "IDxWalk.Txt"),
  show_col_types = FALSE,
  name_repair = "minimal"
)

# Inspect dimensions
dim(id_crosswalk)

# Inspect column names
names(id_crosswalk)

# Inspect first 10 records
print(head(id_crosswalk, 10), width = Inf)

# Identify the workbook's sheets
place_crosswalk_path <- file.path(
  finance_folder,
  "GOVS_ID_to_FIPS_Place_Codes_2012.xls"
)

readxl::excel_sheets(place_crosswalk_path)

# Read the first sheet for an initial inspection
place_crosswalk_raw <- readxl::read_excel(
  place_crosswalk_path,
  sheet = 1,
  col_names = FALSE
)

# Inspect dimensions and first 15 rows
dim(place_crosswalk_raw)

print(
  place_crosswalk_raw[1:15, ],
  width = Inf
)

# Inspect the first 25 rows, including all 10 columns
print(
  place_crosswalk_raw[1:25, ],
  n = 25,
  width = Inf
)

# Inspect the structure and data types
str(place_crosswalk_raw)

place_crosswalk <- place_crosswalk_raw %>%
  slice(16:n()) %>%
  transmute(
    govs_id_14 = ...1,
    state_fips = ...2,
    govs_type = ...3,
    govs_county = ...4,
    government_name = ...5,
    county_name = ...6,
    fips_state = ...7,
    fips_county = ...8,
    fips_place = ...9
  ) %>%
  filter(!is.na(govs_id_14)) %>%
  mutate(
    govs_id_9 = substr(govs_id_14, 1, 9),
    place_geoid = paste0(fips_state, fips_place)
  )

dim(place_crosswalk)

place_crosswalk %>%
  select(
    govs_id_9,
    government_name,
    govs_type,
    fips_state,
    fips_place,
    place_geoid
  ) %>%
  print(n = 15, width = Inf)

# Check the finance ID format
class(finance_2008_2012_a$ID)

head(finance_2008_2012_a$ID, 10)

# Compare municipal IDs
finance_2008_2012_a %>%
  filter(`Type Code` == 2) %>%
  mutate(ID = as.character(ID)) %>%
  summarise(
    total_municipalities = n(),
    matching_ids = sum(ID %in% place_crosswalk$govs_id_9),
    unmatched_ids = sum(!ID %in% place_crosswalk$govs_id_9)
  )

place_crosswalk_raw %>%
  slice(16) %>%
  tidyr::pivot_longer(
    cols = everything(),
    names_to = "column",
    values_to = "value"
  ) %>%
  print(n = Inf)

place_crosswalk <- place_crosswalk_raw %>%
  slice(16:n()) %>%
  transmute(
    govs_id = ...1,
    govs_id_14 = ...2,
    state_fips = ...3,
    govs_type = ...4,
    govs_county = ...5,
    government_name = ...6,
    county_name = ...7,
    fips_state = ...8,
    fips_county = ...9,
    fips_place = ...10
  ) %>%
  filter(!is.na(govs_id)) %>%
  mutate(
    place_geoid = paste0(fips_state, fips_place)
  )

place_crosswalk %>%
  filter(
    grepl("PRATTVILLE|FAIRHOPE|FOLEY", government_name)
  ) %>%
  select(
    govs_id,
    government_name,
    govs_type,
    fips_state,
    fips_county,
    fips_place,
    place_geoid
  )

finance_2008_2012_a %>%
  filter(`Type Code` == 2) %>%
  summarise(
    total_municipalities = n(),
    matching_ids = sum(ID %in% place_crosswalk$govs_id),
    unmatched_ids = sum(!ID %in% place_crosswalk$govs_id)
  )


unmatched_municipalities_2008 <- finance_2008_2012_a %>%
  filter(`Type Code` == 2) %>%
  anti_join(
    place_crosswalk,
    by = c("ID" = "govs_id")
  ) %>%
  select(
    ID,
    Name,
    `Type Code`,
    Population,
    YearofData,
    `Imputed Record`,
    `JacketUnit`
  )

unmatched_municipalities_2008 %>%
  summarise(
    total_unmatched = n(),
    missing_population = sum(is.na(Population)),
    imputed_records = sum(`Imputed Record` == 1, na.rm = TRUE),
    jacket_units = sum(JacketUnit == 1, na.rm = TRUE)
  )

unmatched_municipalities_2008 %>%
  arrange(Name) %>%
  print(n = 92, width = Inf)

unmatched_municipalities_2008 %>%
  mutate(
    imputed_status = if_else(
      `Imputed Record` == 1,
      "Imputed",
      "Not imputed"
    ),
    id_prefix = substr(ID, 1, 2)
  ) %>%
  count(imputed_status, id_prefix, sort = TRUE)


normalize_place_name <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace_all("[^A-Z0-9]+", " ") %>%
    str_squish() %>%
    str_remove("( CITY| TOWN| VILLAGE| BOROUGH| MUNICIPALITY| TOWNSHIP)+$")
}

unmatched_for_matching <- unmatched_municipalities_2008 %>%
  mutate(
    state_fips = substr(ID, 1, 2),
    name_key = normalize_place_name(Name)
  )

places_for_matching <- incorporated_places_2010 %>%
  sf::st_drop_geometry() %>%
  mutate(
    name_key = normalize_place_name(NAME10)
  )

unmatched_place_candidates <- unmatched_for_matching %>%
  left_join(
    places_for_matching,
    by = c(
      "state_fips" = "STATEFP10",
      "name_key" = "name_key"
    )
  )

unmatched_place_candidates %>%
  count(ID, Name, sort = TRUE) %>%
  count(n, name = "number_of_finance_records")

unmatched_place_candidates %>%
  summarise(
    total_records = n(),
    matched_geoid = sum(!is.na(GEOID10)),
    unmatched_geoid = sum(is.na(GEOID10)),
    unique_geoids = n_distinct(GEOID10, na.rm = TRUE)
  )

unmatched_place_candidates %>%
  select(
    ID,
    Name,
    GEOID10,
    NAME10,
    FUNCSTAT10,
    CLASSFP10,
    `Imputed Record`
  ) %>%
  arrange(Name) %>%
  print(n = 100, width = Inf)

unmatched_municipalities_2008 %>%
  filter(Population >= 65000) %>%
  arrange(desc(Population)) %>%
  select(
    ID,
    Name,
    Population,
    YearofData,
    `Imputed Record`
  )


priority_unmatched <- unmatched_municipalities_2008 %>%
  filter(Population >= 65000) %>%
  mutate(
    state_fips = substr(ID, 1, 2),
    name_key = normalize_place_name(Name)
  )

places_2010_all <- places_2010 %>%
  sf::st_drop_geometry() %>%
  mutate(
    name_key = normalize_place_name(NAME10)
  )

priority_candidates <- priority_unmatched %>%
  left_join(
    places_2010_all,
    by = c(
      "state_fips" = "STATEFP10",
      "name_key" = "name_key"
    )
  )

priority_candidates %>%
  select(
    ID,
    Name,
    Population,
    GEOID10,
    NAME10,
    MTFCC10,
    FUNCSTAT10,
    CLASSFP10
  ) %>%
  print(n = Inf, width = Inf)

eligible_cities %>%
  filter(
    GEOID %in% priority_candidates$GEOID10
  ) %>%
  select(
    GEOID,
    NAME10,
    population_2008,
    poverty_rate,
    poverty_quintile
  )

place_crosswalk <- place_crosswalk_raw %>%
  slice(16:n()) %>%
  transmute(
    govs_id = ...1,
    govs_id_14 = ...2,
    govs_state_code = ...3,
    govs_type = ...4,
    govs_county = ...5,
    government_name = ...6,
    county_name = ...7,
    fips_state = ...8,
    fips_county = ...9,
    fips_place = ...10
  ) %>%
  filter(!is.na(govs_id)) %>%
  mutate(
    place_geoid = paste0(fips_state, fips_place)
  )

govs_state_to_fips <- place_crosswalk %>%
  distinct(govs_state_code, fips_state)

govs_state_to_fips %>%
  count(govs_state_code) %>%
  filter(n > 1)

unmatched_for_matching <- unmatched_municipalities_2008 %>%
  mutate(
    govs_state_code = substr(ID, 1, 2),
    name_key = normalize_place_name(Name)
  ) %>%
  left_join(
    govs_state_to_fips,
    by = "govs_state_code"
  )


unmatched_for_matching %>%
  summarise(
    total_records = n(),
    matched_state = sum(!is.na(fips_state)),
    unmatched_state = sum(is.na(fips_state))
  )


unmatched_place_candidates <- unmatched_for_matching %>%
  left_join(
    places_for_matching,
    by = c(
      "fips_state" = "STATEFP10",
      "name_key" = "name_key"
    )
  )

unmatched_place_candidates %>%
  filter(Population >= 65000) %>%
  select(
    ID,
    Name,
    Population,
    fips_state,
    GEOID10,
    NAME10,
    FUNCSTAT10,
    CLASSFP10
  )


unmatched_place_candidates %>%
  summarise(
    total_records = n(),
    matched_geoid = sum(!is.na(GEOID10)),
    unmatched_geoid = sum(is.na(GEOID10)),
    unique_geoids = n_distinct(GEOID10, na.rm = TRUE)
  )

unmatched_place_candidates %>%
  filter(Population >= 65000) %>%
  select(
    ID,
    Name,
    Population,
    GEOID10,
    NAME10
  )

unmatched_place_candidates %>%
  filter(is.na(GEOID10)) %>%
  select(
    ID,
    Name,
    Population,
    YearofData,
    `Imputed Record`
  ) %>%
  arrange(desc(Population))

readr::write_csv(
  unmatched_place_candidates,
  "data/social_services/cleaned/unmatched_municipality_crosswalk.csv"
)

list.files(
  finance_folder,
  pattern = "^IndFin[0-9]{2}[abc]\\.Txt$"
) %>%
  sort()

# 2013 Finance Data (This is a different format than the 2008-2012 data, so AI was used to help figure out how to go about it)
archive_folder <- "data/social_services/raw/census_finances"

# Find the downloaded ZIP files
list.files(
  archive_folder,
  pattern = "\\.zip$",
  full.names = TRUE
)

  # inspecting the contents 
finance_zip <- file.path(
  archive_folder,
  "Fin_Data_2013.zip"
)

gid_zip <- file.path(
  archive_folder,
  "Fin_GID_2013.zip"
)

unzip(finance_zip, list = TRUE)
unzip(gid_zip, list = TRUE)

# creating the 2013 extracted folder 
finance_2013_folder <- file.path(
  archive_folder,
  "extracted",
  "2013"
)

dir.create(
  finance_2013_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

unzip(
  finance_zip,
  exdir = finance_2013_folder
)

unzip(
  gid_zip,
  exdir = finance_2013_folder
)

# checking if the files are both listed 
list.files(
  finance_2013_folder,
  full.names = TRUE
)

# reads the first 10 lines of the finance file
readLines(
  file.path(finance_2013_folder, "2013FinEstDAT_08172017modp_pu.txt"),
  n = 10
)

# reads the first 10 lines of the GID file
readLines(
  file.path(finance_2013_folder, "Fin_GID_2013.txt"),
  n = 10
)

finance_lines <- readLines(
  file.path(
    finance_2013_folder,
    "2013FinEstDAT_08172017modp_pu.txt"
  ),
  n = 1000
)

gid_lines <- readLines(
  file.path(
    finance_2013_folder,
    "Fin_GID_2013.txt"
  ),
  n = 1000
)

# Check record lengths and import the finance file 
unique(nchar(finance_lines))
unique(nchar(gid_lines))

finance_2013 <- read_fwf(
  file.path(
    finance_2013_folder,
    "2013FinEstDAT_08172017modp_pu.txt"
  ),
  col_positions = fwf_positions(
    start = c(1, 15, 18, 30, 34),
    end   = c(14, 17, 29, 33, 34),
    col_names = c(
      "ID",
      "item_code",
      "amount",
      "year",
      "flag"
    )
  ),
  col_types = cols(
    ID = col_character(),
    item_code = col_character(),
    amount = col_double(),
    year = col_integer(),
    flag = col_character()
  )
)

# import the government identifier file 
gid_2013 <- read_fwf(
  file.path(
    finance_2013_folder,
    "Fin_GID_2013.txt"
  ),
  col_positions = fwf_positions(
    start = c(1, 15, 79, 114, 116, 119, 124, 133),
    end   = c(14, 78, 113, 115, 118, 123, 132, 134),
    col_names = c(
      "ID",
      "government_name",
      "county_name",
      "state_fips",
      "county_fips",
      "place_fips",
      "population",
      "population_year"
    )
  ),
  col_types = cols(
    ID = col_character(),
    government_name = col_character(),
    county_name = col_character(),
    state_fips = col_character(),
    county_fips = col_character(),
    place_fips = col_character(),
    population = col_double(),
    population_year = col_character()
  )
)

dim(finance_2013)
head(finance_2013, 10)

# GID file
dim(gid_2013)
head(gid_2013, 10)

# 1. Check finance ID structure
finance_2013 %>%
  summarise(
    min_id_length = min(nchar(ID)),
    max_id_length = max(nchar(ID)),
    unique_ids = n_distinct(ID)
  )

# 2. Check GID ID structure and duplicates
gid_2013 %>%
  summarise(
    min_id_length = min(nchar(ID)),
    max_id_length = max(nchar(ID)),
    unique_ids = n_distinct(ID),
    duplicate_ids = sum(duplicated(ID))
  )

# 3. Check finance IDs without a GID match
finance_2013 %>%
  distinct(ID) %>%
  anti_join(
    gid_2013 %>% distinct(ID),
    by = "ID"
  ) %>%
  summarise(unmatched_finance_ids = n())

# 4. Check the three priority cities
gid_2013 %>%
  filter(
    stringr::str_detect(
      government_name,
      stringr::regex(
        "MIAMI GARDENS|SANDY SPRINGS|SPOKANE VALLEY",
        ignore_case = TRUE
      )
    )
  ) %>%
  select(
    ID,
    government_name,
    state_fips,
    county_fips,
    place_fips,
    population
  )

# checking th ID matching results 
  # finance ID lengths
finance_2013 %>%
  summarise(
    min_id_length = min(nchar(ID)),
    max_id_length = max(nchar(ID)),
    unique_ids = n_distinct(ID)
  )

  # GID ID lengths and duplicates
gid_2013 %>%
  summarise(
    min_id_length = min(nchar(ID)),
    max_id_length = max(nchar(ID)),
    unique_ids = n_distinct(ID),
    duplicate_ids = sum(duplicated(ID))
  )

  # finance IDs without a GID match
finance_2013 %>%
  distinct(ID) %>%
  anti_join(
    gid_2013 %>% distinct(ID),
    by = "ID"
  ) %>%
  summarise(unmatched_finance_ids = n())

  # checking the distribution
gid_2013 %>%
  mutate(
    government_type_code = substr(ID, 3, 3)
  ) %>%
  count(government_type_code, sort = TRUE)

  # dataset containing only municipal governments
municipalities_2013 <- gid_2013 %>%
  mutate(
    government_type_code = substr(ID, 3, 3)
  ) %>%
  filter(government_type_code == "2")

  # results 
dim(municipalities_2013)

municipalities_2013 %>%
  select(
    ID,
    government_name,
    state_fips,
    county_fips,
    place_fips,
    population
  ) %>%
  head(10)

# how many of the 462 cities match
  # creates a geographic identifier for 2013 municipalities
municipalities_2013 <- municipalities_2013 %>%
  mutate(
    GEOID = paste0(state_fips, place_fips)
  )

  # compares against the 462 eligible cities
municipality_matches_2013 <- eligible_cities %>%
  select(GEOID, NAME10, population_2008, poverty_rate) %>%
  left_join(
    municipalities_2013 %>%
      select(
        GEOID,
        ID,
        government_name,
        population
      ),
    by = "GEOID"
  )

  # summarizes matching coverage
municipality_matches_2013 %>%
  summarise(
    eligible_cities = n(),
    matched_cities = sum(!is.na(ID)),
    unmatched_cities = sum(is.na(ID))
  )

# inspecting the 19 unmatched cities
unmatched_cities_2013 <- municipality_matches_2013 %>%
  filter(is.na(ID)) %>%
  select(
    GEOID,
    NAME10,
    population_2008,
    poverty_rate
  )

unmatched_cities_2013

unmatched_cities_2013 %>%
  summarise(
    unmatched_cities = n(),
    smallest_population = min(population_2008),
    largest_population = max(population_2008)
  )

# do cities appear under different geographic codes 
  # normalize city names in the unmatched list
unmatched_name_check <- unmatched_cities_2013 %>%
  mutate(
    state_fips = substr(GEOID, 1, 2),
    name_key = toupper(trimws(NAME10))
  )

  # normalize government names in the GID directory
gid_name_check <- municipalities_2013 %>%
  mutate(
    name_key = government_name %>%
      toupper() %>%
      stringr::str_remove(
        "\\s+(CITY|TOWN|VILLAGE|BOROUGH)$"
      ) %>%
      trimws()
  )

  # look for matching names within the same state
unmatched_name_candidates <- unmatched_name_check %>%
  left_join(
    gid_name_check %>%
      select(
        ID,
        government_name,
        state_fips,
        county_fips,
        place_fips,
        population,
        name_key
      ),
    by = c("state_fips", "name_key"),
    suffix = c("_acs", "_gid")
  )

unmatched_name_candidates %>%
  select(
    NAME10,
    GEOID,
    government_name,
    ID,
    state_fips,
    place_fips
  )

# do the missing cities differe from the match cities
municipality_matches_2013 %>%
  mutate(
    match_status = if_else(
      is.na(ID),
      "Unmatched",
      "Matched"
    )
  ) %>%
  group_by(match_status) %>%
  summarise(
    city_count = n(),
    average_poverty_rate = mean(poverty_rate, na.rm = TRUE),
    minimum_poverty_rate = min(poverty_rate, na.rm = TRUE),
    maximum_poverty_rate = max(poverty_rate, na.rm = TRUE),
    .groups = "drop"
  )

# identify the 2013 spending categories 
finance_2013 %>%
  count(item_code, sort = TRUE) %>%
  print(n = 50)

# checking how often relevant codes appear (connected to health, housing and community development, and public wlefare)
relevant_codes_2013 <- c(
  # Health
  "E32", "E36",
  "F32", "F36",
  "G32", "G36",
  
  # Housing and community development
  "E50", "F50", "G50",
  
  # Public welfare
  "E74", "E75", "E77", "E79",
  "F77", "F79",
  "G77", "G79",
  "J67", "J68"
)

finance_2013 %>%
  filter(item_code %in% relevant_codes_2013) %>%
  count(item_code, sort = TRUE)

# which of these records belong to municipalities 
finance_2013 %>%
  filter(
    substr(ID, 3, 3) == "2",
    item_code %in% relevant_codes_2013
  ) %>%
  count(item_code, sort = TRUE)

# measuring government coverage (how many distinct municipalities report each code)
municipal_code_coverage <- finance_2013 %>%
  filter(
    substr(ID, 3, 3) == "2",
    item_code %in% relevant_codes_2013
  ) %>%
  group_by(item_code) %>%
  summarise(
    municipalities_reporting = n_distinct(ID),
    .groups = "drop"
  ) %>%
  mutate(
    total_municipalities = nrow(municipalities_2013),
    coverage_percent =
      municipalities_reporting / total_municipalities * 100
  ) %>%
  arrange(desc(coverage_percent))

municipal_code_coverage

# seeing the coverage amoung the citiy candidates for this study 
eligible_ids_2013 <- municipality_matches_2013 %>%
  filter(!is.na(ID)) %>%
  distinct(ID)

eligible_code_coverage_2013 <- finance_2013 %>%
  filter(
    ID %in% eligible_ids_2013$ID,
    item_code %in% relevant_codes_2013
  ) %>%
  group_by(item_code) %>%
  summarise(
    cities_reporting = n_distinct(ID),
    .groups = "drop"
  ) %>%
  mutate(
    eligible_cities = nrow(eligible_ids_2013),
    coverage_percent =
      cities_reporting / eligible_cities * 100
  ) %>%
  arrange(desc(coverage_percent))

eligible_code_coverage_2013

# examining the 5 most relevant codes to see whether they contain zero amounts, missing amounts, or different reporting flags
finance_2013 %>%
  filter(
    ID %in% eligible_ids_2013$ID,
    item_code %in% c(
      "E32", "E50", "E79",
      "F50", "G50"
    )
  ) %>%
  group_by(item_code, flag) %>%
  summarise(
    records = n(),
    zero_amounts = sum(amount == 0, na.rm = TRUE),
    missing_amounts = sum(is.na(amount)),
    .groups = "drop"
  ) %>%
  arrange(item_code, flag)

# inspecting actual spending amounts for each category 
finance_2013 %>%
  filter(
    ID %in% eligible_ids_2013$ID,
    item_code %in% c(
      "E32", "E50", "E79",
      "F50", "G50"
    )
  ) %>%
  group_by(item_code, flag) %>%
  summarise(
    records = n(),
    minimum = min(amount, na.rm = TRUE),
    median = median(amount, na.rm = TRUE),
    mean = mean(amount, na.rm = TRUE),
    maximum = max(amount, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(item_code, flag)

# inspecting the S records directly because it is not defined in the flag table 
finance_2013 %>%
  filter(
    flag == "S",
    item_code %in% c(
      "E32", "E50", "E79",
      "F50", "G50"
    )
  ) %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# S is still a mystery, isolating the records for the 443 matched candidate cities 
finance_2013 %>%
  filter(
    ID %in% eligible_ids_2013$ID,
    flag == "S"
  ) %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  count(item_code, sort = TRUE)

# what government type has S flags 
finance_2013 %>%
  filter(flag == "S") %>%
  mutate(
    government_type_code = substr(ID, 3, 3)
  ) %>%
  count(government_type_code, sort = TRUE)
  # result - every major government type 

# 2014 files (extracting them before 2013 is done to see if I can figure out what the S tag is about)

  # inspecting the contents 
finance_zip_14 <- file.path(
  archive_folder,
  "Fin_Data_2014.zip"
)

gid_zip_14 <- file.path(
  archive_folder,
  "Fin_GID_2014.zip"
)

unzip(finance_zip_14, list = TRUE)
unzip(gid_zip_14, list = TRUE)

  # creating the 2014 extracted folder 
finance_2014_folder <- file.path(
  archive_folder,
  "extracted",
  "2014"
)

dir.create(
  finance_2014_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

unzip(
  finance_zip_14,
  exdir = finance_2014_folder
)

unzip(
  gid_zip_14,
  exdir = finance_2014_folder
)

finance_2014_folder <- file.path(
  archive_folder,
  "extracted",
  "2014"
)

list.files(finance_2014_folder)

# importing the 2014 files 
finance_2014 <- readr::read_fwf(
  file.path(
    finance_2014_folder,
    "2014FinEstDAT_08172017modp_pu.txt"
  ),
  col_positions = readr::fwf_positions(
    start = c(1, 15, 18, 30, 34),
    end   = c(14, 17, 29, 33, 34),
    col_names = c(
      "ID",
      "item_code",
      "amount",
      "year",
      "flag"
    )
  ),
  col_types = readr::cols(
    ID = readr::col_character(),
    item_code = readr::col_character(),
    amount = readr::col_double(),
    year = readr::col_integer(),
    flag = readr::col_character()
  )
)

gid_2014 <- readr::read_fwf(
  file.path(
    finance_2014_folder,
    "Fin_GID_2014.txt"
  ),
  col_positions = readr::fwf_positions(
    start = c(1, 15, 79, 114, 116, 119, 124, 133),
    end   = c(14, 78, 113, 115, 118, 123, 132, 134),
    col_names = c(
      "ID",
      "government_name",
      "county_name",
      "state_fips",
      "county_fips",
      "place_fips",
      "population",
      "population_year"
    )
  ),
  col_types = readr::cols(
    ID = readr::col_character(),
    government_name = readr::col_character(),
    county_name = readr::col_character(),
    state_fips = readr::col_character(),
    county_fips = readr::col_character(),
    place_fips = readr::col_character(),
    population = readr::col_double(),
    population_year = readr::col_character()
  )
)

dim(finance_2014)
dim(gid_2014)

head(finance_2014)
head(gid_2014)

# comparing the flag distributions 
finance_2013 %>%
  count(flag, sort = TRUE) %>%
  mutate(year = 2013)

finance_2014 %>%
  count(flag, sort = TRUE) %>%
  mutate(year = 2014)

# combined comparison 
bind_rows(
  finance_2013 %>% mutate(survey_year = 2013),
  finance_2014 %>% mutate(survey_year = 2014)
) %>%
  count(survey_year, flag) %>%
  arrange(survey_year, flag)

# inspecting the other flags in 2014 (A, M and N are also in the 2014 data)
finance_2014 %>%
  filter(flag %in% c("A", "M", "S")) %>%
  left_join(
    gid_2014 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  group_by(flag) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# 2013 inspection for additional flags
finance_2013 %>%
  filter(flag %in% c("A", "M", "N", "S")) %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  group_by(flag) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# 2014 inspection for additional flags
finance_2014 %>%
  filter(flag %in% c("A", "M", "N", "S")) %>%
  left_join(
    gid_2014 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  group_by(flag) %>%
  slice_head(n = 10) %>%
  ungroup() %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# Found via 2014 school-finance documentation
# R	As reported	- Reported data
# A	Adjustment made by analyst - Census analyst modified the value
# I	Imputed value- Census estimated a missing or invalid value
# M	Missing value	- No usable value was available
# N	Not applicable - A value was not expected
# S	Value from alternative source	- Data came from a source other than the original respondent

# checking for N records 

finance_2013 %>%
  filter(flag == "N") %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# inspecting M records 

finance_2013 %>%
  filter(flag == "M") %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  group_by(item_code) %>%
  summarise(
    records = n(),
    zero_amounts = sum(amount == 0, na.rm = TRUE),
    nonzero_amounts = sum(amount != 0, na.rm = TRUE),
    missing_amounts = sum(is.na(amount)),
    .groups = "drop"
  ) %>%
  arrange(desc(records))

# inspecting the amounts and governments for M
finance_2013 %>%
  filter(flag == "M") %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  ) %>%
  print(n = 30)

# investigating whether M is associated with particular item codes/government types
finance_2013 %>%
  filter(flag == "M") %>%
  mutate(
    government_type_code = substr(ID, 3, 3)
  ) %>%
  count(government_type_code, sort = TRUE)

# isolating the 21 municipal records 
finance_2013 %>%
  filter(
    flag == "M",
    substr(ID, 3, 3) == "2"
  ) %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  ) %>%
  arrange(government_name)

# if it matters for teh 100-city sample 
finance_2013 %>%
  filter(
    flag == "M",
    ID %in% eligible_ids_2013$ID
  ) %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# does M match the things that matter for this project 
finance_2013 %>%
  filter(
    flag == "M",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    )
  ) %>%
  count(item_code, sort = TRUE)

# inspecting the 5 records 
finance_2013 %>%
  filter(
    flag == "M",
    item_code %in% c("E32", "E79", "F36")
  ) %>%
  left_join(
    gid_2013 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# comparing against candidiate cities 
finance_2013 %>%
  filter(
    flag == "M",
    item_code %in% c("E32", "E79", "F36"),
    ID %in% eligible_ids_2013$ID
  ) %>%
  left_join(
    gid_2013 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(government_name, item_code, amount, flag)

# repeating the process for A
finance_2013 %>%
  filter(
    flag == "A",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    )
  ) %>%
  count(item_code, sort = TRUE)

# identify the governments
finance_2013 %>%
  filter(
    flag == "A",
    item_code %in% c(
      "E32", "E36", "E50", "E75",
      "G32", "G50"
    )
  ) %>%
  left_join(
    gid_2013 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  )

# do any of these governments match the candidates 
finance_2013 %>%
  filter(
    flag == "A",
    item_code %in% c(
      "E32", "E36", "E50", "E75",
      "G32", "G50"
    ),
    ID %in% eligible_ids_2013$ID
  ) %>%
  left_join(
    gid_2013 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    government_name,
    item_code,
    amount,
    flag
  )

# investigating the S flag 
finance_2013 %>%
  filter(
    flag == "S",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    )
  ) %>%
  count(item_code, sort = TRUE)

# does it matter for our cities 
finance_2013 %>%
  filter(
    flag == "S",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    ),
    ID %in% eligible_ids_2013$ID
  ) %>%
  count(item_code, sort = TRUE)

# identifying the 17 cities
finance_2013 %>%
  filter(
    flag == "S",
    item_code %in% c("E32", "E36", "E50", "E79"),
    ID %in% eligible_ids_2013$ID
  ) %>%
  left_join(
    gid_2013 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(
    ID,
    government_name,
    item_code,
    amount,
    year,
    flag
  ) %>%
  arrange(government_name, item_code)

# moving on to 2014 to narrow down more cities to see if the S flag will matter for the chosen 100 cities
finance_2014 %>%
  filter(
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    )
  ) %>%
  count(flag, sort = TRUE)

# isolating the S category 
finance_2014 %>%
  filter(
    flag == "S",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    ),
    ID %in% eligible_ids_2013$ID
  ) %>%
  count(item_code, sort = TRUE)

# which cities are effected 
finance_2014 %>%
  filter(
    flag == "S",
    item_code %in% c(
      "E32", "E36", "E50",
      "E74", "E75", "E77", "E79",
      "F32", "F36", "F50", "F77", "F79",
      "G32", "G36", "G50", "G77", "G79"
    ),
    ID %in% eligible_ids_2013$ID
  ) %>%
  left_join(
    gid_2014 %>% select(ID, government_name),
    by = "ID"
  ) %>%
  select(ID, government_name, item_code, amount, year, flag) %>%
  arrange(government_name, item_code) %>%
  print(n = Inf)

# comparing 2013 and 2014 side by side

# candidate city reference 
candidate_cities_443 <- eligible_ids_2013 %>%
  left_join(
    gid_2013 %>%
      select(ID, government_name, state_fips, place_fips),
    by = "ID"
  ) %>%
  mutate(
    GEOID = paste0(state_fips, place_fips)
  ) %>%
  distinct(GEOID, .keep_all = TRUE)

# Check the number of cities
nrow(candidate_cities_443)

# Inspect the first few rows
head(candidate_cities_443)

# 2014 directory coverage 
# Identify municipalities in the 2014 directory
municipalities_2014 <- gid_2014 %>%
  mutate(
    government_type_code = substr(ID, 3, 3),
    GEOID = paste0(state_fips, place_fips)
  ) %>%
  filter(government_type_code == "2") %>%
  distinct(GEOID, .keep_all = TRUE)

# Compare the 443 candidate cities against the 2014 directory
directory_comparison <- candidate_cities_443 %>%
  summarise(
    candidate_cities = n(),
    cities_in_2014_directory = sum(
      GEOID %in% municipalities_2014$GEOID
    ),
    cities_not_in_2014_directory = sum(
      !GEOID %in% municipalities_2014$GEOID
    )
  )

directory_comparison

# missing 67 cities 
cities_missing_2014 <- candidate_cities_443 %>%
  anti_join(
    municipalities_2014,
    by = "GEOID"
  )

# Confirm the count
nrow(cities_missing_2014)

# View the missing cities
cities_missing_2014 %>%
  select(
    government_name,
    state_fips,
    place_fips,
    GEOID
  ) %>%
  arrange(state_fips, government_name)

cities_missing_2014 %>%
  count(state_fips, sort = TRUE)

# California cities in actually in 2014 data
municipalities_2014 %>%
  filter(state_fips == "06") %>%
  summarise(
    california_cities_in_directory = n()
  )

# Inspect California municipalities in the directory
municipalities_2014 %>%
  filter(state_fips == "06") %>%
  select(government_name, GEOID) %>%
  arrange(government_name) %>%
  print(n = 30)

# compare candidate cities with 2014 directory coverage by state
state_coverage_2014 <- candidate_cities_443 %>%
  group_by(state_fips) %>%
  summarise(
    candidate_cities = n(),
    cities_in_2014 = sum(
      GEOID %in% municipalities_2014$GEOID
    ),
    cities_missing_2014 = sum(
      !GEOID %in% municipalities_2014$GEOID
    ),
    coverage_percent = round(
      cities_in_2014 / candidate_cities * 100, 1
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(candidate_cities))

state_coverage_2014

# how many 2014 cities have finance records
# match candidate cities to their 2014 government IDs
candidate_2014_match <- candidate_cities_443 %>%
  left_join(
    municipalities_2014 %>%
      select(
        GEOID,
        ID_2014 = ID,
        government_name_2014 = government_name
      ),
    by = "GEOID"
  )

# count cities with any finance records
finance_coverage_2014 <- candidate_2014_match %>%
  summarise(
    candidate_cities = n(),
    cities_in_directory = sum(!is.na(ID_2014)),
    cities_with_finance_records = sum(
      ID_2014 %in% finance_2014$ID
    ),
    cities_without_finance_records = sum(
      !is.na(ID_2014) & !(ID_2014 %in% finance_2014$ID)
    ),
    cities_missing_from_directory = sum(is.na(ID_2014))
  )

finance_coverage_2014

# do they have the codes we're looking for 
# Define the expenditure categories
relevant_codes <- c(
  "E32", "E36", "E50",
  "E74", "E75", "E79"
)

# Calculate city coverage for each expenditure code
coverage_by_code_2014 <- finance_2014 %>%
  filter(
    ID %in% candidate_2014_match$ID_2014,
    item_code %in% relevant_codes
  ) %>%
  distinct(ID, item_code) %>%
  count(item_code, name = "cities_with_records") %>%
  complete(
    item_code = relevant_codes,
    fill = list(cities_with_records = 0)
  ) %>%
  mutate(
    directory_cities = 376,
    coverage_percent = round(
      cities_with_records / directory_cities * 100,
      1
    )
  ) %>%
  arrange(item_code)

coverage_by_code_2014

# Examine amounts and flags for the six expenditure categories
records_by_code_2014 <- finance_2014 %>%
  filter(
    ID %in% candidate_2014_match$ID_2014,
    item_code %in% relevant_codes
  ) %>%
  group_by(item_code) %>%
  summarise(
    total_records = n(),
    zero_amounts = sum(amount == 0, na.rm = TRUE),
    nonzero_amounts = sum(amount != 0, na.rm = TRUE),
    reported_R = sum(flag == "R", na.rm = TRUE),
    imputed_I = sum(flag == "I", na.rm = TRUE),
    other_flags = sum(
      !flag %in% c("R", "I"),
      na.rm = TRUE
    ),
    .groups = "drop"
  )

records_by_code_2014

# Identify records with flags other than R or I
other_flag_records_2014 <- finance_2014 %>%
  filter(
    ID %in% candidate_2014_match$ID_2014,
    item_code %in% relevant_codes,
    !flag %in% c("R", "I")
  ) %>%
  left_join(
    candidate_2014_match %>%
      select(
        ID_2014,
        government_name
      ),
    by = c("ID" = "ID_2014")
  ) %>%
  select(
    government_name,
    item_code,
    amount,
    year,
    flag
  ) %>%
  arrange(flag, item_code)

other_flag_records_2014

# Count each flag by expenditure category
finance_2014 %>%
  filter(
    ID %in% candidate_2014_match$ID_2014,
    item_code %in% relevant_codes
  ) %>%
  count(item_code, flag) %>%
  arrange(item_code, flag)

# Extract the 2014 S records and attach their geographic identifiers
s_records_2014 <- finance_2014 %>%
  filter(
    ID %in% candidate_2014_match$ID_2014,
    item_code %in% relevant_codes,
    flag == "S"
  ) %>%
  left_join(
    candidate_2014_match %>%
      select(
        ID_2014,
        GEOID,
        government_name
      ),
    by = c("ID" = "ID_2014")
  )

# Match those cities to their 2013 government IDs
s_records_comparison <- s_records_2014 %>%
  left_join(
    candidate_cities_443 %>%
      select(
        GEOID,
        ID_2013 = ID
      ),
    by = "GEOID"
  ) %>%
  left_join(
    finance_2013 %>%
      select(
        ID,
        item_code,
        amount_2013 = amount,
        flag_2013 = flag
      ),
    by = c(
      "ID_2013" = "ID",
      "item_code"
    )
  ) %>%
  select(
    government_name,
    item_code,
    amount_2013,
    flag_2013,
    amount_2014 = amount,
    flag_2014 = flag
  ) %>%
  arrange(item_code, government_name)

s_records_comparison

# Identify the 376 cities present in both directories
common_cities <- candidate_2014_match %>%
  filter(!is.na(ID_2014)) %>%
  select(
    GEOID,
    government_name,
    ID_2013 = ID,
    ID_2014
  )

# Check the number of cities
nrow(common_cities)

# Compare expenditure coverage for the same cities
coverage_comparison <- bind_rows(
  
  finance_2013 %>%
    filter(
      ID %in% common_cities$ID_2013,
      item_code %in% relevant_codes
    ) %>%
    distinct(ID, item_code) %>%
    count(item_code, name = "cities_with_records") %>%
    mutate(year = 2013),
  
  finance_2014 %>%
    filter(
      ID %in% common_cities$ID_2014,
      item_code %in% relevant_codes
    ) %>%
    distinct(ID, item_code) %>%
    count(item_code, name = "cities_with_records") %>%
    mutate(year = 2014)
  
) %>%
  complete(
    year,
    item_code = relevant_codes,
    fill = list(cities_with_records = 0)
  ) %>%
  mutate(
    common_cities = 376,
    coverage_percent = round(
      cities_with_records / common_cities * 100,
      1
    )
  ) %>%
  arrange(item_code, year)

coverage_comparison

# Create a city-by-city coverage comparison for E32 and E50
city_category_coverage <- common_cities %>%
  select(GEOID, government_name, ID_2013, ID_2014) %>%
  crossing(item_code = c("E32", "E50")) %>%
  left_join(
    finance_2013 %>%
      filter(item_code %in% c("E32", "E50")) %>%
      distinct(ID, item_code) %>%
      mutate(present_2013 = TRUE),
    by = c("ID_2013" = "ID", "item_code")
  ) %>%
  left_join(
    finance_2014 %>%
      filter(item_code %in% c("E32", "E50")) %>%
      distinct(ID, item_code) %>%
      mutate(present_2014 = TRUE),
    by = c("ID_2014" = "ID", "item_code")
  ) %>%
  mutate(
    present_2013 = coalesce(present_2013, FALSE),
    present_2014 = coalesce(present_2014, FALSE)
  )

# Summarize how coverage overlaps
city_category_coverage %>%
  group_by(item_code) %>%
  summarise(
    present_both_years = sum(present_2013 & present_2014),
    present_2013_only = sum(present_2013 & !present_2014),
    present_2014_only = sum(!present_2013 & present_2014),
    missing_both_years = sum(!present_2013 & !present_2014),
    .groups = "drop"
  )

# Identify cities missing E50 in both 2013 and 2014
missing_e50_both <- city_category_coverage %>%
  filter(
    item_code == "E50",
    !present_2013,
    !present_2014
  ) %>%
  select(
    government_name,
    GEOID,
    ID_2013,
    ID_2014
  )

missing_e50_both

# Identify cities whose E50 reporting changed between years
changing_e50 <- city_category_coverage %>%
  filter(
    item_code == "E50",
    present_2013 != present_2014
  ) %>%
  select(
    government_name,
    GEOID,
    present_2013,
    present_2014
  )

changing_e50

# reporting gap or meaniful change in spending? 
changing_e50_amounts <- city_category_coverage %>%
  filter(
    item_code == "E50",
    present_2013 != present_2014
  ) %>%
  left_join(
    finance_2013 %>%
      filter(item_code == "E50") %>%
      select(ID, amount_2013 = amount, flag_2013 = flag),
    by = c("ID_2013" = "ID")
  ) %>%
  left_join(
    finance_2014 %>%
      filter(item_code == "E50") %>%
      select(ID, amount_2014 = amount, flag_2014 = flag),
    by = c("ID_2014" = "ID")
  ) %>%
  select(
    government_name,
    GEOID,
    amount_2013,
    flag_2013,
    amount_2014,
    flag_2014
  )

changing_e50_amounts

dim(finance_2008_2012_b)
dim(finance_2013)
dim(finance_2014)
dim(finance_2015)
dim(finance_2016)
dim(finance_2018)

# inspecting historical expenditure variables 
finance_2008_2012_b %>%
  select(
    ID,
    Year4,
    contains("Health"),
    contains("Hospital"),
    contains("Hous & Com"),
    contains("Public Welf"),
    contains("Welf-Vend"),
    contains("Welf-NEC")
  ) %>%
  glimpse()

# Examine the relationship between historical housing expenditures
housing_2008_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    Year4,
    total = `Hous & Com-Total Exp`,
    direct = `Hous & Com-Direct Exp`,
    capital = `Hous & Com-Cap Outlay`,
    construction = `Hous & Com-Construct`,
    ig_state = `Hous & Com-IG To State`,
    ig_local = `Hous & Com-IG-Loc Govts`,
    calculated_total = direct + ig_state + ig_local
  )

# Summarize the relationships
housing_2008_check %>%
  summarise(
    total_records = n(),
    missing_total = sum(is.na(total)),
    missing_direct = sum(is.na(direct)),
    matching_totals = sum(total == calculated_total, na.rm = TRUE),
    different_totals = sum(total != calculated_total, na.rm = TRUE),
    zero_total = sum(total == 0, na.rm = TRUE)
  )

# relationship for health
health_2008_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    total = `Health-Total Expend`,
    direct = `Health-Direct Expend`,
    ig_state = `Health-IG To State`,
    ig_local = `Health-IG-Local Govts`,
    calculated_total = direct + ig_state + ig_local
  )

health_2008_check %>%
  summarise(
    total_records = n(),
    missing_total = sum(is.na(total)),
    missing_direct = sum(is.na(direct)),
    matching_totals = sum(total == calculated_total, na.rm = TRUE),
    different_totals = sum(total != calculated_total, na.rm = TRUE),
    zero_total = sum(total == 0, na.rm = TRUE)
  )

# hospital expenditures
hospital_2008_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    total = `Total Hospital-Total Exp`,
    direct = `Total Hospital-Dir Exp`,
    cap_outlay = `Total Hospital-Cap Out`,
    construction = `Total Hospital-Construct`,
    ig_state = `Total Hospital-IG To State`,
    ig_local = `Total Hospital-IG-Loc Govts`,
    calculated_total = direct + ig_state + ig_local
  )

hospital_2008_check %>%
  summarise(
    total_records = n(),
    missing_total = sum(is.na(total)),
    missing_direct = sum(is.na(direct)),
    matching_totals = sum(total == calculated_total, na.rm = TRUE),
    different_totals = sum(total != calculated_total, na.rm = TRUE),
    zero_total = sum(total == 0, na.rm = TRUE)
  )

# welfare expindetures 
welfare_2008_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    total = `Public Welf-Total Exp`,
    direct = `Public Welf-Direct Exp`,
    cash_assistance = `Public Welf-Cash Asst`,
    cap_outlay = `Public Welf-Cap Outlay`,
    construction = `Public Welf-Construct`,
    medical_vendor = `Welf-Vend Pmts-Medical`,
    other_vendor = `Welf-Vend Pmts-NEC`,
    welfare_nec = `Welf-NEC-Total Expend`
  )

welfare_2008_check %>%
  summarise(
    total_records = n(),
    missing_total = sum(is.na(total)),
    missing_direct = sum(is.na(direct)),
    zero_total = sum(total == 0, na.rm = TRUE),
    matching_direct_and_total = sum(total == direct, na.rm = TRUE)
  )

welfare_2008_check %>%
  filter(total != direct) %>%
  select(
    ID,
    total,
    direct,
    cash_assistance,
    cap_outlay,
    construction,
    medical_vendor,
    other_vendor,
    welfare_nec
  ) %>%
  head(15)

welfare_2008_check %>%
  mutate(
    difference = total - direct
  ) %>%
  summarise(
    total_records = n(),
    matching_total_direct = sum(total == direct, na.rm = TRUE),
    positive_difference = sum(difference > 0, na.rm = TRUE),
    negative_difference = sum(difference < 0, na.rm = TRUE),
    average_difference = mean(difference, na.rm = TRUE),
    largest_difference = max(difference, na.rm = TRUE)
  )

names(finance_2008_2012_b) %>%
  grep("Public Welf|Welf-", ., value = TRUE)

# inspecting the records where the amounts differ 
finance_2008_2012_b %>%
  filter(`Public Welf-Total Exp` != `Public Welf-Direct Exp`) %>%
  select(
    ID,
    `Public Welf-Total Exp`,
    `Public Welf-Direct Exp`,
    `Welf-Categ-IG To State`,
    `Welf-Categ-IG-Loc Govts`,
    `Welf-Cash-IG-Local Govts`,
    `Welf-NEC-IG To State`,
    `Welf-NEC-IG-Local Govts`
  ) %>%
  head(15)

# testing all transfer columns together 
welfare_transfer_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    total = `Public Welf-Total Exp`,
    direct = `Public Welf-Direct Exp`,
    difference = total - direct,
    categ_state = `Welf-Categ-IG To State`,
    categ_local = `Welf-Categ-IG-Loc Govts`,
    cash_local = `Welf-Cash-IG-Local Govts`,
    nec_state = `Welf-NEC-IG To State`,
    nec_local = `Welf-NEC-IG-Local Govts`
  ) %>%
  mutate(
    calculated_transfers =
      categ_state + categ_local +
      cash_local + nec_state + nec_local,
    unexplained_difference = difference - calculated_transfers
  )

welfare_transfer_check %>%
  filter(difference != 0) %>%
  summarise(
    records = n(),
    matching_differences = sum(
      difference == calculated_transfers,
      na.rm = TRUE
    ),
    unexplained_records = sum(
      difference != calculated_transfers,
      na.rm = TRUE
    ),
    total_difference = sum(difference, na.rm = TRUE),
    total_transfers = sum(calculated_transfers, na.rm = TRUE)
  )

# inspecting the 12 that don't match 
welfare_transfer_check %>%
  filter(
    difference != calculated_transfers
  ) %>%
  arrange(desc(abs(unexplained_difference))) %>%
  print(n = 12)

finance_2008_2012_b %>%
  semi_join(
    welfare_transfer_check %>%
      filter(unexplained_difference != 0),
    by = "ID"
  ) %>%
  select(
    ID,
    starts_with("Welf-"),
    starts_with("Public Welf-")
  ) %>%
  print(n = 12, width = Inf)

# relationship between the overall public welafar totals and subcatefories 
welfare_category_check <- finance_2008_2012_b %>%
  transmute(
    ID,
    public_total = `Public Welf-Total Exp`,
    public_direct = `Public Welf-Direct Exp`,
    
    categorical_total = `Welf-Categ-Total Exp`,
    cash_total = `Welf-Cash-Total Exp`,
    insurance_total = `Welf-Ins-Total Exp`,
    nec_total = `Welf-NEC-Total Expend`,
    
    medical_vendor = `Welf-Vend Pmts-Medical`,
    other_vendor = `Welf-Vend Pmts-NEC`
  ) %>%
  mutate(
    calculated_subcategories =
      categorical_total +
      cash_total +
      insurance_total +
      nec_total +
      medical_vendor +
      other_vendor
  )

welfare_category_check %>%
  summarise(
    records = n(),
    matching_total = sum(
      public_total == calculated_subcategories,
      na.rm = TRUE
    ),
    different_total = sum(
      public_total != calculated_subcategories,
      na.rm = TRUE
    )
  )

# creating cleaned public welfare dataset 2008-2012
public_welfare_2008 <- finance_2008_2012_b %>%
  transmute(
    ID,
    Year = Year4,
    
    # Overall public welfare expenditures
    Public_Welfare_Total = `Public Welf-Total Exp`,
    Public_Welfare_Direct = `Public Welf-Direct Exp`,
    
    # Public welfare subcategories
    Categorical_Assistance = `Welf-Categ-Total Exp`,
    Cash_Assistance = `Welf-Cash-Total Exp`,
    Insurance = `Welf-Ins-Total Exp`,
    Medical_Vendor_Payments = `Welf-Vend Pmts-Medical`,
    Other_Vendor_Payments = `Welf-Vend Pmts-NEC`,
    Welfare_NEC = `Welf-NEC-Total Expend`
  )

public_welfare_2008 %>%
  summarise(
    records = n(),
    missing_total = sum(is.na(Public_Welfare_Total)),
    missing_direct = sum(is.na(Public_Welfare_Direct)),
    zero_total = sum(Public_Welfare_Total == 0, na.rm = TRUE),
    zero_direct = sum(Public_Welfare_Direct == 0, na.rm = TRUE)
  )

glimpse(public_welfare_2008)

saveRDS(
  public_welfare_2008,
  "data/social_services/cleaned/public_welfare_2008.rds"
)

# clean housing data 
housing_2008 <- finance_2008_2012_b %>%
  transmute(
    ID,
    Year = Year4,
    
    # Overall housing and community development expenditures
    Housing_Community_Total = `Hous & Com-Total Exp`,
    Housing_Community_Direct = `Hous & Com-Direct Exp`,
    
    # Additional expenditure components
    Capital_Outlay = `Hous & Com-Cap Outlay`,
    Construction = `Hous & Com-Construct`
  )

# check missing and zero values
housing_2008 %>%
  summarise(
    records = n(),
    missing_total = sum(is.na(Housing_Community_Total)),
    missing_direct = sum(is.na(Housing_Community_Direct)),
    zero_total = sum(Housing_Community_Total == 0, na.rm = TRUE),
    zero_direct = sum(Housing_Community_Direct == 0, na.rm = TRUE)
  )

glimpse(housing_2008)

housing_2008 %>%
  summarise(
    matching_totals = sum(
      Housing_Community_Total ==
        finance_2008_2012_b$`Hous & Com-Direct Exp` +
        finance_2008_2012_b$`Hous & Com-IG To State` +
        finance_2008_2012_b$`Hous & Com-IG-Loc Govts`,
      na.rm = TRUE
    )
  )

saveRDS(
  housing_2008,
  "data/social_services/cleaned/housing_2008.rds"
)

# cleaned health dataset
health_2008 <- finance_2008_2012_b %>%
  transmute(
    ID,
    Year = Year4,
    
    # Overall health expenditures
    Health_Total = `Health-Total Expend`,
    Health_Direct = `Health-Direct Expend`,
    
    # Additional expenditure components
    Capital_Outlay = `Health-Capital Outlay`,
    Construction = `Health-Construction`
  )

names(finance_2008_2012_b) %>%
  grep("^Health-", ., value = TRUE)

health_2008 %>%
  summarise(
    records = n(),
    missing_total = sum(is.na(Health_Total)),
    missing_direct = sum(is.na(Health_Direct)),
    zero_total = sum(Health_Total == 0, na.rm = TRUE),
    zero_direct = sum(Health_Direct == 0, na.rm = TRUE)
  )

glimpse(health_2008)

health_2008 %>%
  summarise(
    matching_totals = sum(
      Health_Total ==
        finance_2008_2012_b$`Health-Direct Expend` +
        finance_2008_2012_b$`Health-IG To State` +
        finance_2008_2012_b$`Health-IG-Local Govts`,
      na.rm = TRUE
    )
  )

saveRDS(
  health_2008,
  "data/social_services/cleaned/health_2008.rds"
)

# checking for duplicate government records 
# Check public welfare
public_welfare_2008 %>%
  count(ID, Year) %>%
  filter(n > 1)

# Check housing
housing_2008 %>%
  count(ID, Year) %>%
  filter(n > 1)

# Check health
health_2008 %>%
  count(ID, Year) %>%
  filter(n > 1)

# join the 3 datasets 
social_services_2008 <- public_welfare_2008 %>%
  full_join(
    housing_2008,
    by = c("ID", "Year")
  ) %>%
  full_join(
    health_2008,
    by = c("ID", "Year")
  )

dim(social_services_2008)

glimpse(social_services_2008)

social_services_2008 %>%
  count(ID, Year) %>%
  filter(n > 1)

# category specific names 
social_services_2008 <- social_services_2008 %>%
  rename(
    Housing_Capital_Outlay = Capital_Outlay.x,
    Housing_Construction = Construction.x,
    Health_Capital_Outlay = Capital_Outlay.y,
    Health_Construction = Construction.y
  )

names(social_services_2008)

saveRDS(
  social_services_2008,
  "data/social_services/cleaned/social_services_2008.rds"
)

# checking for missing values by category
social_services_2008 %>%
  summarise(
    records = n(),
    missing_welfare = sum(is.na(Public_Welfare_Total)),
    missing_housing = sum(is.na(Housing_Community_Total)),
    missing_health = sum(is.na(Health_Total)),
    missing_welfare_direct = sum(is.na(Public_Welfare_Direct)),
    missing_housing_direct = sum(is.na(Housing_Community_Direct)),
    missing_health_direct = sum(is.na(Health_Direct))
  )

# check for number of reported zeros 
social_services_2008 %>%
  summarise(
    zero_welfare = sum(Public_Welfare_Total == 0, na.rm = TRUE),
    zero_housing = sum(Housing_Community_Total == 0, na.rm = TRUE),
    zero_health = sum(Health_Total == 0, na.rm = TRUE)
  )

# verifying money conversion 
social_services_2008 %>%
  select(ID, Public_Welfare_Total) %>%
  slice(1) %>%
  mutate(
    Public_Welfare_Dollars = Public_Welfare_Total * 1000
  )

# creating converted expenditure columns 
social_services_2008_dollars <- social_services_2008 %>%
  mutate(
    across(
      -c(ID, Year),
      ~ .x * 1000
    )
  )

social_services_2008_dollars %>%
  select(
    ID,
    Year,
    Public_Welfare_Total
  ) %>%
  slice(1)

saveRDS(
  social_services_2008_dollars,
  "data/social_services/cleaned/social_services_2008_dollars.rds"
)

names(acs_matched)

ls(pattern = "crosswalk|govs")

# inspect the crosswalk
glimpse(id_crosswalk)

head(id_crosswalk)

glimpse(place_crosswalk)

head(place_crosswalk)

# check for dup;licate GOVS IDs
place_crosswalk %>%
  count(govs_id) %>%
  filter(n > 1)

place_crosswalk %>%
  summarise(
    records = n(),
    unique_govs_ids = n_distinct(govs_id),
    missing_govs_id = sum(is.na(govs_id)),
    missing_place_geoid = sum(is.na(place_geoid))
  )

# check how many of the 2008-2012 governments match 
finance_2008_crosswalk_check <- social_services_2008 %>%
  left_join(
    place_crosswalk %>%
      select(govs_id, place_geoid, government_name),
    by = c("ID" = "govs_id")
  )

finance_2008_crosswalk_check %>%
  summarise(
    total_records = n(),
    matched = sum(!is.na(place_geoid)),
    unmatched = sum(is.na(place_geoid)),
    match_rate = round(
      mean(!is.na(place_geoid)) * 100,
      2
    )
  )

# Matched records
finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  select(ID, government_name, place_geoid) %>%
  head(15)

# Unmatched records
finance_2008_crosswalk_check %>%
  filter(is.na(place_geoid)) %>%
  select(ID) %>%
  head(15)

place_crosswalk %>%
  count(govs_type, sort = TRUE)

# checking ACS population match
acs_matched %>%
  filter(year == 2008) %>%
  count(GEOID) %>%
  filter(n > 1)

finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  left_join(
    acs_matched %>%
      filter(year == 2008) %>%
      select(GEOID, populationE, poverty_rate),
    by = c("place_geoid" = "GEOID")
  ) %>%
  summarise(
    finance_cities = n(),
    population_matches = sum(!is.na(populationE)),
    missing_population = sum(is.na(populationE))
  )

# checking GEOID formats
finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  select(ID, government_name, place_geoid) %>%
  head(10)

# Inspect 2008 ACS GEOIDs
acs_matched %>%
  filter(year == 2008) %>%
  select(GEOID, NAME, populationE) %>%
  head(10)

# Compare GEOID lengths
finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  summarise(
    min_length = min(nchar(place_geoid)),
    max_length = max(nchar(place_geoid))
  )

acs_matched %>%
  filter(year == 2008) %>%
  summarise(
    min_length = min(nchar(GEOID)),
    max_length = max(nchar(GEOID))
  )

# which cities are missing from ACS
finance_cities_2008 <- finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  distinct(place_geoid, government_name)

acs_cities_2008 <- acs_matched %>%
  filter(year == 2008) %>%
  distinct(GEOID, NAME, populationE)

missing_acs_cities <- finance_cities_2008 %>%
  anti_join(
    acs_cities_2008,
    by = c("place_geoid" = "GEOID")
  )

nrow(missing_acs_cities)

missing_acs_cities %>%
  head(20)

# compare finance matches against city candidates
ls(pattern = "candidate|city|sample")

glimpse(candidate_cities_443)

head(candidate_cities_443)

# finance and ACS data comparision
candidate_2008_check <- candidate_cities_443 %>%
  left_join(
    finance_cities_2008 %>%
      distinct(place_geoid) %>%
      mutate(has_finance_2008 = TRUE),
    by = c("GEOID" = "place_geoid")
  ) %>%
  left_join(
    acs_matched %>%
      filter(year == 2008) %>%
      distinct(GEOID) %>%
      mutate(has_acs_2008 = TRUE),
    by = "GEOID"
  ) %>%
  mutate(
    has_finance_2008 = coalesce(has_finance_2008, FALSE),
    has_acs_2008 = coalesce(has_acs_2008, FALSE)
  )

candidate_2008_check %>%
  summarise(
    candidate_cities = n(),
    finance_matches = sum(has_finance_2008),
    missing_finance = sum(!has_finance_2008),
    acs_matches = sum(has_acs_2008),
    missing_acs = sum(!has_acs_2008),
    both_matches = sum(has_finance_2008 & has_acs_2008),
    finance_without_acs = sum(has_finance_2008 & !has_acs_2008),
    acs_without_finance = sum(!has_finance_2008 & has_acs_2008)
  )

# identify the missing cities
candidate_2008_check %>%
  filter(!has_finance_2008) %>%
  select(ID, government_name, state_fips, place_fips, GEOID)

# checking 12-digit government IDs
candidate_missing_crosswalk <- candidate_2008_check %>%
  filter(!has_finance_2008) %>%
  left_join(
    place_crosswalk %>%
      select(govs_id, govs_id_14, place_geoid) %>%
      distinct(),
    by = c("ID" = "govs_id_14")
  )

candidate_missing_crosswalk %>%
  mutate(
    geoid_matches = GEOID == place_geoid
  ) %>%
  select(
    government_name,
    ID,
    govs_id,
    GEOID,
    place_geoid,
    geoid_matches
  )

# verify the 17 historical IDs against the original finance data
candidate_2008_finance_recheck <- candidate_missing_crosswalk %>%
  filter(!is.na(govs_id)) %>%
  left_join(
    social_services_2008 %>%
      distinct(ID) %>%
      mutate(found_in_finance = TRUE),
    by = c("govs_id" = "ID")
  ) %>%
  mutate(
    found_in_finance = coalesce(found_in_finance, FALSE)
  )

candidate_2008_finance_recheck %>%
  summarise(
    cities_checked = n(),
    finance_records_found = sum(found_in_finance),
    finance_records_missing = sum(!found_in_finance)
  )

candidate_2008_finance_recheck %>%
  filter(!found_in_finance) %>%
  select(government_name, govs_id, GEOID)

# checking the finance ID format
social_services_2008 %>%
  summarise(
    total_records = n(),
    min_id_length = min(nchar(ID)),
    max_id_length = max(nchar(ID)),
    unique_ids = n_distinct(ID)
  )

head(social_services_2008$ID, 15)

social_services_2008 %>%
  filter(startsWith(ID, "05")) %>%
  distinct(ID) %>%
  head(15)

social_services_2008 %>%
  filter(startsWith(ID, "05")) %>%
  left_join(
    place_crosswalk %>%
      select(govs_id, government_name, place_geoid),
    by = c("ID" = "govs_id")
  ) %>%
  filter(!is.na(government_name)) %>%
  distinct(ID, government_name, place_geoid) %>%
  head(30)

# do they appear under diffent IDs
candidate_finance_geoid_check <- candidate_2008_check %>%
  filter(!has_finance_2008) %>%
  left_join(
    finance_2008_crosswalk_check %>%
      filter(!is.na(place_geoid)) %>%
      distinct(ID, government_name, place_geoid),
    by = c("GEOID" = "place_geoid")
  ) %>%
  select(
    candidate_name = government_name.x,
    GEOID,
    candidate_ID = ID.x,
    finance_ID = ID.y,
    finance_name = government_name.y
  )

candidate_finance_geoid_check

candidate_alternate_ids <- candidate_2008_check %>%
  filter(!has_finance_2008) %>%
  select(
    candidate_name = government_name,
    GEOID
  ) %>%
  left_join(
    place_crosswalk %>%
      select(govs_id, government_name, place_geoid) %>%
      distinct(),
    by = c("GEOID" = "place_geoid")
  ) %>%
  left_join(
    social_services_2008 %>%
      distinct(ID) %>%
      mutate(in_finance_2008 = TRUE),
    by = c("govs_id" = "ID")
  ) %>%
  mutate(
    in_finance_2008 = coalesce(in_finance_2008, FALSE)
  ) %>%
  arrange(candidate_name, govs_id)

candidate_alternate_ids

# Get the government names associated with 2008 finance IDs
finance_government_names <- social_services_2008 %>%
  distinct(ID) %>%
  left_join(
    place_crosswalk %>%
      select(govs_id, government_name, fips_state) %>%
      distinct(),
    by = c("ID" = "govs_id")
  ) %>%
  filter(!is.na(government_name)) %>%
  distinct(ID, government_name, fips_state) %>%
  mutate(
    clean_name = str_remove(
      str_to_upper(government_name),
      "\\s+(CITY|TOWN|VILLAGE|BOROUGH)$"
    )
  )

# Prepare the 20 unmatched candidate cities
candidate_names <- candidate_2008_check %>%
  filter(!has_finance_2008) %>%
  transmute(
    candidate_name = government_name,
    state_fips,
    clean_name = str_remove(
      str_to_upper(government_name),
      "\\s+(CITY|TOWN|VILLAGE|BOROUGH)$"
    )
  )

# Compare names within each state
name_comparison <- candidate_names %>%
  inner_join(
    finance_government_names,
    by = c("state_fips" = "fips_state"),
    relationship = "many-to-many"
  ) %>%
  mutate(
    name_distance = mapply(
      function(x, y) {
        as.numeric(adist(x, y))
      },
      clean_name.x,
      clean_name.y
    )
  ) %>%
  group_by(candidate_name) %>%
  slice_min(
    order_by = name_distance,
    n = 3,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    candidate_name,
    candidate_name_clean = clean_name.x,
    finance_ID = ID,
    finance_name = government_name,
    finance_name_clean = clean_name.y,
    name_distance
  ) %>%
  arrange(candidate_name, name_distance)

name_comparison

name_comparison %>%
  group_by(candidate_name) %>%
  summarise(
    closest_finance_name = first(finance_name),
    closest_distance = first(name_distance),
    .groups = "drop"
  ) %>%
  arrange(desc(closest_distance))

# creating a reduced sample based on the 20 cities not having 2008-2012 finance info 
candidate_cities_423 <- candidate_2008_check %>%
  filter(has_finance_2008)

candidate_cities_423 %>%
  summarise(
    total_cities = n(),
    unique_cities = n_distinct(GEOID),
    missing_finance = sum(!has_finance_2008),
    missing_acs = sum(!has_acs_2008)
  )

saveRDS(
  candidate_cities_423,
  "data/social_services/cleaned/candidate_cities_423.rds"
)

# joining the 2008 finance data to the city sample 
finance_2008_geoid <- finance_2008_crosswalk_check %>%
  filter(!is.na(place_geoid)) %>%
  distinct(place_geoid, .keep_all = TRUE) %>%
  rename(GEOID = place_geoid)

candidate_finance_2008 <- candidate_cities_423 %>%
  left_join(
    finance_2008_geoid,
    by = "GEOID"
  )

candidate_finance_2008 %>%
  summarise(
    total_cities = n(),
    unique_cities = n_distinct(GEOID),
    missing_finance_totals = sum(is.na(Public_Welfare_Total)),
    missing_housing_totals = sum(is.na(Housing_Community_Total)),
    missing_health_totals = sum(is.na(Health_Total))
  )

# 2008 ACS data 
acs_2008 <- acs_matched %>%
  filter(year == 2008) %>%
  select(
    GEOID,
    NAME,
    populationE,
    populationM,
    poverty_universeE,
    below_povertyE,
    poverty_rate
  )

candidate_full_2008 <- candidate_finance_2008 %>%
  left_join(
    acs_2008,
    by = "GEOID"
  )

candidate_full_2008 %>%
  summarise(
    total_cities = n(),
    unique_cities = n_distinct(GEOID),
    missing_population = sum(is.na(populationE)),
    missing_poverty_rate = sum(is.na(poverty_rate)),
    missing_welfare = sum(is.na(Public_Welfare_Total)),
    missing_housing = sum(is.na(Housing_Community_Total)),
    missing_health = sum(is.na(Health_Total))
  )

# 2009

# Read 2009 finance files
finance_2009_a <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin09a.Txt",
  show_col_types = FALSE
)

finance_2009_b <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin09b.Txt",
  show_col_types = FALSE
)

finance_2009_c <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin09c.Txt",
  show_col_types = FALSE
)

dim(finance_2009_a)
dim(finance_2009_b)
dim(finance_2009_c)

table(finance_2009_a$Year4, useNA = "ifany")

head(finance_2009_a$ID)

# 2010
finance_2010_a <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin10a.Txt",
  show_col_types = FALSE
)

finance_2010_b <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin10b.Txt",
  show_col_types = FALSE
)

finance_2010_c <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin10c.Txt",
  show_col_types = FALSE
)

dim(finance_2010_a)
dim(finance_2010_b)
dim(finance_2010_c)

table(finance_2010_a$Year4, useNA = "ifany")

head(finance_2010_a$ID)

# 2011
finance_2011_a <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin11a.Txt",
  show_col_types = FALSE
)

finance_2011_b <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin11b.Txt",
  show_col_types = FALSE
)

finance_2011_c <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin11c.Txt",
  show_col_types = FALSE
)

dim(finance_2011_a)
dim(finance_2011_b)
dim(finance_2011_c)

table(finance_2011_a$Year4, useNA = "ifany")

head(finance_2011_a$ID)

# 2012
finance_2012_a <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin12a.Txt",
  show_col_types = FALSE
)

finance_2012_b <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin12b.Txt",
  show_col_types = FALSE
)

finance_2012_c <- readr::read_csv(
  "data/social_services/raw/census_finances/extracted/IndFin12c.Txt",
  show_col_types = FALSE
)

dim(finance_2012_a)
dim(finance_2012_b)
dim(finance_2012_c)

table(finance_2012_a$Year4, useNA = "ifany")

head(finance_2012_a$ID)

# theres different row counts
# Compare record counts and unique government IDs
data.frame(
  File = c("A", "B", "C"),
  Total_Rows = c(
    nrow(finance_2012_a),
    nrow(finance_2012_b),
    nrow(finance_2012_c)
  ),
  Unique_IDs = c(
    n_distinct(finance_2012_a$ID),
    n_distinct(finance_2012_b$ID),
    n_distinct(finance_2012_c$ID)
  ),
  Duplicate_IDs = c(
    sum(duplicated(finance_2012_a$ID)),
    sum(duplicated(finance_2012_b$ID)),
    sum(duplicated(finance_2012_c$ID))
  )
)

table(finance_2012_a$`Type Code`, useNA = "ifany")
table(finance_2012_b$`Type Code`, useNA = "ifany")
table(finance_2012_c$`Type Code`, useNA = "ifany")

length(setdiff(finance_2012_b$ID, finance_2012_a$ID))
length(setdiff(finance_2012_a$ID, finance_2012_b$ID))

names(finance_2012_b)[1:15]
names(finance_2012_c)[1:15]

head(finance_2012_b$ID)
head(finance_2012_c$ID)

length(setdiff(finance_2012_b$ID, finance_2012_c$ID))
length(setdiff(finance_2012_c$ID, finance_2012_b$ID))

# Compare the number of columns in each year's File B
sapply(
  list(
    finance_2008_b,
    finance_2009_b,
    finance_2010_b,
    finance_2011_b,
    finance_2012_b
  ),
  ncol
)

all(
  names(finance_2008_b) == names(finance_2009_b)
)

all(
  names(finance_2008_b) == names(finance_2010_b)
)

all(
  names(finance_2008_b) == names(finance_2011_b)
)

all(
  names(finance_2008_b) == names(finance_2012_b)
)

# Search File B for relevant expenditure variables
grep(
  "Public Welf|Hous.*Com|Health",
  names(finance_2008_b),
  value = TRUE,
  ignore.case = TRUE
)

grep(
  "Public Welf",
  names(finance_2008_b),
  value = TRUE,
  ignore.case = TRUE
)

grep(
  "Health|Hous & Com",
  names(finance_2008_b),
  value = TRUE,
  ignore.case = TRUE
)

finance_b_years <- list(
  finance_2008_b,
  finance_2009_b,
  finance_2010_b,
  finance_2011_b,
  finance_2012_b
)

# Variables to retain
social_service_variables <- c(
  "ID",
  "Year4",
  "Health-Total Expend",
  "Health-Direct Expend",
  "Health-Capital Outlay",
  "Health-Construction",
  "Health-IG To State",
  "Health-IG-Local Govts",
  "Hous & Com-Total Exp",
  "Hous & Com-Direct Exp",
  "Hous & Com-Cap Outlay",
  "Hous & Com-Construct",
  "Hous & Com-IG To State",
  "Hous & Com-IG-Loc Govts",
  "Public Welf-Total Exp",
  "Public Welf-Direct Exp",
  "Public Welf-Cash Asst",
  "Public Welf-Cap Outlay",
  "Public Welf-Construct"
)

# Extract and combine all five years
social_services_2008_2012_raw <- bind_rows(
  lapply(finance_b_years, function(df) {
    df %>%
      select(all_of(social_service_variables))
  })
)

dim(social_services_2008_2012_raw)

table(
  social_services_2008_2012_raw$Year4,
  useNA = "ifany"
)

head(social_services_2008_2012_raw)

# how many candidate cities appear each year
candidate_finance_ids <- candidate_cities_423 %>%
  left_join(
    place_crosswalk %>%
      select(govs_id_14, govs_id) %>%
      distinct(),
    by = c("ID" = "govs_id_14")
  )

candidate_finance_ids %>%
  summarise(
    total_cities = n(),
    matched_finance_IDs = sum(!is.na(govs_id)),
    missing_finance_IDs = sum(is.na(govs_id)),
    unique_finance_IDs = n_distinct(govs_id, na.rm = TRUE)
  )

# annual coverage for the cities
sample_year_coverage <- candidate_finance_ids %>%
  select(ID, government_name, govs_id) %>%
  inner_join(
    social_services_2008_2012_raw %>%
      select(ID, Year4) %>%
      distinct(),
    by = c("govs_id" = "ID")
  ) %>%
  count(Year4, name = "cities_present")

sample_year_coverage

sample_missing_cities <- candidate_finance_ids %>%
  select(ID, government_name, govs_id) %>%
  crossing(Year4 = 2008:2012) %>%
  anti_join(
    social_services_2008_2012_raw %>%
      select(ID, Year4) %>%
      distinct(),
    by = c("govs_id" = "ID", "Year4")
  )

sample_missing_cities %>%
  count(Year4, name = "missing_cities")

# building teh 2008-2012 panel for teh candidate cities
social_services_panel_2008_2012 <- candidate_finance_ids %>%
  select(
    ID,
    government_name,
    state_fips,
    place_fips,
    GEOID,
    govs_id
  ) %>%
  inner_join(
    social_services_2008_2012_raw,
    by = c("govs_id" = "ID")
  )

dim(social_services_panel_2008_2012)

social_services_panel_2008_2012 %>%
  count(Year4)

social_services_panel_2008_2012 %>%
  summarise(
    total_records = n(),
    unique_cities = n_distinct(GEOID),
    unique_years = n_distinct(Year4),
    missing_finance_IDs = sum(is.na(govs_id))
  )

social_services_panel_2008_2012 %>%
  count(GEOID, Year4) %>%
  filter(n > 1)

social_services_panel_2008_2012 %>%
  summarise(
    across(
      where(is.numeric),
      ~ sum(is.na(.)),
      .names = "missing_{.col}"
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_count"
  )

social_services_panel_2008_2012 %>%
  summarise(
    across(
      -c(ID, government_name, state_fips, place_fips, GEOID, govs_id, Year4),
      list(
        zeros = ~ sum(. == 0, na.rm = TRUE),
        minimum = ~ min(., na.rm = TRUE),
        median = ~ median(., na.rm = TRUE),
        maximum = ~ max(., na.rm = TRUE)
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.+)_(zeros|minimum|median|maximum)"
  )

social_services_panel_2008_2012 %>%
  group_by(Year4) %>%
  summarise(
    across(
      c(
        `Health-Total Expend`,
        `Hous & Com-Total Exp`,
        `Public Welf-Total Exp`
      ),
      ~ sum(. == 0, na.rm = TRUE)
    ),
    .groups = "drop"
  )

# cities reporting 0 public welfare spending 
public_welfare_zero_patterns <- social_services_panel_2008_2012 %>%
  mutate(
    zero_public_welfare = `Public Welf-Total Exp` == 0
  ) %>%
  group_by(GEOID, government_name) %>%
  summarise(
    years_zero = sum(zero_public_welfare),
    .groups = "drop"
  )

public_welfare_zero_patterns %>%
  count(years_zero, name = "number_of_cities")

# how do they compare in health and housing expenditures
public_welfare_comparison <- social_services_panel_2008_2012 %>%
  left_join(
    public_welfare_zero_patterns %>%
      select(GEOID, years_zero),
    by = "GEOID"
  ) %>%
  mutate(
    welfare_group = if_else(
      years_zero == 5,
      "Zero in all five years",
      "Reported spending at least once"
    )
  ) %>%
  group_by(welfare_group) %>%
  summarise(
    cities = n_distinct(GEOID),
    median_health = median(`Health-Total Expend`, na.rm = TRUE),
    median_housing = median(`Hous & Com-Total Exp`, na.rm = TRUE),
    median_welfare = median(`Public Welf-Total Exp`, na.rm = TRUE),
    .groups = "drop"
  )

public_welfare_comparison

# is this related to population 
names(acs_matched)

acs_matched %>%
  count(year, name = "records_per_year")

acs_matched %>%
  summarise(
    total_records = n(),
    unique_cities = n_distinct(GEOID),
    unique_years = n_distinct(year),
    missing_population = sum(is.na(populationE))
  )

# are any candidate cities missing
acs_sample_coverage <- candidate_cities_423 %>%
  select(GEOID, government_name) %>%
  inner_join(
    acs_matched %>%
      filter(year %in% 2008:2012) %>%
      select(GEOID, year, populationE, poverty_rate),
    by = "GEOID"
  ) %>%
  count(year, name = "cities_present")

acs_sample_coverage

# joining the ACS and finance panel 
social_services_acs_panel <- social_services_panel_2008_2012 %>%
  left_join(
    acs_matched %>%
      filter(year %in% 2008:2012) %>%
      select(
        GEOID,
        year,
        populationE,
        populationM,
        poverty_universeE,
        below_povertyE,
        poverty_rate
      ),
    by = c("GEOID" = "GEOID", "Year4" = "year")
  )

social_services_acs_panel %>%
  summarise(
    total_records = n(),
    unique_cities = n_distinct(GEOID),
    unique_years = n_distinct(Year4),
    missing_population = sum(is.na(populationE)),
    missing_poverty = sum(is.na(poverty_rate))
  )

# calculating per-capita expenditures 
social_services_per_capita <- social_services_acs_panel %>%
  mutate(
    health_per_capita =
      (`Health-Total Expend` * 1000) / populationE,
    
    housing_per_capita =
      (`Hous & Com-Total Exp` * 1000) / populationE,
    
    public_welfare_per_capita =
      (`Public Welf-Total Exp` * 1000) / populationE
  )

social_services_per_capita %>%
  summarise(
    across(
      c(
        health_per_capita,
        housing_per_capita,
        public_welfare_per_capita
      ),
      list(
        minimum = ~ min(., na.rm = TRUE),
        median = ~ median(., na.rm = TRUE),
        mean = ~ mean(., na.rm = TRUE),
        maximum = ~ max(., na.rm = TRUE)
      )
    )
  )

social_services_acs_panel %>%
  summarise(
    minimum_poverty = min(poverty_rate, na.rm = TRUE),
    median_poverty = median(poverty_rate, na.rm = TRUE),
    mean_poverty = mean(poverty_rate, na.rm = TRUE),
    maximum_poverty = max(poverty_rate, na.rm = TRUE)
  )

# examine poverty over time 
poverty_by_year <- social_services_acs_panel %>%
  group_by(Year4) %>%
  summarise(
    mean_poverty = mean(poverty_rate, na.rm = TRUE),
    median_poverty = median(poverty_rate, na.rm = TRUE),
    .groups = "drop"
  )

poverty_by_year

# did spending change with poverty
spending_by_year <- social_services_per_capita %>%
  group_by(Year4) %>%
  summarise(
    health_mean = mean(health_per_capita, na.rm = TRUE),
    health_median = median(health_per_capita, na.rm = TRUE),
    
    housing_mean = mean(housing_per_capita, na.rm = TRUE),
    housing_median = median(housing_per_capita, na.rm = TRUE),
    
    welfare_mean = mean(public_welfare_per_capita, na.rm = TRUE),
    welfare_median = median(public_welfare_per_capita, na.rm = TRUE),
    
    .groups = "drop"
  )

spending_by_year

glimpse(cpi_data)

# inflation 
cpi_data %>%
  filter(Year >= 2008, Year <= 2018) %>%
  select(Year, C_CPI_U)

social_services_real <- social_services_per_capita %>%
  left_join(
    cpi_data %>%
      select(Year, C_CPI_U),
    by = c("Year4" = "Year")
  ) %>%
  mutate(
    inflation_factor = 106.0 / C_CPI_U,
    
    health_per_capita_2018 =
      health_per_capita * inflation_factor,
    
    housing_per_capita_2018 =
      housing_per_capita * inflation_factor,
    
    public_welfare_per_capita_2018 =
      public_welfare_per_capita * inflation_factor
  )

social_services_real %>%
  select(
    Year4,
    C_CPI_U,
    inflation_factor,
    health_per_capita,
    health_per_capita_2018,
    housing_per_capita,
    housing_per_capita_2018,
    public_welfare_per_capita,
    public_welfare_per_capita_2018
  ) %>%
  head(10)

# making sure all the records remain intact 
social_services_real %>%
  summarise(
    total_records = n(),
    unique_cities = n_distinct(GEOID),
    unique_years = n_distinct(Year4),
    missing_CPI = sum(is.na(C_CPI_U)),
    missing_inflation_factor = sum(is.na(inflation_factor)),
    missing_health = sum(is.na(health_per_capita_2018)),
    missing_housing = sum(is.na(housing_per_capita_2018)),
    missing_welfare = sum(is.na(public_welfare_per_capita_2018))
  )

# inflation adjusted spending trends
spending_real_by_year <- social_services_real %>%
  group_by(Year4) %>%
  summarise(
    health_mean_2018 = mean(health_per_capita_2018, na.rm = TRUE),
    health_median_2018 = median(health_per_capita_2018, na.rm = TRUE),
    
    housing_mean_2018 = mean(housing_per_capita_2018, na.rm = TRUE),
    housing_median_2018 = median(housing_per_capita_2018, na.rm = TRUE),
    
    welfare_mean_2018 = mean(public_welfare_per_capita_2018, na.rm = TRUE),
    welfare_median_2018 = median(public_welfare_per_capita_2018, na.rm = TRUE),
    
    .groups = "drop"
  )

spending_real_by_year

# correlation between poverty and spending 
# pearson
poverty_spending_correlations <- social_services_real %>%
  summarise(
    health_correlation = cor(
      poverty_rate,
      health_per_capita_2018,
      method = "pearson"
    ),
    
    housing_correlation = cor(
      poverty_rate,
      housing_per_capita_2018,
      method = "pearson"
    ),
    
    welfare_correlation = cor(
      poverty_rate,
      public_welfare_per_capita_2018,
      method = "pearson"
    )
  )

poverty_spending_correlations

# spearman
poverty_spending_spearman <- social_services_real %>%
  summarise(
    health_spearman = cor(
      poverty_rate,
      health_per_capita_2018,
      method = "spearman"
    ),
    
    housing_spearman = cor(
      poverty_rate,
      housing_per_capita_2018,
      method = "spearman"
    ),
    
    welfare_spearman = cor(
      poverty_rate,
      public_welfare_per_capita_2018,
      method = "spearman"
    )
  )

poverty_spending_spearman

# relationship between cities
city_level_social_services <- social_services_real %>%
  group_by(GEOID, government_name) %>%
  summarise(
    mean_poverty_rate = mean(poverty_rate, na.rm = TRUE),
    
    mean_health_per_capita =
      mean(health_per_capita_2018, na.rm = TRUE),
    
    mean_housing_per_capita =
      mean(housing_per_capita_2018, na.rm = TRUE),
    
    mean_welfare_per_capita =
      mean(public_welfare_per_capita_2018, na.rm = TRUE),
    
    .groups = "drop"
  )

dim(city_level_social_services)

# city level correlations
city_level_correlations <- city_level_social_services %>%
  summarise(
    health_pearson = cor(
      mean_poverty_rate,
      mean_health_per_capita,
      method = "pearson"
    ),
    
    housing_pearson = cor(
      mean_poverty_rate,
      mean_housing_per_capita,
      method = "pearson"
    ),
    
    welfare_pearson = cor(
      mean_poverty_rate,
      mean_welfare_per_capita,
      method = "pearson"
    ),
    
    health_spearman = cor(
      mean_poverty_rate,
      mean_health_per_capita,
      method = "spearman"
    ),
    
    housing_spearman = cor(
      mean_poverty_rate,
      mean_housing_per_capita,
      method = "spearman"
    ),
    
    welfare_spearman = cor(
      mean_poverty_rate,
      mean_welfare_per_capita,
      method = "spearman"
    )
  )

city_level_correlations

# plotting it 
ggplot(
  city_level_social_services,
  aes(
    x = mean_poverty_rate,
    y = mean_housing_per_capita
  )
) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess", se = TRUE) +
  labs(
    title = "Poverty and Municipal Housing Spending",
    subtitle = "Average 2008–2012 values across 423 cities",
    x = "Average poverty rate (%)",
    y = "Average housing spending per capita (2018 dollars)"
  ) +
  theme_minimal()

# 2015 social service data
if (!requireNamespace("pdftools", quietly = TRUE)) {
  install.packages("pdftools")
}

# Read the technical documentation
tech_doc <- pdftools::pdf_text(
  "data/social_services/raw/census_finances/extracted/2015/2015 S&L Indiv Unit Data File Tech Doc.pdf"
)

# Check how many pages it contains
length(tech_doc)

# Display the first page
cat(tech_doc[1])

# Define the 2015 finance file path
finance_2015_file <- file.path(
  finance_2015_folder,
  "2015FinEstDAT_08172017modp_pu.txt"
)

# Read the first 10 raw records
raw_2015_preview <- readLines(
  finance_2015_file,
  n = 10
)

# Display records
raw_2015_preview

# Check record lengths
nchar(raw_2015_preview)

# import 2015
finance_2015 <- readr::read_fwf(
  finance_2015_file,
  col_positions = readr::fwf_positions(
    start = c(1, 15, 18, 30, 34),
    end   = c(14, 17, 29, 33, 34),
    col_names = c(
      "ID",
      "item_code",
      "amount",
      "year",
      "flag"
    )
  ),
  col_types = readr::cols(
    ID = readr::col_character(),
    item_code = readr::col_character(),
    amount = readr::col_double(),
    year = readr::col_character(),
    flag = readr::col_character()
  ),
  trim_ws = TRUE
)

dim(finance_2015)

glimpse(finance_2015)

table(finance_2015$year, useNA = "ifany")

table(finance_2015$flag, useNA = "ifany")

# inspect government ID files
gid_2015_file <- file.path(
  finance_2015_folder,
  "Fin_GID_2015.txt"
)

# Preview the first 10 records
gid_2015_preview <- readLines(
  gid_2015_file,
  n = 10
)

gid_2015_preview

# Check record lengths
nchar(gid_2015_preview)

# inspect the ID file documentation 
# Extract text from the 2015 technical documentation
tech_doc_text <- pdftools::pdf_text(
  file.path(
    finance_2015_folder,
    "2015 S&L Indiv Unit Data File Tech Doc.pdf"
  )
)

# Find references to the government identification file
grep(
  "Government Identification|GID|Identification File|record layout",
  tech_doc_text,
  ignore.case = TRUE,
  value = TRUE
)

#import the GID files
gid_2015 <- readr::read_fwf(
  gid_2015_file,
  col_positions = readr::fwf_positions(
    start = c(1, 15, 79, 114, 116, 119, 124, 133, 135, 142, 144, 146, 148, 152),
    end   = c(14, 78, 113, 115, 118, 123, 132, 134, 141, 143, 145, 147, 151, 153),
    col_names = c(
      "ID",
      "government_name",
      "county_name",
      "state_fips",
      "county_fips",
      "place_fips",
      "population",
      "population_year",
      "enrollment",
      "enrollment_year",
      "function_code",
      "school_level_code",
      "fiscal_year_ending",
      "survey_year"
    )
  ),
  col_types = readr::cols(
    ID = readr::col_character(),
    government_name = readr::col_character(),
    county_name = readr::col_character(),
    state_fips = readr::col_character(),
    county_fips = readr::col_character(),
    place_fips = readr::col_character(),
    population = readr::col_double(),
    population_year = readr::col_character(),
    enrollment = readr::col_double(),
    enrollment_year = readr::col_character(),
    function_code = readr::col_character(),
    school_level_code = readr::col_character(),
    fiscal_year_ending = readr::col_character(),
    survey_year = readr::col_character()
  ),
  trim_ws = TRUE
)

dim(gid_2015)
dplyr::glimpse(gid_2015)

# Check for duplicate government IDs in the GID file
gid_2015 %>%
  count(ID) %>%
  filter(n > 1)

# Check whether every finance ID appears in the GID file
finance_2015 %>%
  distinct(ID) %>%
  anti_join(gid_2015 %>% distinct(ID), by = "ID") %>%
  nrow()

# Check whether every GID ID appears in the finance file
gid_2015 %>%
  distinct(ID) %>%
  anti_join(finance_2015 %>% distinct(ID), by = "ID") %>%
  nrow()

# creating a seperate joined dataset
finance_2015_joined <- finance_2015 %>%
  left_join(
    gid_2015,
    by = "ID"
  )

dim(finance_2015_joined)

finance_2015_joined %>%
  summarise(
    total_records = n(),
    missing_government_names = sum(is.na(government_name)),
    missing_population = sum(is.na(population)),
    unique_governments = n_distinct(ID)
  )

# 2016
candidate_2016_id_check <- candidate_full_2008 %>%
  select(GEOID, government_name.x, ID.x) %>%
  left_join(
    government_ids_2016 %>%
      select(ID, Government_Name, Population),
    by = c("ID.x" = "ID")
  )

candidate_2016_id_check %>%
  summarise(
    candidate_cities = n(),
    matched_2016_ids = sum(!is.na(Government_Name)),
    unmatched_2016_ids = sum(is.na(Government_Name))
  )

candidate_2016_id_check %>%
  filter(is.na(Government_Name)) %>%
  select(GEOID, government_name.x, ID.x) %>%
  arrange(government_name.x) %>%
  print(n = 60)

candidate_2016_name_check <- candidate_full_2008 %>%
  mutate(State_FIPS = substr(GEOID, 1, 2)) %>%
  left_join(
    government_ids_2016 %>%
      select(State_FIPS, Government_Name, ID, Population),
    by = c(
      "State_FIPS",
      "government_name.x" = "Government_Name"
    )
  )

candidate_2016_name_check %>%
  summarise(
    original_candidates = n_distinct(GEOID),
    matched_by_name_and_state = n_distinct(GEOID[!is.na(ID)]),
    unmatched_by_name_and_state = n_distinct(GEOID[is.na(ID)])
  )

# only 365 remain
candidate_365 <- candidate_2016_id_check %>%
  filter(!is.na(Government_Name))

candidate_365 %>%
  summarise(
    total_cities = n(),
    unique_cities = n_distinct(GEOID),
    missing_2016_population = sum(is.na(Population))
  )

dim(candidate_365)

candidate_365 %>%
  summarise(
    total_cities = n(),
    unique_cities = n_distinct(GEOID),
    missing_2016_population = sum(is.na(Population))
  )

# which have finance records
candidate_2016_finance_check <- candidate_365 %>%
  left_join(
    finance_2016 %>%
      distinct(ID) %>%
      mutate(has_finance_2016 = TRUE),
    by = c("ID.x" = "ID")
  ) %>%
  mutate(
    has_finance_2016 = coalesce(has_finance_2016, FALSE)
  )

candidate_2016_finance_check %>%
  summarise(
    total_cities = n(),
    cities_with_finance = sum(has_finance_2016),
    cities_without_finance = sum(!has_finance_2016)
  )

finance_2016 %>%
  count(Item_Code, sort = TRUE) %>%
  print(n = Inf)

# category coverage across the cities
category_codes_2016 <- finance_2016 %>%
  group_by(ID) %>%
  summarise(
    has_housing_2016 = any(Item_Code %in% c("E50", "F50", "G50")),
    has_welfare_2016 = any(Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    )),
    has_health_2016 = any(Item_Code %in% c(
      "E32", "E36", "F32", "F36", "G32", "G36"
    )),
    .groups = "drop"
  )

candidate_2016_category_coverage <- candidate_365 %>%
  left_join(category_codes_2016, by = c("ID.x" = "ID")) %>%
  mutate(
    across(
      starts_with("has_"),
      ~ coalesce(.x, FALSE)
    )
  )

candidate_2016_category_coverage %>%
  summarise(
    total_cities = n(),
    housing_cities = sum(has_housing_2016),
    welfare_cities = sum(has_welfare_2016),
    health_cities = sum(has_health_2016)
  )

# inspect public welfare codes
welfare_code_coverage_2016 <- finance_2016 %>%
  filter(Item_Code %in% c(
    "E74", "E75", "E77", "E79",
    "F77", "F79", "G77", "G79",
    "J67", "J68"
  )) %>%
  inner_join(
    candidate_365 %>% select(ID.x),
    by = c("ID" = "ID.x")
  ) %>%
  group_by(Item_Code) %>%
  summarise(
    cities_reporting = n_distinct(ID),
    records = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(cities_reporting))

welfare_code_coverage_2016

finance_2016 %>%
  filter(
    Item_Code == "E79",
    ID %in% candidate_365$ID.x
  ) %>%
  summarise(
    records = n(),
    positive_amounts = sum(Amount > 0, na.rm = TRUE),
    zero_amounts = sum(Amount == 0, na.rm = TRUE),
    negative_amounts = sum(Amount < 0, na.rm = TRUE),
    missing_amounts = sum(is.na(Amount))
  )

finance_2016 %>%
  filter(
    Item_Code == "E79",
    ID %in% candidate_365$ID.x
  ) %>%
  count(Flag, sort = TRUE)

finance_2016 %>%
  filter(
    Item_Code == "E79",
    ID %in% candidate_365$ID.x,
    Flag == "S"
  ) %>%
  select(ID, Amount, Year, Flag)

candidate_365 %>%
  filter(ID.x %in% c(
    "05203800100000",
    "25202500400000",
    "47212200100000"
  )) %>%
  select(ID.x, government_name.x, Government_Name, GEOID)

# housing expenditure
finance_2016 %>%
  filter(
    Item_Code %in% c("E50", "F50", "G50"),
    ID %in% candidate_365$ID.x
  ) %>%
  count(Item_Code, Flag, sort = TRUE)

finance_2016 %>%
  filter(
    Item_Code %in% c("E32", "E36", "F32", "F36", "G32", "G36"),
    ID %in% candidate_365$ID.x
  ) %>%
  count(Item_Code, Flag, sort = TRUE)

# compare unique city coverage 
finance_2016 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Flag %in% c("R", "I")
  ) %>%
  group_by(ID) %>%
  summarise(
    housing = any(Item_Code %in% c("E50", "F50", "G50")),
    health = any(Item_Code %in% c("E32", "F32", "G32")),
    hospitals = any(Item_Code %in% c("E36", "F36", "G36")),
    welfare = any(Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    )),
    .groups = "drop"
  ) %>%
  summarise(
    housing_cities = sum(housing),
    health_cities = sum(health),
    hospital_cities = sum(hospitals),
    welfare_cities = sum(welfare)
  )

finance_2016 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    Flag %in% c("R", "I")
  ) %>%
  group_by(Item_Code) %>%
  summarise(
    cities = n_distinct(ID),
    .groups = "drop"
  ) %>%
  arrange(desc(cities))

# is the coverage pattern consistent
candidate_2016_category_coverage %>%
  mutate(
    usable_welfare = ID.x %in% (
      finance_2016 %>%
        filter(
          Item_Code %in% c(
            "E74", "E75", "E77", "E79",
            "F77", "F79", "G77", "G79",
            "J67", "J68"
          ),
          Flag %in% c("R", "I")
        ) %>%
        distinct(ID) %>%
        pull(ID)
    ),
    usable_housing = ID.x %in% (
      finance_2016 %>%
        filter(
          Item_Code %in% c("E50", "F50", "G50"),
          Flag %in% c("R", "I")
        ) %>%
        distinct(ID) %>%
        pull(ID)
    ),
    usable_health = ID.x %in% (
      finance_2016 %>%
        filter(
          Item_Code %in% c("E32", "F32", "G32"),
          Flag %in% c("R", "I")
        ) %>%
        distinct(ID) %>%
        pull(ID)
    )
  ) %>%
  count(usable_housing, usable_health, usable_welfare)

welfare_2013_ids <- finance_2013 %>%
  filter(
    ID %in% candidate_365$ID.x,
    item_code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    flag %in% c("R", "I")
  ) %>%
  distinct(ID)

welfare_2016_ids <- finance_2016 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    Flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    welfare_2013 = ID.x %in% welfare_2013_ids$ID,
    welfare_2016 = ID.x %in% welfare_2016_ids$ID
  ) %>%
  count(welfare_2013, welfare_2016)


housing_2013_ids <- finance_2013 %>%
  filter(
    ID %in% candidate_365$ID.x,
    item_code %in% c("E50", "F50", "G50"),
    flag %in% c("R", "I")
  ) %>%
  distinct(ID)

housing_2016_ids <- finance_2016 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code %in% c("E50", "F50", "G50"),
    Flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    housing_2013 = ID.x %in% housing_2013_ids$ID,
    housing_2016 = ID.x %in% housing_2016_ids$ID
  ) %>%
  count(housing_2013, housing_2016)

health_2013_ids <- finance_2013 %>%
  filter(
    ID %in% candidate_365$ID.x,
    item_code %in% c("E32", "F32", "G32"),
    flag %in% c("R", "I")
  ) %>%
  distinct(ID)

health_2016_ids <- finance_2016 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code %in% c("E32", "F32", "G32"),
    Flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    health_2013 = ID.x %in% health_2013_ids$ID,
    health_2016 = ID.x %in% health_2016_ids$ID
  ) %>%
  count(health_2013, health_2016)

welfare_2014_ids <- finance_2014 %>%
  filter(
    ID %in% candidate_365$ID.x,
    item_code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    welfare_2013 = ID.x %in% welfare_2013_ids$ID,
    welfare_2014 = ID.x %in% welfare_2014_ids$ID,
    welfare_2016 = ID.x %in% welfare_2016_ids$ID
  ) %>%
  count(welfare_2013, welfare_2014, welfare_2016)

welfare_2015_ids <- finance_2015 %>%
  filter(
    ID %in% candidate_365$ID.x,
    item_code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    welfare_2013 = ID.x %in% welfare_2013_ids$ID,
    welfare_2014 = ID.x %in% welfare_2014_ids$ID,
    welfare_2015 = ID.x %in% welfare_2015_ids$ID,
    welfare_2016 = ID.x %in% welfare_2016_ids$ID
  ) %>%
  count(
    welfare_2013,
    welfare_2014,
    welfare_2015,
    welfare_2016
  )

welfare_2018_ids <- finance_2018 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    Flag %in% c("R", "I")
  ) %>%
  distinct(ID)

candidate_365 %>%
  transmute(
    ID = ID.x,
    welfare_2013 = ID.x %in% welfare_2013_ids$ID,
    welfare_2014 = ID.x %in% welfare_2014_ids$ID,
    welfare_2015 = ID.x %in% welfare_2015_ids$ID,
    welfare_2016 = ID.x %in% welfare_2016_ids$ID,
    welfare_2018 = ID.x %in% welfare_2018_ids$ID
  ) %>%
  count(
    welfare_2013,
    welfare_2014,
    welfare_2015,
    welfare_2016,
    welfare_2018
  )

# running 2018 codes list 
finance_2018 %>%
  count(Item_Code, sort = TRUE) %>%
  print(n = 100)

finance_2018 %>%
  filter(
    ID %in% candidate_365$ID.x,
    Item_Code == "E79"
  ) %>%
  count(Flag, sort = TRUE)

candidate_365 %>%
  summarise(
    candidate_cities = n(),
    matching_2018_ids = sum(ID.x %in% unique(finance_2018$ID)),
    unmatched_2018_ids = sum(!ID.x %in% unique(finance_2018$ID))
  )

list(
  candidate_2016_IDs = head(candidate_365$ID.x, 10),
  finance_2018_IDs = head(unique(finance_2018$ID), 10),
  candidate_ID_lengths = table(nchar(candidate_365$ID.x)),
  finance_2018_ID_lengths = table(nchar(unique(finance_2018$ID)))
)

ls(pattern = "government|gid|2018")

candidate_365 %>%
  left_join(
    government_ids_2016 %>%
      select(ID, Government_Name, State_FIPS, Place_FIPS),
    by = c("ID.x" = "ID")
  ) %>%
  mutate(FIPS_Place = paste0(State_FIPS, Place_FIPS)) %>%
  summarise(
    candidates = n(),
    missing_state_fips = sum(is.na(State_FIPS)),
    missing_place_fips = sum(is.na(Place_FIPS)),
    unique_fips = n_distinct(FIPS_Place, na.rm = TRUE)
  )

# build the crosswalk
candidate_365 %>%
  left_join(
    government_ids_2016 %>%
      select(ID, Government_Name, State_FIPS, Place_FIPS),
    by = c("ID.x" = "ID")
  ) %>%
  mutate(FIPS_Place_2016 = paste0(State_FIPS, Place_FIPS)) %>%
  select(government_name.x, State_FIPS, Place_FIPS, FIPS_Place_2016) %>%
  head(10)

government_ids_2018 %>%
  filter(FIPS_Place != "99003") %>%
  select(Government_Name, FIPS_Place, ID) %>%
  head(10)

candidate_365 %>%
  left_join(
    government_ids_2016 %>%
      select(ID, State_FIPS, County_FIPS, Place_FIPS),
    by = c("ID.x" = "ID")
  ) %>%
  select(
    government_name.x,
    State_FIPS,
    County_FIPS,
    Place_FIPS
  ) %>%
  head(15)

candidate_crosswalk_2018 <- candidate_365 %>%
  left_join(
    government_ids_2016 %>%
      select(ID, State_FIPS, Place_FIPS),
    by = c("ID.x" = "ID")
  ) %>%
  mutate(FIPS_key = paste0(State_FIPS, Place_FIPS)) %>%
  left_join(
    government_ids_2018 %>%
      mutate(FIPS_key = paste0(substr(ID, 1, 2), FIPS_Place)) %>%
      select(
        FIPS_key,
        ID_2018 = ID,
        Government_Name_2018 = Government_Name
      ),
    by = "FIPS_key"
  )

candidate_crosswalk_2018 %>%
  summarise(
    candidate_cities = n(),
    matched_2018 = sum(!is.na(ID_2018)),
    unmatched_2018 = sum(is.na(ID_2018))
  )

candidate_crosswalk_2018 %>%
  count(FIPS_key) %>%
  count(n, name = "number_of_candidates")

# 2016 and 2018 welfare comparision 
finance_2018 %>%
  filter(
    ID %in% candidate_crosswalk_2018$ID_2018,
    Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    )
  ) %>%
  count(Item_Code, Flag, sort = TRUE)

welfare_2018_cities <- finance_2018 %>%
  filter(
    ID %in% candidate_crosswalk_2018$ID_2018,
    Item_Code %in% c(
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    ),
    Flag %in% c("R", "I")
  ) %>%
  distinct(ID)

nrow(welfare_2018_cities)

# comparision of 5 years (exclusing 2017)
welfare_coverage_5yr <- candidate_crosswalk_2018 %>%
  mutate(
    year2013 = ID.x %in% welfare_2013_ids$ID,
    year2014 = ID.x %in% welfare_2014_ids$ID,
    year2015 = ID.x %in% welfare_2015_ids$ID,
    year2016 = ID.x %in% welfare_2016_ids$ID,
    year2018 = ID_2018 %in% welfare_2018_ids
  )

welfare_coverage_5yr %>%
  count(year2013, year2014, year2015, year2016, year2018) %>%
  arrange(desc(n))

welfare_consistent_77 <- welfare_coverage_5yr %>%
  filter(
    year2013,
    year2014,
    year2015,
    year2016,
    year2018
  )

nrow(welfare_consistent_77)

head(
  welfare_consistent_77 %>%
    select(GEOID, government_name.x, ID.x, ID_2018),
  10
)

# 2017
list(
  government_ids_2017 = readLines(
    "data/social_services/Fin_PID_2017.txt",
    n = 8
  ),
  finance_2017 = readLines(
    "data/social_services/2017FinEstDAT_06122023modp_pu.txt",
    n = 8
  )
)

nchar(readLines(
  "data/social_services/2017FinEstDAT_06122023modp_pu.txt",
  n = 10
))

substr(
  readLines(
    "data/social_services/2017FinEstDAT_06122023modp_pu.txt",
    n = 5
  ),
  c(1, 13, 18, 28, 32),
  c(12, 17, 27, 31, 32)
)

finance_2017 <- read_fwf(
  "data/social_services/2017FinEstDAT_06122023modp_pu.txt",
  fwf_positions(
    start = c(1, 13, 18, 28, 32),
    end   = c(12, 17, 27, 31, 32),
    col_names = c("ID", "Item_Code", "Amount", "Year", "Flag")
  ),
  col_types = cols(
    ID = col_character(),
    Item_Code = col_character(),
    Amount = col_number(),
    Year = col_integer(),
    Flag = col_character()
  )
)

dim(finance_2017)
head(finance_2017)

finance_2017 %>%
  summarise(
    total_records = n(),
    unique_governments = n_distinct(ID),
    years_present = paste(sort(unique(Year)), collapse = ", "),
    missing_IDs = sum(is.na(ID)),
    missing_item_codes = sum(is.na(Item_Code))
  )

government_ids_2017 <- read_fwf(
  "data/social_services/Fin_PID_2017.txt",
  fwf_positions(
    start = c(1, 13, 81, 117, 122, 130),
    end   = c(12, 80, 115, 121, 129, 134),
    col_names = c(
      "ID", "Government_Name", "County_Name",
      "FIPS_Place", "Population", "Survey_Year"
    )
  ),
  col_types = cols(.default = col_character())
)

dim(government_ids_2017)
head(government_ids_2017)

# correcting the layout 
id_lines_2017 <- readLines(
  "data/social_services/Fin_PID_2017.txt",
  n = 3
)

lapply(id_lines_2017, function(x) {
  starts <- seq(1, nchar(x), by = 10)
  data.frame(
    position = starts,
    text = substring(x, starts, starts + 9)
  )
})

x <- id_lines_2017[2]

data.frame(
  position = 101:150,
  character = strsplit(x, "")[[1]][101:150]
)

data.frame(
  ID = substr(id_lines_2017, 1, 12),
  Government_Name = trimws(substr(id_lines_2017, 13, 80)),
  County_Name = trimws(substr(id_lines_2017, 81, 110)),
  FIPS_Place = trimws(substr(id_lines_2017, 112, 116)),
  Population = trimws(substr(id_lines_2017, 121, 127)),
  Survey_Date = substr(id_lines_2017, 141, 146)
)

x <- id_lines_2017[2]

data.frame(
  position = 65:115,
  character = strsplit(x, "")[[1]][65:115]
)

data.frame(
  ID = substr(id_lines_2017, 1, 12),
  Government_Name = trimws(substr(id_lines_2017, 13, 76)),
  County_Name = trimws(substr(id_lines_2017, 77, 110)),
  FIPS_Place = trimws(substr(id_lines_2017, 112, 116)),
  Population = trimws(substr(id_lines_2017, 121, 127)),
  Survey_Date = substr(id_lines_2017, 141, 146)
)

# importing 2017 gov IDs with correct positions
government_ids_2017 <- read_fwf(
  "data/social_services/Fin_PID_2017.txt",
  fwf_positions(
    start = c(1, 13, 77, 112, 121, 141),
    end   = c(12, 76, 110, 116, 127, 146),
    col_names = c(
      "ID", "Government_Name", "County_Name",
      "FIPS_Place", "Population", "Survey_Date"
    )
  ),
  col_types = cols(.default = col_character())
)

dim(government_ids_2017)
head(government_ids_2017)

# checking for unique gov IDs
government_ids_2017 %>%
  summarise(
    total_rows = n(),
    unique_IDs = n_distinct(ID),
    duplicate_IDs = sum(duplicated(ID)),
    missing_IDs = sum(is.na(ID)),
    unique_FIPS = n_distinct(FIPS_Place, na.rm = TRUE)
  )

candidate_crosswalk_2017 <- candidate_crosswalk_2018 %>%
  left_join(
    government_ids_2017 %>%
      mutate(
        FIPS_key = paste0(
          substr(ID, 1, 2),
          FIPS_Place
        )
      ) %>%
      select(
        FIPS_key,
        ID_2017 = ID,
        Government_Name_2017 = Government_Name
      ),
    by = "FIPS_key"
  )

candidate_crosswalk_2017 %>%
  summarise(
    candidate_cities = n(),
    matched_2017 = sum(!is.na(ID_2017)),
    unmatched_2017 = sum(is.na(ID_2017))
  )

category_coverage_2017 <- candidate_crosswalk_2017 %>%
  select(GEOID, government_name.x, ID_2017) %>%
  left_join(
    finance_2017 %>%
      filter(
        ID %in% candidate_crosswalk_2017$ID_2017,
        Flag %in% c("R", "I")
      ) %>%
      mutate(
        category = case_when(
          Item_Code %in% c("E50", "F50", "G50") ~ "housing",
          Item_Code %in% c("E32", "F32", "G32") ~ "health",
          Item_Code %in% c(
            "E74", "E75", "E77", "E79",
            "F77", "F79", "G77", "G79", "J67", "J68"
          ) ~ "welfare",
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(category)) %>%
      distinct(ID, category) %>%
      mutate(present = TRUE) %>%
      pivot_wider(
        names_from = category,
        values_from = present,
        values_fill = FALSE
      ),
    by = c("ID_2017" = "ID")
  ) %>%
  mutate(
    across(
      c(housing, health, welfare),
      ~replace_na(.x, FALSE)
    )
  )

category_coverage_2017 %>%
  summarise(
    cities = n(),
    housing = sum(housing),
    health = sum(health),
    welfare = sum(welfare)
  )

# welfare coverGE 2013-2018
welfare_coverage_6yr <- candidate_crosswalk_2017 %>%
  mutate(
    year2013 = ID.x %in% welfare_2013_ids$ID,
    year2014 = ID.x %in% welfare_2014_ids$ID,
    year2015 = ID.x %in% welfare_2015_ids$ID,
    year2016 = ID.x %in% welfare_2016_ids$ID,
    year2017 = ID_2017 %in% (
      category_coverage_2017 %>%
        filter(welfare) %>%
        pull(ID_2017)
    ),
    year2018 = ID_2018 %in% welfare_2018_ids
  )

welfare_coverage_6yr %>%
  summarise(
    cities_all_six_years = sum(
      year2013 & year2014 & year2015 &
        year2016 & year2017 & year2018
    ),
    cities_any_year = sum(
      year2013 | year2014 | year2015 |
        year2016 | year2017 | year2018
    )
  )

# housing coverage 2013-2018
housing_coverage_2013_2018 <- candidate_crosswalk_2017 %>%
  transmute(
    GEOID,
    city = government_name.x,
    ID_2013 = ID.x,
    ID_2017,
    ID_2018
  ) %>%
  mutate(
    year2013 = ID_2013 %in% housing_2013_ids$ID,
    
    year2014 = ID_2013 %in% (
      finance_2014 %>%
        filter(item_code %in% c("E50", "F50", "G50"),
               flag %in% c("R", "I")) %>%
        pull(ID)
    ),
    
    year2015 = ID_2013 %in% (
      finance_2015 %>%
        filter(item_code %in% c("E50", "F50", "G50"),
               flag %in% c("R", "I")) %>%
        pull(ID)
    ),
    
    year2016 = ID_2013 %in% housing_2016_ids$ID,
    
    year2017 = ID_2017 %in% (
      category_coverage_2017 %>%
        filter(housing) %>%
        pull(ID_2017)
    ),
    
    year2018 = ID_2018 %in% (
      finance_2018 %>%
        filter(
          Item_Code %in% c("E50", "F50", "G50"),
          Flag %in% c("R", "I")
        ) %>%
        pull(ID)
    )
  )

housing_coverage_2013_2018 %>%
  summarise(
    total_cities = n(),
    all_six_years = sum(
      year2013 & year2014 & year2015 &
        year2016 & year2017 & year2018
    )
  )

# health coverage 2013-2018
health_coverage_2013_2018 <- candidate_crosswalk_2017 %>%
  transmute(
    GEOID,
    city = government_name.x,
    ID_2013 = ID.x,
    ID_2017,
    ID_2018
  ) %>%
  mutate(
    year2013 = ID_2013 %in% health_2013_ids$ID,
    
    year2014 = ID_2013 %in% (
      finance_2014 %>%
        filter(
          item_code %in% c("E32", "F32", "G32"),
          flag %in% c("R", "I")
        ) %>%
        pull(ID)
    ),
    
    year2015 = ID_2013 %in% (
      finance_2015 %>%
        filter(
          item_code %in% c("E32", "F32", "G32"),
          flag %in% c("R", "I")
        ) %>%
        pull(ID)
    ),
    
    year2016 = ID_2013 %in% health_2016_ids$ID,
    
    year2017 = ID_2017 %in% (
      category_coverage_2017 %>%
        filter(health) %>%
        pull(ID_2017)
    ),
    
    year2018 = ID_2018 %in% (
      finance_2018 %>%
        filter(
          Item_Code %in% c("E32", "F32", "G32"),
          Flag %in% c("R", "I")
        ) %>%
        pull(ID)
    )
  )

health_coverage_2013_2018 %>%
  summarise(
    total_cities = n(),
    all_six_years = sum(
      year2013 & year2014 & year2015 &
        year2016 & year2017 & year2018
    )
  )

# all 3 coverage 2013-2018
complete_category_coverage_2013_2018 <- housing_coverage_2013_2018 %>%
  select(GEOID, city, starts_with("year")) %>%
  rename_with(~ paste0("housing_", .x), starts_with("year")) %>%
  left_join(
    health_coverage_2013_2018 %>%
      select(GEOID, starts_with("year")) %>%
      rename_with(~ paste0("health_", .x), starts_with("year")),
    by = "GEOID"
  ) %>%
  left_join(
    welfare_coverage_6yr %>%
      select(GEOID, starts_with("year")) %>%
      rename_with(~ paste0("welfare_", .x), starts_with("year")),
    by = "GEOID"
  )

complete_category_coverage_2013_2018 %>%
  summarise(
    housing_all_six = sum(if_all(starts_with("housing_year"), ~ .x)),
    health_all_six = sum(if_all(starts_with("health_year"), ~ .x)),
    welfare_all_six = sum(if_all(starts_with("welfare_year"), ~ .x)),
    all_three_all_six = sum(
      if_all(
        c(starts_with("housing_year"),
          starts_with("health_year"),
          starts_with("welfare_year")),
        ~ .x
      )
    )
  )

# earlier panel containing 365 candidates
panel_2008_2012_365 <- social_services_panel_2008_2012 %>%
  semi_join(
    candidate_365 %>% distinct(GEOID),
    by = "GEOID"
  )

dim(panel_2008_2012_365)

panel_2008_2012_365 %>%
  count(Year4)

spending_2008_2012_by_year <- panel_2008_2012_365 %>%
  group_by(Year4) %>%
  summarise(
    housing_positive = sum(`Hous & Com-Total Exp` > 0, na.rm = TRUE),
    health_positive = sum(`Health-Total Expend` > 0, na.rm = TRUE),
    welfare_positive = sum(`Public Welf-Total Exp` > 0, na.rm = TRUE),
    .groups = "drop"
  )

spending_2008_2012_by_year

# how many cities had positive spending consistently across the 5 years
spending_2008_2012_consistency <- panel_2008_2012_365 %>%
  group_by(GEOID) %>%
  summarise(
    housing_all_five = all(`Hous & Com-Total Exp` > 0),
    health_all_five = all(`Health-Total Expend` > 0),
    welfare_all_five = all(`Public Welf-Total Exp` > 0),
    .groups = "drop"
  ) %>%
  summarise(
    housing_all_five = sum(housing_all_five),
    health_all_five = sum(health_all_five),
    welfare_all_five = sum(welfare_all_five),
    all_three_all_five = sum(
      housing_all_five & health_all_five & welfare_all_five
    )
  )

spending_2008_2012_consistency

# compare each periods consistency 
period_comparison <- tibble(
  category = c("Housing", "Health", "Public welfare", "All three"),
  `2008–2012` = c(347, 236, 91, 1),
  `2013–2018` = c(314, 200, 76, 55)
) %>%
  mutate(
    `2008–2012 percent` = round(`2008–2012` / 365 * 100, 1),
    `2013–2018 percent` = round(`2013–2018` / 365 * 100, 1)
  )

period_comparison

# 55 city group creation
cities_complete_2013_2018 <- complete_category_coverage_2013_2018 %>%
  filter(
    if_all(starts_with("housing_year"), ~ .x),
    if_all(starts_with("health_year"), ~ .x),
    if_all(starts_with("welfare_year"), ~ .x)
  ) %>%
  select(GEOID, city)

nrow(cities_complete_2013_2018)


# compare to the 55 cities
spending_for_55 <- panel_2008_2012_365 %>%
  semi_join(cities_complete_2013_2018, by = "GEOID") %>%
  group_by(GEOID) %>%
  summarise(
    housing_positive_years = sum(`Hous & Com-Total Exp` > 0),
    health_positive_years = sum(`Health-Total Expend` > 0),
    welfare_positive_years = sum(`Public Welf-Total Exp` > 0),
    .groups = "drop"
  )

spending_for_55 %>%
  summarise(
    cities = n(),
    housing_all_five = sum(housing_positive_years == 5),
    health_all_five = sum(health_positive_years == 5),
    welfare_all_five = sum(welfare_positive_years == 5),
    all_three_all_five = sum(
      housing_positive_years == 5 &
        health_positive_years == 5 &
        welfare_positive_years == 5
    )
  )

# identify the 9 cities that don't match the three period criteria
spending_for_55 %>%
  filter(
    housing_positive_years < 5 |
      health_positive_years < 5 |
      welfare_positive_years < 5
  ) %>%
  arrange(
    housing_positive_years,
    health_positive_years,
    welfare_positive_years
  )

spending_for_55 %>%
  filter(
    housing_positive_years < 5 |
      health_positive_years < 5 |
      welfare_positive_years < 5
  ) %>%
  left_join(
    cities_complete_2013_2018 %>% select(GEOID, city),
    by = "GEOID"
  ) %>%
  select(
    city,
    GEOID,
    housing_positive_years,
    health_positive_years,
    welfare_positive_years
  )

# cities meering at least 4 positive-spending years in each category
spending_thresholds_2008_2012 <- panel_2008_2012_365 %>%
  group_by(GEOID) %>%
  summarise(
    housing_years = sum(`Hous & Com-Total Exp` > 0),
    health_years = sum(`Health-Total Expend` > 0),
    welfare_years = sum(`Public Welf-Total Exp` > 0),
    .groups = "drop"
  ) %>%
  summarise(
    housing_4plus = sum(housing_years >= 4),
    health_4plus = sum(health_years >= 4),
    welfare_4plus = sum(welfare_years >= 4),
    all_three_4plus = sum(
      housing_years >= 4 &
        health_years >= 4 &
        welfare_years >= 4
    )
  )

spending_thresholds_2008_2012

cities_4plus_2008_2012 <- panel_2008_2012_365 %>%
  group_by(GEOID) %>%
  summarise(
    housing_years = sum(`Hous & Com-Total Exp` > 0),
    health_years = sum(`Health-Total Expend` > 0),
    welfare_years = sum(`Public Welf-Total Exp` > 0),
    .groups = "drop"
  ) %>%
  filter(
    housing_years >= 4,
    health_years >= 4,
    welfare_years >= 4
  ) %>%
  select(GEOID)

cities_4plus_2008_2012 %>%
  inner_join(cities_complete_2013_2018, by = "GEOID") %>%
  summarise(overlap_cities = n_distinct(GEOID))

# inspect the 51 cities
cities_51 <- cities_4plus_2008_2012 %>%
  inner_join(cities_complete_2013_2018, by = "GEOID") %>%
  left_join(
    panel_2008_2012_365 %>%
      group_by(GEOID) %>%
      summarise(
        housing_years = sum(`Hous & Com-Total Exp` > 0),
        health_years = sum(`Health-Total Expend` > 0),
        welfare_years = sum(`Public Welf-Total Exp` > 0),
        .groups = "drop"
      ),
    by = "GEOID"
  )

dim(cities_51)
head(cities_51)

# merging 2008-2012 and 2013-2018 data
panel_early <- panel_2008_2012_365 %>%
  transmute(
    GEOID,
    city = government_name,
    state_fips = substr(GEOID, 1, 2),
    year = as.integer(Year4),
    
    housing_amount = `Hous & Com-Total Exp`,
    health_amount = `Health-Total Expend`,
    welfare_amount = `Public Welf-Total Exp`,
    
    housing_positive_spending = housing_amount > 0,
    health_positive_spending = health_amount > 0,
    welfare_positive_spending = welfare_amount > 0,
    
    housing_reported_or_imputed = NA,
    health_reported_or_imputed = NA,
    welfare_reported_or_imputed = NA,
    
    source_period = "2008-2012"
  )

# 2013–2018: reporting/imputation indicators
panel_later <- complete_category_coverage_2013_2018 %>%
  pivot_longer(
    cols = matches("^(housing|health|welfare)_year\\d{4}$"),
    names_to = c("category", "year"),
    names_pattern = "^(housing|health|welfare)_year(\\d{4})$",
    values_to = "reported_or_imputed"
  ) %>%
  pivot_wider(
    names_from = category,
    values_from = reported_or_imputed,
    names_glue = "{category}_reported_or_imputed"
  ) %>%
  transmute(
    GEOID,
    city,
    state_fips = substr(GEOID, 1, 2),
    year = as.integer(year),
    
    housing_amount = NA_real_,
    health_amount = NA_real_,
    welfare_amount = NA_real_,
    
    housing_positive_spending = NA,
    health_positive_spending = NA,
    welfare_positive_spending = NA,
    
    housing_reported_or_imputed,
    health_reported_or_imputed,
    welfare_reported_or_imputed,
    
    source_period = "2013-2018"
  )

# Combine both periods
city_year_panel_2008_2018 <- bind_rows(
  panel_early,
  panel_later
) %>%
  arrange(GEOID, year)

# Check the combined dataset
dim(city_year_panel_2008_2018)

city_year_panel_2008_2018 %>%
  count(year)

city_year_panel_2008_2018 %>%
  count(GEOID, year) %>%
  filter(n > 1)

panel_completeness <- city_year_panel_2008_2018 %>%
  group_by(GEOID, city) %>%
  summarise(
    housing_early_years = sum(housing_positive_spending[year <= 2012], na.rm = TRUE),
    health_early_years = sum(health_positive_spending[year <= 2012], na.rm = TRUE),
    welfare_early_years = sum(welfare_positive_spending[year <= 2012], na.rm = TRUE),
    
    housing_later_years = sum(housing_reported_or_imputed[year >= 2013], na.rm = TRUE),
    health_later_years = sum(health_reported_or_imputed[year >= 2013], na.rm = TRUE),
    welfare_later_years = sum(welfare_reported_or_imputed[year >= 2013], na.rm = TRUE),
    
    .groups = "drop"
  )

summary(panel_completeness)

# how many cities qualify under different standards 
panel_eligibility <- panel_completeness %>%
  summarise(
    strict = sum(
      housing_early_years >= 5 &
        health_early_years >= 5 &
        welfare_early_years >= 5 &
        housing_later_years >= 6 &
        health_later_years >= 6 &
        welfare_later_years >= 6
    ),
    
    moderate = sum(
      housing_early_years >= 4 &
        health_early_years >= 4 &
        welfare_early_years >= 4 &
        housing_later_years >= 5 &
        health_later_years >= 5 &
        welfare_later_years >= 5
    ),
    
    flexible = sum(
      housing_early_years >= 3 &
        health_early_years >= 3 &
        welfare_early_years >= 3 &
        housing_later_years >= 4 &
        health_later_years >= 4 &
        welfare_later_years >= 4
    )
  )

panel_eligibility

# which category is limiting eligibility 
panel_category_eligibility <- panel_completeness %>%
  summarise(
    housing_flexible = sum(
      housing_early_years >= 3 &
        housing_later_years >= 4
    ),
    health_flexible = sum(
      health_early_years >= 3 &
        health_later_years >= 4
    ),
    welfare_flexible = sum(
      welfare_early_years >= 3 &
        welfare_later_years >= 4
    )
  )

panel_category_eligibility

# which cities meet housing and health 
panel_housing_health_eligibility <- panel_completeness %>%
  summarise(
    housing_health_flexible = sum(
      housing_early_years >= 3 &
        housing_later_years >= 4 &
        health_early_years >= 3 &
        health_later_years >= 4
    )
  )

panel_housing_health_eligibility

# identiy the 218 eligible cities
eligible_218 <- panel_completeness %>%
  filter(
    housing_early_years >= 3,
    housing_later_years >= 4,
    health_early_years >= 3,
    health_later_years >= 4
  ) %>%
  mutate(state_fips = substr(GEOID, 1, 2))

nrow(eligible_218)

eligible_218 %>%
  count(state_fips, sort = TRUE)

# Strict group: 5/5 early and 6/6 later, all three categories
strict_46 <- panel_completeness %>%
  filter(
    housing_early_years == 5,
    health_early_years == 5,
    welfare_early_years == 5,
    housing_later_years == 6,
    health_later_years == 6,
    welfare_later_years == 6
  )

# Flexible group: 3/5 early and 4/6 later, all three categories
flexible_74 <- panel_completeness %>%
  filter(
    housing_early_years >= 3,
    health_early_years >= 3,
    welfare_early_years >= 3,
    housing_later_years >= 4,
    health_later_years >= 4,
    welfare_later_years >= 4
  )

# Flexible cities that are not already in the strict group
flexible_additional <- flexible_74 %>%
  anti_join(strict_46, by = "GEOID")

# Verify group sizes
tibble(
  group = c("Strict", "Flexible total", "Flexible additional"),
  cities = c(
    nrow(strict_46),
    nrow(flexible_74),
    nrow(flexible_additional)
  )
)

# check the remaining pool 
remaining_eligible <- eligible_218 %>%
  anti_join(flexible_74, by = "GEOID")

nrow(remaining_eligible)

remaining_eligible %>%
  count(state_fips, sort = TRUE)

# allocation of remaining 26 spots 
allocation_26 <- remaining_eligible %>%
  count(state_fips, name = "eligible_cities") %>%
  mutate(
    exact_allocation = eligible_cities / sum(eligible_cities) * 26,
    initial_allocation = floor(exact_allocation),
    remainder = exact_allocation - initial_allocation
  )

spots_remaining <- 26 - sum(allocation_26$initial_allocation)

allocation_26 <- allocation_26 %>%
  arrange(desc(remainder), state_fips) %>%
  mutate(
    sample_n = initial_allocation +
      as.integer(row_number() <= spots_remaining)
  ) %>%
  arrange(state_fips)

allocation_26

sum(allocation_26$sample_n)

# select the 26 cities
set.seed(2026)

selected_26 <- bind_rows(
  lapply(seq_len(nrow(allocation_26)), function(i) {
    state <- allocation_26$state_fips[i]
    n_to_sample <- allocation_26$sample_n[i]
    
    if (n_to_sample == 0) {
      return(NULL)
    }
    
    remaining_eligible %>%
      filter(state_fips == state) %>%
      slice_sample(n = n_to_sample)
  })
)

# Verify the selection
nrow(selected_26)
selected_26 %>% count(state_fips, sort = TRUE)

# combining with the remaining cities
sample_100 <- bind_rows(
  flexible_74 %>%
    mutate(
      state_fips = substr(GEOID, 1, 2),
      sample_group = "All-category eligible"
    ),
  selected_26 %>%
    mutate(sample_group = "Housing-health supplemental")
)

# Check sample size and unique cities
nrow(sample_100)
n_distinct(sample_100$GEOID)

# Check the two sample groups
sample_100 %>%
  count(sample_group)

# Check geographic distribution
sample_100 %>%
  count(state_fips, sort = TRUE)

# final 100 cities!!!
sample_100_final <- sample_100

# Save a CSV copy
write.csv(
  sample_100_final,
  "sample_100_final.csv",
  row.names = FALSE
)

# Save the finalized sample in the dashboard project
dir.create(
  "data/social_spending/cleaned",
  recursive = TRUE,
  showWarnings = FALSE
)

readr::write_csv(
  sample_100_final,
  "data/social_spending/cleaned/sample_100_final.csv"
)

# Verify the saved file and inspect its columns
file.exists("data/social_spending/cleaned/sample_100_final.csv")

names(sample_100_final)

head(sample_100_final)

# adjusting for inflation

cpi_2018 <- tibble(
  year = 2008:2018,
  cpi = c(
    215.303, 214.537, 218.056, 224.939,
    229.594, 232.957, 236.736, 237.017,
    240.007, 245.120, 251.107
  )
) %>%
  mutate(
    inflation_factor = 251.107 / cpi
  )

cpi_2018

city_year_panel_2008_2018_real <- city_year_panel_2008_2018 %>%
  left_join(
    cpi_2018 %>% select(year, inflation_factor),
    by = "year"
  ) %>%
  mutate(
    housing_2018 = housing_amount * inflation_factor,
    health_2018 = health_amount * inflation_factor,
    welfare_2018 = welfare_amount * inflation_factor
  )

city_year_panel_2008_2018_real %>%
  filter(year %in% c(2008, 2018)) %>%
  select(
    year,
    housing_amount,
    housing_2018,
    health_amount,
    health_2018,
    welfare_amount,
    welfare_2018
  ) %>%
  head(10)

city_year_panel_2008_2018_real %>%
  group_by(year) %>%
  summarise(
    housing_available = sum(!is.na(housing_2018)),
    health_available = sum(!is.na(health_2018)),
    welfare_available = sum(!is.na(welfare_2018)),
    .groups = "drop"
  )

candidate_2015_geoid <- candidate_cities_2015 %>%
  mutate(
    GEOID = if_else(
      !is.na(state_fips) & !is.na(place_fips),
      paste0(state_fips, place_fips),
      NA_character_
    )
  ) %>%
  select(GEOID, ID_2015 = ID)

sample_100_dashboard %>%
  select(GEOID, city) %>%
  left_join(candidate_2015_geoid, by = "GEOID") %>%
  summarise(
    total_cities = n(),
    matched_2015_ids = sum(!is.na(ID_2015)),
    unmatched_2015_ids = sum(is.na(ID_2015))
  )

finance_2013_2018_standardized <- bind_rows(
  finance_2013 %>%
    transmute(ID, item_code, amount, year = as.integer(year), flag),
  
  finance_2014 %>%
    transmute(ID, item_code, amount, year = as.integer(year), flag),
  
  finance_2015 %>%
    transmute(ID, item_code, amount, year = as.integer(year), flag),
  
  finance_2016 %>%
    transmute(
      ID,
      item_code = Item_Code,
      amount = Amount,
      year = as.integer(Year),
      flag = Flag
    ),
  
  finance_2017 %>%
    transmute(
      ID,
      item_code = Item_Code,
      amount = Amount,
      year = as.integer(Year),
      flag = Flag
    ),
  
  finance_2018 %>%
    transmute(
      ID,
      item_code = Item_Code,
      amount = Amount,
      year = as.integer(Year),
      flag = Flag
    )
)

finance_2013_2018_standardized %>%
  count(ID, item_code, year) %>%
  filter(n > 1) %>%
  arrange(desc(n))

# filter social services
social_services_2013_2018 <- finance_2013_2018_standardized %>%
  filter(
    item_code %in% c(
      "E50", "F50", "G50",
      "E32", "F32", "G32",
      "E74", "E75", "E77", "E79",
      "F77", "F79", "G77", "G79",
      "J67", "J68"
    )
  ) %>%
  mutate(
    category = case_when(
      item_code %in% c("E50", "F50", "G50") ~ "Housing",
      item_code %in% c("E32", "F32", "G32") ~ "Health",
      item_code %in% c(
        "E74", "E75", "E77", "E79",
        "F77", "F79", "G77", "G79", "J67", "J68"
      ) ~ "Welfare"
    )
  )

social_services_2013_2018 %>%
  count(year, category) %>%
  arrange(year, category)

# inflation 
sample_spending_city_year_real <- sample_spending_city_year %>%
  left_join(
    cpi_2018 %>% select(year, inflation_factor),
    by = "year"
  ) %>%
  mutate(
    amount_dollars = amount_thousands * 1000,
    amount_2018 = amount_dollars * inflation_factor
  )

sample_spending_city_year_real %>%
  group_by(year) %>%
  summarise(
    records = n(),
    missing_inflation = sum(is.na(inflation_factor)),
    total_spending_2018 = sum(amount_2018, na.rm = TRUE),
    .groups = "drop"
  )

sample_spending_city_year_real %>%
  group_by(year, category) %>%
  summarise(
    total_spending_2018 = sum(amount_2018),
    cities_reporting = n_distinct(GEOID),
    .groups = "drop"
  ) %>%
  arrange(year, category)

# check between only cities that reported every year

complete_city_trends <- sample_spending_city_year_real %>%
  group_by(GEOID, category) %>%
  summarise(
    years_reported = n_distinct(year),
    .groups = "drop"
  ) %>%
  filter(years_reported == 6) %>%
  inner_join(
    sample_spending_city_year_real,
    by = c("GEOID", "category")
  )

complete_city_trends %>%
  group_by(year, category) %>%
  summarise(
    total_spending_2018 = sum(amount_2018),
    cities_reporting = n_distinct(GEOID),
    .groups = "drop"
  ) %>%
  arrange(year, category)

sample_spending_2008_2012 <- city_year_panel_2008_2018 %>%
  filter(
    year %in% 2008:2012,
    GEOID %in% sample_100_dashboard$GEOID
  ) %>%
  select(
    GEOID, city, state_fips, year,
    housing_amount, health_amount, welfare_amount
  )

# combining the two periods 
sample_spending_2013_2018_wide <- sample_spending_city_year %>%
  select(GEOID, city, year, category, amount_thousands) %>%
  tidyr::pivot_wider(
    names_from = category,
    values_from = amount_thousands,
    names_glue = "{tolower(category)}_amount"
  )

sample_spending_2008_2018 <- bind_rows(
  sample_spending_2008_2012,
  sample_spending_2013_2018_wide %>%
    left_join(
      sample_100_dashboard %>% select(GEOID, state_fips),
      by = "GEOID"
    ) %>%
    select(
      GEOID, city, state_fips, year,
      housing_amount, health_amount, welfare_amount
    )
)

# actually applying the infaltion
sample_spending_2008_2018_real <- sample_spending_2008_2018 %>%
  left_join(
    cpi_2018 %>% select(year, inflation_factor),
    by = "year"
  ) %>%
  mutate(
    housing_2018 = housing_amount * 1000 * inflation_factor,
    health_2018 = health_amount * 1000 * inflation_factor,
    welfare_2018 = welfare_amount * 1000 * inflation_factor
  )

sample_spending_2008_2018_real %>%
  group_by(year) %>%
  summarise(
    cities = n_distinct(GEOID),
    missing_inflation = sum(is.na(inflation_factor)),
    housing_spending_2018 = sum(housing_2018, na.rm = TRUE),
    health_spending_2018 = sum(health_2018, na.rm = TRUE),
    welfare_spending_2018 = sum(welfare_2018, na.rm = TRUE),
    .groups = "drop"
  )

# separating comparable groups 
complete_cities_11_years <- sample_spending_2008_2018_real %>%
  tidyr::pivot_longer(
    cols = c(housing_2018, health_2018, welfare_2018),
    names_to = "category",
    values_to = "amount_2018"
  ) %>%
  group_by(GEOID, category) %>%
  summarise(
    years_reported = sum(!is.na(amount_2018)),
    .groups = "drop"
  ) %>%
  filter(years_reported == 11)

complete_cities_11_years %>%
  count(category, name = "cities_reporting_all_11_years")

spending_trends_2008_2018 <- sample_spending_2008_2018_real %>%
  tidyr::pivot_longer(
    cols = c(housing_2018, health_2018, welfare_2018),
    names_to = "category",
    values_to = "amount_2018"
  ) %>%
  inner_join(
    complete_cities_11_years %>% select(GEOID, category),
    by = c("GEOID", "category")
  ) %>%
  group_by(year, category) %>%
  summarise(
    total_spending_2018 = sum(amount_2018),
    cities_reporting = n_distinct(GEOID),
    .groups = "drop"
  )

spending_trends_2008_2018 %>%
  arrange(year, category)

spending_trends_2008_2018 %>%
  mutate(
    category = recode(
      category,
      housing_2018 = "Housing",
      health_2018 = "Health",
      welfare_2018 = "Welfare"
    ),
    spending_billions = total_spending_2018 / 1e9
  ) %>%
  ggplot(aes(
    x = year,
    y = spending_billions,
    color = category
  )) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 2008:2018) +
  labs(
    title = "Social Services Spending, 2008–2018",
    subtitle = "Consistently reporting cities; adjusted to 2018 dollars",
    x = "Year",
    y = "Spending (billions of 2018 dollars)",
    color = "Category"
  ) +
  theme_minimal()

# strict cities only 
strict_city_spending <- sample_spending_2008_2018_real %>%
  filter(GEOID %in% strict_46$GEOID) %>%
  tidyr::pivot_longer(
    cols = c(housing_2018, health_2018, welfare_2018),
    names_to = "category",
    values_to = "spending_2018"
  ) %>%
  mutate(
    category = recode(
      category,
      housing_2018 = "Housing",
      health_2018 = "Health",
      welfare_2018 = "Welfare"
    )
  )

strict_spending_trends <- strict_city_spending %>%
  group_by(year, category) %>%
  summarise(
    average_spending = mean(spending_2018),
    total_spending = sum(spending_2018),
    .groups = "drop"
  )

ggplot(
  strict_spending_trends,
  aes(
    x = year,
    y = average_spending,
    color = category,
    group = category
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2008:2018) +
  scale_y_continuous(labels = scales::label_dollar()) +
  labs(
    title = "Average Social Services Spending Across 46 Cities",
    subtitle = "Housing, health, and welfare spending, 2008–2018",
    x = "Year",
    y = "Average Spending per City (2018 dollars)",
    color = "Spending Category"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )