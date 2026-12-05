#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#


library(shiny)
library(tidyverse)
library(ggplot2)
library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)
library(tidycensus)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(tigris)
library(sf)

#Figure 2: Recidivism rates
recidivism <- read_csv(
  "data/recidivism/bjs_figure_2.csv",
  skip = 10,
  show_col_types = FALSE
)

  # cleaning dataset and organizing it for line graph 
recidivism_clean <- recidivism %>%
      # selecting the columns I want to use 
  select(
      # renaming the columns 
    year = `Year of release`,
    arrest = `Arrest/a`,
    conviction = `Conviction/b`,
    return_prison = `Return to prison/c`
  ) %>%
      # changes year numbers from "1st" to "1" 
  mutate(
    year = row_number()
  )

  # converting data from wide to long for graph 
recidivism_long <- recidivism_clean %>%
    #coverts columns into rows
  pivot_longer(
    #keep year column 
    cols = -year,
    # new "outcome" column for original column names  
    names_to = "outcome",
    # new "percentage" column to put the values in
    values_to = "percentage"
  )

# Table 1: Characteristics of released prisoners
recidivism_table1 <- read_csv(
  "data/recidivism/bjs_table_1.csv",
  # skip first 10 lines (file description)
  skip = 10,
  # treats row 11 as column names
  col_names = TRUE,
  show_col_types = FALSE
)

# cleaning and preparing the data
recidivism_table1_clean <- recidivism_table1 %>%
  
  # fills in missing category names using the previous row
  fill(Characteristic) %>%
  
  # creating two new columns (group and category)
  mutate(
    # removes the NA values by combining column 2 and 3
    group = coalesce(`...2`, `...3`),
    # creates values based on certain conditions
    category = case_when(
      # if "this name" then change it to "that name"
      Characteristic == "Type of prison admission" ~ "Prison admission type",
      Characteristic == "Type of prison release" ~ "Prison release type",
      # if neither condition applies, keep original category name
      TRUE ~ Characteristic
    )
  ) %>%
  
  # removes rows that don't meet the conditions
  filter(
    # keeps groups that are not missing
    !is.na(group),
    # removes rows where the percentage is missing
    !is.na(Percent),
    # removes median and mean
    !group %in% c("Median", "Mean")
  ) %>%
  
  # selects the columns I need
  select(
    category,
    group,
    percent = Percent
  ) %>%
  # the ages were formatted differently than the other data, so this makes it usable and changes "?" between numbers on the graph to "-"
  mutate(
    group = case_when(
      group == "25\x9639" ~ "25-39",
      group == "25\x9629" ~ "25-29",
      group == "30\x9634" ~ "30-34",
      group == "35\x9639" ~ "35-39",
      group == "40\x9654" ~ "40-54",
      group == "55\x9664" ~ "55-64",
      TRUE ~ group
    )
  )


# Table 4: Recidivism patterns over time
recidivism_table4 <- read_csv(
  "data/recidivism/bjs_table_4.csv"
)

  # clean the data
recidivism_table4_clean <- recidivism_table4 %>%
  
  # remove report info and keep the actual data rows
  slice(12:28) %>%
  
  # create category and group columns
  mutate(
    category = case_when(
      # since we sliced the data, the row "sex" is now row 1, this section of code assigns the category ( i.e. "Sex") to those rows 
      row_number() %in% 1:3 ~ "Sex",
      row_number() %in% 4:10 ~ "Race/ethnicity",
      row_number() %in% 11:17 ~ "Age",
      # assign a missing character value if none of the conditions are met 
      TRUE ~ NA_character_
    ),
    # creates a group column, combining 2 and 3 
    group = coalesce(...2, ...3)
  ) %>%
  
  # keep rows with actual demographic groups
  filter(!is.na(group)) %>%
  
  # select the percentage columns and rename them 
  select(
    category,
    group,
    year1 = ...5,
    year2 = ...7,
    year3 = ...9,
    year4 = ...11,
    year5 = ...13,
    year6 = ...15,
    year7 = ...17,
    year8 = ...19,
    year9 = ...21,
    year10 = ...23
  ) %>%
  
  # convert percentages from character to numeric
  mutate(
    across(starts_with("year"), as.numeric),
    # formatting ages 
    group = case_when(
      str_detect(group, "25") & str_detect(group, "39") ~ "25-39",
      str_detect(group, "40") & str_detect(group, "54") ~ "40-54",
      str_detect(group, "55") & str_detect(group, "64") ~ "55-64",
      # keep the original lable in none of the replacement conditions match 
      TRUE ~ group
    )
  ) %>%
  
  # remove categories I don't want 
  filter(!group %in% c("40 or older"))

# long format
recidivism_table4_long <- recidivism_table4_clean %>%
  pivot_longer(
    # selects all 10 columns
    cols = starts_with("year"),
    # puts original column names into "year" column 
    names_to = "year",
    # values go into percentage column 
    values_to = "percentage"
  ) %>%
  # removing "year" from names so they are numeric (i.e. year1 -> 1)
  mutate(
    year = as.numeric(str_remove(year, "year"))
  )


# Table 8: Returns to prison over time
recidivism_table8 <- read_csv(
  "data/recidivism/bjs_table_8.csv",
  show_col_types = FALSE
)

  # clean Table 8
recidivism_table8_clean <- recidivism_table8 %>%
  slice(13:28) %>%
  mutate(
    category = case_when(
      row_number() %in% 1:3 ~ "Sex",
      row_number() %in% 4:10 ~ "Race/ethnicity",
      row_number() %in% 11:16 ~ "Age",
      TRUE ~ NA_character_
    ),
    group = coalesce(...2, ...3)
  ) %>%
  filter(
    !is.na(group),
    group != "40 or older"
  ) %>%
  select(
    category,
    group,
    year1 = `...4`,
    year2 = `...6`,
    year3 = `...8`,
    year4 = `...10`,
    year5 = `...12`,
    year6 = `...14`,
    year7 = `...16`,
    year8 = `...18`,
    year9 = `...20`,
    year10 = `...22`
  ) %>%
  mutate(
    across(starts_with("year"), as.numeric),
    group = case_when(
      str_detect(group, "25") & str_detect(group, "39") ~ "25-39",
      str_detect(group, "40") & str_detect(group, "54") ~ "40-54",
      str_detect(group, "55") & str_detect(group, "64") ~ "55-64",
      TRUE ~ group
    )
  )

  # convert Table 8 to long format
recidivism_table8_long <- recidivism_table8_clean %>%
  pivot_longer(
    cols = starts_with("year"),
    names_to = "year",
    values_to = "percentage"
  ) %>%
  mutate(
    year = as.numeric(str_remove(year, "year"))
  )


# Table 17: Arrest data post release 
recidivism_table17 <- read_csv(
  "data/recidivism/bjs_table_17.csv",
  show_col_types = FALSE
)

  # clean Table 17
recidivism_table17_clean <- recidivism_table17 %>%
  slice(13:28) %>%
  mutate(
    category = case_when(
      row_number() %in% 1:3 ~ "Sex",
      row_number() %in% 4:10 ~ "Race/ethnicity",
      row_number() %in% 11:16 ~ "Age",
      TRUE ~ NA_character_
    ),
    group = coalesce(...2, ...3)
  ) %>%
  filter(
    !is.na(group),
    group != "40 or older"
  ) %>%
  select(
    category,
    group,
    year1 = `...4`,
    year2 = `...6`,
    year3 = `...8`,
    year4 = `...10`,
    year5 = `...12`,
    year6 = `...14`,
    year7 = `...16`,
    year8 = `...18`,
    year9 = `...20`,
    year10 = `...22`
  ) %>%
  mutate(
    across(starts_with("year"), as.numeric),
    group = case_when(
      str_detect(group, "25") & str_detect(group, "39") ~ "25-39",
      str_detect(group, "40") & str_detect(group, "54") ~ "40-54",
      str_detect(group, "55") & str_detect(group, "64") ~ "55-64",
      TRUE ~ group
    )
  )

  # convert Table 17 to long format
recidivism_table17_long <- recidivism_table17_clean %>%
  pivot_longer(
    cols = starts_with("year"),
    names_to = "year",
    values_to = "percentage"
  ) %>%
  mutate(
    year = as.numeric(str_remove(year, "year"))
  )

# Formally Incarcerated Employment 
cjars_files <- list.files(
  "data/employment",
  pattern = "^cjars_statistics_\\d{4}\\.csv$",
  full.names = TRUE
)

cjars_recidivism <- purrr::map_dfr(
  cjars_files,
  readr::read_csv,
  show_col_types = FALSE
)

# combining yearly files
cjars <- map_dfr(
  cjars_files,
  read_csv,
  show_col_types = FALSE
)

# Public assistance data
cjars_assistance <- cjars %>%
  filter(
    Statistic %in% c(
      "Medicaid take-up rate",
      "HUD benefit take-up rate",
      "SSI take-up rate"
    ),
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

# preparing annual employment data
cjars_employment <- cjars %>%
  filter(
    Statistic == "Annual employment rate",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

cjars_employment %>%
  count(`Cohort Year`)


# formally incarcerated annual earnings data 
cjars_earnings <- cjars %>%
  filter(
    Statistic == "Annual earnings",
    `Outcome Period` == "One year",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

# general public annual earnings data
  # hard coded because dataset is small and no readily available CSV 
general_earnings <- tibble(
  Year = 2008:2018,
  Earnings = c(
    41334.97, 40711.61, 41673.83, 42979.61,
    44321.67, 44888.16, 46481.52, 48098.63,
    48642.15, 50321.89, 52145.80
  )
)

  # hard coded because dataset is small and no readily available CSV 
cpi_data <- tibble(
  Year = 2008:2018,
  C_CPI_U = c(
    93.144, 92.708, 94.029, 96.902, 98.791,
    100.000, 101.447, 101.326, 102.271,
    104.075, 106.176
  )
)

  # transforming the general_earnings dataset 
general_earnings <- general_earnings %>%
  # combining with cpi_data by the year column 
  left_join(cpi_data, by = "Year") %>%
  mutate(
    # adjusting for inflation 
    Earnings_2018 = Earnings * (106.176 / C_CPI_U)
  )

earnings_comparison <- cjars_earnings %>%
  select(`Cohort Year`, Population, Value) %>%
  # combining the datasets vertically 
  bind_rows(
    general_earnings %>%
      transmute(
        `Cohort Year` = Year,
        Population = "General Population (SSA AWI)",
        Value = Earnings_2018
      )
  )



# Employment and new felony change comparison 
  # comparing CJARS employment and recidivism data 
cjars_comparison <- cjars %>%
  filter(
    Statistic %in% c(
      "Annual employment rate",
      "New felony charge rate"
    ),
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  ) %>%
  select(
    Population,
    Statistic,
    `Cohort Year`,
    Value
  )

  # comparing the BJS recidivism data to the CJARS employment data
cjars_bjs_employment <- cjars %>%
  filter(
    Statistic == "Annual employment rate",
    `Outcome Period` == "One year",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  ) %>%
  group_by(`Cohort Year`) %>%
  summarise(
    Employment_Rate = mean(Value, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  arrange(`Cohort Year`) %>%
  mutate(
    year = row_number()
  )

  # BJS recidivism data
bjs_recidivism_comparison <- recidivism_long %>%
  filter(
    outcome %in% c("arrest", "return_prison")
  ) %>%
  select(
    year,
    outcome,
    percentage
  ) %>%
  mutate(
    Measure = case_when(
      outcome == "arrest" ~ "BJS Cumulative Arrest",
      outcome == "return_prison" ~ "BJS Return to Prison"
    )
  ) %>%
  select(
    year,
    Measure,
    Value = percentage
  )

# Convert CJARS employment into long format

cjars_bjs_long <- cjars_bjs_employment %>%
  transmute(
    year,
    Measure = "CJARS Employment",
    Value = Employment_Rate
  )

# Combine datasets

employment_bjs_comparison <- bind_rows(
  cjars_bjs_long,
  bjs_recidivism_comparison
)

# Gen pop employment (comparison)

general_employment <- read_csv(
  "data/employment/general_employment.csv",
  show_col_types = FALSE
)

general_employment_annual <- general_employment %>%
  rowwise() %>%
  mutate(
    Employment_Rate = mean(c_across(Jan:Dec), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(Year, Employment_Rate)

employment_comparison <- cjars_employment %>%
  mutate(Value = Value * 100) %>%
  select(`Cohort Year`, Population, Value) %>%
  bind_rows(
    general_employment_annual %>%
      transmute(
        `Cohort Year` = Year,
        Population = "General Population",
        Value = Employment_Rate
      )
  )









# UI 
ui <- page_navbar(
  title = "Poverty & Recidivism",
  theme = bs_theme(version = 5),
  
  nav_panel(
    "Overview",
    page_sidebar(
      sidebar = sidebar(
        selectInput(
          "outcome",
          "Select Recidivism Outcome:",
          choices = c(
            "New Arrest" = "arrest",
            "New Conviction" = "conviction",
            "Return to Prison" = "return_prison",
            "All Three Outcomes" = "all"
          ),
          selected = "all"
        ),
        selectInput(
          "cjars_population",
          "Select CJARS Population:",
          choices = c(
            "Felony Defendants" = "Felony defendants",
            "Misdemeanor Defendants" = "Misdemeanor defendants",
            "Parolees" = "Parolees",
            "Prison Inmates" = "Prison inmates",
            "Probationers" = "Probationers"
          ),
          selected = "Probationers"
        )
      ),
      
      h3("BJS Recidivism Trends"),
      
      p(
        "Visit my GitHub for my research methods: ",
        a(
          "SDS570 Capstone Research Methods",
          href = "https://github.com/jazminenecessary-dot/SDS570-Capstone/tree/main",
          target = "_blank"
        )
      ),
      
      p(
        "The Bureau of Justice Statistics (BJS) recidivism data
      follows prisoners released in 2008 across a ten-year
      observation period (2008–2018). The data examines
      cumulative arrests, convictions, and returns to prison."
      ),
      
      
      plotlyOutput("recidivism_plot"),
      
      hr(),
      
      h3("CJARS Recidivism Trends"),
      
      p(
        "The Criminal Justice Administrative Records System
      (CJARS) provides additional information on justice-related
      outcomes. This section examines new felony charges among
      probationers from 2008–2017."
      ),
      
      plotlyOutput("cjars_recidivism_plot")
    )
  ),
  # Demographics Tab
  nav_panel(
    "Demographics",
    layout_columns(
      plotlyOutput("race_plot"),
      plotlyOutput("age_plot"),
      plotlyOutput("admission_plot"),
      plotlyOutput("release_plot"),
      col_widths = c(6, 6)
    ),
    p(
      "The Bureau of Justice Statistics demographics data 2008-2018"
    ),
  ),
  
  # Recidivism Patterns Tab 
  nav_panel(
    "Recidivism Patterns",
    selectInput(
      "recidivism_category",
      "Compare groups by:",
      choices = c(
        "Sex" = "Sex",
        "Race/Ethnicity" = "Race/ethnicity",
        "Age" = "Age"
      )
    ),
    selectInput(
      "recidivism_measure",
      "Recidivism measure:",
      choices = c(
        "Cumulative arrests" = "cumulative",
        "Annual arrests" = "annual",
        "Return to prison" = "return_prison"
      )
    ),
    plotlyOutput("recidivism_patterns_plot"),
    p(
      class = "text-muted",
      "Cumulative arrests show the percentage arrested at least once by each year. Annual arrests show the percentage arrested during that specific year; individuals may be counted in multiple years. Return to prison measures the percentage returned to prison following release."
    )
  ),
  
  # Employment and Earnings Tab
  nav_panel(
    "Employment & Earnings",
    
    h4("Employment Rates"),
    p(
      "Employment outcomes among different criminal justice populations compared to the general population using Criminal Justice Adminstratice Records System"
    ),
    plotlyOutput("employment_plot"),
    
    hr(),
    
    h4("Annual Earnings"),
    
    p(
      "Earning outcomes among different criminal justice populations compared to the general population using Criminal Justice Adminstratice Records System"
    ),
    
    selectInput(
      "earnings_population",
      "Select Populations:",
      choices = c(
        "All Populations",
        "Criminal Justice Populations",
        "General Population"
      ),
      selected = "Criminal Justice Populations"
    ),
    
    plotlyOutput("earnings_plot")
  ),
  
  
  
# Employment and Recidivism Tab
  nav_panel(
    "Employment & Recidivism",
    selectInput(
      "comparison_population",
      "Select Population:",
      choices = unique(cjars_comparison$Population),
      selected = "Parolees"
    ),
    p(
      "CJARS employment outcomes of different criminal justice populations"
    ),
    plotlyOutput("comparison_plot"),
    
    hr(),
    
    h4("Employment and BJS Recidivism Comparison"),
    
    p(
      class = "text-muted",
      "Comparison of CJARS employment outcomes and BJS
  cumulative recidivism outcomes."
    ),
    
    plotlyOutput("employment_bjs_plot")
  ),
  
# Data Tab 
  nav_panel(
    "Data",
    
    selectInput(
      "selected_dataset",
      "Select Dataset:",
      choices = c(
        "Recidivism Overview",
        "Demographics",
        "Cumulative Arrests",
        "Return to Prison",
        "Annual Arrests",
        "Employment",
        "Earnings",
        "Employment and Recidivism"
      ),
      selected = "Recidivism Overview"
    ),
    p(
      "This section provides access to the datasets used throughout the dashboard, including the Bureau of Justice Statistics (BJS) and the Criminal Justice Administrative Records System (CJARS). The datasets include information on recidivism, employment, earnings, poverty, and housing."
    ),
    
    DTOutput("data_table")
  )
)

server <- function(input, output) {
  
  # Helper function for demographic charts (AI used to help create function)
  make_demographic_plot <- function(category_name, plot_title, x_title) {
    # building the chart
    plot <- ggplot(
      recidivism_table1_clean %>%
        # keeps only the rows where category column = "category_name" 
        filter(category == category_name),
      # which variables to use for this chart 
      aes(x = reorder(group, percent), y = percent)
    ) +
      # bar chart using values provided in aes section above
      geom_col() +
      # switches chart's horizontal and vertical axes -> makes them horizonal 
      coord_flip() +
      # how text is displayed 
      labs(
        title = plot_title,
        x = x_title,
        y = "Percentage of Released Prisoners"
      ) +
      # takes away the background, personal stylization touch 
      theme_minimal()
    
  # Overview tab graph (AI was used to help make this graph)
    ggplotly(plot)
  }
  
    # create the graph "recidivism_plot"    
  output$recidivism_plot <- renderPlotly({
    
    # Check whether the user selected all outcomes
    if (input$outcome == "all") {
      
      plot_data <- recidivism_long
      
    } else {
      
      # Otherwise, filter to the selected outcome
      plot_data <- recidivism_long %>%
        filter(outcome == input$outcome)
      
    }
    
    plot <- ggplot(
      plot_data,
      aes(
        x = year,
        y = percentage,
        color = outcome,
        group = outcome
      )
    ) +
      
      # Connects the data points
      geom_line(linewidth = 1.2) +
      
      # Adds individual data points
      geom_point(size = 2) +
      
      # Formats the y-axis
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        limits = c(0, 100),
        breaks = seq(0, 100, 10),
        expand = c(0, 0)
      ) +
      
      # Formats the x-axis
      scale_x_continuous(
        limits = c(1, 10),
        breaks = seq(1, 10)
      ) +
      
      # Labels and title
      labs(
        title = "Recidivism Over a 10-Year Period",
        subtitle = "Prisoners released in 24 states in 2008",
        x = "Years Following Release",
        y = "Cumulative Percentage",
        color = "Recidivism Outcome"
      ) +
      
      theme_light()
    
    # Converts ggplot into an interactive Plotly graph
    ggplotly(plot)
    
  })
  
  # CJARS Recidivism Graph
  output$cjars_recidivism_plot <- renderPlotly({
    
    # Filter CJARS data based on selected population
    cjars_plot_data <- cjars_recidivism %>%
      filter(
        Statistic == "New felony charge rate",
        Population == input$cjars_population
      ) %>%
      arrange(`Cohort Year`)
    
    # Create graph
    plot <- ggplot(
      cjars_plot_data,
      aes(
        x = `Cohort Year`,
        y = Value
      )
    ) +
      
      geom_line(
        linewidth = 1.2,
        color = "#29966B"
      ) +
      
      geom_point(
        size = 2,
        color = "#29966B"
      ) +
      
      scale_x_continuous(
        breaks = 2008:2018
      ) +
      
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0, 0.1))
      ) +
      
      labs(
        title = "New Felony Charge Rate Over Time",
        subtitle = paste(
          "CJARS:",
          input$cjars_population,
          "| One-year outcome period"
        ),
        x = "Cohort Year",
        y = "New Felony Charge Rate"
      ) +
      
      theme_light()
    
    ggplotly(plot)
    
  })
  
  # Prison release chart
   # calling back from " plotlyOutput("release_plot")" as information to display to go with the UI 
  output$release_plot <- renderPlotly({
    # calling back to the function made above 
    make_demographic_plot(
      # which category to select 
      "Prison release type",
      # chart title 
      "Type of Prison Release",
      #sets the x-axis label
      "Release Type"
    )
  })
  
  # Race and ethnicity chart
  output$race_plot <- renderPlotly({
    make_demographic_plot(
      "Race/ethnicity",
      "Race and Ethnicity of Released Prisoners",
      "Race/Ethnicity"
    )
  })
  
  # Age chart
  output$age_plot <- renderPlotly({
    make_demographic_plot(
      "Age at release",
      "Age at Release",
      "Age Group"
    )
  })
  
  # Prison admission chart
  output$admission_plot <- renderPlotly({
    make_demographic_plot(
      "Prison admission type",
      "Type of Prison Admission",
      "Admission Type"
    )
  })
  
  
  # Arrest patterns plot (Partial use of AI to help with if else statement format)
    # creating an interactive graph 
  output$recidivism_patterns_plot <- renderPlotly({
    
    # check whether a condition is true, choose the dataset based on the selected measure
    if (input$recidivism_measure == "cumulative") {
      
      plot_data <- recidivism_table4_long
      chart_title <- "Cumulative Arrest Rates Following Release"
      y_title <- "Cumulative Percentage Ever Arrested"
      sample_subtitle <- "24-state sample"
      
    } else if (input$recidivism_measure == "annual") {
      
      plot_data <- recidivism_table17_long
      chart_title <- "Annual Arrest Rates Following Release"
      y_title <- "Percentage Arrested During Each Year"
      sample_subtitle <- "24-state sample"
      
    } else {
      
      plot_data <- recidivism_table8_long
      chart_title <- "Cumulative Return-to-Prison Rates Following Release"
      y_title <- "Cumulative Percentage Returned to Prison"
      sample_subtitle <- "18-state sample"
      
    }
    
    # Create the chart
    plot <- ggplot(
      plot_data %>%
        filter(category == input$recidivism_category),
      aes(
        x = year,
        y = percentage,
        color = group,
        group = group
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(
        title = chart_title,
        subtitle = paste(
          "By demographic group",
          sample_subtitle
        ),
        x = "Years Following Release",
        y = y_title,
        color = "Group"
      ) +
      theme_light()
    
    ggplotly(plot)
    
  })
  
  # Employment plot
  output$employment_plot <- renderPlotly({
    
    plot <- ggplot(
      employment_comparison,
      aes(
        x = `Cohort Year`,
        y = Value,
        color = Population,
        group = Population
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 2008:2018) +
      scale_y_continuous(limits = c(20, 75)) +
      labs(
        title = "Annual Employment Rates by Criminal Justice Population",
        subtitle = "2008–2018",
        x = "Year",
        y = "Employment Rate (%)",
        color = "Population"
      ) +
      theme_minimal()
    
    ggplotly(plot)
    
  })
  
  # Earnings plot 
  output$earnings_plot <- renderPlotly({
    
    plot_data <- earnings_comparison
    
    if (input$earnings_population == "Criminal Justice Populations") {
      plot_data <- plot_data %>%
        filter(Population != "General Population (SSA AWI)")
      
    } else if (input$earnings_population == "General Population") {
      plot_data <- plot_data %>%
        filter(Population == "General Population (SSA AWI)")
    }
    
    plot <- ggplot(
      plot_data,
      aes(
        x = `Cohort Year`,
        y = Value,
        color = Population,
        group = Population
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 2008:2018) +
      scale_y_continuous(
        limits = if (input$earnings_population == "Criminal Justice Populations") {
          c(2500, NA)
        } else {
          NULL
        },
        labels = scales::dollar
      )+
      labs(
        title = "Annual Earnings by Population",
        subtitle = "2008–2018, adjusted to 2017 dollars",
        x = "Year",
        y = "Average Annual Earnings (2017 dollars)",
        color = "Population"
      ) +
      theme_minimal()
    
    ggplotly(plot)
  })
  

  
  # Employment and recidivism plot
  output$comparison_plot <- renderPlotly({
    
    comparison_data <- cjars_comparison %>%
      filter(Population == input$comparison_population) %>%
      mutate(
        Measure = case_when(
          Statistic == "Annual employment rate" ~ "Employment Rate",
          Statistic == "New felony charge rate" ~ "New Felony Charge Rate",
          TRUE ~ NA_character_
        ),
        Value = Value * 100
      ) %>%
      filter(!is.na(Measure))
    
    req(nrow(comparison_data) > 0)
    
    plot <- ggplot(
      comparison_data,
      aes(
        x = `Cohort Year`,
        y = Value,
        color = Measure,
        group = Measure
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 2008:2018) +
      scale_y_continuous(
        labels = function(x) paste0(x, "%"),
        breaks = seq(0, 70, by = 10)
      ) +
      coord_cartesian(ylim = c(0, 70)) +
      labs(
        title = "Employment and New Felony Charge Rates",
        subtitle = input$comparison_population,
        x = "Year",
        y = "Rate (%)",
        color = "Measure"
      ) +
      theme_minimal()
    
    ggplotly(plot)
      
    })
  
  # CJARS employment vs BJS recidivism
  
  output$employment_bjs_plot <- renderPlotly({
    
    plot <- ggplot(
      employment_bjs_comparison,
      aes(
        x = year,
        y = Value,
        color = Measure,
        group = Measure
      )
    ) +
      
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      
      scale_x_continuous(
        breaks = 1:10
      ) +
      
      scale_y_continuous(
        limits = c(0, 100),
        breaks = seq(0, 100, 10),
        labels = function(x) paste0(x, "%")
      ) +
      
      labs(
        title = "Employment and Recidivism Trends",
        subtitle = "CJARS and BJS data",
        x = "Follow-up Year",
        y = "Percentage (%)",
        color = "Measure",
        caption = paste(
          "Sources: CJARS and Bureau of Justice Statistics.",
          "Independent datasets; populations and denominators differ."
        )
      ) +
      
      theme_minimal()
    
    ggplotly(plot)
    
  })
  
  # Dataset browser
  output$data_table <- renderDT({
    
    datasets <- list(
      "Recidivism Overview" = recidivism_clean,
      "Demographics" = recidivism_table1_clean,
      "Cumulative Arrests" = recidivism_table4_long,
      "Return to Prison" = recidivism_table8_long,
      "Annual Arrests" = recidivism_table17_long,
      "Employment" = cjars_employment,
      "Earnings" = cjars_earnings,
      "Employment and Recidivism" = cjars_comparison
    )
    
    selected_dataset <- input$selected_dataset
    
    if (is.null(selected_dataset) || !selected_dataset %in% names(datasets)) {
      selected_dataset <- "Recidivism Overview"
    }
    
    selected_data <- datasets[[selected_dataset]]
    
    datatable(
      selected_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
}

# run the application 
shinyApp(ui = ui, server = server)
