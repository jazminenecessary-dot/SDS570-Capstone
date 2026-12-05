#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(DT)
library(purrr)
library(dplyr)
library(readr)
library(bslib)
library(tidyr)
library(plotly)
library(ggplot2)

# Public assistance data 

cjars_files <- list.files(
  "data/employment",
  pattern = "^cjars_statistics_\\d{4}\\.csv$",
  full.names = TRUE
)

cjars <- purrr::map_dfr(
  cjars_files,
  readr::read_csv,
  show_col_types = FALSE
)

cjars_assistance <- cjars %>%
  dplyr::filter(
    Statistic %in% c(
      "Medicaid take-up rate",
      "HUD benefit take-up rate",
      "SSI take-up rate"
    ),
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

# Finalized 100-city sample
sample_100_dashboard <- read_csv(
  "data/social_spending/cleaned/sample_100_final.csv",
  col_types = cols(
    GEOID = col_character(),
    state_fips = col_character()
  ),
  show_col_types = FALSE
) %>%
  mutate(
    sample_group = factor(
      sample_group,
      levels = c(
        "All-category eligible",
        "Housing-health supplemental"
      )
    )
  )


sample_spending_2008_2018_real <- readr::read_csv(
  "data/social_spending/cleaned/sample_spending_2008_2018_real.csv",
  show_col_types = FALSE
)

# Prepare 100-city spending trends

spending_100_trends <- sample_spending_2008_2018_real %>%
  pivot_longer(
    cols = c(
      housing_amount,
      health_amount,
      welfare_amount
    ),
    names_to = "category",
    values_to = "spending"
  ) %>%
  mutate(
    category = recode(
      category,
      housing_amount = "Housing",
      health_amount = "Health",
      welfare_amount = "Welfare"
    )
  ) %>%
  group_by(year, category) %>%
  summarise(
    average_spending = mean(spending, na.rm = TRUE),
    .groups = "drop"
  )

# Recreate original strict 46-city sample
strict_46 <- sample_100_dashboard %>%
  dplyr::filter(
    housing_early_years == 5,
    health_early_years == 5,
    welfare_early_years == 5,
    housing_later_years == 6,
    health_later_years == 6,
    welfare_later_years == 6
  )

# Original 46-city strict sample spending data
strict_city_spending <- sample_spending_2008_2018_real %>%
  filter(GEOID %in% strict_46$GEOID) %>%
  pivot_longer(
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

# Calculate average spending across the 46 cities

strict_spending_trends <- strict_city_spending %>%
  group_by(year, category) %>%
  summarise(
    average_spending = if (all(is.na(spending_2018))) {
      NA_real_
    } else {
      mean(spending_2018, na.rm = TRUE)
    },
    total_spending = sum(spending_2018, na.rm = TRUE),
    .groups = "drop"
  )

# preparing the city level graph data
city_spending_long <- sample_spending_2008_2018_real %>%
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
 # changes the city names to lowercase
city_choices <- city_spending_long %>%
  distinct(GEOID, city) %>%
  arrange(city) %>%
  mutate(city_label = stringr::str_to_title(city)) %>%
  {setNames(.$GEOID, .$city_label)}

# incarcerated poverty data 

cjars_poverty <- cjars %>%
  filter(
    Statistic == "Earnings above poverty rate",
    `Outcome Period` == "One year",
    `Race & Ethnicity` == "All races and ethnicities",
    `Age Group` == "All age groups"
  )

# general poverty data

poverty_files <- list.files(
  "data/poverty",
  pattern = "^state_poverty_\\d{4}\\.csv$",
  full.names = TRUE
)

state_poverty <- map_dfr(
  poverty_files,
  read_csv,
  show_col_types = FALSE
)

state_poverty_clean <- state_poverty %>%
  arrange(Location, Year) %>%
  select(
    Location,
    Year,
    Poverty_Rate = `Estimate (%)`,
    Margin_of_Error = `90% MOE (%)`
  ) %>%
  mutate(
    Poverty_Rate = readr::parse_number(Poverty_Rate),
    Margin_of_Error = readr::parse_number(Margin_of_Error)
  )

# crime rates state
crime_rate_state <- read_csv(
  "data/crime/state_crime.csv",
  show_col_types = FALSE
)

# cleaning crime rate data 
crime_rate_clean <- crime_rate_state %>%
  filter(
    State != "United States",
    Year >= 2008,
    Year <= 2018
  ) %>%
  select(
    State,
    Year,
    Violent_Crime = Data.Rates.Violent.All,
    Property_Crime = Data.Rates.Property.All
  )

# manually adding in colors for each population 
poverty_colors <- c(
  "United States General Population" = "#F8766D",
  "Felony defendants" = "#C49A00",
  "Misdemeanor defendants" = "#53B400",
  "Parolees" = "#00C094",
  "Prison inmates" = "#00B6EB",
  "Probationers" = "#A58AFF"
)

# UI
ui <- navbarPage(
  "Poverty & Recidivism",
  
  # Public assistance tab
  tabPanel(
    "Public Assistance",
    
    selectInput(
      "assistance_type",
      "Select Assistance Type:",
      choices = c(
        "HUD Benefits" = "HUD benefit take-up rate",
        "Medicaid" = "Medicaid take-up rate",
        "SSI" = "SSI take-up rate"
      ),
      selected = "Medicare"
    ),
    
    selectInput(
      "assistance_population",
      "Select Population:",
      choices = c(
        "Felony defendants",
        "Misdemeanor defendants",
        "Parolees",
        "Prison inmates",
        "Probationers"
      ),
      selected = "Parolees"
    ),
    
    p(
      "Public assistance participation among different criminal justice populations using CJARS data."
    ),
    
    plotlyOutput("assistance_plot")
  ),
  
  # Social Spending Trends
  tabPanel(
    "Social Spending Trends",
    h3(
      "Social Services Spending Across Cities",
      style = "margin-top: 5px; margin-bottom: 5px;"
    ),
    p(
      "Compare average local government spending on housing, health, ",
      "and public welfare across cities from 2008–2018. ",
      "All amounts are adjusted to 2018 dollars."
    ),
    h4("46-City Strict Sample"),
    plotlyOutput("strict_spending_plot", height = "550px"),
    
    hr(),
    h4("100-City Expanded Sample"),
    p(
      "This expanded sample includes 74 cities meeting all-category ",
      "eligibility requirements and 26 supplemental cities meeting ",
      "housing and health coverage requirements."
    ),
    plotlyOutput("expanded_spending_plot", height = "550px")
  ),
  
  # 100 city spending explorer 
  tabPanel(
    "City Spending Explorer",
    
    h3("Explore Social Services Spending"),
    p("Compare spending on housing, health, and welfare from 2008–2018 in 100 cities, adjusted to 2018 dollars."),
    
    selectInput(
      inputId = "selected_city",
      label = "Select a city:",
      choices = city_choices,
      selected = unname(city_choices[1])
    ),
    
    selectInput(
      inputId = "selected_category",
      label = "Select a spending category:",
      choices = c("Housing", "Health", "Welfare"),
      selected = "Housing"
    ),
    
    plotlyOutput("city_spending_plot", height = "550px")
  ),
  
  # general poverty 
  nav_panel(
    "Poverty Rates",
    
    h4("United States Poverty Rate"),
    
    p(
      "Poverty Rates Below Poverty Threshold: A Comparision Between Criminal Justice Populations and the General Public using CJARS data (2008-2018)."
    ),
    
    plotlyOutput("us_poverty_plot", height = "550px"),
  ),
  
  # Poverty and crime
  nav_panel(
    "Poverty & Crime",
    
    h4("Poverty and Crime Rate Trends"),
    
    selectInput(
      "comparison_state",
      "Select State:",
      choices = sort(unique(
        state_poverty_clean$Location[
          state_poverty_clean$Location != "United States" 
        ]
      )),
      selected = "Texas"
    ),
    
    sliderInput(
      "comparison_year_range",
      "Select Year Range:",
      min = 2008,
      max = 2018,
      value = c(2008, 2018),
      sep = ""
    ),
    p(
      "The Relationship Between Poverty and Violent Crime Across the United States from 2008-2018"
    ),
    plotlyOutput("poverty_crime_plot"),
    p(
      "The visualization compares changes in the percentage of the population living below the poverty threshold with violent crime rates per 100,000 residents."
    ),
  ),
  
# Data tab
  tabPanel(
    "Social Service Data",
    
    h3("Local Government Social Services Spending"),
    
    p(
      "This section examines local government spending on housing,
      health, and public welfare across the selected 100-city sample."
    ),
    
    h4("City Sample"),
    
    DTOutput("sample_100_table")
  ),
)

# Define server logic required to draw a histogram
server <- function(input, output) {

  # Public assistance plot 
  output$assistance_plot <- renderPlotly({
    
    plot_data <- cjars_assistance %>%
      filter(
        Statistic == input$assistance_type,
        Population == input$assistance_population
      )
    
    plot <- ggplot(
      plot_data,
      aes(
        x = `Cohort Year`,
        y = Value
      )
    ) +
      geom_line(linewidth = 1.2, color = "#2C7FB8") +
      geom_point(size = 2.5, color = "#2C7FB8") +
      scale_x_continuous(breaks = sort(unique(plot_data$`Cohort Year`))) +
      scale_y_continuous(
        limits = c(0, 0.7),
        breaks = seq(0, 0.7, by = .10)
      ) +
      labs(
        title = paste(
          input$assistance_type,
          "for",
          input$assistance_population
        ),
        subtitle = "Public assistance take-up rates by cohort year",
        x = "Cohort Year",
        y = "Take-up Rate (%)"
      ) +
      theme_minimal()
    
    ggplotly(plot)
    
  })
  
  # 46 city social services trend graph
  output$strict_spending_plot <- renderPlotly({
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
  })
  
  # expanded 100 cities social services and trend graph
  output$expanded_spending_plot <- renderPlotly({
    
    ggplot(
      spending_100_trends,
      aes(
        x = year,
        y = average_spending,
        color = category,
        group = category
      )
    ) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 2008:2018) +
      scale_y_continuous(
        labels = scales::dollar_format()
      ) +
      labs(
        title = "Average Social Services Spending Across 100 Cities",
        subtitle = "Housing, health, and welfare spending, 2008–2018",
        x = "Year",
        y = "Average Spending per City (2018 dollars",
        color = "Spending Category"
      )+
      theme_minimal()+
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "bottom"
      )
  })
  
  # graph of the cities and social services
  output$city_spending_plot <- renderPlotly({
    
    city_spending_long %>%
      filter(
        GEOID == input$selected_city,
        category == input$selected_category
      ) %>%
      ggplot(aes(
        x = year,
        y = spending_2018
      )) +
      geom_line(linewidth = 1.1, na.rm = TRUE) +
      geom_point(size = 2, na.rm = TRUE) +
      scale_x_continuous(breaks = 2008:2018) +
      scale_y_continuous(
        labels = scales::label_dollar()
      ) +
      labs(
        title = paste(
          input$selected_category,
          "Spending Over Time"
        ),
        subtitle = paste(
          city_spending_long %>%
            filter(GEOID == input$selected_city) %>%
            distinct(city) %>%
            pull(city)
        ),
        x = "Year",
        y = "Spending (2018 dollars)"
      ) +
      theme_minimal()
    
  })
  
 
  # Incarcerated Poverty plot 
  output$poverty_plot <- renderPlotly({
    
    plot <- ggplot(
      cjars_poverty,
      aes(
        x = `Cohort Year`,
        y = Value * 100,
        color = Population,
        group = Population
      )
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = 2008:2018) +
      labs(
        title = "Earnings Above Poverty Threshold",
        subtitle = "2008–2018",
        x = "Year",
        y = "Rate (%)",
        color = "Population"
      ) +
      theme_minimal()
    
    ggplotly(plot)
    
  })
  
  # general poverty plot 
  output$us_poverty_plot <- renderPlotly({
    
    # General U.S. poverty rate
    us_poverty <- state_poverty_clean %>%
      filter(Location == "United States") %>%
      select(
        Year,
        Poverty_Rate
      ) %>%
      mutate(
        Population = "United States General Population"
      )
    
    # Criminal justice population poverty rates
    cjars_poverty_comparison <- cjars %>%
      filter(
        Statistic == "Earnings above poverty rate",
        `Outcome Period` == "One year",
        `Race & Ethnicity` == "All races and ethnicities",
        `Age Group` == "All age groups"
      ) %>%
      mutate(
        Poverty_Rate = (1 - Value) * 100,
        Year = as.integer(`Cohort Year`)
      ) %>%
      filter(
        Year >= 2008,
        Year <= 2018
      ) %>%
      select(
        Year,
        Population,
        Poverty_Rate
      )
    
    # Combine both datasets
    combined_poverty <- bind_rows(
      us_poverty,
      cjars_poverty_comparison
    )
    
    # Create comparison graph
    plot <- ggplot(
      combined_poverty,
      aes(
        x = Year,
        y = Poverty_Rate,
        color = Population,
        group = Population
      )
    ) +
      geom_line(linewidth = 1.2, na.rm = TRUE) +
      geom_point(size = 2.5, na.rm = TRUE) +
      scale_x_continuous(
        breaks = 2008:2018
      ) +
      scale_y_continuous(
        limits = c(0, 100),
        breaks = seq(0, 100, by = 10)
      ) +
      # manually adding in color coding to match graph below it 
      labs(
        title = "Poverty Rates: General and Criminal Justice Populations",
        subtitle = "United States and criminal justice populations, 2008–2018",
        x = "Year",
        y = "Population Below Poverty Threshold (%)",
        color = "Population"
      ) +
      scale_color_manual(values = poverty_colors) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "bottom"
      )
    
    ggplotly(plot)
    
  })
  
  # state poverty plot vs crime rate plot 
  
  output$poverty_crime_plot <- renderPlotly({
    
    comparison_data <- state_poverty_clean %>%
      inner_join(
        crime_rate_clean,
        by = c("Location" = "State", "Year" = "Year")
      ) %>%
      filter(
        Location == input$comparison_state,
        Year >= input$comparison_year_range[1],
        Year <= input$comparison_year_range[2]
      )
    
    req(nrow(comparison_data) > 0)
    
    scale_factor <- max(comparison_data$Poverty_Rate, na.rm = TRUE) /
      max(comparison_data$Violent_Crime, na.rm = TRUE)
    
    plot <- ggplot(comparison_data, aes(x = Year)) +
      
      geom_line(
        aes(y = Poverty_Rate, color = "Poverty Rate"),
        linewidth = 1.2
      ) +
      
      geom_point(
        aes(y = Poverty_Rate, color = "Poverty Rate"),
        size = 2.5
      ) +
      
      geom_line(
        aes(
          y = Violent_Crime * scale_factor,
          color = "Violent Crime Rate"
        ),
        linewidth = 1.2
      ) +
      
      geom_point(
        aes(
          y = Violent_Crime * scale_factor,
          color = "Violent Crime Rate"
        ),
        size = 2.5
      ) +
      
      scale_color_manual(
        values = c(
          "Poverty Rate" = "#2C7FB8",
          "Violent Crime Rate" = "#D95F0E"
        )
      ) +
      
      scale_x_continuous(
        breaks = seq(
          input$comparison_year_range[1],
          input$comparison_year_range[2],
          by = 1
        )
      ) +
      
      scale_y_continuous(
        name = "Population Below Poverty Level (%)",
        sec.axis = sec_axis(
          ~ . / scale_factor,
          name = "Violent Crime Rate per 100,000 Residents"
        )
      ) +
      
      labs(
        title = paste(
          "Poverty and Violent Crime Rates in",
          input$comparison_state
        ),
        x = "Year",
        color = "Measure"
      ) +
      
      theme_minimal()
    
    ggplotly(plot)
    
  })
  
  # 100-city sample table
  output$sample_100_table <- renderDT({
    
    sample_100_dashboard %>%
      select(
        city,
        GEOID,
        state_fips,
        sample_group
      ) %>%
      arrange(city) %>%
      datatable(
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE
        )
      )
    
    
    
  })
  
  
  }



 
  
# Run the application 
shinyApp(ui = ui, server = server)
