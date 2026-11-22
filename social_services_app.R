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

# Define UI for application that draws a histogram
ui <- navbarPage(
  "Poverty & Recidivism",
  
  tabPanel(
    "Public Assistance",
    
    selectInput(
      "assistance_type",
      "Select Assistance Type:",
      choices = c(
        "HUD Benefits" = "HUD benefit take-up rate",
        "Medicaid" = "Medicaid take-up rate",
        "SSI" = "SSI take-up rate"
      )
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
    
    plotlyOutput("assistance_plot")
  ),
  
  tabPanel(
    "Social Spending Trends",
    h3("Social Services Spending Across Cities"),
    p(
      "Compare average local government spending on housing, health, ",
      "and public welfare across the 46 strict-sample cities from 2008–2018. ",
      "All amounts are adjusted to 2018 dollars."
    ),
    plotOutput("strict_spending_plot")
  ),
  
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
    
    plotOutput("city_spending_plot")
  ),
  
  tabPanel(
    "Social Service Data",
    
    h3("Local Government Social Services Spending"),
    
    p(
      "This section examines local government spending on housing,
      health, and public welfare across the selected 100-city sample."
    ),
    
    h4("City Sample"),
    
    DTOutput("sample_100_table")
  )
  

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
  output$strict_spending_plot <- renderPlot({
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
  
  # graph of the cities and social services
  output$city_spending_plot <- renderPlot({
    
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
    

    
  })}

 
  
# Run the application 
shinyApp(ui = ui, server = server)
