
# Packages
library(shiny)
library(readxl)
library(dplyr)
library(ggplot2)
library(stringr)
library(tidyr)
library(plotly)

# Import only the first table's actual data
crime_raw <- read_excel(
  "CIUS_Table_1_Crime_in_the_United_States_by_Volume_and_Rate_per_100000_Inhabitants_2006-2025.xlsx",
  range = "A5:T24",
  col_names = FALSE
)

# Rename columns
names(crime_raw) <- c(
  "year",
  "population",
  "violent_crime",
  "violent_crime_rate",
  "murder",
  "murder_rate",
  "rape",
  "rape_rate",
  "robbery",
  "robbery_rate",
  "aggravated_assault",
  "aggravated_assault_rate",
  "property_crime",
  "property_crime_rate",
  "burglary",
  "burglary_rate",
  "larceny_theft",
  "larceny_theft_rate",
  "motor_vehicle_theft",
  "motor_vehicle_theft_rate"
)

# Convert columns to numeric
crime_data <- crime_raw %>%
  mutate(across(everything(), as.numeric)) %>%
  arrange(year)

# Create total crime rate
crime_data <- crime_data %>%
  mutate(
    total_crime = violent_crime + property_crime,
    total_crime_rate = (total_crime / population) * 100000
  )

# Check data
head(crime_data)
dim(crime_data)
str(crime_data)

# Crime categories
crime_choices <- c(
  "Total Crime" = "total_crime_rate",
  "Violent Crime" = "violent_crime_rate",
  "Murder" = "murder_rate",
  "Rape" = "rape_rate",
  "Robbery" = "robbery_rate",
  "Aggravated Assault" = "aggravated_assault_rate",
  "Property Crime" = "property_crime_rate",
  "Burglary" = "burglary_rate",
  "Larceny-Theft" = "larceny_theft_rate",
  "Motor Vehicle Theft" = "motor_vehicle_theft_rate"
)

crime_colors <- c(
  total_crime_rate = "#111827",
  violent_crime_rate = "#285F78",
  murder_rate = "#D97706",
  rape_rate = "#8B5CF6",
  robbery_rate = "#0D9488",
  aggravated_assault_rate = "#DB5575",
  property_crime_rate = "#64748B",
  burglary_rate = "#65A30D",
  larceny_theft_rate = "#0891B2",
  motor_vehicle_theft_rate = "#9333EA"
)

ui <- fluidPage(
  titlePanel("Crime in the United States (2006–2025)"),
  sidebarLayout(
    sidebarPanel(
      selectizeInput(
        "crimes",
        "Select Crime Categories to Compare:",
        choices = crime_choices,
        selected = c(
          "total_crime_rate",
          "violent_crime_rate",
          "property_crime_rate"
        ),
        multiple = TRUE,
        options = list(
          plugins = list("remove_button"),
          placeholder = "Select crime categories..."
        )
      ),
      fluidRow(
        column(3,
               actionButton("range_5", "5Y", width = "100%")
        ),
        column(3,
               actionButton("range_10", "10Y", width = "100%")
        ),
        column(3,
               actionButton("range_15", "15Y", width = "100%")
        ),
        column(3,
               actionButton("range_all", "ALL", width = "100%")
        )
      ),
      
      br(),
      
      sliderInput(
        "years",
        "Select Year Range:",
        min = 2006,
        max = 2025,
        value = c(2006, 2025),
        sep = ""
      ),
      checkboxInput(
        "log_scale",
        "Use logarithmic scale",
        value = FALSE
      )
    ),
    mainPanel(
      h3("Crime Rate Over Time"),
      plotlyOutput("crime_plot", height = "450px"),
      br(),
      
      actionButton(
        "show_notes",
        "Show / Hide Interpretation Notes"
      ),
      
      conditionalPanel(
        condition = "input.show_notes % 2 == 1",
        
        wellPanel(
          h4("Interpretation Notes"),
          
          p(
            strong("Total Crime Rate: "),
            "Represents the combined rate of violent and property crimes per 100,000 people."
          ),
          
          p(
            strong("Violent Crime: "),
            "Includes murder, rape, robbery, and aggravated assault."
          ),
          
          p(
            strong("Property Crime: "),
            "Includes burglary, larceny-theft, and motor vehicle theft."
          ),
          
          p(
            strong("Changes Over Time: "),
            "Crime rates may be affected by changes in reporting practices and definitions. Comparisons across years should be interpreted carefully."
          ),
          
          p(
            strong("Logarithmic Scale: "),
            "Equal distances represent equal ratios rather than equal differences."
          )
        )
      ),
        open = FALSE
      )
    ),
  )

server <- function(input, output, session) {
  # Time range buttons
  
  observeEvent(input$range_5, {
    updateSliderInput(
      session, "years",
      value = c(2021, 2025)
    )
  })
  
  observeEvent(input$range_10, {
    updateSliderInput(
      session, "years",
      value = c(2016, 2025)
    )
  })
  
  observeEvent(input$range_15, {
    updateSliderInput(
      session, "years",
      value = c(2011, 2025)
    )
  })
  
  observeEvent(input$range_all, {
    updateSliderInput(
      session, "years",
      value = c(2006, 2025)
    )
  })
  
  output$crime_plot <- renderPlotly({
    
    plot_data <- crime_data %>%
      filter(
        year >= input$years[1],
        year <= input$years[2]
      ) %>%
      arrange(year)
    
    selected_crimes <- input$crimes
    
    validate(
      need(
        length(selected_crimes) > 0,
        "Please select at least one crime category."
      )
    )
    
    p <- plot_ly()
    
    for (crime in selected_crimes) {
      
      crime_name <- names(crime_choices)[
        crime_choices == crime
      ]
      
      p <- p %>%
        add_trace(
          x = plot_data$year,
          y = plot_data[[crime]],
          type = "scatter",
          mode = "lines+markers",
          name = crime_name,
          
          line = list(
            color = crime_colors[[crime]],
            width = 3
          ),
          
          marker = list(
            color = crime_colors[[crime]],
            size = 7
          ),
          
          text = paste(
            "Crime:", crime_name,
            "<br>Year:", plot_data$year,
            "<br>Rate:", round(plot_data[[crime]], 2)
          ),
          hovertemplate = "%{text}<extra></extra>"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title = "Year",
          dtick = 2,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = TRUE,
          linecolor = "#D1D5DB"
        ),
        
        yaxis = list(
          title = "Rate per 100,000 People",
          type = if (input$log_scale) "log" else "linear",
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE
        ),
        
        hovermode = "x unified",
        
        margin = list(
          l = 70,
          r = 30,
          t = 30,
          b = 100
        ),
        
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      ) %>%
      config(
        displayModeBar = TRUE,
        displaylogo = FALSE,
        responsive = TRUE
      )
    
  })
}

shinyApp(ui = ui, server = server)