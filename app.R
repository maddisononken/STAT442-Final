
# Packages
library(shiny)
library(tidyverse)
library(readxl)
library(plotly)

# Import Five Excel Files
# Arrests by age
age_raw <- read_excel(
  "CIUS_Table_38_Arrests_by_Age_2025.xlsx",
  col_names = FALSE
)

# Arrests by sex
sex_raw <- read_excel(
  "CIUS_Table_42_Arrests_by_Sex_2025.xlsx",
  col_names = FALSE
)

# Arrests by race and ethnicity
race_a <- read_excel(
  "CIUS_Table_43A_Arrests_by_Race_and_Ethnicity_2025.xlsx",
  col_names = FALSE
)

race_b <- read_excel(
  "CIUS_Table_43B_Arrests_by_Race_and_Ethnicity_2025_Continued.xlsx",
  col_names = FALSE
)

race_c <- read_excel(
  "CIUS_Table_43C_Arrests_by_Race_and_Ethnicity_2025_Continued.xlsx",
  col_names = FALSE
)

age_column_names <- c(
  "offense",
  "total",
  "under_15",
  "under_18",
  "age_18_over",
  "under_10",
  "age_10_12",
  "age_13_14",
  "age_15",
  "age_16",
  "age_17",
  "age_18",
  "age_19",
  "age_20",
  "age_21",
  "age_22",
  "age_23",
  "age_24",
  "age_25_29",
  "age_30_34",
  "age_35_39",
  "age_40_44",
  "age_45_49",
  "age_50_54",
  "age_55_59",
  "age_60_64",
  "age_65_over"
)

age_data <- age_raw %>%
  slice(6:38) %>%
  setNames(age_column_names) %>%
  mutate(
    across(-offense, ~ as.numeric(as.character(.x)))
  )

# Keep the overall totals
age_summary <- age_data %>%
  filter(offense %in% c("TOTAL", "Total percent distribution1"))

# Keep individual offense categories
age_data <- age_data %>%
  filter(!offense %in% c("TOTAL", "Total percent distribution1"))

sex_column_names <- c(
  "offense",
  "total",
  "male",
  "female",
  "male_percent",
  "female_percent",
  "total_distribution",
  "male_distribution",
  "female_distribution"
)

sex_data <- sex_raw %>%
  slice(7:38) %>%
  setNames(sex_column_names) %>%
  mutate(
    across(-offense, ~ as.numeric(as.character(.x)))
  )

# Keep the overall total
sex_summary <- sex_data %>%
  filter(offense == "TOTAL")

# Keep individual offense categories
sex_data <- sex_data %>%
  filter(offense != "TOTAL")

race_column_names <- c(
  "offense",
  "race_total",
  "race_white",
  "race_black",
  "race_american_indian",
  "race_asian",
  "race_pacific_islander",
  "race_pct_total",
  "race_pct_white",
  "race_pct_black",
  "race_pct_american_indian",
  "race_pct_asian",
  "race_pct_pacific_islander",
  "ethnicity_total",
  "ethnicity_hispanic",
  "ethnicity_not_hispanic",
  "ethnicity_pct_total",
  "ethnicity_pct_hispanic",
  "ethnicity_pct_not_hispanic"
)

race_a_data <- race_a %>%
  slice(8:38) %>%
  setNames(race_column_names) %>%
  mutate(
    across(-offense, ~ as.numeric(as.character(.x)))
  )

# Keep the overall total
race_a_summary <- race_a_data %>%
  filter(offense == "TOTAL")

# Keep individual offense categories
race_a_data <- race_a_data %>%
  filter(offense != "TOTAL")

race_b_data <- race_b %>%
  slice(8:38) %>%
  setNames(race_column_names) %>%
  mutate(
    across(-offense, ~ as.numeric(as.character(.x)))
  )

race_c_data <- race_c %>%
  slice(8:38) %>%
  setNames(race_column_names) %>%
  mutate(
    across(-offense, ~ as.numeric(as.character(.x)))
  )

race_b_summary <- race_b_data %>%
  filter(offense == "TOTAL")

race_b_data <- race_b_data %>%
  filter(offense != "TOTAL")


race_c_summary <- race_c_data %>%
  filter(offense == "TOTAL")

race_c_data <- race_c_data %>%
  filter(offense != "TOTAL")

race_a_data <- race_a_data %>%
  mutate(age_group = "All ages")

race_b_data <- race_b_data %>%
  mutate(age_group = "Under 18")

race_c_data <- race_c_data %>%
  mutate(age_group = "18 and over")

race_data <- bind_rows(
  race_a_data,
  race_b_data,
  race_c_data
)

race_data %>%
  count(age_group)

age_plot_data <- age_data %>%
  select(offense, age_15:age_65_over) %>%
  pivot_longer(
    cols = -offense,
    names_to = "age_group",
    values_to = "arrests"
  )

head(age_plot_data)

sex_plot_data <- sex_data %>%
  select(offense, male_percent, female_percent) %>%
  pivot_longer(
    cols = c(male_percent, female_percent),
    names_to = "sex",
    values_to = "percentage"
  ) %>%
  mutate(
    sex = recode(
      sex,
      male_percent = "Male",
      female_percent = "Female"
    )
  )

race_plot_data <- race_data %>%
  select(
    offense,
    age_group,
    race_pct_white,
    race_pct_black,
    race_pct_american_indian,
    race_pct_asian,
    race_pct_pacific_islander
  ) %>%
  pivot_longer(
    cols = starts_with("race_pct_"),
    names_to = "race",
    values_to = "percentage"
  ) %>%
  mutate(
    race = recode(
      race,
      race_pct_white = "White",
      race_pct_black = "Black or African American",
      race_pct_american_indian = "American Indian or Alaska Native",
      race_pct_asian = "Asian",
      race_pct_pacific_islander = "Native Hawaiian or Other Pacific Islander"
    )
  )

ethnicity_plot_data <- race_data %>%
  select(
    offense,
    age_group,
    ethnicity_pct_hispanic,
    ethnicity_pct_not_hispanic
  ) %>%
  pivot_longer(
    cols = starts_with("ethnicity_pct_"),
    names_to = "ethnicity",
    values_to = "percentage"
  ) %>%
  mutate(
    ethnicity = recode(
      ethnicity,
      ethnicity_pct_hispanic = "Hispanic or Latino",
      ethnicity_pct_not_hispanic = "Not Hispanic or Latino"
    )
  )

age_plot_data <- age_data %>%
  select(
    offense,
    under_10,
    age_10_12,
    age_13_14,
    age_15:age_65_over
  ) %>%
  pivot_longer(
    cols = -offense,
    names_to = "age_group",
    values_to = "arrests"
  ) %>%
  mutate(
    age_group = recode(
      age_group,
      under_10 = "Under 10",
      age_10_12 = "10–12",
      age_13_14 = "13–14",
      age_15 = "15",
      age_16 = "16",
      age_17 = "17",
      age_18 = "18",
      age_19 = "19",
      age_20 = "20",
      age_21 = "21",
      age_22 = "22",
      age_23 = "23",
      age_24 = "24",
      age_25_29 = "25–29",
      age_30_34 = "30–34",
      age_35_39 = "35–39",
      age_40_44 = "40–44",
      age_45_49 = "45–49",
      age_50_54 = "50–54",
      age_55_59 = "55–59",
      age_60_64 = "60–64",
      age_65_over = "65 and over"
    )
  )

ui <- fluidPage(
  
  titlePanel("Arrests by Demographics"),
  
  h4("Explore arrest patterns across different demographic groups"),
  
  hr(),
  
  h3("Arrests by Age"),
  
  selectInput(
    "age_offense",
    "Select an offense:",
    choices = sort(unique(age_plot_data$offense))
  ),
  
  plotlyOutput("age_plot"),
  
  hr(),
  
  h3("Arrests by Sex"),
  
  selectInput(
    "sex_offense",
    "Select an offense:",
    choices = sort(unique(sex_plot_data$offense))
  ),
  
  plotlyOutput("sex_plot"),
  
  hr(),
  
  h3("Arrests by Race"),
  
  selectInput(
    "race_offense",
    "Select an offense:",
    choices = sort(unique(race_plot_data$offense))
  ),
  
  selectInput(
    "race_age",
    "Select an age group:",
    choices = c("All ages", "Under 18", "18 and over")
  ),
  
  plotlyOutput("race_plot"),
  
  hr(),
  
  h3("Arrests by Ethnicity"),
  
  selectInput(
    "ethnicity_offense",
    "Select an offense:",
    choices = sort(unique(ethnicity_plot_data$offense))
  ),
  
  selectInput(
    "ethnicity_age",
    "Select an age group:",
    choices = c("All ages", "Under 18", "18 and over")
  ),
  
  plotlyOutput("ethnicity_plot")
  
)

server <- function(input, output, session) {
  
  output$age_plot <- renderPlotly({
    
    age_plot_data %>%
      filter(offense == input$age_offense) %>%
      plot_ly(
        x = ~age_group,
        y = ~arrests,
        type = "bar",
        marker = list(color = "#285F78"),
        hovertemplate = paste(
          "Age group: %{x}<br>",
          "Arrests: %{y:,.0f}",
          "<extra></extra>"
        )
      ) %>%
      layout(
        xaxis = list(
          title = "Age Group",
          categoryorder = "array",
          categoryarray = c(
            "Under 10", "10–12", "13–14",
            "15", "16", "17", "18", "19", "20",
            "21", "22", "23", "24", "25–29",
            "30–34", "35–39", "40–44", "45–49",
            "50–54", "55–59", "60–64", "65 and over"
          )
        ),
        yaxis = list(
          title = "Number of Arrests",
          separatethousands = TRUE
        ),
        bargap = 0.25
      )
    
  })
  
  output$sex_plot <- renderPlotly({
    
    sex_plot_data %>%
      filter(offense == input$sex_offense) %>%
      plot_ly(
        x = ~sex,
        y = ~percentage,
        type = "bar",
        marker = list(color = c("#285F78", "#D97706")),
        hovertemplate = paste(
          "Sex: %{x}<br>",
          "Percentage: %{y:.1f}%",
          "<extra></extra>"
        )
      ) %>%
      layout(
        xaxis = list(title = "Sex"),
        yaxis = list(
          title = "Percentage of Arrests",
          ticksuffix = "%",
          range = c(0, 100)
        ),
        bargap = 0.4
      )
    
  })
  
  
  output$race_plot <- renderPlotly({
    
    race_plot_data %>%
      filter(
        offense == input$race_offense,
        age_group == input$race_age
      ) %>%
      plot_ly(
        x = ~race,
        y = ~percentage,
        type = "bar",
        marker = list(color = "#285F78"),
        hovertemplate = paste(
          "Race: %{x}<br>",
          "Percentage: %{y:.1f}%",
          "<extra></extra>"
        )
      ) %>%
      layout(
        xaxis = list(
          title = "Race",
          tickangle = -30
        ),
        yaxis = list(
          title = "Percentage of Arrests",
          ticksuffix = "%",
          range = c(0, 100)
        ),
        bargap = 0.3
      )
    
  })
  
  
  output$ethnicity_plot <- renderPlotly({
    
    ethnicity_plot_data %>%
      filter(
        offense == input$ethnicity_offense,
        age_group == input$ethnicity_age
      ) %>%
      plot_ly(
        x = ~ethnicity,
        y = ~percentage,
        type = "bar",
        marker = list(color = "#D97706"),
        hovertemplate = paste(
          "Ethnicity: %{x}<br>",
          "Percentage: %{y:.1f}%",
          "<extra></extra>"
        )
      ) %>%
      layout(
        xaxis = list(
          title = "Ethnicity"
        ),
        yaxis = list(
          title = "Percentage of Arrests",
          ticksuffix = "%",
          range = c(0, 100)
        ),
        bargap = 0.4
      )
    
  })

}

shinyApp(ui = ui, server = server)