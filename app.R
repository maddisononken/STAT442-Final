library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidyr)

csv_path <- "State Crime 2024-2025 (FBI Tables 4 and 5 merged) - Combined.csv"

# ---- Load & clean ----
raw <- read.csv(csv_path, check.names = FALSE, stringsAsFactors = FALSE)

# Numbers may come through as text like "1,461.8" or "-6.6%": strip and convert
to_num <- function(x) suppressWarnings(as.numeric(gsub("[,%$ ]", "", as.character(x))))
id_cols <- c("State", "Region", "Division", "Data note")
crime <- raw %>%
  mutate(across(-any_of(id_cols), to_num)) %>%
  filter(Region != "Territory")          # drop Puerto Rico -> 50 states + DC

abbr <- c(setNames(state.abb, state.name), "District of Columbia" = "DC")
crime$abb <- abbr[crime$State]

# Crime types: label, statewide rate column prefix, count column prefix, area-type key
types <- data.frame(
  label = c("Violent crime (all)", "Property crime (all)", "Murder", "Rape", "Robbery",
            "Aggravated assault", "Burglary", "Larceny-theft", "Motor vehicle theft"),
  rate  = c("Violent rate", "Property rate", "Murder rate", "Rape rate", "Robbery rate",
            "Aggravated assault rate", "Burglary rate", "Larceny-theft rate",
            "Motor vehicle theft rate"),
  count = c("Violent crime", "Property crime", "Murder", "Rape", "Robbery",
            "Aggravated assault", "Burglary", "Larceny-theft", "Motor vehicle theft"),
  area  = c("violent", "property", "murder", "rape", "robbery", "aggravated assault",
            "burglary", "larceny-theft", "motor vehicle theft"),
  group = c("Total", "Total", rep("Violent", 4), rep("Property", 3)),
  stringsAsFactors = FALSE
)
type_choices <- setNames(types$label, types$label)
specific <- types$label[types$group != "Total"]
area_types <- c("Metro", "Nonmetro city", "Rural county")

# ---- UI ----
ui <- fluidPage(
  titlePanel("US Crime Rates by Geography (FBI, 2024-2025)"),
  radioButtons("view", NULL, inline = TRUE,
               choices = c("State map", "Regions", "Metro vs. rural")),
  hr(),
  sidebarLayout(
    sidebarPanel(width = 3,
                 # State map controls
                 conditionalPanel("input.view == 'State map'",
                                  selectInput("map_type", "Crime type", type_choices),
                                  radioButtons("map_measure", "Show",
                                               c("Rate 2025" = "2025", "Rate 2024" = "2024",
                                                 "% change 2024-25" = "% change"))
                 ),
                 # Region controls
                 conditionalPanel("input.view == 'Regions'",
                                  radioButtons("reg_mode", "Chart",
                                               c("Rate for one crime type" = "one",
                                                 "Mix of crime types in each region" = "mix")),
                                  conditionalPanel("input.reg_mode == 'one'",
                                                   selectInput("reg_type", "Crime type", type_choices)),
                                  conditionalPanel("input.reg_mode == 'mix'",
                                                   radioButtons("reg_mix_group", "Offenses",
                                                                c("Violent", "Property", "All specific offenses" = "All")),
                                                   radioButtons("reg_mix_scale", "Scale",
                                                                c("Rate per 100k" = "rate", "Share of region's offenses" = "share"))),
                                  selectInput("reg_year", "Year", c("2025", "2024"))
                 ),
                 # Area type controls
                 conditionalPanel("input.view == 'Metro vs. rural'",
                                  selectInput("area_type", "Crime type", type_choices),
                                  selectizeInput("area_states", "States to compare (up to 5)",
                                                 choices = sort(crime$State), multiple = TRUE,
                                                 selected = c("South Dakota", "North Dakota"),
                                                 options = list(maxItems = 5))
                 ),
                 helpText("Rates are offenses per 100,000 people. Region rates are",
                          "population-weighted (total offenses / total population).",
                          "Reported crimes do not reflect all crime.")
    ),
    mainPanel(width = 9,
              plotlyOutput("plot", height = "600px"),
              br(),
              tableOutput("tbl")
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  
  t_row <- function(lbl) types[types$label == lbl, ]
  
  # Population-weighted region rates from raw counts
  region_rates <- reactive({
    yr <- input$reg_year
    pop <- paste("Population", yr)
    lapply(seq_len(nrow(types)), function(i) {
      cnt <- paste(types$count[i], yr)
      crime %>% group_by(Region) %>%
        summarise(rate = sum(.data[[cnt]], na.rm = TRUE) /
                    sum(.data[[pop]], na.rm = TRUE) * 1e5, .groups = "drop") %>%
        mutate(type = types$label[i], group = types$group[i])
    }) %>% bind_rows()
  })
  
  # Long table of area-type rates for the chosen crime type
  area_data <- reactive({
    key <- t_row(input$area_type)$area
    cols <- paste(area_types, key, "rate 2025")
    crime %>% select(State, Region, all_of(cols)) %>%
      pivot_longer(all_of(cols), names_to = "Area", values_to = "Rate") %>%
      mutate(Area = factor(sub(paste0(" ", key, " rate 2025"), "", Area),
                           levels = area_types))
  })
  
  output$plot <- renderPlotly({
    if (input$view == "State map") {
      tr <- t_row(input$map_type)
      m  <- input$map_measure
      col <- paste(tr$rate, m)
      z <- crime[[col]]
      is_chg <- m == "% change"
      plot_geo(crime, locationmode = "USA-states") %>%
        add_trace(z = z, locations = ~abb, type = "choropleth",
                  text = ~paste0(State, "<br>", col, ": ",
                                 formatC(z, format = "f", digits = 1, big.mark = ","),
                                 if (is_chg) "%" else ""),
                  hoverinfo = "text",
                  colorscale = if (is_chg) "RdBu" else "Reds",
                  reversescale = is_chg,
                  zmid = if (is_chg) 0 else NULL,
                  colorbar = list(title = if (is_chg) "% change" else "Per 100k")) %>%
        layout(title = paste(input$map_type, "-", if (is_chg) "% change 2024-25" else paste("rate", m)),
               geo = list(scope = "usa", projection = list(type = "albers usa")))
      
    } else if (input$view == "Regions") {
      d <- region_rates()
      if (input$reg_mode == "one") {
        d <- d %>% filter(type == input$reg_type) %>% arrange(desc(rate))
        plot_ly(d, x = ~reorder(Region, -rate), y = ~rate, type = "bar",
                text = ~round(rate, 1), textposition = "outside",
                marker = list(color = "#3b6ea5")) %>%
          layout(title = paste(input$reg_type, "rate by region,", input$reg_year),
                 xaxis = list(title = ""), yaxis = list(title = "Per 100,000"))
      } else {
        g <- input$reg_mix_group
        d <- d %>% filter(type %in% specific, g == "All" | group == g) %>%
          group_by(Region) %>% mutate(share = rate / sum(rate) * 100) %>% ungroup()
        yv <- if (input$reg_mix_scale == "share") ~share else ~rate
        plot_ly(d, x = ~Region, y = yv, color = ~type, type = "bar") %>%
          layout(barmode = if (input$reg_mix_scale == "share") "stack" else "group",
                 title = paste("Crime mix by region,", input$reg_year),
                 xaxis = list(title = ""),
                 yaxis = list(title = if (input$reg_mix_scale == "share")
                   "% of region's offenses" else "Per 100,000"))
      }
      
    } else {
      validate(need(length(input$area_states) > 0, "Pick at least one state."))
      d <- area_data() %>% filter(State %in% input$area_states)
      plot_ly(d, x = ~Area, y = ~Rate, color = ~State, type = "bar",
              text = ~round(Rate, 1), textposition = "outside") %>%
        layout(barmode = "group",
               title = paste(input$area_type, "rate by area type (2025)"),
               xaxis = list(title = ""), yaxis = list(title = "Per 100,000"))
    }
  })
  
  # Supporting table under each chart
  output$tbl <- renderTable({
    if (input$view == "State map") {
      col <- paste(t_row(input$map_type)$rate, input$map_measure)
      crime %>% select(State, Region, Value = all_of(col)) %>%
        arrange(desc(Value)) %>% head(10) %>% rename(!!col := Value)
    } else if (input$view == "Regions") {
      region_rates() %>% filter(type %in% specific) %>%
        select(Region, type, rate) %>%
        pivot_wider(names_from = type, values_from = rate)
    } else {
      area_data() %>% filter(State %in% input$area_states) %>%
        pivot_wider(names_from = Area, values_from = Rate)
    }
  }, digits = 1, caption = "Supporting numbers", caption.placement = "top")
}

shinyApp(ui, server)