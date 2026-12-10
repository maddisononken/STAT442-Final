# =============================================================================
# STAT 442 Final Project: Crime & Arrests in the United States
# Combined Shiny app:
#   1. Introduction
#   2. Arrests by Demographics   (from app.R)
#   3. Geographic Analysis       (from Geographic_analysis_app.R)
#
# Run from the project folder (the one holding the data files):
#   shiny::runApp()
# =============================================================================

# ---- Packages ----------------------------------------------------------------
library(shiny)
library(bslib)
library(tidyverse)
library(readxl)
library(plotly)

# ---- Shared look -------------------------------------------------------------
pal <- list(
  navy   = "#1F3A5F",
  teal   = "#285F78",
  amber  = "#D97706",
  slate  = "#5B6B7F",
  red    = "#B23A48",
  bg     = "#F6F7F9"
)

# Colors for multi-series charts (offense mix, state comparison)
series_cols <- c("#285F78", "#D97706", "#7A4E9E", "#2E8B57", "#B23A48",
                 "#3B82C4", "#C2A13A", "#6B7280", "#D46A9F")

app_theme <- bs_theme(
  version   = 5,
  bg        = "#FFFFFF",
  fg        = "#1E2A38",
  primary   = pal$teal,
  secondary = pal$slate,
  warning   = pal$amber,
  base_font    = font_collection("Inter", "system-ui", "-apple-system",
                                 "Segoe UI", "Roboto", "sans-serif"),
  heading_font = font_collection("Inter", "system-ui", "sans-serif"),
  "border-radius" = "0.6rem"
)

app_css <- "
body { background: #F6F7F9; }
.navbar { box-shadow: 0 2px 8px rgba(0,0,0,.12); }
.navbar-brand { font-weight: 700; letter-spacing: .2px; }
.card { border: 1px solid #E5E8EC; box-shadow: 0 1px 3px rgba(16,24,40,.06); }
.card-header { background: #FFFFFF; font-weight: 600; }
.hero {
  background: linear-gradient(135deg, #1F3A5F 0%, #285F78 60%, #2F7A8F 100%);
  color: #fff; border-radius: .9rem; padding: 2.2rem 2.4rem; margin-bottom: 1.2rem;
}
.hero h1 { font-weight: 800; font-size: 2.1rem; margin-bottom: .4rem; }
.hero p  { font-size: 1.05rem; opacity: .92; max-width: 780px; margin-bottom: 0; }
.hero .tag {
  display: inline-block; background: rgba(255,255,255,.16); border-radius: 999px;
  padding: .2rem .8rem; font-size: .8rem; margin-bottom: .8rem; letter-spacing: .4px;
}
.explore-card h5 { font-weight: 700; }
.explore-card ul { padding-left: 1.1rem; margin-bottom: .6rem; }
.bslib-value-box .value-box-title { font-size: .85rem; text-transform: uppercase;
  letter-spacing: .5px; opacity: .85; }
.bslib-value-box .value-box-value { font-weight: 800; }
.sidebar .form-label, .sidebar label { font-weight: 600; font-size: .9rem; }
.note { font-size: .82rem; color: #5B6B7F; }
.table { font-size: .9rem; }
.table caption { font-weight: 600; color: #1E2A38; }
"

# Apply a consistent plotly look
style_plot <- function(p, margin = list(t = 50, r = 20, b = 60, l = 70), ...) {
  p %>%
    layout(
      font = list(family = "Inter, system-ui, sans-serif", size = 13, color = "#1E2A38"),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = "#C9D1DA",
                        font = list(color = "#1E2A38")),
      margin = margin,
      ...
    ) %>%
    config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"))
}

# Strip FBI footnote markers (e.g. "Violent crime2" -> "Violent crime")
clean_offense <- function(x) str_trim(str_remove(x, "\\d+$"))


# =============================================================================
# DATA: National trend (CIUS Table 1) — used on the Introduction tab
# =============================================================================
trend_raw <- read_excel(
  "CIUS_Table_1_Crime_in_the_United_States_by_Volume_and_Rate_per_100000_Inhabitants_2006-2025.xlsx",
  col_names = FALSE
)

trend <- trend_raw %>%
  slice(5:24) %>%
  select(year = 1, population = 2, violent = 3, violent_rate = 4,
         property = 13, property_rate = 14) %>%
  mutate(
    year = as.integer(substr(year, 1, 4)),         # "20214" (footnoted 2021) -> 2021
    across(-year, ~ as.numeric(as.character(.x)))
  )

trend_2025 <- trend %>% filter(year == 2025)
trend_2006 <- trend %>% filter(year == 2006)


# =============================================================================
# DATA: Arrests by Demographics (from app.R)
# =============================================================================
age_raw  <- read_excel("CIUS_Table_38_Arrests_by_Age_2025.xlsx", col_names = FALSE)
sex_raw  <- read_excel("CIUS_Table_42_Arrests_by_Sex_2025.xlsx", col_names = FALSE)
race_a   <- read_excel("CIUS_Table_43A_Arrests_by_Race_and_Ethnicity_2025.xlsx", col_names = FALSE)
race_b   <- read_excel("CIUS_Table_43B_Arrests_by_Race_and_Ethnicity_2025_Continued.xlsx", col_names = FALSE)
race_c   <- read_excel("CIUS_Table_43C_Arrests_by_Race_and_Ethnicity_2025_Continued.xlsx", col_names = FALSE)

age_column_names <- c(
  "offense", "total", "under_15", "under_18", "age_18_over",
  "under_10", "age_10_12", "age_13_14", "age_15", "age_16", "age_17",
  "age_18", "age_19", "age_20", "age_21", "age_22", "age_23", "age_24",
  "age_25_29", "age_30_34", "age_35_39", "age_40_44", "age_45_49",
  "age_50_54", "age_55_59", "age_60_64", "age_65_over"
)

age_data <- age_raw %>%
  slice(6:38) %>%
  setNames(age_column_names) %>%
  mutate(across(-offense, ~ as.numeric(as.character(.x))))

age_summary <- age_data %>% filter(offense %in% c("TOTAL", "Total percent distribution1"))
age_data    <- age_data %>% filter(!offense %in% c("TOTAL", "Total percent distribution1"))

sex_column_names <- c(
  "offense", "total", "male", "female", "male_percent", "female_percent",
  "total_distribution", "male_distribution", "female_distribution"
)

sex_data <- sex_raw %>%
  slice(7:38) %>%
  setNames(sex_column_names) %>%
  mutate(across(-offense, ~ as.numeric(as.character(.x))))

sex_summary <- sex_data %>% filter(offense == "TOTAL")
sex_data    <- sex_data %>% filter(offense != "TOTAL")

race_column_names <- c(
  "offense", "race_total", "race_white", "race_black", "race_american_indian",
  "race_asian", "race_pacific_islander", "race_pct_total", "race_pct_white",
  "race_pct_black", "race_pct_american_indian", "race_pct_asian",
  "race_pct_pacific_islander", "ethnicity_total", "ethnicity_hispanic",
  "ethnicity_not_hispanic", "ethnicity_pct_total", "ethnicity_pct_hispanic",
  "ethnicity_pct_not_hispanic"
)

prep_race <- function(raw, label) {
  raw %>%
    slice(8:38) %>%
    setNames(race_column_names) %>%
    mutate(across(-offense, ~ as.numeric(as.character(.x)))) %>%
    filter(offense != "TOTAL") %>%
    mutate(age_group = label)
}

race_data <- bind_rows(
  prep_race(race_a, "All ages"),
  prep_race(race_b, "Under 18"),
  prep_race(race_c, "18 and over")
)

# Readable offense names (drop footnote digits), and drop the
# "... percent distribution" rows, which are percentages rather than offenses
tidy_offenses <- function(d) {
  d %>%
    mutate(offense = clean_offense(offense)) %>%
    filter(!str_detect(offense, "percent distribution"))
}
age_data  <- tidy_offenses(age_data)
sex_data  <- tidy_offenses(sex_data)
race_data <- tidy_offenses(race_data)

age_levels <- c(
  "Under 10", "10–12", "13–14", "15", "16", "17", "18", "19", "20",
  "21", "22", "23", "24", "25–29", "30–34", "35–39", "40–44", "45–49",
  "50–54", "55–59", "60–64", "65 and over"
)

age_plot_data <- age_data %>%
  select(offense, under_10, age_10_12, age_13_14, age_15:age_65_over) %>%
  pivot_longer(-offense, names_to = "age_group", values_to = "arrests") %>%
  mutate(
    age_group = recode(
      age_group,
      under_10 = "Under 10", age_10_12 = "10–12", age_13_14 = "13–14",
      age_15 = "15", age_16 = "16", age_17 = "17", age_18 = "18",
      age_19 = "19", age_20 = "20", age_21 = "21", age_22 = "22",
      age_23 = "23", age_24 = "24", age_25_29 = "25–29", age_30_34 = "30–34",
      age_35_39 = "35–39", age_40_44 = "40–44", age_45_49 = "45–49",
      age_50_54 = "50–54", age_55_59 = "55–59", age_60_64 = "60–64",
      age_65_over = "65 and over"
    )
  )

sex_plot_data <- sex_data %>%
  select(offense, total, male, female, male_percent, female_percent) %>%
  pivot_longer(c(male_percent, female_percent), names_to = "sex", values_to = "percentage") %>%
  mutate(
    count = if_else(sex == "male_percent", male, female),
    sex   = recode(sex, male_percent = "Male", female_percent = "Female")
  )

race_plot_data <- race_data %>%
  select(offense, age_group, starts_with("race_pct_"), -race_pct_total) %>%
  pivot_longer(starts_with("race_pct_"), names_to = "race", values_to = "percentage") %>%
  mutate(
    race = recode(
      race,
      race_pct_white            = "White",
      race_pct_black            = "Black or African American",
      race_pct_american_indian  = "American Indian or Alaska Native",
      race_pct_asian            = "Asian",
      race_pct_pacific_islander = "Native Hawaiian or Other Pacific Islander"
    )
  )

ethnicity_plot_data <- race_data %>%
  select(offense, age_group, ethnicity_pct_hispanic, ethnicity_pct_not_hispanic) %>%
  pivot_longer(starts_with("ethnicity_pct_"), names_to = "ethnicity", values_to = "percentage") %>%
  mutate(
    ethnicity = recode(
      ethnicity,
      ethnicity_pct_hispanic     = "Hispanic or Latino",
      ethnicity_pct_not_hispanic = "Not Hispanic or Latino"
    )
  )

offense_choices <- sort(unique(age_plot_data$offense))
default_offense <- if ("Violent crime" %in% offense_choices) "Violent crime" else offense_choices[1]

total_arrests  <- sex_summary$total
male_share     <- sex_summary$male_percent
under18_share  <- age_summary %>% filter(offense == "Total percent distribution1") %>% pull(under_18)


# =============================================================================
# DATA: Geographic Analysis (from Geographic_analysis_app.R)
# =============================================================================
csv_path <- "State Crime 2024-2025 (FBI Tables 4 and 5 merged) - Combined.csv"
raw <- read.csv(csv_path, check.names = FALSE, stringsAsFactors = FALSE,
                fileEncoding = "UTF-8-BOM")

to_num  <- function(x) suppressWarnings(as.numeric(gsub("[,%$ ]", "", as.character(x))))
id_cols <- c("State", "Region", "Division", "Data note")

crime <- raw %>%
  mutate(across(-any_of(id_cols), to_num)) %>%
  filter(Region != "Territory")                  # 50 states + DC

abbr <- c(setNames(state.abb, state.name), "District of Columbia" = "DC")
crime$abb <- abbr[crime$State]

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
specific     <- types$label[types$group != "Total"]
area_types   <- c("Metro", "Nonmetro city", "Rural county")

n_states_down <- sum(crime$`Violent rate % change` < 0, na.rm = TRUE)


# =============================================================================
# UI
# =============================================================================

# ---- Tab 1: Introduction ----------------------------------------------------
intro_tab <- nav_panel(
  title = "Introduction",
  icon  = icon("house"),
  div(
    class = "container-xxl py-3",

    div(
      class = "hero",
      span(class = "tag", "STAT 442 · FINAL PROJECT"),
      h1("Crime & Arrests in the United States"),
      p("An interactive look at the FBI's 2025 Crime in the United States data:",
        "who is arrested, for what, and how crime rates differ across states,",
        "regions, and metro versus rural areas.")
    ),

    layout_column_wrap(
      width = 1/4, fill = FALSE,
      value_box(
        title = "Violent crime rate, 2025",
        value = format(round(trend_2025$violent_rate, 1), nsmall = 1),
        p("per 100,000 people"),
        p(sprintf("%.0f%% lower than 2006",
                  100 * (1 - trend_2025$violent_rate / trend_2006$violent_rate))),
        showcase = icon("hand-fist"), theme = value_box_theme(bg = pal$navy, fg = "#fff")
      ),
      value_box(
        title = "Property crime rate, 2025",
        value = format(round(trend_2025$property_rate, 1), big.mark = ",", nsmall = 1),
        p("per 100,000 people"),
        p(sprintf("%.0f%% lower than 2006",
                  100 * (1 - trend_2025$property_rate / trend_2006$property_rate))),
        showcase = icon("house-crack"), theme = value_box_theme(bg = pal$teal, fg = "#fff")
      ),
      value_box(
        title = "Arrests reported, 2025",
        value = format(total_arrests, big.mark = ","),
        p(sprintf("%.1f%% male", male_share)),
        p(sprintf("%.1f%% under age 18", under18_share)),
        showcase = icon("handcuffs"), theme = value_box_theme(bg = pal$amber, fg = "#fff")
      ),
      value_box(
        title = "States with falling violent crime",
        value = sprintf("%d of %d", n_states_down, nrow(crime)),
        p("2024 → 2025 rate change"),
        p("50 states + DC"),
        showcase = icon("arrow-trend-down"), theme = value_box_theme(bg = pal$slate, fg = "#fff")
      )
    ),

    br(),

    layout_columns(
      col_widths = c(8, 4),
      card(
        full_screen = TRUE,
        card_header("National crime rates, 2006–2025"),
        radioButtons("trend_measure", NULL, inline = TRUE,
                     choices = c("Violent crime" = "violent_rate",
                                 "Property crime" = "property_rate")),
        plotlyOutput("trend_plot", height = "340px"),
        div(class = "note",
            "2021 is marked with an open circle: the FBI notes that 2021 estimates are",
            "below the threshold for national representativeness and are not comparable",
            "to other years.")
      ),
      card(
        card_header("About the data"),
        p("All data come from the FBI's ",
          tags$em("Crime in the United States"), " (CIUS) 2025 release."),
        tags$ul(
          tags$li(tags$b("Table 1:"), " national volume and rates, 2006–2025"),
          tags$li(tags$b("Tables 38, 42, 43A–C:"), " arrests by age, sex, race, and ethnicity"),
          tags$li(tags$b("Tables 4 & 5:"), " state-level offenses and rates, 2024–2025,",
                  " including metro / nonmetro / rural breakdowns")
        ),
        p(class = "note",
          "Rates are offenses per 100,000 inhabitants. Reported crime does not capture",
          "all crime, and arrest counts reflect the agencies that submitted data",
          "(14,108 agencies covering about 313 million people in 2025).")
      )
    ),

    br(),

    layout_column_wrap(
      width = 1/2, fill = FALSE,
      card(
        class = "explore-card",
        card_body(
          h5(icon("users"), " Arrests by Demographics"),
          p("How do arrests break down by the characteristics of the people arrested?"),
          tags$ul(
            tags$li("Arrest counts across 22 age groups for any offense"),
            tags$li("Male vs. female share of arrests"),
            tags$li("Race and ethnicity shares, for all ages, juveniles, and adults")
          ),
          actionButton("go_demo", "Explore demographics", class = "btn-primary",
                       icon = icon("arrow-right"))
        )
      ),
      card(
        class = "explore-card",
        card_body(
          h5(icon("map-location-dot"), " Geographic Analysis"),
          p("Where is crime highest, and how has it changed from 2024 to 2025?"),
          tags$ul(
            tags$li("State choropleth map of rates and year-over-year change"),
            tags$li("Population-weighted rates and offense mix by Census region"),
            tags$li("Metro vs. nonmetro city vs. rural county comparisons")
          ),
          actionButton("go_geo", "Explore geography", class = "btn-primary",
                       icon = icon("arrow-right"))
        )
      )
    )
  )
)

# ---- Tab 2: Arrests by Demographics -----------------------------------------
age_select_groups <- c("All ages", "Under 18", "18 and over")

demo_tab <- nav_panel(
  title = "Arrests by Demographics",
  value = "demographics",
  icon  = icon("users"),
  navset_card_underline(
    full_screen = TRUE,
    title = "Explore arrest patterns across demographic groups (2025)",

    nav_panel(
      "Age",
      layout_sidebar(
        sidebar = sidebar(
          width = 290,
          selectInput("age_offense", "Offense", choices = offense_choices,
                      selected = default_offense),
          uiOutput("age_stats"),
          div(class = "note", "Counts of arrests by single year of age (15–24)",
              "and by age band elsewhere, so bar widths are not equal-length age ranges.")
        ),
        plotlyOutput("age_plot", height = "520px")
      )
    ),

    nav_panel(
      "Sex",
      layout_sidebar(
        sidebar = sidebar(
          width = 290,
          selectInput("sex_offense", "Offense", choices = sort(unique(sex_plot_data$offense)),
                      selected = default_offense),
          uiOutput("sex_stats")
        ),
        plotlyOutput("sex_plot", height = "520px")
      )
    ),

    nav_panel(
      "Race",
      layout_sidebar(
        sidebar = sidebar(
          width = 290,
          selectInput("race_offense", "Offense", choices = sort(unique(race_plot_data$offense)),
                      selected = default_offense),
          radioButtons("race_age", "Age group", choices = age_select_groups),
          div(class = "note", "Shares of arrests for which race was reported.")
        ),
        plotlyOutput("race_plot", height = "520px")
      )
    ),

    nav_panel(
      "Ethnicity",
      layout_sidebar(
        sidebar = sidebar(
          width = 290,
          selectInput("ethnicity_offense", "Offense",
                      choices = sort(unique(ethnicity_plot_data$offense)),
                      selected = default_offense),
          radioButtons("ethnicity_age", "Age group", choices = age_select_groups),
          div(class = "note", "Shares of arrests for which ethnicity was reported.")
        ),
        plotlyOutput("ethnicity_plot", height = "520px")
      )
    )
  )
)

# ---- Tab 3: Geographic Analysis ---------------------------------------------
geo_tab <- nav_panel(
  title = "Geographic Analysis",
  value = "geography",
  icon  = icon("map-location-dot"),
  layout_sidebar(
    sidebar = sidebar(
      width = 310,
      radioButtons("view", "View",
                   choices = c("State map", "Regions", "Metro vs. rural")),
      hr(),
      conditionalPanel(
        "input.view == 'State map'",
        selectInput("map_type", "Crime type", type_choices),
        radioButtons("map_measure", "Show",
                     c("Rate 2025" = "2025", "Rate 2024" = "2024",
                       "% change 2024-25" = "% change"))
      ),
      conditionalPanel(
        "input.view == 'Regions'",
        radioButtons("reg_mode", "Chart",
                     c("Rate for one crime type" = "one",
                       "Mix of crime types in each region" = "mix")),
        conditionalPanel("input.reg_mode == 'one'",
                         selectInput("reg_type", "Crime type", type_choices)),
        conditionalPanel("input.reg_mode == 'mix'",
                         radioButtons("reg_mix_group", "Offenses",
                                      c("Violent", "Property", "All specific offenses" = "All")),
                         radioButtons("reg_mix_scale", "Scale",
                                      c("Rate per 100k" = "rate",
                                        "Share of region's offenses" = "share"))),
        selectInput("reg_year", "Year", c("2025", "2024"))
      ),
      conditionalPanel(
        "input.view == 'Metro vs. rural'",
        selectInput("area_type", "Crime type", type_choices),
        selectizeInput("area_states", "States to compare (up to 5)",
                       choices = sort(crime$State), multiple = TRUE,
                       selected = c("South Dakota", "North Dakota"),
                       options = list(maxItems = 5))
      ),
      div(class = "note",
          "Rates are offenses per 100,000 people. Region rates are population-weighted",
          "(total offenses ÷ total population). Reported crimes do not reflect all crime.")
    ),
    card(
      full_screen = TRUE,
      card_header(textOutput("geo_title", inline = TRUE)),
      plotlyOutput("geo_plot", height = "560px")
    ),
    card(
      card_header("Supporting numbers"),
      div(style = "overflow-x: auto;", tableOutput("geo_tbl"))
    )
  )
)

# ---- Page --------------------------------------------------------------------
ui <- page_navbar(
  id     = "main_nav",
  title  = tags$span(icon("scale-balanced"), " U.S. Crime Explorer"),
  theme  = app_theme,
  bg     = pal$navy,
  inverse = TRUE,
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    tags$style(HTML(app_css))
  ),
  intro_tab,
  demo_tab,
  geo_tab,
  nav_spacer(),
  nav_item(tags$span(class = "navbar-text small", "Source: FBI CIUS 2025"))
)


# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  # ---- Introduction ----------------------------------------------------------
  observeEvent(input$go_demo, nav_select("main_nav", "demographics"))
  observeEvent(input$go_geo,  nav_select("main_nav", "geography"))

  output$trend_plot <- renderPlotly({
    col   <- input$trend_measure
    lab   <- if (col == "violent_rate") "Violent crime rate" else "Property crime rate"
    color <- if (col == "violent_rate") pal$navy else pal$amber
    d <- trend %>% mutate(y = .data[[col]], flag = year == 2021)

    plot_ly(d, x = ~year, y = ~y, type = "scatter", mode = "lines+markers",
            line = list(color = color, width = 3),
            marker = list(color = ifelse(d$flag, "#FFFFFF", color), size = 8,
                          line = list(color = color, width = 2)),
            hovertemplate = paste0("%{x}<br>", lab, ": %{y:,.1f} per 100k<extra></extra>")) %>%
      layout(
        xaxis = list(title = "", dtick = 2, showgrid = FALSE),
        yaxis = list(title = "Per 100,000 people", rangemode = "tozero",
                     gridcolor = "#E8ECF0", separatethousands = TRUE),
        showlegend = FALSE
      ) %>%
      style_plot()
  })

  # ---- Demographics: Age -----------------------------------------------------
  output$age_stats <- renderUI({
    r <- age_data %>% filter(offense == input$age_offense)
    req(nrow(r) == 1)
    tagList(
      div(class = "mb-2", tags$b(format(r$total, big.mark = ",")), " total arrests"),
      div(class = "mb-2", tags$b(sprintf("%.1f%%", 100 * r$under_18 / r$total)), " under 18"),
      div(class = "mb-3", tags$b(sprintf("%.1f%%", 100 * r$age_18_over / r$total)), " 18 and over")
    )
  })

  output$age_plot <- renderPlotly({
    age_plot_data %>%
      filter(offense == input$age_offense) %>%
      plot_ly(
        x = ~age_group, y = ~arrests, type = "bar",
        marker = list(color = pal$teal),
        hovertemplate = "Age group: %{x}<br>Arrests: %{y:,.0f}<extra></extra>"
      ) %>%
      layout(
        title = list(text = paste0("<b>Arrests by age</b> · ", input$age_offense),
                     x = 0, xanchor = "left"),
        xaxis = list(title = "Age group", categoryorder = "array", categoryarray = age_levels),
        yaxis = list(title = "Number of arrests", separatethousands = TRUE,
                     gridcolor = "#E8ECF0"),
        bargap = 0.25
      ) %>%
      style_plot()
  })

  # ---- Demographics: Sex -----------------------------------------------------
  output$sex_stats <- renderUI({
    r <- sex_data %>% filter(offense == input$sex_offense)
    req(nrow(r) == 1)
    tagList(
      div(class = "mb-2", tags$b(format(r$total, big.mark = ",")), " total arrests"),
      div(class = "mb-2", tags$b(format(r$male, big.mark = ",")), " male"),
      div(class = "mb-3", tags$b(format(r$female, big.mark = ",")), " female")
    )
  })

  output$sex_plot <- renderPlotly({
    d <- sex_plot_data %>% filter(offense == input$sex_offense)
    plot_ly(
      d, x = ~sex, y = ~percentage, type = "bar",
      marker = list(color = ifelse(d$sex == "Male", pal$teal, pal$amber)),
      text = ~sprintf("%.1f%%", percentage), textposition = "outside",
      customdata = ~count,
      hovertemplate = "Sex: %{x}<br>Share: %{y:.1f}%<br>Arrests: %{customdata:,.0f}<extra></extra>"
    ) %>%
      layout(
        title = list(text = paste0("<b>Arrests by sex</b> · ", input$sex_offense),
                     x = 0, xanchor = "left"),
        xaxis = list(title = ""),
        yaxis = list(title = "Percentage of arrests", ticksuffix = "%",
                     range = c(0, 105), gridcolor = "#E8ECF0"),
        bargap = 0.5
      ) %>%
      style_plot()
  })

  # ---- Demographics: Race ----------------------------------------------------
  output$race_plot <- renderPlotly({
    race_plot_data %>%
      filter(offense == input$race_offense, age_group == input$race_age) %>%
      arrange(percentage) %>%
      mutate(race = factor(race, levels = race)) %>%
      plot_ly(
        y = ~race, x = ~percentage, type = "bar", orientation = "h",
        marker = list(color = pal$teal),
        text = ~sprintf("%.1f%%", percentage), textposition = "outside",
        hovertemplate = "%{y}<br>Share: %{x:.1f}%<extra></extra>"
      ) %>%
      layout(
        title = list(text = paste0("<b>Arrests by race</b> · ", input$race_offense,
                                   " · ", input$race_age),
                     x = 0, xanchor = "left"),
        xaxis = list(title = "Percentage of arrests", ticksuffix = "%",
                     range = c(0, 105), gridcolor = "#E8ECF0"),
        yaxis = list(title = ""),
        bargap = 0.35
      ) %>%
      style_plot(margin = list(t = 50, r = 30, b = 60, l = 280))
  })

  # ---- Demographics: Ethnicity -----------------------------------------------
  output$ethnicity_plot <- renderPlotly({
    d <- ethnicity_plot_data %>%
      filter(offense == input$ethnicity_offense, age_group == input$ethnicity_age)
    plot_ly(
      d, x = ~ethnicity, y = ~percentage, type = "bar",
      marker = list(color = ifelse(d$ethnicity == "Hispanic or Latino", pal$amber, pal$slate)),
      text = ~sprintf("%.1f%%", percentage), textposition = "outside",
      hovertemplate = "%{x}<br>Share: %{y:.1f}%<extra></extra>"
    ) %>%
      layout(
        title = list(text = paste0("<b>Arrests by ethnicity</b> · ", input$ethnicity_offense,
                                   " · ", input$ethnicity_age),
                     x = 0, xanchor = "left"),
        xaxis = list(title = ""),
        yaxis = list(title = "Percentage of arrests", ticksuffix = "%",
                     range = c(0, 105), gridcolor = "#E8ECF0"),
        bargap = 0.5
      ) %>%
      style_plot()
  })

  # ---- Geographic ------------------------------------------------------------
  t_row <- function(lbl) types[types$label == lbl, ]

  region_rates <- reactive({
    yr  <- input$reg_year
    pop <- paste("Population", yr)
    lapply(seq_len(nrow(types)), function(i) {
      cnt <- paste(types$count[i], yr)
      crime %>%
        group_by(Region) %>%
        summarise(rate = sum(.data[[cnt]], na.rm = TRUE) /
                         sum(.data[[pop]], na.rm = TRUE) * 1e5, .groups = "drop") %>%
        mutate(type = types$label[i], group = types$group[i])
    }) %>% bind_rows()
  })

  area_data <- reactive({
    key  <- t_row(input$area_type)$area
    cols <- paste(area_types, key, "rate 2025")
    crime %>%
      select(State, Region, all_of(cols)) %>%
      pivot_longer(all_of(cols), names_to = "Area", values_to = "Rate") %>%
      mutate(Area = factor(sub(paste0(" ", key, " rate 2025"), "", Area), levels = area_types))
  })

  output$geo_title <- renderText({
    switch(
      input$view,
      "State map" = paste0(input$map_type, " \u2014 ",
                           if (input$map_measure == "% change") "% change 2024\u201325"
                           else paste("rate per 100k,", input$map_measure)),
      "Regions" = if (input$reg_mode == "one")
                    paste0(input$reg_type, " rate by region, ", input$reg_year)
                  else paste0("Crime mix by region, ", input$reg_year),
      "Metro vs. rural" = paste0(input$area_type, " rate by area type, 2025")
    )
  })

  output$geo_plot <- renderPlotly({
    if (input$view == "State map") {
      tr     <- t_row(input$map_type)
      m      <- input$map_measure
      col    <- paste(tr$rate, m)
      z      <- crime[[col]]
      is_chg <- m == "% change"

      plot_geo(crime, locationmode = "USA-states") %>%
        add_trace(
          z = z, locations = ~abb, type = "choropleth",
          text = ~paste0("<b>", State, "</b><br>", col, ": ",
                         formatC(z, format = "f", digits = 1, big.mark = ","),
                         if (is_chg) "%" else ""),
          hoverinfo = "text",
          colorscale = if (is_chg) "RdBu" else list(c(0, "#EEF4F7"), c(0.5, "#5E9BB3"), c(1, "#14324A")),
          reversescale = is_chg,
          zmid = if (is_chg) 0 else NULL,
          marker = list(line = list(color = "#FFFFFF", width = 0.8)),
          colorbar = list(title = if (is_chg) "% change" else "Per 100k",
                          thickness = 14, outlinewidth = 0)
        ) %>%
        layout(geo = list(scope = "usa", projection = list(type = "albers usa"),
                          bgcolor = "rgba(0,0,0,0)", lakecolor = "#FFFFFF")) %>%
        style_plot(margin = list(t = 10, r = 10, b = 10, l = 10))

    } else if (input$view == "Regions") {
      d <- region_rates()
      if (input$reg_mode == "one") {
        d <- d %>% filter(type == input$reg_type) %>% arrange(desc(rate))
        plot_ly(d, x = ~reorder(Region, -rate), y = ~rate, type = "bar",
                text = ~formatC(rate, format = "f", digits = 1, big.mark = ","),
                textposition = "outside",
                marker = list(color = pal$teal),
                hovertemplate = "%{x}<br>%{y:,.1f} per 100k<extra></extra>") %>%
          layout(xaxis = list(title = ""),
                 yaxis = list(title = "Per 100,000", gridcolor = "#E8ECF0",
                              separatethousands = TRUE),
                 bargap = 0.45) %>%
          style_plot()
      } else {
        g <- input$reg_mix_group
        d <- d %>%
          filter(type %in% specific, g == "All" | group == g) %>%
          group_by(Region) %>%
          mutate(share = rate / sum(rate) * 100) %>%
          ungroup()
        is_share <- input$reg_mix_scale == "share"
        yv <- if (is_share) ~share else ~rate
        plot_ly(d, x = ~Region, y = yv, color = ~type, type = "bar",
                colors = series_cols[seq_along(unique(d$type))]) %>%
          layout(barmode = if (is_share) "stack" else "group",
                 xaxis = list(title = ""),
                 yaxis = list(title = if (is_share) "% of region's offenses" else "Per 100,000",
                              gridcolor = "#E8ECF0", separatethousands = TRUE),
                 legend = list(orientation = "h", y = -0.12)) %>%
          style_plot()
      }

    } else {
      validate(need(length(input$area_states) > 0, "Pick at least one state to compare."))
      d <- area_data() %>% filter(State %in% input$area_states)
      plot_ly(d, x = ~Area, y = ~Rate, color = ~State, type = "bar",
              colors = series_cols[seq_along(unique(d$State))],
              text = ~round(Rate, 1), textposition = "outside",
              hovertemplate = "%{x}<br>%{y:,.1f} per 100k<extra></extra>") %>%
        layout(barmode = "group",
               xaxis = list(title = ""),
               yaxis = list(title = "Per 100,000", gridcolor = "#E8ECF0",
                            separatethousands = TRUE),
               legend = list(orientation = "h", y = -0.12)) %>%
        style_plot()
    }
  })

  output$geo_tbl <- renderTable({
    if (input$view == "State map") {
      col <- paste(t_row(input$map_type)$rate, input$map_measure)
      crime %>%
        select(State, Region, Value = all_of(col)) %>%
        arrange(desc(Value)) %>%
        head(10) %>%
        rename(!!col := Value)
    } else if (input$view == "Regions") {
      region_rates() %>%
        filter(type %in% specific) %>%
        select(Region, type, rate) %>%
        pivot_wider(names_from = type, values_from = rate)
    } else {
      area_data() %>%
        filter(State %in% input$area_states) %>%
        pivot_wider(names_from = Area, values_from = Rate)
    }
  },
  digits = 1, striped = TRUE, hover = TRUE, width = "100%")
}

shinyApp(ui, server)
