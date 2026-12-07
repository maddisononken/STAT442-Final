library(shiny)
library(readxl)
library(plotly)

crime_file  <- "CIUS_Table_5_Crime_in_the_United_States_by_State_2025.xlsx"
arrest_file <- "CIUS_Table_69_Arrest_by_State_2025.xlsx"

# ---- Helpers ---------------------------------------------------------------
clean_state <- function(x) {
  x <- gsub("[0-9,]+$", "", trimws(x))   # drop footnote numbers 
  tools::toTitleCase(tolower(trimws(x)))
}
fill_down <- function(x) {
  for (i in seq_along(x)[-1]) if (is.na(x[i]) || x[i] == "") x[i] <- x[i - 1]
  x
}
num <- function(x) suppressWarnings(as.numeric(x))

offenses <- c("Violent crime (All)", "Property crime (All)", "Murder", "Rape", "Robbery",
              "Aggravated assault", "Burglary", "Larceny-theft", "Motor vehicle theft")

# ---- Table 5: offenses known, rate per 100,000 (state estimates) -----------
read_crime <- function(path) {
  d <- read_excel(path, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  d[[1]] <- fill_down(d[[1]])
  d <- d[!is.na(d[[3]]) & trimws(d[[3]]) == "Rate per 100,000 inhabitants", ]
  out <- data.frame(state = clean_state(d[[1]]))
  # Table 5 columns: 5 violent, 6 murder, 7 rape, 8 robbery, 9 agg assault,
  #                  10 property, 11 burglary, 12 larceny, 13 MVT
  cols <- c(5, 10, 6, 7, 8, 9, 11, 12, 13)
  for (i in seq_along(offenses)) out[[offenses[i]]] <- num(d[[cols[i]]])
  out
}

# ---- Table 69: arrests (reporting agencies only) ---------------------------
read_arrests <- function(path) {
  d <- read_excel(path, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  d[[1]] <- fill_down(d[[1]])
  lab <- trimws(d[[2]])
  tot <- d[!is.na(lab) & lab == "Total all ages", ]
  u18 <- d[!is.na(lab) & lab == "Under 18", ]
  out <- data.frame(state = clean_state(tot[[1]]))
  # Table 69 columns: 4 violent, 5 property, 6 murder, 7 rape, 8 robbery, 9 agg assault, 10 burglary, 11 larceny, 12 MVT
  cols <- c(4, 5, 6, 7, 8, 9, 10, 11, 12)
  for (i in seq_along(offenses)) out[[offenses[i]]] <- num(tot[[cols[i]]])
  pop <- data.frame(state = clean_state(u18[[1]]), covered_pop = num(u18[[35]]))
  merge(out, pop, by = "state")
}

crime   <- read_crime(crime_file)
arrests <- read_arrests(arrest_file)

# one row per state x offense
make_long <- function() {
  do.call(rbind, lapply(offenses, function(o) {
    m <- merge(crime[, c("state", o)], arrests[, c("state", o, "covered_pop")],
               by = "state", suffixes = c("_crime", "_arrest"))
    data.frame(state        = m$state,
               offense      = o,
               crime_rate   = m[[paste0(o, "_crime")]],
               arrests      = m[[paste0(o, "_arrest")]],
               covered_pop  = m$covered_pop)
  }))
}
dat <- make_long()
dat$arrest_rate     <- dat$arrests / dat$covered_pop * 1e5
dat$arrests_per_100 <- dat$arrest_rate / dat$crime_rate * 100

state_abb <- c(setNames(state.abb, state.name), "District of Columbia" = "DC")
dat$abb   <- unname(state_abb[dat$state])

# ---- UI ---------------------------------------------------------------------
# Tick marks
log_ticks <- function(v) {
  t <- as.vector(outer(c(1, 2, 3, 5), 10^(-2:6)))
  t <- t[t >= min(v, na.rm = TRUE) / 1.2 & t <= max(v, na.rm = TRUE) * 1.2]
  list(tickvals = t, ticktext = prettyNum(t, big.mark = ","))
}

ui <- fluidPage(
  titlePanel("Are arrests proportional to crime? U.S. states, 2025"),
  sidebarLayout(
    sidebarPanel(
      selectInput("offense", "Offense", offenses),
      checkboxInput("drop_limited", "Exclude Florida & North Dakota (limited 2025 data)", TRUE),
      checkboxInput("log", "Log-log scale", FALSE),
      checkboxInput("labels", "Show state labels", TRUE),
      hr(),
      
      actionButton(
        "explain",
        "How to interpret these results?",
        class = "btn-sm btn-outline-secondary"
      ),
      
      conditionalPanel(
        condition = "input.explain % 2 == 1",
        wellPanel(
          h5("Understanding the analysis"),
          
          p(strong("1. Correlation:"),
            "Measures the strength and direction of the relationship between
      reported crime rates and arrest rates. A positive correlation means
      states with more reported offenses generally have more arrests."),
          
          p(strong("2. Why use a log-log scale?"),
            "Taking the logarithm of both variables allows us to interpret
      the slope as an elasticity. The slope represents the
      percentage change in arrests associated with a 1% increase in
      reported offenses."),
          
          p(strong("3. Testing proportionality:"),
            "If arrests increase proportionally with reported offenses,
      the log-log regression slope should equal 1. We test whether
      the slope differs from 1. A slope below 1 means arrests increase
      at a slower percentage rate than reported offenses."),
          
          p(strong("Important:"),
            "These results describe associations between states and do not
      establish causation.")
        )
      ),
      
      hr(),
      helpText("Crime rates are FBI state estimates (Table 5).",
               "Arrest rates divide arrests by the population covered by agencies that",
               "reported arrests (Table 69), so states with partial reporting stay comparable."),
      helpText("Dashed line = perfect proportionality (the same arrests-per-crime ratio in every state).")
    ),
    mainPanel(
      plotlyOutput("scatter", height = "560px"),
      h4("Test of proportionality"),
      verbatimTextOutput("stats")
    )
  )
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  
  sel <- reactive({
    d <- dat[dat$offense == input$offense, ]
    if (input$drop_limited) d <- d[!d$state %in% c("Florida", "North Dakota"), ]
    d[is.finite(d$arrest_rate) & is.finite(d$crime_rate) &
        d$crime_rate > 0 & d$arrest_rate > 0, ]
  })
  
  output$scatter <- renderPlotly({
    d <- sel()
    k <- median(d$arrest_rate / d$crime_rate)   # typical arrests-per-crime ratio
    xs <- seq(min(d$crime_rate), max(d$crime_rate), length.out = 200)
    
    # fitted line 
    if (input$log) {
      fit  <- lm(log(arrest_rate) ~ log(crime_rate), data = d)
      pr   <- exp(predict(fit, data.frame(crime_rate = xs), interval = "confidence"))
    } else {
      fit  <- lm(arrest_rate ~ crime_rate, data = d)
      pr   <- predict(fit, data.frame(crime_rate = xs), interval = "confidence")
    }
    line <- data.frame(x = xs, fit = pr[, "fit"], lwr = pr[, "lwr"], upr = pr[, "upr"],
                       prop = k * xs)   # y = k*x is the proportional line on both scales
    
    # expected values (blue line)
    d$exp_rate <- if (input$log) exp(predict(fit, d)) else predict(fit, d)
    d$exp_100  <- d$exp_rate / d$crime_rate * 100
    d$diff_pct <- (d$arrest_rate / d$exp_rate - 1) * 100
    d$verdict  <- ifelse(abs(d$diff_pct) < 10, "About expected",
                         sprintf("%.0f%% %s than expected", abs(d$diff_pct),
                                 ifelse(d$diff_pct > 0, "more", "fewer")))
    
    d$hover <- sprintf(paste0("<b>%s</b><br>Offenses per 100k: %.1f<br>Arrests per 100k: %.1f",
                              "<br>Arrests per 100 offenses: %.1f (expected %.1f)",
                              "<br><b>%s</b><br>Arrests: %s"),
                       d$state, d$crime_rate, d$arrest_rate, d$arrests_per_100, d$exp_100,
                       d$verdict, format(d$arrests, big.mark = ","))
    ax_type <- if (input$log) "log" else "linear"
    
    p <- plot_ly() |>
      add_ribbons(data = line, x = ~x, ymin = ~lwr, ymax = ~upr, name = "95% CI",
                  fillcolor = "rgba(42,111,219,0.15)", line = list(color = "transparent"),
                  hoverinfo = "skip") |>
      add_lines(data = line, x = ~x, y = ~fit, name = "Fitted relationship",
                line = list(color = "#2a6fdb", width = 2), hoverinfo = "skip") |>
      add_lines(data = line, x = ~x, y = ~prop, name = "Perfectly proportional",
                line = list(color = "grey", dash = "dash"), hoverinfo = "skip") |>
      add_markers(data = d, x = ~crime_rate, y = ~arrest_rate, name = "States",
                  text = ~hover, hoverinfo = "text",
                  marker = list(size = 9, color = "#2a6fdb", line = list(color = "white", width = 1)))
    if (input$labels) {
      p <- p |> add_text(data = d, x = ~crime_rate, y = ~arrest_rate, text = ~abb,
                         textposition = "top center", textfont = list(size = 10, color = "grey30"),
                         hoverinfo = "skip", showlegend = FALSE)
    }
    xaxis <- list(title = paste(input$offense, "offenses per 100,000"), type = ax_type)
    yaxis <- list(title = paste(input$offense, "arrests per 100,000"),  type = ax_type)
    if (input$log) {   # full-number tick labels (plotly abbreviates them on log axes)
      xaxis <- modifyList(xaxis, log_ticks(c(d$crime_rate, line$x)))
      yaxis <- modifyList(yaxis, log_ticks(c(d$arrest_rate, line$lwr, line$upr, line$prop)))
    }
    p |> layout(
      title  = paste0(input$offense, ": reported offenses vs. arrests"),
      xaxis  = xaxis,
      yaxis  = yaxis,
      legend = list(orientation = "h", y = -0.15)
    )
  })
  
  output$stats <- renderPrint({
    d   <- sel()
    r   <- cor.test(d$crime_rate, d$arrest_rate)
    fit <- lm(log(arrest_rate) ~ log(crime_rate), data = d)
    b   <- coef(fit)[2]
    ci  <- confint(fit)[2, ]
    p1  <- 2 * pt(-abs((b - 1) / coef(summary(fit))[2, 2]), df.residual(fit))
    cat(sprintf("States (and D.C.) included: %d\n", nrow(d)))
    cat(sprintf("Correlation (crime rate vs. arrest rate): r = %.2f, p = %.3g\n", r$estimate, r$p.value))
    cat(sprintf("Elasticity (log-log slope): %.2f  [95%% CI %.2f to %.2f]\n", b, ci[1], ci[2]))
    cat(sprintf("Test of slope = 1 (proportional): p = %.3g\n\n", p1))
    cat(if (ci[1] > 1) "Arrests rise FASTER than crime: high-crime states arrest more per offense.\n"
        else if (ci[2] < 1) "Arrests rise SLOWER than crime: high-crime states arrest fewer per offense.\n"
        else "Can't reject proportionality: arrests scale roughly 1-to-1 with crime.\n")
    cat(sprintf("\nMedian arrests per 100 offenses: %.1f (range %.1f to %.1f)\n",
                median(d$arrests_per_100), min(d$arrests_per_100), max(d$arrests_per_100)))
  })

}

shinyApp(ui, server)