if(!require(pacman)){install.packages("pacman"); library(pacman)}
p_load(shiny,shinythemes,plotly,dplyr,DT,readxl,tidyr,bslib)

# ---------------------------
# Load Data
# ---------------------------

va_ac <- read_excel("saf.xlsx", sheet = "State_Actual")
va_ta <- read_excel("saf.xlsx", sheet = "State_Target")
mp_ac <- read_excel("saf.xlsx", sheet = "MPO_Actual")
vmt <- read.csv("vmt.csv")[, -1]

# Compute MPO Target using 5-year average
avg_mpo_actual_5yr <- mp_ac %>%
  filter(df_perf == "hs_perf", mpo_state_perf == "MPO Actual") %>%
  filter(year >= max(year, na.rm = TRUE) - 4) %>%
  group_by(perf_measure) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

mp_ta <- avg_mpo_actual_5yr %>%
  mutate(
    mpo_state = "mpo",
    year = 2026,
    mpo_state_perf = "MPO Target",
    df_perf = "hs_targ"
  ) %>%
  select(perf_measure, mpo_state, value, year, mpo_state_perf, df_perf)

df_final <- rbind(va_ac, va_ta, mp_ac, mp_ta)

# Update MPO Target using 5-year avg from 2021–2025
avg_mpo_actual_5yr <- df_final %>%
  filter(df_perf == "hs_perf", mpo_state_perf == "MPO Actual",
         year >= 2021, year <= 2025) %>%
  group_by(perf_measure) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

replacement_data <- avg_mpo_actual_5yr %>% rename(new_value = value)

df_final <- df_final %>%
  left_join(replacement_data, by = c("perf_measure" = "perf_measure")) %>%
  mutate(value = case_when(
    df_perf == "hs_targ" & mpo_state_perf == "MPO Target" ~ new_value,
    TRUE ~ value
  )) %>%
  select(-new_value)

# ---------------------------
# VMT Forecasting Function
# ---------------------------
forecast_vmt <- function(vmt_data) {
  # Ensure data is sorted by year
  vmt_data <- vmt_data %>% arrange(year)
  
  # Get the last three years of data (2022, 2023, 2024)
  if(nrow(vmt_data) >= 3) {
    vmt_2022 <- vmt_data$hmvmt[nrow(vmt_data)-2]  # 2022
    vmt_2023 <- vmt_data$hmvmt[nrow(vmt_data)-1]  # 2023  
    vmt_2024 <- vmt_data$hmvmt[nrow(vmt_data)]    # 2024 (most recent)
    
    # Calculate growth rates using the corrected formulae
    # VMT2025 = VMT2024 × (VMT2024/VMT2023)
    growth_rate_2025 <- vmt_2024 / vmt_2023
    vmt_2025 <- vmt_2024 * growth_rate_2025
    
    # VMT2026 = VMT2025 × (VMT2025/VMT2024)
    growth_rate_2026 <- vmt_2025 / vmt_2024
    vmt_2026 <- vmt_2025 * growth_rate_2026
    
    # Create forecast data frame
    forecast_df <- data.frame(
      year = c(2025, 2026),
      hmvmt = c(vmt_2025, vmt_2026),
      type = c("VMT Forecast", "VMT Forecast")
    )
    
    return(forecast_df)
  } else {
    return(data.frame(year = integer(), hmvmt = numeric(), type = character()))
  }
}

# Apply VMT forecasting
vmt_forecast <- forecast_vmt(vmt)
vmt_with_forecast <- rbind(
  vmt %>% mutate(type = "VMT Actual"),
  vmt_forecast
)

# ---------------------------
# Measures and Colors
# ---------------------------

ctps_measures <- c("Fatalities", "Fatality Rate", "Serious Injuries", "Serious Injury Rate", "NMFSI")

measure_mapping <- list(
  "Fatalities" = "Fatalities",
  "Fatality Rate" = "Fatalities Rate", 
  "Serious Injuries" = "Number of Serious Injuries",
  "Serious Injury Rate" = "Serious Injuries Rate",
  "NMFSI" = "NMFSI"
)

custom_colors <- c(
  "MPO Actual" = "#00A4E6",
  "State Actual" = "#FF8C00", 
  "MPO Target" = "#00A4E6",
  "State Target" = "#FF8C00"
)

# Colors for different forecast models
forecast_colors <- c(
  "Exponential" = "red",
  "Linear" = "yellow", 
  "Logarithmic" = "green",
  "Quadratic" = "blue",
  "Power" = "orange",
  "MPO Actual" = "#00A4E6",
  "2026 Forecast" = "#FF6B6B",
  "2026 Target" = "#4ECDC4",
  "2026 Selected" = "#9B59B6",
  "VMT Actual" = "#FFFFFF",
  "VMT Forecast" = "#FFA500"
)

# ---------------------------
# Prepare Safety Table (Page 2)
# ---------------------------

safety_data <- data.frame(
  Measures = c("Fatalities", "Fatalities Rate", "Number of Serious Injuries", "Serious Injuries Rate", "NMFSI"),
  State_2025_Target = c(913.8, 1.047, 7200.4, 8.241, 706.6),
  State_2026_Target = c(882, 1, 6424, 7.286, 604),
  MPO_2025_Target = c(19, 1.109, 207, 12.794, 17),
  MPO_2026_Target = c(20.26, 0.91, 206.4, 9.29, 14.1)
)

colnames(safety_data) <- c("Measures", "State 2025 Target", "State 2026 Target", "MPO 2025 Target", "MPO 2026 Target")

# ---------------------------
# Forecast Function for Safety Models
# ---------------------------

generate_forecasts <- function(data, target_year = 2026) {
  if(nrow(data) < 2) return(data.frame())
  
  years <- data$year
  values <- data$value
  
  # Create data frame for modeling
  df_model <- data.frame(x = years, y = values)
  forecasts <- data.frame()
  
  tryCatch({
    # Linear model
    lm_fit <- lm(y ~ x, data = df_model)
    linear_pred <- predict(lm_fit, newdata = data.frame(x = target_year))
    
    # Exponential model (log-linear)
    exp_fit <- lm(log(y) ~ x, data = df_model)
    exp_pred <- exp(predict(exp_fit, newdata = data.frame(x = target_year)))
    
    # Logarithmic model
    log_fit <- lm(y ~ log(x), data = df_model)
    log_pred <- predict(log_fit, newdata = data.frame(x = target_year))
    
    # Quadratic model
    quad_fit <- lm(y ~ x + I(x^2), data = df_model)
    quad_pred <- predict(quad_fit, newdata = data.frame(x = target_year))
    
    # Power model (log-log)
    power_fit <- lm(log(y) ~ log(x), data = df_model)
    power_pred <- exp(predict(power_fit, newdata = data.frame(x = target_year)))
    
    # Create forecast data
    forecasts <- data.frame(
      year = target_year,
      value = c(exp_pred, linear_pred, log_pred, quad_pred, power_pred),
      model = c("Exponential", "Linear", "Logarithmic", "Quadratic", "Power"),
      perf_measure = unique(data$perf_measure)[1],
      stringsAsFactors = FALSE
    )
  }, error = function(e) {
    message("Error in forecasting: ", e$message)
  })
  
  return(forecasts)
}

# ---------------------------
# Final Model Functions
# ---------------------------

# Updated forecast function to use only 2021-2025
generate_forecasts_final <- function(data, target_year = 2026) {
  # Filter to use only 2021-2025 data for forecasting
  recent_data <- data %>% filter(year >= 2021, year <= 2025)
  
  if(nrow(recent_data) < 2) return(data.frame())
  
  years <- recent_data$year
  values <- recent_data$value
  
  # Create data frame for modeling
  df_model <- data.frame(x = years, y = values)
  forecasts <- data.frame()
  
  tryCatch({
    # Linear model
    lm_fit <- lm(y ~ x, data = df_model)
    linear_pred <- predict(lm_fit, newdata = data.frame(x = target_year))
    
    # Exponential model (log-linear)
    exp_fit <- lm(log(y) ~ x, data = df_model)
    exp_pred <- exp(predict(exp_fit, newdata = data.frame(x = target_year)))
    
    # Logarithmic model
    log_fit <- lm(y ~ log(x), data = df_model)
    log_pred <- predict(log_fit, newdata = data.frame(x = target_year))
    
    # Quadratic model
    quad_fit <- lm(y ~ x + I(x^2), data = df_model)
    quad_pred <- predict(quad_fit, newdata = data.frame(x = target_year))
    
    # Power model (log-log)
    power_fit <- lm(log(y) ~ log(x), data = df_model)
    power_pred <- exp(predict(power_fit, newdata = data.frame(x = target_year)))
    
    # Create forecast data
    forecasts <- data.frame(
      year = target_year,
      value = c(exp_pred, linear_pred, log_pred, quad_pred, power_pred),
      model = c("Exponential", "Linear", "Logarithmic", "Quadratic", "Power"),
      perf_measure = unique(data$perf_measure)[1],
      stringsAsFactors = FALSE
    )
    
  }, error = function(e) {
    message("Error in forecasting: ", e$message)
  })
  
  return(forecasts)
}

# Calculate 5-year average (2022-2026) for Target
calculate_target <- function(mpo_actual_data, forecast_2026) {
  # Get data from 2022-2025
  recent_data <- mpo_actual_data %>% 
    filter(year >= 2022, year <= 2025)
  
  if(nrow(recent_data) == 0) return(NA)
  
  # Combine with 2026 forecast
  all_years_data <- rbind(
    recent_data %>% select(year, value),
    data.frame(year = 2026, value = forecast_2026)
  )
  
  # Calculate 5-year average
  target_value <- mean(all_years_data$value, na.rm = TRUE)
  return(target_value)
}

# Apply selection rule for 2026 value
select_2026_value <- function(forecast_value, target_value, last_actual_value) {
  # Rule: if both 2026 Target and 2026 Forecast are less than 2025, return 2026 Target, else 2026 Forecast
  if (forecast_value < last_actual_value && target_value < last_actual_value) {
    return(list(
      value = target_value,
      type = "Target",
      reason = "Both Forecast and Target < 2025 value"
    ))
  } else {
    return(list(
      value = forecast_value,
      type = "Forecast", 
      reason = "Either Forecast or Target ≥ 2025 value"
    ))
  }
}

# Function to get base measure forecast for rate calculations
get_base_measure_forecast <- function(base_measure_name) {
  # Filter only MPO actual data for the base measure
  mpo_actual_data <- df_final %>% 
    filter(perf_measure == base_measure_name, 
           df_perf == "hs_perf", 
           mpo_state_perf == "MPO Actual") %>% 
    arrange(year)
  
  # Generate forecasts using only 2021-2025 data
  forecasts <- generate_forecasts_final(mpo_actual_data)
  
  # Get only the lowest forecast model for 2026
  lowest_forecast <- NULL
  target_value <- NA
  selected_2026 <- NULL
  last_actual_value <- NA
  
  if(nrow(forecasts) > 0 && nrow(mpo_actual_data) > 0) {
    lowest_forecast <- forecasts %>% 
      arrange(value) %>% 
      slice(1)  # Get the model with the lowest value
    
    # Calculate 5-year average target (2022-2026)
    target_value <- calculate_target(mpo_actual_data, lowest_forecast$value)
    
    # Get last actual value (2025)
    last_actual_value <- mpo_actual_data %>% 
      slice_max(year) %>% 
      pull(value)
    
    # Apply selection rule
    selected_2026 <- select_2026_value(
      forecast_value = lowest_forecast$value,
      target_value = target_value,
      last_actual_value = last_actual_value
    )
  }
  
  return(list(
    actual_2025 = last_actual_value,
    selected_2026 = selected_2026$value
  ))
}

# ---------------------------
# UI
# ---------------------------

ui <- navbarPage(
  title = "Highway Safety Performance Dashboard",
  theme = shinytheme("superhero"),
  tags$head(
    tags$style(HTML("
      /* Continuous outer red border around both 2026 columns */
      table.dataTable tbody td.state2026, table.dataTable thead th.state2026 {
        border-top: 3px solid red !important;
        border-bottom: 3px solid red !important;
        border-left: 3px solid red !important;
        border-right: none !important;
      }
      table.dataTable tbody td.mpo2026, table.dataTable thead th.mpo2026 {
        border-top: 3px solid red !important;
        border-bottom: 3px solid red !important;
        border-right: 3px solid red !important;
        border-left: none !important;
      }
      /* Remove internal double border */
      table.dataTable tbody td.state2026 + td.mpo2026, table.dataTable thead th.state2026 + th.mpo2026 {
        border-left: none !important;
      }
      
      /* Model description styling */
      .model-description {
        background-color: rgba(44, 62, 80, 0.8);
        border-left: 4px solid #DF691A;
        padding: 12px;
        margin-bottom: 15px;
        border-radius: 4px;
        font-size: 14px;
        line-height: 1.4;
      }
    "))
  ),
  
  # Page 1: Introduction
  tabPanel(
    "Introduction",
    fluidPage(
      br(),
      h2("Introduction", style="font-weight:bold;"),
      tags$div(
        style="max-width:850px; font-size:16px; line-height:1.8; padding:10px;",
        tags$p("As part of the Federal Highway Administration (FHWA)'s Highway Safety Improvement Program (HSIP), State DOTs and MPOs are required to annually report safety performance measures (PM1)."),
        tags$p("MPOs can either:"),
        tags$ul(
          tags$li("Support statewide targets"),
          tags$li("Develop their own regional targets"), 
          tags$li("Combine statewide targets with MPO targets")
        ),
        tags$p("The goal is to demonstrate 'constant or improved performance', typically aiming for 2-4% average declines per year."),
        tags$p("Previously, the MPO adopted the Virginia Department of Transportation (VDOT)'s statewide safety performance targets."),
        tags$p("It is now recommended to set MPO-specific targets."),
        tags$p("There are no penalties for MPOs for not meeting or making significant progress toward targets.")
      )
    )
  ),
  
  # Page 2: Safety Target Summary
  tabPanel(
    "Safety Target Summary",
    fluidPage(
      br(),
      h2("Safety Target Summary", style="font-weight:bold; text-align:center;"),
      DTOutput("safety_table"),
      br()
    )
  ),
  
  # Page 3: Forecast Models
  tabPanel(
    "Forecast Models",
    fluidPage(
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          selectInput("function_type", "Select Model Type:", 
                      choices = c("Linear", "Power", "Logarithmic", "Quadratic", "Exponential", "All"), 
                      selected = "All")
        ),
        mainPanel(
          width = 9,
          # Model description panel (conditionally shown when a specific model is selected)
          uiOutput("model_description"),
          plotlyOutput("function_plot", height = "600px")
        )
      )
    )
  ),
  
  # Page 4: Safety Models
  tabPanel(
    "Safety Models",
    fluidPage(
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Select Performance Measure", style = "color: #ecf0f1; text-align: center;"),
          selectInput(
            "perf_measure_safety",
            "Performance Measure:",
            choices = ctps_measures,
            selected = ctps_measures[1]
          ),
          checkboxInput("show_vmt_safety", "Show VMT Plot", value = FALSE),
          width = 3
        ),
        mainPanel(
          plotlyOutput("safety_plot", height = "500px", width = "100%"),
          br(),
          tableOutput("forecast_table")
        )
      )
    )
  ),
  
  # Page 5: Final Model
  tabPanel(
    "Final Model",
    fluidPage(
      br(),
      sidebarLayout(
        sidebarPanel(
          h4("Select Performance Measure", style = "color: #ecf0f1; text-align: center;"),
          selectInput(
            "perf_measure_final",
            "Performance Measure:",
            choices = ctps_measures,
            selected = ctps_measures[1]
          ),
          checkboxInput("show_vmt_final", "Show VMT Plot", value = FALSE),
          width = 3
        ),
        mainPanel(
          plotlyOutput("final_plot", height = "500px", width = "100%")
        )
      )
    )
  )
)

# ---------------------------
# Server
# ---------------------------

server <- function(input, output, session) {
  
  # Page 2: Safety Table
  output$safety_table <- renderDT({
    datatable(
      safety_data,
      rownames = FALSE,
      colnames = c(
        "Measure", "State<br>2025 Target", "State<br>2026 Target", 
        "MPO<br>2025 Target", "MPO<br>2026 Target"
      ),
      escape = FALSE,
      class = "stripe hover cell-border",
      options = list(
        dom = 't',
        ordering = FALSE,
        autoWidth = TRUE,
        pageLength = 10,
        columnDefs = list(
          list(className = 'dt-left', targets = 0),
          list(className = 'dt-center', targets = 1:4)
        ),
        initComplete = JS(
          "function(settings, json) {",
          "$('th').css({",
          "  'color': 'white',",
          "  'background-color': '#2c3e50',", 
          "  'font-size': '20px',",
          "  'font-weight': 'bold',",
          "  'white-space': 'normal',",
          "  'word-wrap': 'break-word',",
          "  'line-height': '1.2',",
          "  'padding': '10px'",
          "});",
          "}"
        )
      )
    ) %>%
      formatStyle(
        columns = names(safety_data),
        fontSize = "16px",
        fontWeight = "bold", 
        color = "#34495e", # default text color
        padding = "12px"
      ) %>%
      formatStyle('Measures', backgroundColor = "#ecf0f1") %>%
      formatStyle(c('State 2025 Target', 'State 2026 Target', 'MPO 2025 Target', 'MPO 2026 Target'), 
                  backgroundColor = "#f9f9f9") %>%
      formatStyle(c('State 2026 Target', 'MPO 2026 Target'), color = "blue") %>%
      formatRound(c('State 2025 Target', 'State 2026 Target', 'MPO 2025 Target', 'MPO 2026 Target'), digits = 2)
  })
  
  # Model descriptions for Page 3
  output$model_description <- renderUI({
    selected_model <- input$function_type
    
    if (selected_model != "All") {
      description <- switch(selected_model,
                            "Linear" = "• Linear - assumes a constant rate of change: y = mx + b",
                            "Power" = "• Power - variable exponent: y = xⁿ", 
                            "Quadratic" = "• Quadratic - parabolic relationship: y = ax² + bx + c",
                            "Exponential" = "• Exponential - rapid growth or decay: y = a ⋅ bˣ",
                            "Logarithmic" = "• Logarithmic - inverse of exponential growth: y = logₙ(x)"
      )
      
      div(class = "model-description",
          tags$strong("Model Description:"),
          br(),
          description
      )
    }
  })
  
  # Page 3: Forecast Models
  # Load and prepare data for forecast models
  airline_data <- reactive({
    months <- 1:144
    set.seed(123)
    base_trend <- 100 + 2.5 * months
    seasonal <- 30 * sin(2 * pi * months / 12) + 15 * sin(4 * pi * months / 12)
    noise <- rnorm(length(months), 0, 10)
    passengers <- base_trend + seasonal + noise
    passengers <- pmax(passengers, 0)
    
    data.frame(
      x = months,
      y = passengers,
      time = months
    )
  })
  
  # Helper function to plot all functions with Plotly
  plot_all_functions <- function(df) {
    fits <- list()
    pred_dfs <- list()
    function_names <- c("Linear", "Power", "Logarithmic", "Quadratic", "Exponential")
    # Colors that work well with superhero theme
    colors <- c("#DF691A", "#5BC0DE", "#5CB85C", "#F0AD4E", "#D9534F")
    
    x_pred <- seq(min(df$x), max(df$x), length.out = 200)
    
    for (i in seq_along(function_names)) {
      func <- function_names[i]
      fit <- switch(func,
                    "Linear" = lm(y ~ x, data = df),
                    "Quadratic" = lm(y ~ poly(x, 2, raw = TRUE), data = df),
                    "Exponential" = {
                      df_exp <- df[df$y > 0.1, ]
                      if (nrow(df_exp) > 5) lm(log(y) ~ x, data = df_exp) else NULL
                    },
                    "Logarithmic" = {
                      df_log <- df[df$x > 0.1, ]
                      if (nrow(df_log) > 5) lm(y ~ log(x), data = df_log) else NULL
                    },
                    "Power" = {
                      df_power <- df[df$x > 0.1 & df$y > 0.1, ]
                      if (nrow(df_power) > 5) lm(log(y) ~ log(x), data = df_power) else NULL
                    }
      )
      
      if (!is.null(fit)) {
        pred_df <- switch(func,
                          "Linear" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                          "Quadratic" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                          "Exponential" = {
                            log_pred <- predict(fit, newdata = data.frame(x = x_pred))
                            data.frame(x = x_pred, y = exp(log_pred))
                          },
                          "Logarithmic" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                          "Power" = {
                            log_pred <- predict(fit, newdata = data.frame(x = x_pred))
                            data.frame(x = x_pred, y = exp(log_pred))
                          }
        )
        pred_df$function_type <- func
        pred_dfs[[func]] <- pred_df
      }
    }
    
    # Create Plotly plot
    p <- plot_ly() %>%
      add_trace(
        data = df,
        x = ~x,
        y = ~y,
        type = 'scatter',
        mode = 'markers',
        name = 'Data',
        marker = list(
          color = '#FFFFFF',
          size = 6,
          opacity = 0.7,
          line = list(color = '#DF691A', width = 1)
        ),
        hovertemplate = 'X: %{x}<br>Y: %{y:.0f}<extra></extra>'
      )
    
    for (i in seq_along(function_names)) {
      func <- function_names[i]
      if (!is.null(pred_dfs[[func]])) {
        pred_df <- pred_dfs[[func]]
        p <- p %>%
          add_trace(
            data = pred_df,
            x = ~x,
            y = ~y,
            type = 'scatter',
            mode = 'lines',
            name = func,
            line = list(
              color = colors[i],
              width = 3,
              opacity = 0.9
            ),
            hovertemplate = paste0(func, '<br>X: %{x}<br>Y: %{y:.1f}<extra></extra>')
          )
      }
    }
    
    # Layout with superhero theme compatibility
    p <- p %>%
      layout(
        title = list(
          text = "Forecast Models - All Functions",
          y = 0.98,
          x = 0.5,
          xanchor = 'center',
          yanchor = 'top',
          font = list(size = 18, color = '#FFFFFF')
        ),
        xaxis = list(
          color = "#ffffff",
          gridcolor = 'rgba(255,255,255,0.1)',
          zerolinecolor = 'rgba(255,255,255,0.3)',
          showticklabels = TRUE,
          title = ""
        ),
        yaxis = list(
          color = "#ffffff",
          gridcolor = 'rgba(255,255,255,0.1)',
          zerolinecolor = 'rgba(255,255,255,0.3)',
          showticklabels = TRUE,
          title = ""
        ),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        legend = list(
          font = list(color = "#ffffff"),
          bgcolor = 'rgba(0,0,0,0)',
          bordercolor = 'rgba(255,255,255,0.3)'
        ),
        hoverlabel = list(
          bgcolor = "#2B3E50",
          font = list(color = "white")
        ),
        margin = list(t = 80)
      )
    
    p
  }
  
  # Helper function to plot single function with Plotly
  plot_single_function <- function(df, func_type) {
    fit <- switch(func_type,
                  "Linear" = lm(y ~ x, data = df),
                  "Quadratic" = lm(y ~ poly(x, 2, raw = TRUE), data = df),
                  "Exponential" = {
                    df_exp <- df[df$y > 0.1, ]
                    if (nrow(df_exp) > 5) lm(log(y) ~ x, data = df_exp) else NULL
                  },
                  "Logarithmic" = {
                    df_log <- df[df$x > 0.1, ]
                    if (nrow(df_log) > 5) lm(y ~ log(x), data = df_log) else NULL
                  },
                  "Power" = {
                    df_power <- df[df$x > 0.1 & df$y > 0.1, ]
                    if (nrow(df_power) > 5) lm(log(y) ~ log(x), data = df_power) else NULL
                  }
    )
    
    x_pred <- seq(min(df$x), max(df$x), length.out = 200)
    
    if (!is.null(fit)) {
      pred_df <- switch(func_type,
                        "Linear" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                        "Quadratic" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                        "Exponential" = {
                          log_pred <- predict(fit, newdata = data.frame(x = x_pred))
                          data.frame(x = x_pred, y = exp(log_pred))
                        },
                        "Logarithmic" = data.frame(x = x_pred, y = predict(fit, newdata = data.frame(x = x_pred))),
                        "Power" = {
                          log_pred <- predict(fit, newdata = data.frame(x = x_pred))
                          data.frame(x = x_pred, y = exp(log_pred))
                        }
      )
    }
    
    # Get model description for subtitle
    model_description <- switch(func_type,
                                "Linear" = "• Linear - assumes a constant rate of change: y = mx + b",
                                "Power" = "• Power - variable exponent: y = xⁿ", 
                                "Quadratic" = "• Quadratic - parabolic relationship: y = ax² + bx + c",
                                "Exponential" = "• Exponential - rapid growth or decay: y = a ⋅ bˣ",
                                "Logarithmic" = "• Logarithmic - inverse of exponential growth: y = logₙ(x)"
    )
    
    # Single function plot
    p <- plot_ly() %>%
      add_trace(
        data = df,
        x = ~x,
        y = ~y,
        type = 'scatter',
        mode = 'markers',
        name = 'Data',
        marker = list(
          color = '#DF691A',
          size = 6,
          opacity = 0.7,
          line = list(color = '#FFFFFF', width = 1)
        ),
        hovertemplate = 'X: %{x}<br>Y: %{y:.0f}<extra></extra>'
      )
    
    if (!is.null(fit) && exists('pred_df')) {
      p <- p %>%
        add_trace(
          data = pred_df,
          x = ~x,
          y = ~y,
          type = 'scatter',
          mode = 'lines',
          name = 'Model',
          line = list(
            color = '#5BC0DE',
            width = 3,
            opacity = 0.9
          ),
          hovertemplate = 'Model<br>X: %{x}<br>Y: %{y:.1f}<extra></extra>'
        )
    }
    
    p <- p %>%
      layout(
        title = list(
          text = paste("Forecast Model -", func_type, "<br>", 
                       "<sub>", model_description, "</sub>"),
          y = 0.95,
          x = 0.5,
          xanchor = 'center',
          yanchor = 'top',
          font = list(size = 18, color = '#FFFFFF')
        ),
        xaxis = list(
          color = "#ffffff",
          gridcolor = 'rgba(255,255,255,0.1)',
          zerolinecolor = 'rgba(255,255,255,0.3)',
          showticklabels = TRUE,
          title = ""
        ),
        yaxis = list(
          color = "#ffffff",
          gridcolor = 'rgba(255,255,255,0.1)',
          zerolinecolor = 'rgba(255,255,255,0.3)',
          showticklabels = TRUE,
          title = ""
        ),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        legend = list(
          font = list(color = "#ffffff"),
          bgcolor = 'rgba(0,0,0,0)',
          bordercolor = 'rgba(255,255,255,0.3)'
        ),
        hoverlabel = list(
          bgcolor = "#2B3E50",
          font = list(color = "white")
        ),
        margin = list(t = 100)
      )
    
    p
  }
  
  # Fit models and create plot for forecast models
  output$function_plot <- renderPlotly({
    df <- airline_data()
    if (input$function_type == "All") {
      plot_all_functions(df)
    } else {
      plot_single_function(df, input$function_type)
    }
  })
  
  # Page 4: Safety Models
  output$safety_plot <- renderPlotly({
    selected_display <- input$perf_measure_safety
    selected_actual <- measure_mapping[[selected_display]]
    
    # Filter only MPO actual data for modeling
    mpo_actual_data <- df_final %>%
      filter(perf_measure == selected_actual, df_perf == "hs_perf", mpo_state_perf == "MPO Actual") %>%
      arrange(year)
    
    # Generate forecasts
    forecasts <- generate_forecasts(mpo_actual_data)
    
    all_values <- c(mpo_actual_data$value, forecasts$value)
    y_min_raw <- min(all_values, na.rm = TRUE)
    y_max_raw <- max(all_values, na.rm = TRUE)
    
    p <- plot_ly()
    
    # Add MPO actuals
    if(nrow(mpo_actual_data) > 0){
      p <- p %>%
        add_trace(
          data = mpo_actual_data,
          x = ~year,
          y = ~value,
          name = "MPO Actual",
          color = I(forecast_colors["MPO Actual"]),
          mode = 'lines+markers+text',
          line = list(width = 3, shape = "spline", smoothing = 1.2),
          marker = list(size = 6, symbol = "circle", line = list(width = 1.5, color = "white")),
          text = ~round(value,2),
          textposition = 'top center',
          hoverinfo = "text",
          hovertext = ~paste("Year: ", year, "<br>Value: ", round(value, 2))
        )
    }
    
    # Add forecast points as colored dots and dotted lines
    if(nrow(forecasts) > 0){
      last_actual <- mpo_actual_data %>% slice_max(year)
      
      for(i in 1:nrow(forecasts)) {
        model_color <- forecast_colors[forecasts$model[i]]
        model_value <- forecasts$value[i]
        model_name <- forecasts$model[i]
        
        # Add dotted line
        p <- p %>%
          add_trace(
            x = c(last_actual$year[1], forecasts$year[i]),
            y = c(last_actual$value[1], model_value),
            type = 'scatter',
            mode = 'lines',
            line = list(dash = 'dot', color = model_color, width = 2),
            showlegend = FALSE,
            hoverinfo = 'none'
          )
        
        # Add dot with same color as dotted line and show value as text
        p <- p %>%
          add_trace(
            x = forecasts$year[i],
            y = model_value,
            type = 'scatter',
            mode = 'markers+text',
            name = model_name,
            marker = list(
              symbol = "circle",
              size = 10,
              color = model_color,
              line = list(width = 2, color = "white")
            ),
            text = round(model_value, 2),
            textposition = 'bottom center',
            hoverinfo = "text",
            hovertext = paste(model_name, ": ", round(model_value, 2)),
            showlegend = TRUE
          )
      }
    }
    
    # Optional VMT line
    if(input$show_vmt_safety){
      p <- p %>%
        add_trace(
          data = vmt,
          x = ~year,
          y = ~hmvmt,
          type = 'scatter',
          mode = 'lines+markers+text',
          line = list(color = '#FFFFFF', width = 2),
          marker = list(size = 6, color = '#FFFFFF'),
          text = ~hmvmt,
          textposition = 'top center',
          yaxis = "y2",
          name = "VMT",
          hoverinfo = "text",
          hovertext = ~paste("Year: ", year, "<br>VMT: ", hmvmt)
        ) %>%
        layout(
          yaxis2 = list(
            overlaying = "y",
            side = "right",
            title = "VMT",
            showgrid = FALSE,
            tickfont = list(color = "#FFFFFF"),
            titlefont = list(color = "#FFFFFF")
          )
        )
    }
    
    p <- p %>%
      layout(
        title = list(
          text = paste(selected_display, "- Forecast Models (2026)"),
          y = 0.95,
          x = 0.5,
          xanchor = 'center',
          yanchor = 'top',
          font = list(size = 18, color = '#FFFFFF')
        ),
        margin = list(t = 60, b = 60, l = 60, r = 60),
        xaxis = list(
          title = "",
          showgrid = FALSE,
          showline = FALSE,
          zeroline = FALSE,
          tickvals = unique(c(mpo_actual_data$year, 2026)),
          ticktext = unique(c(mpo_actual_data$year, 2026))
        ),
        yaxis = list(
          title = "",
          showgrid = FALSE,
          showline = FALSE,
          zeroline = FALSE
        ),
        paper_bgcolor = 'rgba(0,0,0,0)',
        plot_bgcolor = 'rgba(52, 73, 94, 0.7)',
        font = list(color = '#FFFFFF', size = 12),
        legend = list(
          orientation = "h",
          x = 0.5,
          y = -0.15,
          xanchor = "center",
          yanchor = "top"
        )
      ) %>%
      config(displayModeBar = TRUE, displaylogo = FALSE)
    
    p
  })
  
  # Forecast Table for Safety Models
  output$forecast_table <- renderTable({
    selected_display <- input$perf_measure_safety
    selected_actual <- measure_mapping[[selected_display]]
    
    mpo_actual_data <- df_final %>%
      filter(perf_measure == selected_actual, df_perf == "hs_perf", mpo_state_perf == "MPO Actual") %>%
      arrange(year)
    
    forecasts <- generate_forecasts(mpo_actual_data)
    
    if(nrow(forecasts) > 0) {
      forecasts %>%
        select(Model = model, `2026 Forecast` = value) %>%
        arrange(`2026 Forecast`) %>% # Sort ascending by forecast value
        mutate(`2026 Forecast` = round(`2026 Forecast`, 2))
    } else {
      data.frame(Model = character(), `2026 Forecast` = numeric())
    }
  }, bordered = TRUE, striped = TRUE, align = 'c', width = "100%")
  
  # Page 5: Final Model
  # Reactive function to get forecasts and target for Final Model
  get_forecast_data_final <- reactive({
    selected_display <- input$perf_measure_final
    selected_actual <- measure_mapping[[selected_display]]
    
    # For rate measures, don't use forecast models - calculate rates directly
    if (selected_display %in% c("Fatality Rate", "Serious Injury Rate")) {
      # Get VMT forecasts
      vmt_2025 <- vmt_forecast$hmvmt[vmt_forecast$year == 2025]
      vmt_2026 <- vmt_forecast$hmvmt[vmt_forecast$year == 2026]
      
      if (length(vmt_2025) == 0 || length(vmt_2026) == 0) {
        return(list(
          mpo_actual_data = data.frame(),
          lowest_forecast = NULL,
          target_value = NA,
          selected_2026 = NULL,
          last_actual_value = NA,
          selected_display = selected_display
        ))
      }
      
      # Get base measure forecasts
      if (selected_display == "Fatality Rate") {
        base_forecast <- get_base_measure_forecast("Fatalities")
      } else if (selected_display == "Serious Injury Rate") {
        base_forecast <- get_base_measure_forecast("Number of Serious Injuries")
      }
      
      # Calculate rates according to the specified formulae
      rate_2025 <- base_forecast$actual_2025 / vmt_2025
      rate_2026 <- base_forecast$selected_2026 / vmt_2026
      
      # Create MPO actual data with calculated rates
      mpo_actual_data <- df_final %>% 
        filter(perf_measure == selected_actual, 
               df_perf == "hs_perf", 
               mpo_state_perf == "MPO Actual") %>% 
        arrange(year)
      
      # Update 2025 value with calculated rate
      mpo_actual_data <- mpo_actual_data %>%
        mutate(value = ifelse(year == 2025, rate_2025, value))
      
      # Create selected 2026 object
      selected_2026 <- list(
        value = rate_2026,
        type = "Target",
        reason = "Rate calculated from base measure forecast and VMT"
      )
      
      return(list(
        mpo_actual_data = mpo_actual_data,
        lowest_forecast = NULL,
        target_value = rate_2026,
        selected_2026 = selected_2026,
        last_actual_value = rate_2025,
        selected_display = selected_display
      ))
      
    } else {
      # For non-rate measures, use final forecasting approach
      mpo_actual_data <- df_final %>% 
        filter(perf_measure == selected_actual, 
               df_perf == "hs_perf", 
               mpo_state_perf == "MPO Actual") %>% 
        arrange(year)
      
      # Generate forecasts using only 2021-2025 data
      forecasts <- generate_forecasts_final(mpo_actual_data)
      
      # Get only the lowest forecast model
      lowest_forecast <- NULL
      target_value <- NA
      selected_2026 <- NULL
      last_actual_value <- NA
      
      if(nrow(forecasts) > 0 && nrow(mpo_actual_data) > 0) {
        lowest_forecast <- forecasts %>% 
          arrange(value) %>% 
          slice(1)  # Get the model with the lowest value
        
        # Calculate 5-year average target (2022-2026)
        target_value <- calculate_target(mpo_actual_data, lowest_forecast$value)
        
        # Get last actual value (2025)
        last_actual_value <- mpo_actual_data %>% 
          slice_max(year) %>% 
          pull(value)
        
        # Apply selection rule
        selected_2026 <- select_2026_value(
          forecast_value = lowest_forecast$value,
          target_value = target_value,
          last_actual_value = last_actual_value
        )
      }
      
      return(list(
        mpo_actual_data = mpo_actual_data,
        lowest_forecast = lowest_forecast,
        target_value = target_value,
        selected_2026 = selected_2026,
        last_actual_value = last_actual_value,
        selected_display = selected_display
      ))
    }
  })
  
  output$final_plot <- renderPlotly({
    data <- get_forecast_data_final()
    mpo_actual_data <- data$mpo_actual_data
    lowest_forecast <- data$lowest_forecast
    selected_2026 <- data$selected_2026
    selected_display <- data$selected_display
    
    all_values <- c(mpo_actual_data$value, 
                    if(!is.null(lowest_forecast)) lowest_forecast$value else numeric(),
                    if(!is.null(selected_2026)) selected_2026$value else numeric())
    y_min_raw <- min(all_values, na.rm = TRUE)
    y_max_raw <- max(all_values, na.rm = TRUE)
    
    p <- plot_ly()
    
    # Add MPO actuals
    if(nrow(mpo_actual_data) > 0){
      p <- p %>% add_trace(
        data = mpo_actual_data,
        x = ~year, 
        y = ~value,
        name = "MPO Actual",
        color = I(forecast_colors["MPO Actual"]),
        mode = 'lines+markers+text',
        line = list(width = 3, shape = "spline", smoothing = 1.2),
        marker = list(size = 6, symbol = "circle", line = list(width = 1.5, color = "white")),
        text = ~round(value,2),
        textposition = 'top center',
        hoverinfo = "text",
        hovertext = ~paste("Year: ", year, "<br>Value: ", round(value, 2))
      )
    }
    
    # Add 2026 forecast point (only show if different from selected and exists)
    if(!is.null(lowest_forecast) && nrow(lowest_forecast) > 0 && !is.null(selected_2026)) {
      # Only show forecast if it's different from selected value
      show_forecast <- abs(lowest_forecast$value - selected_2026$value) > 0.001
      
      if(show_forecast) {
        last_actual <- mpo_actual_data %>% slice_max(year)
        model_value <- lowest_forecast$value
        model_name <- lowest_forecast$model
        
        # Add dotted line to forecast
        p <- p %>% add_trace(
          x = c(last_actual$year[1], 2026),
          y = c(last_actual$value[1], model_value),
          type = 'scatter',
          mode = 'lines',
          line = list(dash = 'dot', color = forecast_colors["2026 Forecast"], width = 2),
          showlegend = FALSE,
          hoverinfo = 'none'
        )
        
        # Add forecast dot
        p <- p %>% add_trace(
          x = 2026,
          y = model_value,
          type = 'scatter',
          mode = 'markers+text',
          name = "2026 Forecast",
          marker = list(
            symbol = "circle",
            size = 10,
            color = forecast_colors["2026 Forecast"],
            line = list(width = 2, color = "white")
          ),
          text = round(model_value, 2),
          textposition = 'bottom center',
          hoverinfo = "text", 
          hovertext = paste("2026 Forecast (", model_name, "): ", round(model_value, 2)),
          showlegend = TRUE
        )
      }
    }
    
    # Add selected 2026 value (always show)
    if(!is.null(selected_2026)){
      selected_value <- selected_2026$value
      selected_type <- selected_2026$type
      last_actual <- mpo_actual_data %>% slice_max(year)
      
      # Add dotted line to selected value
      p <- p %>% add_trace(
        x = c(last_actual$year[1], 2026),
        y = c(last_actual$value[1], selected_value),
        type = 'scatter',
        mode = 'lines',
        line = list(dash = 'dot', color = forecast_colors["2026 Selected"], width = 3),
        showlegend = FALSE,
        hoverinfo = 'none'
      )
      
      # Add highlighted selected value
      p <- p %>% add_trace(
        x = 2026,
        y = selected_value,
        type = 'scatter',
        mode = 'markers+text',
        name = "2026 Selected",
        marker = list(
          symbol = "star",
          size = 14,
          color = forecast_colors["2026 Selected"],
          line = list(width = 3, color = "white")
        ),
        text = round(selected_value, 2),
        textposition = 'top center',
        hoverinfo = "text", 
        hovertext = paste("2026 Selected (", selected_type, "): ", round(selected_value, 2), 
                          "<br>Reason: ", selected_2026$reason),
        showlegend = TRUE
      )
    }
    
    # Optional VMT line with forecasts
    if(input$show_vmt_final){
      # Add actual VMT
      p <- p %>% add_trace(
        data = vmt_with_forecast %>% filter(type == "VMT Actual"),
        x = ~year,
        y = ~hmvmt,
        type = 'scatter',
        mode = 'lines+markers+text',
        line = list(color = forecast_colors["VMT Actual"], width = 2),
        marker = list(size = 6, color = forecast_colors["VMT Actual"]),
        text = ~round(hmvmt, 0),
        textposition = 'top center',
        yaxis = "y2",
        name = "VMT Actual",
        hoverinfo = "text",
        hovertext = ~paste("Year: ", year, "<br>VMT: ", round(hmvmt, 0))
      )
      
      # Add VMT forecast for 2025 and 2026
      if(nrow(vmt_with_forecast %>% filter(type == "VMT Forecast")) > 0) {
        # Get the last actual VMT point to connect with forecast
        last_actual_vmt <- vmt_with_forecast %>% 
          filter(type == "VMT Actual") %>% 
          slice_max(year)
        
        # Add forecast line connecting last actual to forecasts
        forecast_points <- vmt_with_forecast %>% filter(type == "VMT Forecast")
        all_vmt_points <- rbind(last_actual_vmt, forecast_points) %>% arrange(year)
        
        p <- p %>% add_trace(
          data = all_vmt_points,
          x = ~year,
          y = ~hmvmt,
          type = 'scatter',
          mode = 'lines',
          line = list(color = forecast_colors["VMT Forecast"], width = 2, dash = 'dash'),
          yaxis = "y2",
          name = "VMT Forecast",
          showlegend = FALSE,
          hoverinfo = 'none'
        )
        
        # Add forecast points
        p <- p %>% add_trace(
          data = forecast_points,
          x = ~year,
          y = ~hmvmt,
          type = 'scatter',
          mode = 'markers+text',
          marker = list(
            size = 8,
            color = forecast_colors["VMT Forecast"],
            symbol = "diamond",
            line = list(width = 2, color = "white")
          ),
          text = ~round(hmvmt, 0),
          textposition = 'top center',
          yaxis = "y2",
          name = "VMT Forecast",
          hoverinfo = "text",
          hovertext = ~paste("Year: ", year, "<br>VMT Forecast: ", round(hmvmt, 0)),
          showlegend = TRUE
        )
      }
      
      p <- p %>% layout(
        yaxis2 = list(
          overlaying = "y",
          side = "right",
          title = "VMT",
          showgrid = FALSE,
          tickfont = list(color = "#FFFFFF"),
          titlefont = list(color = "#FFFFFF")
        )
      )
    }
    
    p <- p %>% layout(
      title = list(
        text = paste(selected_display, "- 2026 Selected Value"),
        y = 0.95,
        x = 0.5,
        xanchor = 'center',
        yanchor = 'top',
        font = list(size = 18, color = '#FFFFFF')
      ),
      margin = list(t = 60, b = 60, l = 60, r = 60),
      xaxis = list(
        title = "",
        showgrid = FALSE,
        showline = FALSE,
        zeroline = FALSE,
        tickvals = unique(c(mpo_actual_data$year, 2026)),
        ticktext = unique(c(mpo_actual_data$year, 2026))
      ),
      yaxis = list(
        title = "",
        showgrid = FALSE,
        showline = FALSE,
        zeroline = FALSE
      ),
      paper_bgcolor = 'rgba(0,0,0,0)',
      plot_bgcolor = 'rgba(52, 73, 94, 0.7)',
      font = list(color = '#FFFFFF', size = 12),
      legend = list(
        orientation = "h",
        x = 0.5,
        y = -0.15,
        xanchor = "center",
        yanchor = "top"
      )
    ) %>% 
      config(displayModeBar = TRUE, displaylogo = FALSE)
    
    p
  })
}

# ---------------------------
# Run App
# ---------------------------
shinyApp(ui, server)