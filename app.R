library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(shinylive)
library(DT)
library(ggplot2)
library(dplyr)
library(plotly)
library(broom)
library(pROC)
library(leaflet)
library(sf)
library(lubridate)

# ==========================
# SIMULATED LSD DATA
# ==========================

set.seed(123)

n <- 5000

# Zimbabwe districts with province mapping and approximate centroids
district_info <- data.frame(
  district = c(
    # Harare (3)
    "Harare Urban","Chitungwiza","Epworth",
    # Bulawayo (3)
    "Bulawayo Urban","Umguza","Bubi",
    # Manicaland (6)
    "Mutare","Chipinge","Mutasa","Nyanga","Chimanimani","Makoni",
    # Mash East (6)
    "Marondera","Goromonzi","Murehwa","UMP","Mudzi","Mutoko",
    # Mash West (7)  — Karoi correctly placed here
    "Zvimba","Hurungwe","Kariba","Chegutu","Makonde","Kadoma","Karoi",
    # Masvingo (8)
    "Masvingo Urban","Chivi","Gutu","Bikita","Zaka","Chiredzi","Mwenezi","Mberengwa",
    # Midlands (7)  — removed duplicate Chirumanzu
    "Gweru","Kwekwe","Shurugwi","Gokwe South","Gokwe North","Chirumhanzu","Zvishavane",
    # Mash Central (7)
    "Bindura","Rushinga","Mount Darwin","Guruve","Shamva","Mazowe","Centenary",
    # Matebeleland South (6)
    "Beit Bridge","Gwanda","Insiza","Filabusi","Mangwe","Matobo",
    # Matebeleland North (6)
    "Hwange","Lupane","Nkayi","Tsholotsho","Binga","Nyaminyami"
  ),
  province = c(
    rep("Harare",3),
    rep("Bulawayo",3),
    rep("Manicaland",6),
    rep("Mash East",6),
    rep("Mash West",7),
    rep("Masvingo",8),
    rep("Midlands",7),
    rep("Mash Central",7),
    rep("Matebeleland South",6),
    rep("Matebeleland North",6)
  ),
  lat = c(
    # Harare
    -17.83,-18.01,-17.88,
    # Bulawayo
    -20.15,-20.02,-19.85,
    # Manicaland
    -18.97,-20.30,-18.78,-18.22,-19.80,-18.25,
    # Mash East
    -18.18,-17.85,-17.63,-17.47,-16.97,-17.40,
    # Mash West (7)
    -17.65,-16.50,-16.52,-18.02,-17.35,-18.33,-16.85,
    # Masvingo
    -20.07,-20.68,-20.17,-20.90,-20.32,-21.05,-21.33,-20.38,
    # Midlands (7)
    -19.45,-18.93,-19.67,-18.22,-17.15,-19.55,-20.33,
    # Mash Central
    -17.30,-16.55,-16.78,-16.68,-17.33,-17.55,-16.73,
    # Matebeland South
    -22.22,-20.93,-20.58,-20.57,-20.50,-20.38,
    # Matebeland North
    -18.37,-18.92,-19.00,-19.80,-17.62,-17.55
  ),
  lon = c(
    # Harare
    31.05,31.07,31.14,
    # Bulawayo
    28.58,28.62,28.33,
    # Manicaland
    32.67,32.62,32.73,32.75,32.87,32.25,
    # Mash East
    31.57,31.37,31.78,32.33,32.70,32.22,
    # Mash West (7)
    30.18,29.92,28.80,30.15,29.90,29.90,29.68,
    # Masvingo
    30.83,30.42,31.33,31.08,31.50,31.65,30.73,29.75,
    # Midlands (7)
    29.82,29.82,30.05,28.92,28.00,29.90,30.02,
    # Mash Central
    31.33,32.47,31.57,30.70,31.27,30.87,31.15,
    # Matebeland South
    29.97,28.98,29.38,29.87,28.52,28.42,
    # Matebeland North
    26.50,27.83,28.70,27.72,27.33,28.75
  ),
  stringsAsFactors = FALSE
)

lsd_data <- data.frame(
  animal_id = 1:n,
  
  report_date = sample(
    seq.Date(as.Date("2025-01-01"), as.Date("2025-12-31"), by = "day"),
    n, replace = TRUE
  ),
  
  district = sample(district_info$district, n, replace = TRUE,
                    prob = c(rep(0.008,3), rep(0.006,3), rep(0.022,6),
                             rep(0.018,6), rep(0.018,7), rep(0.015,8),
                             rep(0.014,7), rep(0.014,7), rep(0.013,6),
                             rep(0.013,6))),
  
  sex    = sample(c("Male","Female"), n, replace = TRUE),
  age    = sample(1:12, n, replace = TRUE),
  breed  = sample(c("Brahman","Tuli","Mashona","Afrikaner","Crossbred"), n, replace = TRUE),
  
  production_system = sample(
    c("Communal","Commercial","Smallholder"), n, replace = TRUE, prob = c(0.50,0.30,0.20)
  ),
  
  vaccinated = sample(c("Yes","No"), n, replace = TRUE, prob = c(0.70,0.30)),
  
  vector_exposure = sample(
    c("Low","Medium","High"), n, replace = TRUE, prob = c(0.30,0.40,0.30)
  ),
  
  outcome = sample(
    c("Recovered","Died","Slaughtered","Active"), n, replace = TRUE,
    prob = c(0.70,0.08,0.07,0.15)
  )
)

# Attach province
lsd_data <- lsd_data %>%
  left_join(district_info %>% select(district, province, lat, lon), by = "district")

# Disease outcome
risk_score <-
  -3 +
  1.4*(lsd_data$vaccinated == "No") +
  1.2*(lsd_data$vector_exposure == "High") +
  0.5*(lsd_data$vector_exposure == "Medium") +
  0.3*(lsd_data$age < 3)

lsd_data$lsd_case <- rbinom(n, 1, plogis(risk_score))

lsd_data$month   <- format(lsd_data$report_date, "%Y-%m")
lsd_data$week    <- floor_date(lsd_data$report_date, "week")
lsd_data$epi_week <- paste0("W", isoweek(lsd_data$report_date))

# Herd size per district (for incidence rate denominator)
set.seed(42)
district_herd <- district_info %>%
  mutate(herd_size = sample(800:8000, n(), replace = TRUE))

# Outbreak threshold (alert if weekly cases > mean + 2SD of baseline)
weekly_baseline <- lsd_data %>%
  filter(lsd_case == 1) %>%
  count(week) %>%
  summarise(mean_n = mean(n), sd_n = sd(n))

OUTBREAK_THRESHOLD <- round(weekly_baseline$mean_n + 2 * weekly_baseline$sd_n)

# ==========================
# UI
# ==========================

ui <- dashboardPage(
  skin = "red",
  
  dashboardHeader(
    title = tags$span(
      tags$img(src = "https://upload.wikimedia.org/wikipedia/commons/thumb/6/6a/Flag_of_Zimbabwe.svg/20px-Flag_of_Zimbabwe.svg.png",
               style = "margin-right:6px; vertical-align:middle"),
      "ZW LSD Surveillance"
    )
  ),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview",       tabName = "overview", icon = icon("chart-line")),
      menuItem("Epidemic Curve", tabName = "epicurve",  icon = icon("disease")),
      menuItem("Risk Factors",   tabName = "stats",     icon = icon("calculator")),
      menuItem("District Map",   tabName = "map",       icon = icon("map")),
      menuItem("Data",           tabName = "data",      icon = icon("table"))
    ),
    
    hr(),
    
    pickerInput("province", "Province",
                choices  = c("All", sort(unique(lsd_data$province))),
                selected = "All",
                multiple = FALSE),
    
    pickerInput("sex", "Sex",
                choices  = unique(lsd_data$sex),
                selected = unique(lsd_data$sex),
                multiple = TRUE,
                options  = list(`actions-box` = TRUE)),
    
    pickerInput("vaccinated", "Vaccination Status",
                choices  = unique(lsd_data$vaccinated),
                selected = unique(lsd_data$vaccinated),
                multiple = TRUE,
                options  = list(`actions-box` = TRUE)),
    
    pickerInput("production", "Production System",
                choices  = unique(lsd_data$production_system),
                selected = unique(lsd_data$production_system),
                multiple = TRUE,
                options  = list(`actions-box` = TRUE)),
    
    sliderInput("age", "Age (Years)",
                min   = min(lsd_data$age),
                max   = max(lsd_data$age),
                value = c(min(lsd_data$age), max(lsd_data$age))),
    
    hr(),
    tags$div(style = "padding:10px; font-size:11px; color:#aaa;",
             "Outbreak threshold:", tags$b(style="color:#ff6b6b", OUTBREAK_THRESHOLD, " cases/week"))
  ),
  
  dashboardBody(
    
    tags$head(tags$style(HTML("
      .skin-red .main-header .logo { background-color: #8B0000; }
      .skin-red .main-header .navbar { background-color: #8B0000; }
      .skin-red .main-sidebar { background-color: #1a1a2e; }
      .skin-red .sidebar a { color: #ccc; }
      .content-wrapper { background-color: #f4f6f9; }
      .alert-outbreak { background-color: #ff4444; color: white;
                        border-radius: 6px; padding: 10px 15px;
                        font-weight: bold; margin-bottom: 10px; }
      .small-box .icon { font-size: 60px; top: 10px; }
    "))),
    
    tabItems(
      
      # ==========================
      # OVERVIEW
      # ==========================
      tabItem(tabName = "overview",
              
              uiOutput("outbreak_alert"),
              
              fluidRow(
                valueBoxOutput("cases_box",    width = 3),
                valueBoxOutput("prev_box",     width = 3),
                valueBoxOutput("cfr_box",      width = 3),
                valueBoxOutput("vacc_eff_box", width = 3)
              ),
              
              fluidRow(
                valueBoxOutput("incidence_box", width = 3),
                valueBoxOutput("vacc_box",      width = 3),
                valueBoxOutput("records_box",   width = 3),
                valueBoxOutput("districts_box", width = 3)
              ),
              
              fluidRow(
                box(width = 6, title = "Monthly Case Trend with Outbreak Threshold",
                    status = "danger", solidHeader = TRUE,
                    plotlyOutput("trend_plot", height = 300)),
                
                box(width = 6, title = "Cases by Province",
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("province_plot", height = 300))
              ),
              
              fluidRow(
                box(width = 6, title = "Age Distribution of Cases vs Non-Cases",
                    status = "info", solidHeader = TRUE,
                    plotlyOutput("hist_plot", height = 300)),
                
                box(width = 6, title = "Vaccine Effectiveness — Attack Rates",
                    status = "success", solidHeader = TRUE,
                    plotlyOutput("vacc_plot", height = 300))
              )
      ),
      
      # ==========================
      # EPIDEMIC CURVE
      # ==========================
      tabItem(tabName = "epicurve",
              
              fluidRow(
                box(width = 12,
                    title = "Epidemic Curve (Weekly Incidence) with Outbreak Alert Threshold",
                    status = "danger", solidHeader = TRUE,
                    plotlyOutput("epi_curve", height = 380))
              ),
              
              fluidRow(
                box(width = 6,
                    title = "Cases by Production System Over Time",
                    status = "warning", solidHeader = TRUE,
                    plotlyOutput("prod_trend", height = 300)),
                
                box(width = 6,
                    title = "Weekly Case Doubling / Halving Rate",
                    status = "info", solidHeader = TRUE,
                    plotlyOutput("growth_plot", height = 300))
              )
      ),
      
      # ==========================
      # RISK FACTORS
      # ==========================
      tabItem(tabName = "stats",
              
              fluidRow(
                box(width = 6,
                    title = "Logistic Regression — Odds Ratios (95% CI)",
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("or_forest", height = 380)),
                
                box(width = 6,
                    title = "ROC Curve & Model Performance",
                    status = "info", solidHeader = TRUE,
                    plotOutput("roc_plot", height = 380))
              ),
              
              fluidRow(
                box(width = 12,
                    title = "Regression Coefficients Table",
                    status = "primary", solidHeader = TRUE,
                    DTOutput("reg_table"))
              )
      ),
      
      # ==========================
      # DISTRICT MAP
      # ==========================
      tabItem(tabName = "map",
              
              fluidRow(
                column(3,
                       pickerInput("map_metric", "Map Metric",
                                   choices = c("Case Count","Incidence Rate (per 1000)",
                                               "Attack Rate (%)","CFR (%)"),
                                   selected = "Case Count")
                ),
                column(9,
                       box(width = 12,
                           title = "Zimbabwe District-Level LSD Surveillance Map",
                           status = "danger", solidHeader = TRUE,
                           leafletOutput("leaf_map", height = 580))
                )
              )
      ),
      
      # ==========================
      # DATA
      # ==========================
      tabItem(tabName = "data",
              
              fluidRow(
                box(width = 12,
                    title = "Filtered Surveillance Dataset",
                    status = "primary", solidHeader = TRUE,
                    downloadButton("download_data", "Download CSV",
                                   class = "btn-success"),
                    br(), br(),
                    DTOutput("data_table"))
              )
      )
    )
  )
)

# ==========================
# SERVER
# ==========================

server <- function(input, output, session){
  
  # ---- FILTERED DATA ----
  filtered_data <- reactive({
    d <- lsd_data %>%
      filter(
        sex              %in% input$sex,
        vaccinated       %in% input$vaccinated,
        production_system %in% input$production,
        age >= input$age[1],
        age <= input$age[2]
      )
    if(input$province != "All") d <- d %>% filter(province == input$province)
    d
  })
  
  # ---- VACCINE EFFECTIVENESS ----
  ve_stats <- reactive({
    d <- filtered_data()
    ar_vacc   <- mean(d$lsd_case[d$vaccinated == "Yes"])
    ar_unvacc <- mean(d$lsd_case[d$vaccinated == "No"])
    ve        <- (1 - ar_vacc / ar_unvacc) * 100
    list(ar_vacc = ar_vacc, ar_unvacc = ar_unvacc, ve = ve)
  })
  
  # ---- CFR ----
  cfr_val <- reactive({
    d <- filtered_data() %>% filter(lsd_case == 1)
    if(nrow(d) == 0) return(0)
    mean(d$outcome == "Died") * 100
  })
  
  # ---- WEEKLY CASES FOR OUTBREAK ALERT ----
  latest_week_cases <- reactive({
    filtered_data() %>%
      filter(lsd_case == 1) %>%
      count(week) %>%
      arrange(desc(week)) %>%
      slice(1) %>%
      pull(n)
  })
  
  # ---- OUTBREAK ALERT BANNER ----
  output$outbreak_alert <- renderUI({
    wc <- latest_week_cases()
    if(length(wc) == 0) return(NULL)
    if(wc > OUTBREAK_THRESHOLD){
      div(class = "alert-outbreak",
          icon("triangle-exclamation"), " ",
          paste0("OUTBREAK ALERT: Latest week recorded ", wc,
                 " cases — above the alert threshold of ", OUTBREAK_THRESHOLD,
                 " cases/week. Activate rapid response protocol."))
    }
  })
  
  # ---- KPI BOXES ----
  output$cases_box <- renderValueBox({
    valueBox(sum(filtered_data()$lsd_case), "Confirmed LSD Cases",
             icon = icon("virus"), color = "red")
  })
  
  output$prev_box <- renderValueBox({
    prev <- mean(filtered_data()$lsd_case) * 100
    valueBox(paste0(round(prev,1),"%"), "Overall Prevalence",
             icon = icon("percent"), color = "yellow")
  })
  
  output$cfr_box <- renderValueBox({
    valueBox(paste0(round(cfr_val(),1),"%"), "Case Fatality Rate",
             icon = icon("skull-crossbones"), color = "maroon")
  })
  
  output$vacc_eff_box <- renderValueBox({
    ve <- ve_stats()$ve
    col <- if(ve >= 70) "green" else if(ve >= 50) "yellow" else "red"
    valueBox(paste0(round(ve,1),"%"), "Vaccine Effectiveness",
             icon = icon("shield-halved"), color = col)
  })
  
  output$incidence_box <- renderValueBox({
    d <- filtered_data() %>%
      group_by(district) %>%
      summarise(cases = sum(lsd_case), .groups = "drop") %>%
      left_join(district_herd %>% select(district, herd_size), by = "district") %>%
      mutate(ir = cases / herd_size * 1000)
    valueBox(round(mean(d$ir, na.rm = TRUE),1),
             "Incidence Rate /1000 Animals",
             icon = icon("chart-bar"), color = "orange")
  })
  
  output$vacc_box <- renderValueBox({
    vacc <- mean(filtered_data()$vaccinated == "Yes") * 100
    valueBox(paste0(round(vacc,1),"%"), "Vaccinated Animals",
             icon = icon("syringe"), color = "green")
  })
  
  output$records_box <- renderValueBox({
    valueBox(format(nrow(filtered_data()), big.mark = ","), "Animals Monitored",
             icon = icon("cow"), color = "blue")
  })
  
  output$districts_box <- renderValueBox({
    n_dist <- filtered_data() %>%
      filter(lsd_case == 1) %>%
      distinct(district) %>%
      nrow()
    valueBox(n_dist, "Affected Districts",
             icon = icon("map-location-dot"), color = "purple")
  })
  
  # ---- MONTHLY TREND WITH THRESHOLD ----
  output$trend_plot <- renderPlotly({
    df <- filtered_data() %>%
      filter(lsd_case == 1) %>%
      count(month) %>%
      arrange(month)
    
    monthly_thresh <- OUTBREAK_THRESHOLD * 4.3  # weekly → monthly approx
    
    p <- ggplot(df, aes(month, n, group = 1)) +
      geom_col(fill = "#c0392b", alpha = 0.75) +
      geom_hline(yintercept = monthly_thresh, color = "orange",
                 linetype = "dashed", linewidth = 1) +
      annotate("text", x = 1, y = monthly_thresh * 1.05,
               label = "Alert threshold", hjust = 0,
               color = "orange", size = 3) +
      labs(x = NULL, y = "Cases") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  # ---- PROVINCE BAR ----
  output$province_plot <- renderPlotly({
    df <- filtered_data() %>%
      group_by(province) %>%
      summarise(cases = sum(lsd_case), total = n(),
                prevalence = round(mean(lsd_case)*100,1), .groups = "drop") %>%
      arrange(desc(cases))
    
    p <- ggplot(df, aes(reorder(province, cases), cases,
                        fill = prevalence,
                        text = paste0(province, "<br>Cases: ", cases,
                                      "<br>Prev: ", prevalence, "%"))) +
      geom_col() +
      scale_fill_gradient(low = "#ffecd2", high = "#c0392b",
                          name = "Prevalence (%)") +
      coord_flip() +
      labs(x = NULL, y = "Cases") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  # ---- AGE DISTRIBUTION ----
  output$hist_plot <- renderPlotly({
    df <- filtered_data() %>%
      mutate(Status = ifelse(lsd_case == 1, "Case", "Non-case"))
    
    p <- ggplot(df, aes(age, fill = Status)) +
      geom_histogram(bins = 12, position = "dodge", alpha = 0.8) +
      scale_fill_manual(values = c("Case" = "#c0392b", "Non-case" = "#3498db")) +
      labs(x = "Age (years)", y = "Count") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ---- VACCINE EFFECTIVENESS PLOT ----
  output$vacc_plot <- renderPlotly({
    ve  <- ve_stats()
    ar_df <- data.frame(
      Group       = c("Vaccinated","Unvaccinated"),
      Attack_Rate = c(ve$ar_vacc * 100, ve$ar_unvacc * 100)
    )
    
    p <- ggplot(ar_df, aes(Group, Attack_Rate, fill = Group,
                           text = paste0(Group, "<br>Attack Rate: ",
                                         round(Attack_Rate,1), "%"))) +
      geom_col(width = 0.5) +
      scale_fill_manual(values = c("Vaccinated" = "#27ae60", "Unvaccinated" = "#c0392b")) +
      annotate("text", x = 1.5, y = max(ar_df$Attack_Rate) * 0.9,
               label = paste0("VE = ", round(ve$ve,1), "%"), size = 5, fontface = "bold") +
      labs(x = NULL, y = "Attack Rate (%)", title = NULL) +
      theme_minimal() + theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text")
  })
  
  # ---- EPIDEMIC CURVE ----
  output$epi_curve <- renderPlotly({
    df <- filtered_data() %>%
      filter(lsd_case == 1) %>%
      count(week) %>%
      arrange(week)
    
    p <- ggplot(df, aes(week, n)) +
      geom_col(fill = "#e74c3c", alpha = 0.85) +
      geom_hline(yintercept = OUTBREAK_THRESHOLD, color = "orange",
                 linetype = "dashed", linewidth = 1.2) +
      geom_smooth(method = "loess", se = TRUE, color = "#2c3e50",
                  fill = "#bdc3c7", alpha = 0.3) +
      annotate("text",
               x    = min(df$week, na.rm = TRUE),
               y    = OUTBREAK_THRESHOLD * 1.08,
               label = paste0("Outbreak threshold (", OUTBREAK_THRESHOLD, "/wk)"),
               hjust = 0, color = "orange", size = 3.5) +
      labs(x = "Epidemiological Week", y = "Weekly Cases") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ---- PRODUCTION SYSTEM TREND ----
  output$prod_trend <- renderPlotly({
    df <- filtered_data() %>%
      filter(lsd_case == 1) %>%
      count(month, production_system)
    
    p <- ggplot(df, aes(month, n, color = production_system, group = production_system)) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2) +
      scale_color_manual(values = c("Communal" = "#e74c3c",
                                    "Commercial" = "#2980b9",
                                    "Smallholder" = "#27ae60")) +
      labs(x = NULL, y = "Cases", color = "System") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  # ---- GROWTH RATE ----
  output$growth_plot <- renderPlotly({
    df <- filtered_data() %>%
      filter(lsd_case == 1) %>%
      count(week) %>%
      arrange(week) %>%
      mutate(
        growth = (n - lag(n)) / lag(n) * 100,
        color_grp = ifelse(growth >= 0, "Increasing", "Decreasing")
      ) %>%
      filter(!is.na(growth))
    
    p <- ggplot(df, aes(week, growth, fill = color_grp)) +
      geom_col(alpha = 0.8) +
      geom_hline(yintercept = 0, color = "black") +
      scale_fill_manual(values = c("Increasing" = "#e74c3c", "Decreasing" = "#27ae60")) +
      labs(x = "Week", y = "Week-on-week change (%)", fill = NULL) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  # ---- LOGISTIC REGRESSION ----
  model_data <- reactive({
    filtered_data() %>%
      mutate(
        sex               = factor(sex),
        vaccinated        = factor(vaccinated, levels = c("Yes","No")),
        breed             = factor(breed),
        production_system = factor(production_system),
        vector_exposure   = factor(vector_exposure, levels = c("Low","Medium","High"))
      )
  })
  
  model_fit <- reactive({
    glm(lsd_case ~ age + sex + vaccinated + breed +
          production_system + vector_exposure,
        data = model_data(), family = binomial())
  })
  
  output$reg_table <- renderDT({
    tbl <- tidy(model_fit(), exponentiate = TRUE, conf.int = TRUE) %>%
      select(term, estimate, conf.low, conf.high, p.value) %>%
      rename(OR = estimate, `2.5%` = conf.low, `97.5%` = conf.high) %>%
      mutate(
        across(where(is.numeric), round, 3),
        Significant = ifelse(p.value < 0.05, "✓", "")
      )
    
    datatable(tbl, options = list(pageLength = 15, scrollX = TRUE)) %>%
      formatStyle("p.value",
                  backgroundColor = styleInterval(0.05, c("#d5e8d4","white")))
  })
  
  # ---- FOREST PLOT FOR OR ----
  output$or_forest <- renderPlotly({
    tbl <- tidy(model_fit(), exponentiate = TRUE, conf.int = TRUE) %>%
      filter(term != "(Intercept)") %>%
      mutate(term = gsub("vaccinated|vector_exposure|production_system|sex|breed","", term))
    
    p <- ggplot(tbl, aes(estimate, reorder(term, estimate),
                         xmin = conf.low, xmax = conf.high,
                         color = p.value < 0.05)) +
      geom_pointrange(size = 0.7) +
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
      scale_color_manual(values = c("TRUE" = "#c0392b", "FALSE" = "#7f8c8d"),
                         labels = c("TRUE" = "p<0.05", "FALSE" = "p≥0.05"),
                         name = "") +
      labs(x = "Odds Ratio (95% CI)", y = NULL) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ---- ROC ----
  output$roc_plot <- renderPlot({
    probs   <- predict(model_fit(), type = "response")
    roc_obj <- roc(model_data()$lsd_case, probs, quiet = TRUE)
    
    plot(roc_obj,
         main = paste0("AUC = ", round(auc(roc_obj), 3),
                       "  |  Sensitivity = ",
                       round(coords(roc_obj, "best")$sensitivity, 3),
                       "  |  Specificity = ",
                       round(coords(roc_obj, "best")$specificity, 3)),
         col  = "#c0392b", lwd = 2)
    abline(a = 0, b = 1, lty = 2, col = "grey")
  })
  
  # ---- LEAFLET CHOROPLETH MAP ----
  output$leaf_map <- renderLeaflet({
    
    d <- filtered_data() %>%
      group_by(district) %>%
      summarise(
        province = first(province),
        cases  = sum(lsd_case),
        total  = n(),
        deaths = sum(outcome == "Died" & lsd_case == 1),
        ar     = round(mean(lsd_case) * 100, 2),
        cfr    = ifelse(sum(lsd_case) == 0, 0,
                        round(sum(outcome == "Died" & lsd_case == 1) /
                                sum(lsd_case) * 100, 2)),
        .groups = "drop"
      ) %>%
      left_join(district_herd %>% select(district, herd_size), by = "district") %>%
      mutate(ir = round(cases / herd_size * 1000, 2)) %>%
      left_join(district_info %>% select(district, lat, lon), by = "district")
    
    metric_col <- switch(input$map_metric,
                         "Case Count"                 = "cases",
                         "Incidence Rate (per 1000)"  = "ir",
                         "Attack Rate (%)"            = "ar",
                         "CFR (%)"                    = "cfr")
    
    metric_vals <- d[[metric_col]]
    
    pal <- colorNumeric(
      palette = c("#fff5f0","#fc8d59","#d73027","#67000d"),
      domain  = metric_vals,
      na.color = "#cccccc"
    )
    
    leaflet(d) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng    = ~lon,
        lat    = ~lat,
        radius = ~scales::rescale(metric_vals, to = c(5, 25))[match(district, d$district)],
        color  = ~pal(metric_vals[match(district, d$district)]),
        fillColor = ~pal(metric_vals[match(district, d$district)]),
        fillOpacity = 0.85,
        stroke = TRUE,
        weight = 1,
        popup  = ~paste0(
          "<b>", district, "</b> (", province, ")<br>",
          "Cases: <b>", cases, "</b><br>",
          "Attack Rate: <b>", ar, "%</b><br>",
          "Incidence Rate: <b>", ir, " /1000</b><br>",
          "CFR: <b>", cfr, "%</b><br>",
          "Herd Size: <b>", format(herd_size, big.mark=","), "</b>"
        )
      ) %>%
      addLegend(
        pal      = pal,
        values   = metric_vals,
        title    = input$map_metric,
        position = "bottomright"
      )
  })
  
  # ---- DATA TABLE ----
  output$data_table <- renderDT({
    datatable(
      filtered_data() %>% select(-lat, -lon),
      options = list(pageLength = 15, scrollX = TRUE)
    )
  })
  
  # ---- DOWNLOAD ----
  output$download_data <- downloadHandler(
    filename = function() paste0("lsd_surveillance_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(filtered_data(), file, row.names = FALSE)
  )
}

# ==========================
# RUN APP
# ==========================

shinyApp(ui, server)


