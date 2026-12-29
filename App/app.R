# Load required libraries
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(readr)  # Using read_csv from the first script
library(DT)     # For interactive tables
library(e1071)  # For skewness calculation

# --- Helper Function to Calculate Mode (from script 2) ---
# small helper for numeric mode (returns all modes)
get_mode <- function(x) {
  x <- x[!is.na(x)]
  if(length(x) == 0) return(NA)
  ux <- unique(x)
  tab <- tabulate(match(x, ux))
  modes <- ux[tab == max(tab)]
  # if every value equally frequent, return NA to indicate no meaningful mode
  if(length(modes) == length(ux)) return(NA)
  return(modes)
}


# --- User Interface (UI) ---
ui <- dashboardPage(
  dashboardHeader(title = "Purchase Dashboard"),
  
  dashboardSidebar(
    # --- File Input ---
    fileInput("file", "Upload CSV File",
              accept = c(
                "text/csv",
                "text/comma-separated-values,text/plain",
                ".csv")
    ),
    
    actionButton("use_sample", "Use Sample Data"),
    hr(),
    
    # --- Dynamic UI for Column Selection ---
    uiOutput("choose_amount_col_ui"),
    uiOutput("choose_group_col_ui"),
    
    # --- Controls ---
    sliderInput("bins", "Histogram bins:", min = 5, max = 100, value = 30),
    checkboxInput("show_density", "Overlay density", value = TRUE),
    checkboxInput("log_scale", "Log scale axis (for plots)", value = FALSE),
    
    hr(),
    downloadButton("download_sample", "Download sample CSV")
  ),
  
  dashboardBody(
    # --- Row for Value Boxes (from script 1) ---
    fluidRow(
      valueBoxOutput("meanBox", width = 3),
      valueBoxOutput("medianBox", width = 3),
      valueBoxOutput("modeBox", width = 3),
      valueBoxOutput("sdBox", width = 3)
    ),
    
    # --- Main content area with tabs (from script 2) ---
    box(
      title = "Customer Analysis",
      status = "primary",
      solidHeader = TRUE,
      width = 12,
      tabsetPanel(
        id = "mainTabs",
        
        # --- Tab 1: Summary Stats ---
        tabPanel("Summary Stats",
                 br(),
                 fluidRow(
                   box(title = "Central Tendency", status = "info", solidHeader = TRUE, width = 4, tableOutput("central_stats")),
                   box(title = "Variability", status = "info", solidHeader = TRUE, width = 4, tableOutput("var_stats")),
                   box(title = "Other Stats", status = "info", solidHeader = TRUE, width = 4, tableOutput("other_stats"))
                 ),
                 fluidRow(
                   box(title = "Data Table", status = "primary", solidHeader = TRUE, width = 12,
                       DTOutput("data_table")
                   )
                 )
        ),
        
        # --- Tab 2: Distribution Plots ---
        tabPanel("Distribution",
                 br(),
                 fluidRow(
                   box(title = "Distribution Plot", status = "primary", solidHeader = TRUE, width = 12,
                       plotOutput("hist_plot", height = "420px")
                   )
                 ),
                 fluidRow(
                   box(title = "Boxplot", status = "primary", solidHeader = TRUE, width = 12,
                       plotOutput("box_plot", height = "200px")
                   )
                 )
        ),
        
        # --- Tab 3: Frequency Table ---
        tabPanel("Frequency",
                 br(),
                 fluidRow(
                   box(title = "Frequency Distribution", status = "primary", solidHeader = TRUE, width = 12,
                       uiOutput("freq_bins_ui"),
                       plotOutput("freq_bar", height = "420px"),
                       br(),
                       DTOutput("freq_table")
                   )
                 )
        )
      )
    )
  )
)


# --- Server Logic ---
server <- function(input, output, session) {
  
  # --- 1. Data Loading (from script 2) ---
  
  # Sample dataset generator
  sample_data <- reactive({
    set.seed(123)
    n <- 500
    data.frame(
      customer_id = sprintf("C%04d", 1:n),
      segment = sample(c("Regular", "Loyal", "New", "ChurnRisk"), n, replace = TRUE, prob = c(0.5,0.2,0.2,0.1)),
      purchase_amount = round(c(rlnorm(n*0.8, meanlog = 4.2, sdlog = 0.9), rnorm(n*0.2, mean = 2000, sd = 600))[1:n], 2),
      purchase_date = sample(seq.Date(Sys.Date()-365, Sys.Date(), by = "day"), n, replace = TRUE),
      stringsAsFactors = FALSE
    )
  })
  
  # reactive: the chosen dataset (uploaded or sample)
  data_in <- reactiveVal(NULL)
  
  observeEvent(input$use_sample, {
    data_in(sample_data())
  })
  
  observeEvent(input$file, {
    req(input$file)
    # Using read_csv from readr (from script 1)
    df <- tryCatch(read_csv(input$file$datapath), error = function(e) NULL)
    
    if(is.null(df)) {
      showNotification("Could not read the CSV. Check formatting.", type = "error")
      return(NULL)
    }
    data_in(df)
  })
  
  # default to sample if nothing uploaded yet
  observe({
    if(is.null(data_in())) data_in(sample_data())
  })
  
  # --- 2. Dynamic UI (from script 2) ---
  
  output$choose_amount_col_ui <- renderUI({
    df <- data_in()
    req(df)
    nums <- names(df)[sapply(df, is.numeric)]
    if(length(nums) == 0) {
      helpText("No numeric columns found in data.")
    } else {
      # Try to find a column named 'purchase_amount'
      selected_col <- if("purchase_amount" %in% nums) "purchase_amount" else nums[1]
      selectInput("amount_col", "Select purchase amount column:", 
                  choices = nums, 
                  selected = selected_col)
    }
  })
  
  output$choose_group_col_ui <- renderUI({
    df <- data_in()
    req(df)
    cols <- names(df)
    # Try to find 'segment'
    selected_col <- if("segment" %in% cols) "segment" else "(none)"
    selectInput("group_col", "Optional group column:",
                choices = c("(none)", cols), 
                selected = selected_col)
  })
  
  # --- 3. Core Data Reactives (from script 2) ---
  
  cleaned_data <- reactive({
    df <- data_in()
    req(df, input$amount_col)
    col <- input$amount_col
    if(!(col %in% names(df))) return(NULL)
    # Create a standardized .purchase_amount column
    df <- df %>% mutate(.purchase_amount = as.numeric(.data[[col]]))
    df
  })
  
  # Vector of purchase amounts for quick stats
  purchase_vector <- reactive({
    req(cleaned_data())
    na.omit(cleaned_data()$.purchase_amount)
  })
  
  # --- 4. Stats Calculations (from script 2) ---
  
  # Central tendency
  central_stats <- reactive({
    x <- purchase_vector()
    req(length(x) > 0)
    
    m <- mean(x)
    med <- median(x)
    modes <- get_mode(x)
    mode_display <- if(all(is.na(modes))) "No unique mode" else paste(round(modes, 2), collapse = ", ")
    
    data.frame(
      Measure = c("Mean", "Median", "Mode(s)"), 
      Value = c(round(m,2), round(med,2), mode_display), 
      stringsAsFactors = FALSE
    )
  })
  
  # Variability stats
  var_stats_reactive <- reactive({
    x <- purchase_vector()
    req(length(x) > 0)
    
    sdv <- sd(x)
    varv <- var(x)
    iqrv <- IQR(x)
    cv <- if(mean(x) != 0) sdv/mean(x) else NA
    
    data.frame(
      Measure = c("Standard Deviation", "Variance", "IQR", "Coefficient of Variation"),
      Value = c(round(sdv,2), round(varv,2), round(iqrv,2), round(cv,4)), 
      stringsAsFactors = FALSE
    )
  })
  
  # Other stats
  other_stats_reactive <- reactive({
    x <- purchase_vector()
    req(length(x) > 0)
    
    data.frame(
      Measure = c("Count", "Min", "Max", "Range", "Skewness"),
      Value = c(length(x), min(x), max(x), max(x)-min(x), round(e1071::skewness(x),3)), 
      stringsAsFactors = FALSE
    )
  })
  
  # --- 5. Render Value Boxes (Merged) ---
  # These are now driven by the stats reactives
  
  output$meanBox <- renderValueBox({
    stats <- central_stats()
    val <- stats$Value[stats$Measure == "Mean"]
    valueBox(
      paste0("₹", val), "Mean", icon = icon("rupee-sign"),
      color = "blue"
    )
  })
  
  output$medianBox <- renderValueBox({
    stats <- central_stats()
    val <- stats$Value[stats$Measure == "Median"]
    valueBox(
      paste0("₹", val), "Median", icon = icon("star-half-alt"),
      color = "green"
    )
  })
  
  output$modeBox <- renderValueBox({
    stats <- central_stats()
    val <- stats$Value[stats$Measure == "Mode(s)"]
    # Don't add ₹ if it's text
    subtitle <- if (grepl("^[0-9,.]+$", val)) "Mode(s)" else ""
    val_display <- if (grepl("^[0-9,.]+$", val)) paste0("₹", val) else val
    
    valueBox(
      val_display, subtitle, icon = icon("chart-bar"),
      color = "yellow"
    )
  })
  
  output$sdBox <- renderValueBox({
    stats <- var_stats_reactive()
    val <- stats$Value[stats$Measure == "Standard Deviation"]
    valueBox(
      paste0("± ₹", val), "Std. Deviation", icon = icon("arrows-alt-h"),
      color = "red"
    )
  })
  
  # --- 6. Render Tab 1: Summary Stats (from script 2) ---
  
  output$central_stats <- renderTable({ central_stats() }, striped = TRUE, colnames = TRUE)
  output$var_stats <- renderTable({ var_stats_reactive() }, striped = TRUE)
  output$other_stats <- renderTable({ other_stats_reactive() }, striped = TRUE)
  
  output$data_table <- renderDT({
    df <- cleaned_data()
    req(df)
    # Exclude the temporary .purchase_amount
    dat <- df %>% select(-.purchase_amount)
    datatable(dat, options = list(pageLength = 5, scrollX = TRUE))
  })
  
  # --- 7. Render Tab 2: Distribution (from script 2, merged) ---
  
  output$hist_plot <- renderPlot({
    df <- cleaned_data()
    req(df)
    xcol <- ".purchase_amount" # Use standardized column
    
    # Base plot
    p <- ggplot(df, aes(x = .data[[xcol]]))
    
    # Grouping logic
    if(!is.null(input$group_col) && input$group_col != "(none)" && input$group_col %in% names(df)) {
      grp <- input$group_col
      p <- ggplot(df, aes(x = .data[[xcol]], fill = as.factor(.data[[grp]]))) +
        geom_histogram(bins = input$bins, position = "identity", alpha = 0.5, color = "white") +
        labs(fill = grp)
    } else {
      # Non-grouped plot
      p <- ggplot(df, aes(x = .data[[xcol]])) +
        geom_histogram(bins = input$bins, alpha = 0.8, fill = "steelblue", color = "white")
      
      # Add density overlay if checked
      if(input$show_density) {
        p <- p + geom_density(color = "red", size = 1)
      }
      
      # Add Mean/Median lines (from script 1, adapted)
      stats_c <- central_stats()
      mean_val <- as.numeric(stats_c$Value[stats_c$Measure == "Mean"])
      median_val <- as.numeric(stats_c$Value[stats_c$Measure == "Median"])
      
      p <- p + 
        geom_vline(aes(xintercept = mean_val), color = "red", linetype = "dashed", size = 1) +
        geom_vline(aes(xintercept = median_val), color = "darkgreen", linetype = "dotted", size = 1)
    }
    
    # Apply log scale if checked
    if(input$log_scale) p <- p + scale_x_log10()
    
    p <- p + labs(x = input$amount_col, y = "Count", title = "Purchase Amount Distribution") +
      theme_minimal(base_size = 14)
    
    print(p)
  })
  
  output$box_plot <- renderPlot({
    df <- cleaned_data()
    req(df)
    xcol <- ".purchase_amount"
    
    if(!is.null(input$group_col) && input$group_col != "(none)" && input$group_col %in% names(df)) {
      grp <- input$group_col
      p <- ggplot(df, aes(x = as.factor(.data[[grp]]), y = .data[[xcol]], fill = as.factor(.data[[grp]]))) +
        geom_boxplot(outlier.colour = "red") +
        labs(x = grp, y = input$amount_col, title = "Boxplot by group") +
        theme_minimal() + theme(legend.position = "none")
    } else {
      p <- ggplot(df, aes(x = "", y = .data[[xcol]])) + 
        geom_boxplot(fill = "steelblue", outlier.colour = "red") + 
        labs(x = "", y = input$amount_col, title = "Boxplot of All Purchases") + 
        theme_minimal()
    }
    
    # Apply log scale
    if(input$log_scale) p <- p + scale_y_log10()
    
    print(p)
  })
  
  # --- 8. Render Tab 3: Frequency (from script 2) ---
  
  output$freq_bins_ui <- renderUI({
    sliderInput("freq_bins", "Number of bins for frequency table:", min = 5, max = 50, value = 10)
  })
  
  freq_table_reactive <- reactive({
    x <- purchase_vector()
    req(input$freq_bins, length(x) > 0)
    
    bins <- input$freq_bins
    brks <- pretty(range(x), n = bins)
    bin_cut <- cut(x, breaks = brks, include.lowest = TRUE)
    
    t <- as.data.frame(table(bin_cut))
    names(t) <- c("Range", "Count")
    t <- t %>% mutate(Percent = round(100 * Count / sum(Count), 2))
    t
  })
  
  output$freq_table <- renderDT({
    datatable(freq_table_reactive(), options = list(pageLength = 10))
  })
  
  output$freq_bar <- renderPlot({
    t <- freq_table_reactive()
    req(t)
    ggplot(t, aes(x = Range, y = Count, fill = Range)) + 
      geom_col() + 
      theme_minimal() + 
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") + 
      labs(x = "Amount Range", y = "Count", title = "Frequency by Binned Ranges")
  })
  
  # --- 9. Sample Download (from script 2) ---
  
  output$download_sample <- downloadHandler(
    filename = function() { paste0("sample_customer_purchases_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(sample_data(), file, row.names = FALSE) }
  )
  
}

# --- Run the application ---
shinyApp(ui = ui, server = server)