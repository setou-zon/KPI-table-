# =====================================================
# SHINY APP - MULTI-DISTRICT AUTOMATIC DASHBOARD
# Input: TYPE + CATEGORY + (Target, Previous, Current) * N
# View:  TARGET -> PREVIOUS -> CURRENT -> CHANGE -> ▲
# Cell colors by district (fixed with closures)
# =====================================================

library(shiny)
library(shinyWidgets)
library(readxl)
library(dplyr)
library(purrr)
library(reactable)
library(reactablefmtr)
library(htmltools)
library(DT)
library(webshot2)
library(htmlwidgets)

# =====================================================
# UTILITIES
# =====================================================

# Quick Excel structure check (TYPE + CATEGORY + 3 per district)
analyze_excel_structure <- function(file_path, sheet_name = 1) {
  tryCatch({
    raw_data <- read_excel(file_path, sheet = sheet_name)
    if (nrow(raw_data) > 1 && all(as.character(raw_data[1, ]) == names(raw_data))) {
      raw_data <- raw_data[-1, ]
    }
    total_cols <- ncol(raw_data)
    base_cols <- 2                               # TYPE, CATEGORY
    data_cols <- total_cols - base_cols
    cols_per_district <- 3                       # Target, Previous, Current
    num_districts <- floor(data_cols / cols_per_district)
    if (num_districts < 1) {
      return(list(
        success = FALSE,
        error = "Required format: 2 base columns (TYPE, CATEGORY) + 3 columns per district (Target, Previous, Current)."
      ))
    }
    list(
      success = TRUE,
      num_districts = num_districts,
      total_rows = nrow(raw_data),
      total_cols = total_cols,
      expected_cols = base_cols + (num_districts * cols_per_district),
      sample_data = head(raw_data, 3)
    )
  }, error = function(e) list(success = FALSE, error = e$message))
}

# Robust numeric cleaning
clean_num <- function(x) {
  x <- gsub("[[:space:]]", "", as.character(x))  # remove spaces (incl. non-breaking)
  x <- gsub("%", "", x)
  # x <- gsub("\\.", "", x)                      # uncomment if "." is thousands sep
  x <- gsub(",", ".", x)                         # comma -> dot decimal
  suppressWarnings(as.numeric(x))
}

safe_ratio <- function(num, den) ifelse(is.na(den) | den == 0, NA_real_, num / den)

ratio_to_color <- function(r) dplyr::case_when(
  is.na(r) ~ "lightgrey",
  r < 0.50 ~ "#e74c3c",    # low
  r < 1.00 ~ "#f39c12",    # medium
  TRUE     ~ "#2ecc71"    # high
)

# Header color palette
district_header_colors <- c(
  "#3498db", "#2ecc71", "#f39c12", "#e74c3c", "#9b59b6",
  "#1abc9c", "#34495e", "#f1c40f", "#16a085", "#c0392b"
)

# =====================================================
# TABLE BUILDER
# =====================================================

create_dashboard_shiny <- function(file_path, sheet_name = 1, config) {
  
  raw_data <- read_excel(file_path, sheet = sheet_name)
  if (nrow(raw_data) > 1 && all(as.character(raw_data[1, ]) == names(raw_data))) {
    raw_data <- raw_data[-1, ]
  }
  
  names(raw_data) <- make.names(names(raw_data), unique = TRUE)
  
  total_cols <- ncol(raw_data)
  base_cols <- 2                               # TYPE, CATEGORY
  data_cols <- total_cols - base_cols
  cols_per_district <- 3                       # Target, Previous, Current
  num_districts <- floor(data_cols / cols_per_district)
  
  if (num_districts < 1) stop("Invalid format: TYPE + CATEGORY + (Target, Previous, Current) per district is required.")
  
  # Rename: TYPE | CATEGORY | Dk_target | Dk_previous | Dk_current | ...
  district_col_names <- map(1:num_districts, ~ c(
    paste0("D", .x, "_target"),
    paste0("D", .x, "_previous"),
    paste0("D", .x, "_current")
  ))
  new_names <- c(names(raw_data)[1:base_cols], unlist(district_col_names))
  if (length(new_names) > ncol(raw_data)) new_names <- new_names[1:ncol(raw_data)]
  names(raw_data)[1:length(new_names)] <- new_names
  
  # Numeric cleanup
  numeric_pattern <- "D[0-9]+_(current|previous|target)"
  numeric_cols <- grep(numeric_pattern, names(raw_data), value = TRUE)
  for (col in numeric_cols) raw_data[[col]] <- clean_num(raw_data[[col]])
  
  # Per-district calculations and display columns (kept numeric)
  for (i in 1:num_districts) {
    d <- paste0("D", i)
    previous_col <- paste0(d, "_previous")
    current_col  <- paste0(d, "_current")
    target_col   <- paste0(d, "_target")
    
    if (!all(c(previous_col, current_col, target_col) %in% names(raw_data))) next
    
    # Ratios
    raw_data[[paste0(d, "_ratio_previous")]] <- safe_ratio(raw_data[[previous_col]], raw_data[[target_col]])
    raw_data[[paste0(d, "_ratio_current")]]  <- safe_ratio(raw_data[[current_col]],  raw_data[[target_col]])
    
    # Colors (used by reactablefmtr::color_tiles)
    raw_data[[paste0(d, "_color_previous")]] <- ratio_to_color(raw_data[[paste0(d, "_ratio_previous")]])
    raw_data[[paste0(d, "_color_current")]]  <- ratio_to_color(raw_data[[paste0(d, "_ratio_current")]])
    
    # Display (numeric; formatted in cell)
    raw_data[[paste0(d, "_target_display")]]    <- raw_data[[target_col]]
    raw_data[[paste0(d, "_previous_display")]] <- raw_data[[previous_col]]
    raw_data[[paste0(d, "_current_display")]]  <- raw_data[[current_col]]
    
    # Change %
    raw_data[[paste0(d, "_change")]] <- ifelse(
      is.na(raw_data[[previous_col]]) | raw_data[[previous_col]] == 0,
      NA_real_,
      round(((raw_data[[current_col]] - raw_data[[previous_col]]) / raw_data[[previous_col]]) * 100, 2)
    )
    raw_data[[paste0(d, "_change_rounded")]] <- raw_data[[paste0(d, "_change")]]
    raw_data[[paste0(d, "_arrow")]] <- raw_data[[paste0(d, "_change")]]
  }
  
  available_cols <- names(raw_data)
  
  # Widths & formatting
  num_rows <- nrow(raw_data)
  font_size <- case_when(
    num_rows <= 10 ~ 14,
    num_rows <= 20 ~ 12,
    num_rows <= 30 ~ 11,
    TRUE ~ 10
  )
  col_widths <- c(
    type = 180,
    category = 300,
    target = 100,
    previous = 100,
    current = 100,
    arrow = 20,
    change = 100
  )
  format_percentage <- function(value) {
    if (is.na(value)) return("")
    txt_col <- if (value > 0) "#27ae60" else if (value < 0) "#e74c3c" else "#95a5a6"
    htmltools::tags$strong(style = list(color = txt_col), sprintf("%.2f%%", value))
  }
  fmt_value <- function(x) {
    if (is.na(x)) htmltools::div("N/A", style = "color: grey; font-style: italic;")
    else htmltools::div(format(round(as.numeric(x), 2), big.mark = " ", scientific = FALSE))
  }
  
  # Column groups (order: Target -> Previous -> Current -> Change -> Arrow)
  column_groups <- map(1:num_districts, function(i) {
    d <- paste0("D", i)
    label <- if (!is.null(config$district_names) && length(config$district_names) >= i && nzchar(config$district_names[i]))
      config$district_names[i] else paste("District", i)
    bg <- district_header_colors[((i - 1) %% length(district_header_colors)) + 1]
    columns_to_group <- c(
      paste0(d, "_target_display"),
      paste0(d, "_previous_display"),
      paste0(d, "_current_display"),
      paste0(d, "_change_rounded"),
      paste0(d, "_arrow")
    )
    existing <- intersect(columns_to_group, available_cols)
    if (length(existing) == 0) return(NULL)
    colGroup(
      name = label,
      columns = existing,
      headerStyle = list(
        backgroundColor = bg,
        borderBottom = "3px solid #2c3e50",
        color = "white",
        fontWeight = "bold",
        textAlign = "center"
      )
    )
  }) |> compact()
  
  # Column definitions
  columns_def <- list()
  
  # First two columns: TYPE / CATEGORY
  columns_def[[names(raw_data)[1]]] <- colDef(
    name = config$type_name, width = col_widths["type"],
    style = if (isTRUE(config$enable_grouping)) group_merge_sort(names(raw_data)[1]) else NULL
  )
  columns_def[[names(raw_data)[2]]] <- colDef(
    name = config$category_name, width = col_widths["category"]
  )
  
  # Per-district columns (closure to keep per-district refs)
  for (i in 1:num_districts) {
    local({
      di <- i
      d  <- paste0("D", di)
      
      target_display_col   <- paste0(d, "_target_display")
      previous_display_col <- paste0(d, "_previous_display")
      current_display_col  <- paste0(d, "_current_display")
      change_col           <- paste0(d, "_change_rounded")
      arrow_col            <- paste0(d, "_arrow")
      
      # TARGET (not colored)
      if (target_display_col %in% available_cols) {
        columns_def[[target_display_col]] <<- colDef(
          name = config$target_name, width = col_widths["target"],
          cell = (function() { function(x) fmt_value(x) })()
        )
      }
      
      # PREVIOUS (colored)
      if (previous_display_col %in% available_cols) {
        columns_def[[previous_display_col]] <<- colDef(
          name = config$previous_name, width = col_widths["previous"],
          cell = color_tiles(
            data       = raw_data,
            color_ref  = paste0(d, "_color_previous"),
            number_fmt = function(x) ifelse(is.na(x), NA, format(round(as.numeric(x), 2), big.mark = " ", scientific = FALSE))
          )
        )
      }
      
      # CURRENT (colored)
      if (current_display_col %in% available_cols) {
        columns_def[[current_display_col]] <<- colDef(
          name = config$current_name, width = col_widths["current"],
          cell = color_tiles(
            data       = raw_data,
            color_ref  = paste0(d, "_color_current"),
            number_fmt = function(x) ifelse(is.na(x), NA, format(round(as.numeric(x), 2), big.mark = " ", scientific = FALSE))
          )
        )
      }
      
      # CHANGE %
      if (change_col %in% available_cols) {
        columns_def[[change_col]] <<- colDef(
          name = config$change_name, width = col_widths["change"],
          cell = (function() { function(value) format_percentage(value) })()
        )
      }
      
      # ARROW
      if (arrow_col %in% available_cols) {
        columns_def[[arrow_col]] <<- colDef(
          name = "", width = col_widths["arrow"], align = "center",
          cell = (function() {
            function(value) {
              if (is.na(value)) return("")
              color <- if (value > 0) "#27ae60" else if (value < 0) "#e74c3c" else "#95a5a6"
              icon  <- if (value > 0) "↑" else if (value < 0) "↓" else "•"
              tags$span(style = list(color = color, fontSize = "22px", fontWeight = "900"), icon)
            }
          })()
        )
      }
      
      
      # Hide technical columns
      for (suffix in c("_current", "_previous", "_target", "_change",
                       "_ratio_previous", "_ratio_current",
                       "_color_previous", "_color_current")) {
        nm <- paste0(d, suffix)
        if (nm %in% names(raw_data)) columns_def[[nm]] <<- colDef(show = FALSE)
      }
    })
  }
  
  # Final table
  main_table <- reactable(
    raw_data,
    pagination = FALSE,
    rowStyle = if (isTRUE(config$enable_grouping)) group_border_sort(names(raw_data)[1]) else NULL,
    theme = fivethirtyeight(centered = TRUE, header_font_size = max(9, font_size - 2)),
    columnGroups = column_groups,
    columns = columns_def,
    compact = TRUE,
    style = list(
      fontSize = paste0(font_size, "px"),
      fontFamily = "Times New Roman, serif",
      width = "100%",
      height = "auto",
      overflowX = "auto"
    ),
    defaultPageSize = nrow(raw_data),
    showPagination = FALSE,
    height = "auto"
  )
  
  list(
    table = main_table,
    data = raw_data,
    config = list(num_districts = num_districts, district_names = config$district_names)
  )
}

# =====================================================
# UI
# =====================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700;900&display=swap');
      body { font-family: 'Times New Roman', serif; background: #f5f7fa; margin: 0; padding: 0; min-height: 100vh; }
      .main-container { max-width: none; margin: 0 auto; padding: 20px; width: 95%; }
      .header { background: white; border-radius: 10px; padding: 25px; margin-bottom: 25px; box-shadow: 0 2px 10px rgba(0,0,0,0.08); text-align: center; border-top: 4px solid #3498db; }
      .header h1 { color: #2c3e50; font-size: 2.2em; font-weight: 700; margin: 0; }
      .header p { color: #7f8c8d; font-size: 1em; margin: 10px 0 0 0; font-weight: 400; }
      .config-panel { background: white; border-radius: 10px; padding: 25px; margin-bottom: 25px; box-shadow: 0 2px 10px rgba(0,0,0,0.08); }
      .config-section { margin-bottom: 25px; padding: 20px; background: #f8f9fa; border-radius: 8px; border-left: 3px solid #3498db; }
      .config-section h4 { color: #2c3e50; font-weight: 600; margin-bottom: 15px; font-size: 1.1em; }
      .btn-generate { background: #3498db; border: none; color: white; padding: 14px 28px; border-radius: 6px; font-size: 15px; font-weight: 600; cursor: pointer; transition: all 0.2s ease; width: 100%; text-transform: uppercase; letter-spacing: 0.5px; }
      .btn-generate:hover { background: #2980b9; transform: translateY(-1px); box-shadow: 0 4px 12px rgba(52,152,219,0.3); }
      .result-panel { background: white; border-radius: 10px; padding: 25px; box-shadow: 0 2px 10px rgba(0,0,0,0.08); }
      .dashboard-header { display: flex; justify-content: space-between; align-items: center; margin-bottom: 20px; padding: 18px; background: #3498db; border-radius: 8px; color: white; }
      .dashboard-header h3 { margin: 0; font-weight: 600; font-size: 1.3em; }
      .btn-download { background: #27ae60; border: none; color: white; padding: 10px 20px; border-radius: 5px; font-size: 14px; font-weight: 600; cursor: pointer; transition: all 0.2s ease; margin-left: 15px; text-transform: uppercase; letter-spacing: 0.5px; }
      .btn-download:hover { background: #229954; transform: translateY(-1px); box-shadow: 0 4px 12px rgba(39,174,96,0.3); }
      .reactable-row { font-family: 'Times New Roman', serif; }
      .reactable-header { font-family: 'Times New Roman', serif; }
    "))
  ),
  
  div(class = "main-container",
      div(class = "header",
          h1("Automatic Dashboard - Multi-Districts"),
          p("Input: TYPE + CATEGORY + (Target, Previous, Current) per district. Display: TARGET → PREVIOUS → CURRENT → CHANGE → ▲.")
      ),
      tabsetPanel(
        id = "main_tabs", type = "tabs",
        tabPanel(
          title = "Setup", value = "config", br(),
          fluidRow(
            column(6,
                   div(class = "config-panel",
                       div(class = "config-section",
                           h4("Data file"),
                           fileInput("file", label = NULL, accept = c(".xlsx", ".xls"),
                                     buttonLabel = "Choose file...", placeholder = "No file selected"),
                           div(style = "color:#e74c3c; font-weight:600;",
                               "Format: 2 columns (TYPE, CATEGORY) + 3 columns per district (Target, Previous, Current)")
                       ),
                       div(class = "config-section",
                           h4("Excel sheet"),
                           selectInput("sheet", "Select sheet:", choices = NULL, selected = NULL)
                       )
                   )
            ),
            column(6,
                   div(class = "config-panel",
                       div(class = "config-section",
                           h4("Labels"),
                           textInput("type_name", "First column label (TYPE):", value = "TYPE"),
                           textInput("category_name", "Second column label (CATEGORY):", value = "CATEGORY"),
                           textInput("target_name", "Label for 'Target':", value = "TARGET"),
                           textInput("previous_name", "Label for 'Previous':", value = "PREVIOUS"),
                           textInput("current_name", "Label for 'Current':", value = "CURRENT"),
                           textInput("change_name", "Label for 'Change':", value = "CHANGE")
                       ),
                       div(class = "config-section",
                           h4("District names"),
                           p("Comma-separated (e.g., Center, North, South, East)"),
                           textAreaInput("district_names", label = NULL, value = "", rows = 2, resize = "vertical")
                       ),
                       div(class = "config-section",
                           checkboxInput("enable_grouping", "Group by TYPE", value = TRUE)
                       ),
                       actionButton("generate", "Generate Dashboard", class = "btn-generate")
                   )
            )
          )
        ),
        tabPanel(
          title = "File analysis", value = "analysis", br(),
          div(class = "result-panel",
              h3("Automatic file analysis"),
              uiOutput("file_analysis")
          )
        ),
        tabPanel(
          title = "Dashboard", value = "dashboard", br(),
          div(class = "result-panel",
              div(class = "dashboard-header",
                  h3("Generated dashboard"),
                  div(
                    downloadButton("download_html", "Download HTML", class = "btn-download"),
                    downloadButton("download_png", "Download PNG", class = "btn-download")
                  )
              ),
              reactableOutput("main_dashboard")
          )
        )
      )
  )
)

# =====================================================
# SERVER
# =====================================================

server <- function(input, output, session) {
  
  dashboard_result <- reactiveVal(NULL)
  
  # Update sheet list
  observeEvent(input$file, {
    req(input$file)
    sheets <- tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) NULL)
    if (is.null(sheets)) {
      showNotification("Error reading the file.", type = "error")
    } else {
      updateSelectInput(session, "sheet", choices = sheets, selected = sheets[1])
    }
  })
  
  # File analysis
  output$file_analysis <- renderUI({
    req(input$file, input$sheet)
    analysis <- analyze_excel_structure(input$file$datapath, input$sheet)
    if (!analysis$success) {
      return(div(style = "color:#e74c3c; font-weight:600;", "Error: ", analysis$error))
    }
    tagList(
      div(style = "background:#3498db;color:white;padding:16px;border-radius:8px;",
          h4("Analysis successful"),
          p(paste("Detected districts:", analysis$num_districts)),
          p(paste("Total rows:", analysis$total_rows)),
          p(paste("Total columns:", analysis$total_cols)),
          p("Sample:"),
          tags$pre(paste(capture.output(str(analysis$sample_data)), collapse = "\n"))
      )
    )
  })
  
  # Generate dashboard
  observeEvent(input$generate, {
    req(input$file, input$sheet)
    tryCatch({
      district_names <- if (nzchar(input$district_names)) trimws(strsplit(input$district_names, ",")[[1]]) else NULL
      config <- list(
        type_name = input$type_name,
        category_name = input$category_name,
        target_name = input$target_name,
        previous_name = input$previous_name,
        current_name = input$current_name,
        change_name = input$change_name,
        enable_grouping = input$enable_grouping
      )
      result <- create_dashboard_shiny(input$file$datapath, input$sheet, config)
      dashboard_result(result)
      updateTabsetPanel(session, "main_tabs", selected = "dashboard")
      showNotification("Dashboard generated.", type = "message")
    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })
  
  # Render
  output$main_dashboard <- renderReactable({
    req(dashboard_result())
    dashboard_result()$table
  })
  
  # Export HTML
  output$download_html <- downloadHandler(
    filename = function() paste0("dashboard_", Sys.Date(), ".html"),
    content = function(file) {
      req(dashboard_result())
      saveWidget(dashboard_result()$table, file = file, selfcontained = TRUE)
    }
  )
  
  # Export PNG
  output$download_png <- downloadHandler(
    filename = function() paste0("dashboard_", Sys.Date(), ".png"),
    content = function(file) {
      req(dashboard_result())
      tmp <- tempfile(fileext = ".html")
      saveWidget(dashboard_result()$table, file = tmp, selfcontained = TRUE)
      webshot2::webshot(tmp, file, vwidth = 1400, vheight = 800)
      unlink(tmp)
    }
  )
}

# =====================================================
# RUN
# =====================================================

shinyApp(ui = ui, server = server)
