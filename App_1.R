# app.R
library(shiny)
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(DT)

# ---- Helpers ----

safe_read_excel <- function(path, sheet = NULL) {
  tryCatch({
    if (is.null(sheet)) {
      # Read first sheet by default
      shs <- readxl::excel_sheets(path)
      readxl::read_excel(path, sheet = shs[1])
    } else {
      readxl::read_excel(path, sheet = sheet)
    }
  }, error = function(e) {
    NULL
  })
}

# Extract allowed choices for select_one from XLSForm
# Returns a named list: var_name -> character vector of allowed values
choices_from_xlsform <- function(xls_survey, xls_choices) {
  if (is.null(xls_survey) || is.null(xls_choices)) return(list())
  req_cols_s <- c("type", "name")
  req_cols_c <- c("list_name", "name")
  if (!all(req_cols_s %in% names(xls_survey))) return(list())
  if (!all(req_cols_c %in% names(xls_choices))) return(list())
  
  survey <- xls_survey %>%
    mutate(type = as.character(type), name = as.character(name))
  choices <- xls_choices %>%
    mutate(list_name = as.character(list_name), name = as.character(name))
  
  survey %>%
    mutate(
      is_select_one = str_detect(type, "^select_one\\s+"),
      list_name = if_else(is_select_one, str_replace(type, "^select_one\\s+", ""), NA_character_)
    ) %>%
    filter(is_select_one, !is.na(list_name), !is.na(name)) %>%
    left_join(choices, by = c("list_name" = "list_name")) %>%
    filter(!is.na(name.y)) %>%
    group_by(name.x) %>%
    summarise(allowed = list(unique(name.y)), .groups = "drop") %>%
    { setNames(.$allowed, .$name.x) }
}

# Simple outlier detection (Tukey fences)
detect_outliers_iqr <- function(df, id_col, k = 1.5) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  num_vars <- df %>% select(where(is.numeric)) %>% names()
  if (length(num_vars) == 0) return(tibble())
  
  id_col <- rlang::ensym(id_col)
  
  map_dfr(num_vars, function(v) {
    x <- df[[v]]
    x <- x[!is.na(x)]
    if (length(unique(x)) < 5) return(tibble()) # skip non-informative
    q1 <- quantile(x, 0.25, na.rm = TRUE)
    q3 <- quantile(x, 0.75, na.rm = TRUE)
    iqr <- q3 - q1
    low <- q1 - k * iqr
    high <- q3 + k * iqr
    
    df %>%
      mutate(.row_id__ = row_number()) %>%
      filter(.data[[v]] < low | .data[[v]] > high) %>%
      transmute(
        !!id_col := .data[[rlang::as_string(id_col)]],
        variable = v,
        value = .data[[v]],
        bound_low = low,
        bound_high = high
      )
  })
}

# Checklist rule engine
# Supported columns: variable, operator, value, message
# Operators: ==, !=, <, <=, >, >=, %in%, notin (comma-separated for set)
apply_checklist <- function(df, id_col, checklist) {
  if (is.null(df) || is.null(checklist) || nrow(checklist) == 0) return(tibble())
  needed <- c("variable", "operator", "value")
  if (!all(needed %in% names(checklist))) return(tibble())
  
  id_sym <- rlang::ensym(id_col)
  
  check_one <- function(var, op, val) {
    if (!var %in% names(df)) return(rep(FALSE, nrow(df)))
    x <- df[[var]]
    op <- trimws(as.character(op))
    val_raw <- as.character(val[1])
    
    # Parse value to numeric if x is numeric, else keep character
    if (is.numeric(x)) {
      suppressWarnings({
        vv <- as.numeric(str_split(val_raw, ",", simplify = TRUE))
      })
    } else {
      vv <- str_trim(unlist(str_split(val_raw, ",")))
    }
    
    # Evaluate
    if (op == "==") return(x == vv[1])
    if (op == "!=") return(x != vv[1])
    if (op == "<")  return(suppressWarnings(x < as.numeric(vv[1])))
    if (op == "<=") return(suppressWarnings(x <= as.numeric(vv[1])))
    if (op == ">")  return(suppressWarnings(x > as.numeric(vv[1])))
    if (op == ">=") return(suppressWarnings(x >= as.numeric(vv[1])))
    if (op == "%in%") return(x %in% vv)
    if (op == "notin") return(!(x %in% vv))
    
    # Unknown operator => no flags
    rep(FALSE, nrow(df))
  }
  
  res <- pmap_dfr(
    checklist %>% mutate(row__ = row_number()),
    function(variable, operator, value, message = NA, row__, ...) {
      flags <- check_one(variable, operator, value)
      if (!any(flags, na.rm = TRUE)) return(tibble())
      tibble(
        !!id_sym := df[[rlang::as_string(id_sym)]][flags],
        variable = variable,
        operator = operator,
        value = as.character(value),
        message = if (is.null(message) || is.na(message)) paste0("Rule ", row__, " violated") else as.character(message)
      )
    }
  )
  res
}

# Validate select_one values vs XLSForm choices
invalid_select_one <- function(df, id_col, choice_map) {
  if (length(choice_map) == 0 || is.null(df)) return(tibble())
  id_sym <- rlang::ensym(id_col)
  
  map_dfr(names(choice_map), function(var) {
    if (!var %in% names(df)) return(tibble())
    allowed <- as.character(choice_map[[var]])
    df %>%
      filter(!is.na(.data[[var]]), .data[[var]] != "") %>%
      filter(!(.data[[var]] %in% allowed)) %>%
      transmute(
        !!id_sym := .data[[rlang::as_string(id_sym)]],
        variable = var,
        value = .data[[var]],
        allowed = paste(allowed, collapse = ", ")
      )
  })
}

# Compute missingness by column
missingness_summary <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  n <- nrow(df)
  map_dfr(names(df), function(v) {
    miss <- sum(is.na(df[[v]]) | (is.character(df[[v]]) & df[[v]] == ""))
    tibble(variable = v, n = n, missing = miss, pct_missing = round(100 * miss / n, 2))
  }) %>% arrange(desc(pct_missing))
}

# ---- UI ----

ui <- fluidPage(
  titlePanel("High Frequency Checks"),
  sidebarLayout(
    sidebarPanel(
      h4("Upload files"),
      fileInput("xlsform", "XLSForm (XLSTool) .xlsx", accept = c(".xlsx", ".xls")),
      fileInput("raw", "Raw Data .xlsx", accept = c(".xlsx", ".xls")),
      fileInput("checklist", "CheckList .xlsx (optional)", accept = c(".xlsx", ".xls")),
      fileInput("dap", "DAP .xlsx (optional)", accept = c(".xlsx", ".xls")),
      
      tags$hr(),
      h4("Mappings & thresholds"),
      uiOutput("mapping_ui"),
      sliderInput("iqr_k", "Outlier IQR multiplier", min = 1, max = 3, value = 1.5, step = 0.5),
      numericInput("min_duration", "Min duration (seconds) for speed check", value = 180, min = 0, step = 30),
      
      tags$hr(),
      actionButton("run_hfc", "Run High Frequency Checks", class = "btn-primary")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Summary", verbatimTextOutput("summary_txt")),
        tabPanel("Missingness", DTOutput("tbl_missing")),
        tabPanel("Duplicates", DTOutput("tbl_dups")),
        tabPanel("Outliers", DTOutput("tbl_outliers")),
        tabPanel("Invalid choices", DTOutput("tbl_invalid")),
        tabPanel("Checklist rules", DTOutput("tbl_rules")),
        tabPanel("Downloads",
                 br(),
                 downloadButton("dl_missing", "Download missingness"),
                 downloadButton("dl_dups", "Download duplicates"),
                 downloadButton("dl_outliers", "Download outliers"),
                 downloadButton("dl_invalid", "Download invalid choices"),
                 downloadButton("dl_rules", "Download checklist violations")
        ),
        tabPanel("Logs", verbatimTextOutput("log_txt"))
      )
    )
  )
)

# ---- Server ----

server <- function(input, output, session) {
  
  # Read files
  xls_survey <- reactive({
    req(input$xlsform)
    safe_read_excel(input$xlsform$datapath, sheet = "survey")
  })
  xls_choices <- reactive({
    req(input$xlsform)
    safe_read_excel(input$xlsform$datapath, sheet = "choices")
  })
  raw <- reactive({
    req(input$raw)
    safe_read_excel(input$raw$datapath)
  })
  checklist <- reactive({
    if (is.null(input$checklist)) return(NULL)
    safe_read_excel(input$checklist$datapath)
  })
  dap <- reactive({
    if (is.null(input$dap)) return(NULL)
    safe_read_excel(input$dap$datapath)
  })
  
  # Dynamic mapping UI once raw is loaded
  output$mapping_ui <- renderUI({
    df <- raw()
    if (is.null(df)) return(helpText("Upload Raw Data to configure mappings."))
    
    cols <- names(df)
    tagList(
      selectInput("id_col", "Unique ID column", choices = cols, selected = cols[1]),
      selectInput("enum_col", "Enumerator column (optional)", choices = c("", cols), selected = ""),
      selectInput("date_col", "Date column (optional)", choices = c("", cols), selected = ""),
      selectInput("dur_col", "Duration column (optional)", choices = c("", cols), selected = "")
    )
  })
  
  # Storage for results
  rv <- reactiveValues(
    missing = NULL, dups = NULL, outliers = NULL, invalid = NULL, rules = NULL,
    summary = "", log = ""
  )
  
  observeEvent(input$run_hfc, {
    req(raw(), input$id_col)
    df <- raw()
    id_col <- input$id_col
    
    withProgress(message = "Running checks...", value = 0, {
      # 1) Missingness
      incProgress(0.1, detail = "Missingness")
      miss <- missingness_summary(df)
      
      # 2) Duplicates on ID
      incProgress(0.2, detail = "Duplicates")
      dups <- tibble()
      if (id_col %in% names(df)) {
        dups <- df %>%
          group_by(.data[[id_col]]) %>%
          mutate(n__ = n()) %>%
          filter(!is.na(.data[[id_col]]), n__ > 1) %>%
          ungroup() %>%
          select(all_of(id_col), everything(), -n__)
      }
      
      # 3) Outliers (IQR)
      incProgress(0.4, detail = "Outliers")
      outl <- detect_outliers_iqr(df, id_col = id_col, k = input$iqr_k)
      
      # 4) Invalid select_one values using XLSForm
      incProgress(0.6, detail = "Invalid choices")
      choice_map <- tryCatch(choices_from_xlsform(xls_survey(), xls_choices()), error = function(e) list())
      invalid <- invalid_select_one(df, id_col = id_col, choice_map = choice_map)
      
      # 5) Checklist rules
      incProgress(0.8, detail = "Checklist rules")
      rules_out <- tibble()
      if (!is.null(checklist())) {
        rules_out <- apply_checklist(df, id_col = id_col, checklist = checklist())
      }
      
      # 6) Optional speed check if duration selected
      if (!is.null(input$dur_col) && nzchar(input$dur_col) && input$dur_col %in% names(df)) {
        dur <- suppressWarnings(as.numeric(df[[input$dur_col]]))
        speed_flags <- which(!is.na(dur) & dur < input$min_duration)
        if (length(speed_flags) > 0) {
          rules_out <- bind_rows(
            rules_out,
            tibble(
              !!rlang::ensym(id_col) := df[[id_col]][speed_flags],
              variable = input$dur_col,
              operator = ">=",
              value = as.character(input$min_duration),
              message = paste0("Speeding: duration <", input$min_duration, " seconds")
            )
          )
        }
      }
      
      # Summary
      incProgress(0.95, detail = "Finalizing")
      sum_lines <- c(
        paste0("Rows: ", nrow(df), " | Columns: ", ncol(df)),
        paste0("Duplicates (by ", id_col, "): ", ifelse(nrow(dups) > 0, n_distinct(dups[[id_col]]), 0)),
        paste0("Outlier flags: ", nrow(outl)),
        paste0("Invalid choices: ", nrow(invalid)),
        paste0("Checklist violations: ", nrow(rules_out))
      )
      
      rv$missing <- miss
      rv$dups <- dups
      rv$outliers <- outl
      rv$invalid <- invalid
      rv$rules <- rules_out
      rv$summary <- paste(sum_lines, collapse = "\n")
      
      # Log info
      loaded <- c(
        paste0("XLSForm: ", ifelse(is.null(input$xlsform), "No", "Yes")),
        paste0("CheckList: ", ifelse(is.null(input$checklist), "No", "Yes")),
        paste0("DAP: ", ifelse(is.null(input$dap), "No", "Yes"))
      )
      rv$log <- paste(loaded, collapse = " | ")
    })
  }, ignoreInit = TRUE)
  
  # Outputs
  output$summary_txt <- renderText({ rv$summary })
  output$log_txt <- renderText({ rv$log })
  
  output$tbl_missing <- renderDT({
    req(rv$missing)
    datatable(rv$missing, options = list(pageLength = 15), rownames = FALSE)
  })
  output$tbl_dups <- renderDT({
    req(rv$dups)
    datatable(rv$dups, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  output$tbl_outliers <- renderDT({
    req(rv$outliers)
    datatable(rv$outliers, options = list(pageLength = 10), rownames = FALSE)
  })
  output$tbl_invalid <- renderDT({
    req(rv$invalid)
    datatable(rv$invalid, options = list(pageLength = 10), rownames = FALSE)
  })
  output$tbl_rules <- renderDT({
    req(rv$rules)
    datatable(rv$rules, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  # Downloads
  output$dl_missing <- downloadHandler(
    filename = function() paste0("missingness_", Sys.Date(), ".csv"),
    content = function(file) write.csv(rv$missing %||% tibble(), file, row.names = FALSE)
  )
  output$dl_dups <- downloadHandler(
    filename = function() paste0("duplicates_", Sys.Date(), ".csv"),
    content = function(file) write.csv(rv$dups %||% tibble(), file, row.names = FALSE)
  )
  output$dl_outliers <- downloadHandler(
    filename = function() paste0("outliers_", Sys.Date(), ".csv"),
    content = function(file) write.csv(rv$outliers %||% tibble(), file, row.names = FALSE)
  )
  output$dl_invalid <- downloadHandler(
    filename = function() paste0("invalid_choices_", Sys.Date(), ".csv"),
    content = function(file) write.csv(rv$invalid %||% tibble(), file, row.names = FALSE)
  )
  output$dl_rules <- downloadHandler(
    filename = function() paste0("checklist_violations_", Sys.Date(), ".csv"),
    content = function(file) write.csv(rv$rules %||% tibble(), file, row.names = FALSE)
  )
}

# A small helper so download handlers can handle NULL
`%||%` <- function(x, y) if (!is.null(x)) x else y

shinyApp(ui, server)