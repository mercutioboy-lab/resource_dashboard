# Employee Utilisation Dashboard
# Keep load_functions.R in the same folder (it reads and reshapes the upload).
# Email settings come from env variables: SMTP_HOST, SMTP_PORT, SMTP_USERNAME,
# SMTP_PASSWORD, SMTP_FROM. Never store credentials in this file.

# ---- Packages ------------------------------------------------------------

library("shiny")
library("shinydashboard")
library("DT")
library("dplyr")
library("tidyr")
library("readr")
library("readxl")
library("writexl")
library("plotly")
library("ggplot2")
library("emayili")
library("htmltools")

# Loader functions: read_workbook() and normalise_data()
source("load_functions.R", local = TRUE)

# ---- Constants and helpers -----------------------------------------------
PAL <- c(
  Under = "#F2A65A",
  Good = "#42A58A",
  Over = "#DB6B72"
)
GROUPS <- c("Manager", "Study" = "Project", "SPL" = "Lead_Programmer", "Programmer")
TAB_FIELDS <- c(
  Manager = "Manager",
  Study = "Project",
  SPL = "Lead_Programmer",
  Programmer = "Programmer"
)
TABS <- c("manager", "table", "graphics")

# Under < 144 h, Good 144-160 h, Over > 160 h
classify <- function(h)
  ifelse(h < 144, "Under", ifelse(h <= 160, "Good", "Over"))

# Add each programmer's TOTAL monthly hours (all studies) and status
status_data <- function(d) {
  totals <- d %>% group_by(Programmer, Month) %>%
    summarise(Month_Hours = sum(Hours_Utilised),
              .groups = "drop") %>%
    mutate(
      Utilisation_Pct = round(100 * Month_Hours / 160, 1),
      Utilisation_Category = classify(Month_Hours)
    )
  left_join(d, totals, by = c("Programmer", "Month"))
}

# Employees / studies / hours per chosen group
summary_table <- function(d, group) {
  d %>% group_by(.data[[group]]) %>%
    summarise(
      Employees = n_distinct(Programmer),
      Studies = n_distinct(Project),
      Hours = sum(Hours_Utilised),
      .groups = "drop"
    )
}

# Shorthand for a scrollable table and an interactive ggplot
show_table <- function(d, ...)
  datatable(d, rownames = FALSE, options = list(scrollX = TRUE), ...)
interactive_plot <- function(p)
  ggplotly(p + theme_minimal(), tooltip = "text")

# Row of Manager / Study / SPL / Programmer dropdowns for one tab
tab_filter_ui <- function(tab) {
  fluidRow(lapply(names(TAB_FIELDS), function(label)
    column(
      3,
      selectizeInput(
        paste0(tab, "_", TAB_FIELDS[[label]]),
        label,
        choices = NULL,
        multiple = TRUE
      )
    )))
}

# Titled box containing one chart
chart_box <- function(title, id, width = 6)
  box(width = width, title = title, plotlyOutput(id))

# Sidebar filter (applies to every tab)
side_filter <- function(id, label, choices = NULL)
  selectizeInput(id, label, choices = choices, multiple = TRUE)

# ---- User interface ------------------------------------------------------
ui <- dashboardPage(
  dashboardHeader(title = "Employee Utilisation", titleWidth = 290),
  
  # Sidebar: page menu and shared filters
  dashboardSidebar(
    width = 290,
    sidebarMenu(
      id = "tabs",
      menuItem(
        "Input Data",
        tabName = "input",
        icon = icon("file-import")
      ),
      menuItem(
        "Home / Overview",
        tabName = "home",
        icon = icon("house")
      ),
      menuItem(
        "Manager View",
        tabName = "manager",
        icon = icon("people-group")
      ),
      menuItem("Table View", tabName = "table", icon = icon("table")),
      menuItem(
        "Graphics",
        tabName = "graphics",
        icon = icon("chart-column")
      ),
      menuItem(
        "Send Alerts",
        tabName = "alerts",
        icon = icon("envelope")
      )
    ),
    side_filter("f_Manager", "Manager"),
    side_filter("f_Project", "Study"),
    side_filter("f_Lead_Programmer", "SPL"),
    side_filter("f_Programmer", "Programmer"),
    side_filter("f_Month", "Month"),
    side_filter("f_status", "Status", names(PAL)),
    actionButton("clear", "Clear filters")
  ),
  
  dashboardBody(
    tabItems(
      # Upload page
      tabItem(
        "input",
        box(
          width = 12,
          title = "Load utilisation data",
          fileInput(
            "file",
            "Choose CSV, XLSX or XLS",
            accept = c(".csv", ".xlsx", ".xls")
          ),
          DTOutput("preview")
        )
      ),
      
      # Headline numbers and two charts
      tabItem(
        "home",
        fluidRow(
          valueBoxOutput("k_people", 3),
          valueBoxOutput("k_studies", 3),
          valueBoxOutput("k_hours", 3),
          valueBoxOutput("k_avg", 3)
        ),
        fluidRow(chart_box(
          "Status mix (programmer-months)", "home_donut", 12
        )),
        # Full-width bar chart: scrolls by default, can be expanded or collapsed
        fluidRow(
          box(
            width = 12,
            title = "Average monthly hours",
            collapsible = TRUE,
            checkboxInput("bar_expand", "Expand to show all programmers"),
            uiOutput("home_bar_area")
          )
        )
      ),
      
      # Manager view
      tabItem(
        "manager",
        box(
          width = 12,
          title = "Manager view",
          tab_filter_ui("manager"),
          selectInput("manager_group", "Group summary by", GROUPS),
          DTOutput("summary"),
          h4("Hours by month"),
          DTOutput("cross"),
          h4("Programmer-months by status"),
          DTOutput("matrix"),
          h4("Monthly hours trend"),
          selectizeInput(
            "manager_Month",
            "Months (blank = all)",
            choices = NULL,
            multiple = TRUE
          ),
          plotlyOutput("manager_line", height = "500px")
        )
      ),
      
      # Detail rows, monthly pivot and downloads
      tabItem(
        "table",
        box(
          width = 12,
          title = "Table view",
          tab_filter_ui("table"),
          downloadButton("dl_filtered", "Download filtered Excel"),
          downloadButton("dl_full", "Download full Excel"),
          DTOutput("detail"),
          h4("Total monthly hours by programmer"),
          DTOutput("pivot")
        )
      ),
      
      # Charts
      tabItem(
        "graphics",
        box(
          width = 12,
          tab_filter_ui("graphics"),
          selectInput("chart_group", "Group by", GROUPS, selected = "Programmer")
        ),
        fluidRow(
          chart_box("Average monthly hours per group", "g_hours"),
          chart_box("Status count by group", "g_status")
        ),
        fluidRow(
          chart_box("Programmer x month heatmap", "g_heat"),
          chart_box("Status split", "g_donut")
        ),
        fluidRow(
          chart_box("Monthly total and average", "g_trend"),
          chart_box("Assignment hours spread", "g_box")
        ),
        fluidRow(chart_box(
          "Average hours by study and manager", "g_grouped", 12
        ))
      ),
      
      # Email alerts
      tabItem(
        "alerts",
        box(
          width = 12,
          title = "Utilisation alerts",
          selectInput("alert_manager", "Manager", "All"),
          selectInput(
            "alert_type",
            "Alert type",
            c(
              "Under-utilised",
              "Over-utilised",
              "Both exceptions",
              "Full summary"
            )
          ),
          textInput("alert_to", "Recipients (comma-separated)"),
          textInput(
            "alert_subject",
            "Subject",
            "Monthly employee utilisation summary"
          ),
          textAreaInput("alert_message", "Message", "Please review the summary below."),
          downloadButton("alert_xlsx", "Download alert list"),
          actionButton("send", "Send email"),
          DTOutput("alert_table")
        )
      )
    )
  )
)

# ---- Server --------------------------------------------------------------
server <- function(input, output, session) {
  data_r <- reactiveVal(NULL)
  fields <- c(unname(TAB_FIELDS), "Month")
  
  # Read the upload, store it and fill the sidebar dropdowns
  observeEvent(input$file, {
    tryCatch({
      d <- normalise_data(read_workbook(input$file$datapath, tolower(tools::file_ext(
        input$file$name
      ))))
      data_r(d)
      for (f in fields)
        updateSelectizeInput(
          session,
          "manager_Month",
          choices = as.character(sort(unique(d$Month))),
          selected = character()
        )
        updateSelectizeInput(session,
                             paste0("f_", f),
                             selected = character(),
                             choices = as.character(sort(unique(d[[f]]))))
      updateSelectInput(session, "alert_manager", choices = c("All", sort(unique(d$Manager))))
      showNotification(paste("Loaded", nrow(d), "rows"))
    }, error = function(e)
      showNotification(
        paste("Could not load data:", conditionMessage(e)),
        type = "error",
        duration = NULL
      ))
  })
  
  # Reset sidebar and tab dropdowns
  observeEvent(input$clear, {
    ids <- c(
      paste0("f_", c(fields, "status")),
      as.vector(outer(TABS, TAB_FIELDS, paste, sep = "_")),
      "manager_Month"
    )
    for (id in ids)
      updateSelectizeInput(session, id, selected = character())
  })
  
  # Each tab's dropdowns narrow one another, left to right
  lapply(TABS, function(tab) {
    observe({
      x <- data_r()
      req(x)
      for (f in TAB_FIELDS) {
        id <- paste0(tab, "_", f)
        choices <- sort(unique(x[[f]]))
        selected <- intersect(input[[id]], choices)
        updateSelectizeInput(session, id, choices = choices, selected = selected)
        if (length(selected))
          x <- x[x[[f]] %in% selected, ]
      }
    })
  })
  
  # Keep rows matching one dropdown (no selection = keep all)
  keep <- function(d, column, id) {
    if (length(input[[id]]))
      d[d[[column]] %in% input[[id]], ]
    else
      d
  }
  
  # Data after sidebar filters, plus the current tab's filters
  filtered <- reactive({
    req(data_r())
    d <- status_data(data_r())   # status is worked out BEFORE filtering
    for (f in fields)
      d <- keep(d, f, paste0("f_", f))
    d <- keep(d, "Utilisation_Category", "f_status")
    if (input$tabs %in% TABS)
      for (f in TAB_FIELDS)
        d <- keep(d, f, paste0(input$tabs, "_", f))
    d
  })
  
  # One row per programmer per month
  people <- reactive(distinct(
    filtered(),
    Programmer,
    Month,
    Month_Hours,
    Utilisation_Category
  ))
  # Same, but stops quietly when nothing matches (used by charts)
  chart_people <- reactive({
    req(nrow(people()) > 0)
    people()
  })
  chart_rows <- reactive({
    req(nrow(filtered()) > 0)
    filtered()
  })
  
  # Preview of the loaded data
  output$preview <- renderDT({
    req(data_r())
    show_table(data_r())
  })
  
  # ---- Home ----
  output$k_people <- renderValueBox(valueBox(n_distinct(people()$Programmer), "Employees"))
  output$k_studies <- renderValueBox(valueBox(n_distinct(filtered()$Project), "Studies"))
  output$k_hours <- renderValueBox(valueBox(sum(filtered()$Hours_Utilised), "Total hours"))
  output$k_avg <- renderValueBox(valueBox(if (nrow(people()))
    round(mean(
      people()$Month_Hours
    ))
    else
      0, "Avg hours / programmer-month"))
  
  donut <- function(d) {
    s <- count(d, Utilisation_Category)
    plot_ly(
      s,
      labels = ~ Utilisation_Category,
      values = ~ n,
      type = "pie",
      hole = 0.55,
      marker = list(colors = unname(PAL[s$Utilisation_Category]))
    )
  }
  output$home_donut <- renderPlotly(donut(chart_people()))
  output$g_donut <- renderPlotly(donut(chart_people()))
  
  # Chart height grows with the number of programmers (22 px each)
  output$home_bar_area <- renderUI({
    height <- max(400, 22 * n_distinct(people()$Programmer) + 100)
    scroll <- if (!isTRUE(input$bar_expand))
      "max-height: 500px; overflow-y: auto;"
    div(style = scroll, plotlyOutput("home_bar", height = paste0(height, "px")))
  })
  
  output$home_bar <- renderPlotly({
    d <- chart_people() %>% group_by(Programmer) %>%
      summarise(Hours = mean(Month_Hours), .groups = "drop")
    interactive_plot(
      ggplot(d, aes(
        Hours,
        reorder(Programmer, Hours),
        fill = classify(Hours),
        text = paste(Programmer, round(Hours))
      )) +
        geom_col() + scale_fill_manual(values = PAL) + labs(y = NULL, fill = "Status")
    )
  })
  
  # ---- Manager view ----
  output$summary <- renderDT(show_table(summary_table(filtered(), input$manager_group)))
  output$cross <- renderDT({
    d <- chart_rows() %>% group_by(.data[[input$manager_group]], Month) %>%
      summarise(Hours = sum(Hours_Utilised), .groups = "drop") %>%
      pivot_wider(
        names_from = Month,
        values_from = Hours,
        values_fill = 0,
        names_sort = TRUE
      )
    show_table(d)
  })
  output$matrix <- renderDT({
    d <- chart_rows() %>% distinct(Manager, Programmer, Month, Utilisation_Category) %>%
      count(Manager, Utilisation_Category) %>%
      pivot_wider(
        names_from = Utilisation_Category,
        values_from = n,
        values_fill = 0
      )
    show_table(d)
  })
  output$manager_line <- renderPlotly({
    d <- chart_rows()
    if (length(input$manager_Month))
      d <- d[as.character(d$Month) %in% input$manager_Month, ]
    req(nrow(d) > 0)
    
    # Keep months in data order on the x-axis
    month_levels <- as.character(sort(unique(data_r()$Month)))
    
    d <- d %>%
      mutate(Month = factor(as.character(Month), levels = month_levels)) %>%
      group_by(Group = .data[[input$manager_group]], Month) %>%
      summarise(Hours = sum(Hours_Utilised), .groups = "drop")
    
    interactive_plot(
      ggplot(d, aes(
        Month,
        Hours,
        colour = Group,
        group = Group,
        text = paste0(Group, "<br>", Month, ": ", Hours, " h")
      )) +
        geom_line() +
        geom_point(size = 2) +
        labs(x = "Month", y = "Hours", colour = NULL)
    )
  })
  
  # ---- Table view and downloads ----
  output$detail <- renderDT({
    show_table(filtered(), filter = "top") %>%
      formatStyle("Utilisation_Category",
                  backgroundColor = styleEqual(names(PAL), unname(PAL)))
  })
  output$pivot <- renderDT({
    d <- chart_people() %>% select(Programmer, Month, Month_Hours) %>%
      pivot_wider(
        names_from = Month,
        values_from = Month_Hours,
        names_sort = TRUE
      )
    show_table(d)
  })
  
  # Excel with summary, detail and exception sheets
  write_report <- function(d, file)
    write_xlsx(list(
      Summary = summary_table(d, "Manager"),
      Detail = d,
      Exceptions = filter(d, Utilisation_Category != "Good")
    ),
    file)
  output$dl_filtered <- downloadHandler(function()
    paste0("utilisation-filtered-", Sys.Date(), ".xlsx"), function(file)
      write_report(filtered(), file))
  output$dl_full <- downloadHandler(function()
    paste0("utilisation-full-", Sys.Date(), ".xlsx"), function(file)
      write_report(status_data(data_r()), file))
  
  # ---- Graphics ----
  output$g_hours <- renderPlotly({
    d <- chart_rows() %>% group_by(Group = .data[[input$chart_group]], Month) %>%
      summarise(Hours = sum(Hours_Utilised), .groups = "drop_last") %>%
      summarise(Hours = mean(Hours), .groups = "drop")
    interactive_plot(ggplot(d, aes(
      Hours, reorder(Group, Hours), text = paste(Group, round(Hours))
    )) + geom_col(fill = "#42A58A") + labs(y = NULL))
  })
  output$g_status <- renderPlotly({
    d <- chart_rows() %>%
      distinct(Group = .data[[input$chart_group]], Programmer, Month, Utilisation_Category) %>%
      count(Group, Utilisation_Category)
    interactive_plot(
      ggplot(d, aes(
        n,
        Group,
        fill = Utilisation_Category,
        text = paste(Group, Utilisation_Category, n)
      )) +
        geom_col() + scale_fill_manual(values = PAL) + labs(y = NULL, fill = "Status")
    )
  })
  output$g_heat <- renderPlotly(plot_ly(
    chart_people(),
    x = ~ Month,
    y = ~ Programmer,
    z = ~ Month_Hours,
    type = "heatmap"
  ))
  output$g_trend <- renderPlotly({
    d <- chart_people() %>% group_by(Month) %>%
      summarise(
        Total = sum(Month_Hours),
        Average = mean(Month_Hours),
        .groups = "drop"
      )
    plot_ly(d, x = ~ Month) %>%
      add_bars(y = ~ Total, name = "Total") %>%
      add_trace(
        y = ~ Average,
        name = "Average",
        type = "scatter",
        mode = "lines+markers",
        yaxis = "y2"
      ) %>%
      layout(yaxis2 = list(
        overlaying = "y",
        side = "right",
        rangemode = "tozero"
      ))
  })
  output$g_box <- renderPlotly(plot_ly(
    chart_rows(),
    x = ~ Hours_Utilised,
    y = chart_rows()[[input$chart_group]],
    type = "box"
  ))
  output$g_grouped <- renderPlotly({
    d <- chart_rows() %>% group_by(Manager, Project) %>%
      summarise(Average = mean(Hours_Utilised), .groups = "drop")
    interactive_plot(ggplot(d, aes(
      Project,
      Average,
      fill = Manager,
      text = paste(Manager, Project, round(Average))
    )) + geom_col(position = "dodge"))
  })
  
  # ---- Alerts ----
  alerts <- reactive({
    d <- filtered()
    if (input$alert_manager != "All")
      d <- filter(d, Manager == input$alert_manager)
    d <- distinct(d,
                  Programmer,
                  Manager,
                  Month,
                  Month_Hours,
                  Utilisation_Category)
    switch(
      input$alert_type,
      "Under-utilised" = filter(d, Utilisation_Category == "Under"),
      "Over-utilised" = filter(d, Utilisation_Category == "Over"),
      "Both exceptions" = filter(d, Utilisation_Category != "Good"),
      d
    )
  })
  output$alert_table <- renderDT(show_table(alerts()))
  output$alert_xlsx <- downloadHandler(function()
    paste0("utilisation-alerts-", Sys.Date(), ".xlsx"), function(file)
      write_xlsx(list(Alerts = alerts()), file))
  
  # Email the alert list as an HTML table
  observeEvent(input$send, {
    to <- trimws(strsplit(input$alert_to, ",")[[1]])
    to <- to[nzchar(to)]
    needed <- c("SMTP_USERNAME", "SMTP_PASSWORD", "SMTP_FROM")
    if (!length(to) || any(!nzchar(Sys.getenv(needed)))) {
      showNotification("Enter a recipient and set the SMTP variables.", type = "error")
      return()
    }
    tryCatch({
      d <- alerts()
      
      row_html <- function(x, tag)
        paste0("<tr>",
               paste0("<", tag, ">", htmlEscape(x), "</", tag, ">", collapse = ""),
               "</tr>")
      rows <- vapply(seq_len(nrow(d)), function(i)
        row_html(vapply(d[i, ], as.character, ""), "td"), "")
      body <- paste0(
        "<p>",
        htmlEscape(input$alert_message),
        "</p><table border='1'>",
        row_html(names(d), "th"),
        paste(rows, collapse = ""),
        "</table>"
      )
      msg <- envelope(
        to = to,
        from = Sys.getenv("SMTP_FROM"),
        subject = input$alert_subject,
        html = body
      )
      smtp <- emayili::server(
        host = Sys.getenv("SMTP_HOST", "smtp.gmail.com"),
        port = as.integer(Sys.getenv("SMTP_PORT", "587")),
        username = Sys.getenv("SMTP_USERNAME"),
        password = Sys.getenv("SMTP_PASSWORD")
      )
      smtp(msg)
      showNotification("Alert email sent.")
    }, error = function(e)
      showNotification(paste("Email failed:", conditionMessage(e)), type = "error"))
  })
}

shinyApp(ui, server)
