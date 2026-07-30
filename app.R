library(shiny)
library(bslib)
library(DT)
library(ggplot2)
library(dplyr)
library(scales)

add_data <- read.csv("data/add_progress.csv", check.names = FALSE)
district_data <- read.csv("data/district_progress.csv", check.names = FALSE)
epa_data <- read.csv("data/epa_progress.csv", check.names = FALSE)
enumerator_data <- read.csv("data/enumerator_progress.csv", check.names = FALSE, fileEncoding = "UTF-8")
wrong_age <- read.csv("data/wrong_age.csv", check.names = FALSE)
wrong_hh <- read.csv("data/wrong_household_size.csv", check.names = FALSE)

add_data <- add_data |> mutate(Completion = Done / Target)
district_data <- district_data |> mutate(Completion = Done / Target)
epa_data <- epa_data |> mutate(Completion = Done / Target)

total_target <- sum(add_data$Target)
total_done <- sum(add_data$Done)
total_outstanding <- sum(add_data$Outstanding)
overall_completion <- total_done / total_target

metric_card <- function(label, value, note = NULL) {
  div(class = "metric-card",
      div(class = "metric-label", label),
      div(class = "metric-value", value),
      if (!is.null(note)) div(class = "metric-note", note))
}

progress_plot <- function(data, label_col, title = NULL) {
  label_sym <- rlang::sym(label_col)
  data |>
    arrange(Completion) |>
    mutate(label = factor(!!label_sym, levels = !!label_sym)) |>
    ggplot(aes(x = Completion, y = label)) +
    geom_col(width = .68, fill = "#1f6f43") +
    geom_text(aes(label = percent(Completion, accuracy = 0.1)),
              hjust = -0.08, size = 3.5) +
    scale_x_continuous(labels = percent_format(), limits = c(0, max(1, max(data$Completion) * 1.18))) +
    labs(x = "Completion rate", y = NULL, title = title) +
    theme_minimal(base_size = 12) +
    theme(panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold"))
}

ui <- page_navbar(
  title = "SHAP Endline Survey Progress",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1f6f43"),
  header = tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")),

  nav_panel(
    "Overview",
    fluidRow(
      column(3, metric_card("Overall target", comma(total_target), "Planned interviews")),
      column(3, metric_card("Completed", comma(total_done), paste0(percent(overall_completion, accuracy = 0.1), " of target"))),
      column(3, metric_card("Outstanding", comma(total_outstanding), "Interviews still required")),
      column(3, metric_card("Active EPAs", sum(epa_data$Done > 0), paste0("of ", nrow(epa_data), " EPAs")))
    ),
    br(),
    card(
      card_header("Overall completion"),
      div(class = "p-3",
          div(class = "d-flex justify-content-between mb-2",
              strong("Survey progress"), span(percent(overall_completion, accuracy = 0.1))),
          div(class = "progress",
              div(class = "progress-bar", role = "progressbar",
                  style = paste0("width:", overall_completion * 100, "%"),
                  `aria-valuenow` = round(overall_completion * 100, 1),
                  `aria-valuemin` = 0, `aria-valuemax` = 100)))
    ),
    br(),
    layout_columns(
      card(card_header("Progress by ADD"), plotOutput("overview_add_plot", height = "360px")),
      card(card_header("Leading districts"), plotOutput("overview_district_plot", height = "360px")),
      col_widths = c(6, 6)
    ),
    div(class = "footer-note", "Source: SHAP Survey, July 2026 | Last compiled 30 July 2026")
  ),

  nav_panel(
    "ADDs",
    card(
      card_header("Agricultural Development Division progress"),
      layout_sidebar(
        sidebar(
          checkboxInput("add_show_labels", "Show percentage labels", TRUE),
          radioButtons("add_sort", "Sort by", c("Completion" = "completion", "Target" = "target"), selected = "completion")
        ),
        plotOutput("add_plot", height = "430px")
      )
    ),
    br(),
    card(card_header("ADD summary table"), DTOutput("add_table"))
  ),

  nav_panel(
    "Districts",
    card(
      card_header("District progress"),
      layout_sidebar(
        sidebar(
          selectInput("district_filter", "District", choices = c("All districts", district_data$District)),
          sliderInput("district_min", "Minimum completion rate", min = 0, max = 100, value = 0, step = 1, post = "%")
        ),
        plotOutput("district_plot", height = "520px")
      )
    ),
    br(),
    card(card_header("District summary table"), DTOutput("district_table"))
  ),

  nav_panel(
    "EPAs",
    layout_sidebar(
      sidebar(
        selectInput("epa_add", "ADD", choices = c("All", sort(unique(epa_data$ADD)))),
        selectInput("epa_district", "District", choices = c("All", sort(unique(epa_data$District)))),
        checkboxGroupInput("epa_scheme", "Scheme", choices = sort(unique(epa_data$Scheme)), selected = sort(unique(epa_data$Scheme))),
        checkboxInput("epa_active_only", "Show only EPAs with completed interviews", FALSE)
      ),
      card(card_header("EPA progress"), plotOutput("epa_plot", height = "650px"))
    ),
    br(),
    card(card_header("EPA detailed table"), DTOutput("epa_table"))
  ),

  nav_panel(
    "Enumerators",
    fluidRow(
      column(4, metric_card("Enumerators listed", nrow(enumerator_data))),
      column(4, metric_card("Enumerators with interviews", sum(enumerator_data$Done > 0))),
      column(4, metric_card("Top enumerator output", max(enumerator_data$Done), enumerator_data$Enumerator[which.max(enumerator_data$Done)]))
    ),
    br(),
    card(
      card_header("Interviews completed per enumerator"),
      layout_sidebar(
        sidebar(
          sliderInput("enum_min", "Minimum interviews", min = 0, max = max(enumerator_data$Done), value = 0, step = 1),
          checkboxInput("enum_hide_other", "Hide 'Other_' categories", TRUE)
        ),
        plotOutput("enumerator_plot", height = "850px")
      )
    ),
    br(),
    card(card_header("Enumerator table"), DTOutput("enumerator_table"))
  ),

  nav_panel(
    "Data Quality",
    fluidRow(
      column(6, metric_card("Wrong age entries", nrow(wrong_age), "No records listed in the source summary")),
      column(6, metric_card("Wrong household-size entries", nrow(wrong_hh), "No records listed in the source summary"))
    ),
    br(),
    layout_columns(
      card(card_header("Wrong age entries"), DTOutput("wrong_age_table")),
      card(card_header("Wrong household-size entries"), DTOutput("wrong_hh_table")),
      col_widths = c(6, 6)
    ),
    br(),
    div(class = "section-note",
        "The source report contains column headings for these checks but no flagged records. Replace the CSV files in the data folder when new quality-control records become available.")
  )
)

server <- function(input, output, session) {
  output$overview_add_plot <- renderPlot({
    progress_plot(add_data, "ADD")
  })

  output$overview_district_plot <- renderPlot({
    top <- district_data |> arrange(desc(Completion), desc(Done)) |> slice_head(n = 6)
    progress_plot(top, "District")
  })

  output$add_plot <- renderPlot({
    dat <- add_data
    if (input$add_sort == "target") dat <- dat |> arrange(Target) else dat <- dat |> arrange(Completion)
    dat <- dat |> mutate(ADD = factor(ADD, levels = ADD))
    p <- ggplot(dat, aes(Completion, ADD)) +
      geom_col(width = .68, fill = "#1f6f43") +
      scale_x_continuous(labels = percent_format(), limits = c(0, 1)) +
      labs(x = "Completion rate", y = NULL) +
      theme_minimal(base_size = 12) + theme(panel.grid.major.y = element_blank())
    if (isTRUE(input$add_show_labels)) p <- p + geom_text(aes(label = percent(Completion, accuracy = .1)), hjust = -0.08, size = 3.5)
    p
  })

  output$add_table <- renderDT({
    datatable(add_data |> mutate(Completion = percent(Completion, accuracy = .1)),
              rownames = FALSE, options = list(pageLength = 10, dom = "tip"))
  })

  district_filtered <- reactive({
    dat <- district_data |> filter(Completion * 100 >= input$district_min)
    if (input$district_filter != "All districts") dat <- dat |> filter(District == input$district_filter)
    dat
  })

  output$district_plot <- renderPlot({
    validate(need(nrow(district_filtered()) > 0, "No districts match the selected filters."))
    progress_plot(district_filtered(), "District")
  })

  output$district_table <- renderDT({
    datatable(district_filtered() |> mutate(Completion = percent(Completion, accuracy = .1)),
              rownames = FALSE, filter = "top", options = list(pageLength = 12, scrollX = TRUE))
  })

  observeEvent(input$epa_add, {
    choices <- epa_data
    if (input$epa_add != "All") choices <- choices |> filter(ADD == input$epa_add)
    updateSelectInput(session, "epa_district", choices = c("All", sort(unique(choices$District))), selected = "All")
  })

  epa_filtered <- reactive({
    dat <- epa_data
    if (input$epa_add != "All") dat <- dat |> filter(ADD == input$epa_add)
    if (input$epa_district != "All") dat <- dat |> filter(District == input$epa_district)
    dat <- dat |> filter(Scheme %in% input$epa_scheme)
    if (isTRUE(input$epa_active_only)) dat <- dat |> filter(Done > 0)
    dat
  })

  output$epa_plot <- renderPlot({
    validate(need(nrow(epa_filtered()) > 0, "No EPAs match the selected filters."))
    progress_plot(epa_filtered(), "EPA")
  })

  output$epa_table <- renderDT({
    datatable(epa_filtered() |> mutate(Completion = percent(Completion, accuracy = .1)),
              rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(pageLength = 15, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel")))
  })

  enumerator_filtered <- reactive({
    dat <- enumerator_data |> filter(Done >= input$enum_min)
    if (isTRUE(input$enum_hide_other)) dat <- dat |> filter(!grepl("^Other_", Enumerator))
    dat
  })

  output$enumerator_plot <- renderPlot({
    dat <- enumerator_filtered() |> arrange(Done) |> mutate(Enumerator = factor(Enumerator, levels = Enumerator))
    validate(need(nrow(dat) > 0, "No enumerators match the selected filters."))
    ggplot(dat, aes(Done, Enumerator)) +
      geom_col(width = .68, fill = "#1f6f43") +
      geom_text(aes(label = Done), hjust = -0.15, size = 3.2) +
      scale_x_continuous(expand = expansion(mult = c(0, .12))) +
      labs(x = "Completed interviews", y = NULL) +
      theme_minimal(base_size = 11) + theme(panel.grid.major.y = element_blank())
  })

  output$enumerator_table <- renderDT({
    datatable(enumerator_filtered() |> arrange(desc(Done)), rownames = FALSE,
              filter = "top", options = list(pageLength = 15))
  })

  output$wrong_age_table <- renderDT({
    datatable(wrong_age, rownames = FALSE, options = list(dom = "t"))
  })

  output$wrong_hh_table <- renderDT({
    datatable(wrong_hh, rownames = FALSE, options = list(dom = "t"))
  })
}

shinyApp(ui, server)
