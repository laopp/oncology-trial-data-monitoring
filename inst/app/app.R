# Oncology clinical data monitoring dashboard
# Launch with trialdm::run_dashboard() or shiny::runApp(system.file("app", package = "trialdm"))

library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(DT)
library(trialdm)

data_dir <- getOption("trialdm.data_dir", example_data_dir())
default_as_of <- getOption("trialdm.as_of", as.Date("2025-06-30"))
raw_data <- read_trial_data(data_dir)

# Validated categorical palette (8 slots, fixed order) and status colours
site_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                  "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
status_colors <- c(Green = "#0aac23", Amber = "#fbb315", Red = "#dc3c3d")
status_glyph <- c(Green = "\u25cf", Amber = "\u25b2", Red = "\u25a0")
status_label <- c(Green = "On track", Amber = "Review", Red = "Action")
bar_blue <- "#257de0"

theme_monitor <- function() {
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#e6e6e6", linewidth = 0.3),
          axis.title = element_text(colour = "#666666"),
          axis.text = element_text(colour = "#666666"),
          legend.position = "top", legend.title = element_blank())
}

site_bar <- function(sites, metric, label, limits) {
  d <- sites[, c("site_id", metric, "risk_flag")]
  names(d)[2] <- "value"
  d$text <- sprintf("%s<br>%s: %s", d$site_id, label, d$value)
  p <- ggplot(d, aes(site_id, value, text = text)) +
    geom_col(fill = bar_blue, width = 0.6) +
    geom_hline(yintercept = limits[1], linetype = "dashed", colour = "#9c9c9c", linewidth = 0.4) +
    geom_hline(yintercept = limits[2], linetype = "dashed", colour = "#666666", linewidth = 0.4) +
    labs(x = NULL, y = label) +
    theme_monitor()
  ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
}

dt <- function(df, page = 10, ...) {
  datatable(df, rownames = FALSE, class = "compact stripe",
            options = list(pageLength = page, scrollX = TRUE), ...)
}

ui <- page_navbar(
  title = "Oncology Trial Data Monitoring (synthetic)",
  theme = bs_theme(version = 5, primary = "#257de0"),
  sidebar = sidebar(
    width = 260,
    dateInput("as_of", "Data cut-off", value = default_as_of),
    selectizeInput("sites", "Sites", choices = sort(unique(raw_data$enrollment$site_id)),
                   selected = NULL, multiple = TRUE,
                   options = list(placeholder = "All sites")),
    helpText("All data are simulated. Thresholds: dashed lines mark the amber",
             "and red limits used for the site risk flag.")
  ),
  nav_panel(
    "Overview",
    layout_columns(
      fill = FALSE,
      value_box("Patients screened", textOutput("vb_screened"), theme = "light"),
      value_box("Randomized", textOutput("vb_randomized"), theme = "light"),
      value_box("Queries raised", textOutput("vb_queries"), theme = "light"),
      value_box("Overdue visits", textOutput("vb_overdue"), theme = "light"),
      value_box("Reconciliation issues", textOutput("vb_recon"), theme = "light")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Cumulative randomizations by site"), plotlyOutput("enroll_plot")),
      card(card_header("Site risk flags"), DTOutput("risk_table"))
    )
  ),
  nav_panel(
    "Site monitoring",
    layout_columns(
      col_widths = c(4, 4, 4),
      card(card_header("Queries per 100 CRF records"), plotlyOutput("q_rate_plot", height = 280)),
      card(card_header("Missing required fields (%)"), plotlyOutput("miss_plot", height = 280)),
      card(card_header("Overdue visits (% of expected)"), plotlyOutput("overdue_plot", height = 280))
    ),
    card(card_header("Site metrics"), DTOutput("site_table"))
  ),
  nav_panel(
    "Edit checks",
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("Queries by category and site"), plotlyOutput("query_plot")),
      card(card_header("Queries by edit check"), DTOutput("check_table"))
    ),
    card(card_header("Query listing"), DTOutput("query_table"))
  ),
  nav_panel(
    "Overdue visits",
    card(card_header("Scheduled visits past their window with no record"), DTOutput("overdue_table"))
  ),
  nav_panel(
    "Reconciliation",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("EDC vs IRT (randomization)"), tableOutput("recon_enr_summary"),
           DTOutput("recon_enr")),
      card(card_header("EDC vs safety database (SAEs)"), tableOutput("recon_sae_summary"),
           DTOutput("recon_sae"))
    )
  ),
  nav_panel(
    "Patient profile",
    layout_columns(
      col_widths = c(3, 9),
      card(selectInput("patient", "Patient", choices = NULL),
           tableOutput("patient_info")),
      card(card_header("Laboratory results over time (standard units)"),
           plotlyOutput("lab_plot", height = 420))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Adverse events"), DTOutput("patient_ae")),
      card(card_header("Queries for this patient"), DTOutput("patient_queries"))
    )
  ),
  nav_panel(
    "Data",
    selectInput("dataset", "Cleaned dataset",
                choices = c("patients", "visit_level", "demographics", "enrollment",
                            "visits", "labs", "adverse_events", "irt", "safety_db")),
    downloadButton("download", "Download CSV", class = "btn-sm mb-2"),
    card(DTOutput("data_table"))
  )
)

server <- function(input, output, session) {
  res <- reactive({
    run_pipeline(raw_data, as_of = input$as_of)
  })
  site_sel <- reactive({
    if (length(input$sites)) input$sites else sort(unique(res()$integrated$enrollment$site_id))
  })
  f <- function(df) df[df$site_id %in% site_sel(), , drop = FALSE]

  sites <- reactive(f(res()$sites))
  queries <- reactive(f(res()$queries))
  overdue <- reactive(f(res()$overdue))
  recon_enr <- reactive({
    r <- res()$reconciliation$enrollment
    site <- dplyr::coalesce(r$site_id_edc, r$site_id_irt)
    r[site %in% site_sel(), ]
  })
  recon_sae <- reactive({
    r <- res()$reconciliation$sae
    site <- dplyr::coalesce(r$site_id_edc, r$site_id_safety_db)
    r[site %in% site_sel(), ]
  })

  output$vb_screened <- renderText(sum(sites()$screened))
  output$vb_randomized <- renderText(sum(sites()$randomized))
  output$vb_queries <- renderText(nrow(queries()))
  output$vb_overdue <- renderText(nrow(overdue()))
  output$vb_recon <- renderText(sum(recon_enr()$status != "Match") + sum(recon_sae()$status != "Match"))

  output$enroll_plot <- renderPlotly({
    enr <- f(res()$integrated$enrollment)
    enr <- enr[!is.na(enr$randomization_date), ]
    enr <- enr[order(enr$site_id, enr$randomization_date), ]
    enr$cumulative <- stats::ave(seq_len(nrow(enr)), enr$site_id, FUN = seq_along)
    enr$text <- sprintf("%s<br>%s<br>Cumulative: %d", enr$site_id,
                        format(enr$randomization_date), enr$cumulative)
    all_sites <- sort(unique(res()$integrated$enrollment$site_id))
    pal <- stats::setNames(site_palette[seq_along(all_sites)], all_sites)
    p <- ggplot(enr, aes(randomization_date, cumulative, colour = site_id,
                         group = site_id, text = text)) +
      geom_step(linewidth = 0.7) +
      scale_colour_manual(values = pal) +
      labs(x = NULL, y = "Patients randomized") +
      theme_monitor()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })

  risk_dt <- function(df) {
    flag <- df$risk_flag
    df$risk_flag <- sprintf('<span style="color:%s">%s</span> %s',
                            status_colors[flag], status_glyph[flag], status_label[flag])
    datatable(df, rownames = FALSE, escape = FALSE, class = "compact stripe",
              options = list(dom = "t", pageLength = 20, scrollX = TRUE))
  }
  output$risk_table <- renderDT({
    d <- sites()[, c("site_id", "randomized", "pct_missing", "pct_overdue",
                     "queries_per_100_records", "risk_flag")]
    names(d) <- c("site_id", "rand", "% missing", "% overdue", "queries/100", "risk_flag")
    risk_dt(d)
  })

  output$q_rate_plot <- renderPlotly(site_bar(sites(), "queries_per_100_records",
                                              "Queries / 100 records", c(5, 10)))
  output$miss_plot <- renderPlotly(site_bar(sites(), "pct_missing", "% missing", c(3, 6)))
  output$overdue_plot <- renderPlotly(site_bar(sites(), "pct_overdue", "% overdue", c(5, 10)))
  output$site_table <- renderDT(risk_dt(sites()))

  output$query_plot <- renderPlotly({
    q <- queries()
    if (!nrow(q)) return(NULL)
    d <- dplyr::count(q, site_id, category)
    d$text <- sprintf("%s<br>%s: %d", d$site_id, d$category, d$n)
    cats <- c("Missing data", "Inconsistent value", "Invalid date", "Duplicate")
    d$category <- factor(d$category, levels = cats)
    p <- ggplot(d, aes(site_id, n, fill = category, text = text)) +
      geom_col(width = 0.6, colour = "white", linewidth = 0.3) +
      scale_fill_manual(values = stats::setNames(site_palette[1:4], cats)) +
      labs(x = NULL, y = "Queries") + theme_monitor()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  output$check_table <- renderDT({
    d <- dplyr::count(queries(), check_id, category, name = "queries")
    dt(d[order(-d$queries), ], page = 8)
  })
  output$query_table <- renderDT(dt(queries()))
  output$overdue_table <- renderDT(dt(overdue(), page = 15))

  recon_summary <- function(r) {
    d <- as.data.frame(table(Status = r$status))
    names(d)[2] <- "Records"
    d
  }
  output$recon_enr_summary <- renderTable(recon_summary(recon_enr()))
  output$recon_sae_summary <- renderTable(recon_summary(recon_sae()))
  output$recon_enr <- renderDT(dt(recon_enr()[recon_enr()$status != "Match", ], page = 8))
  output$recon_sae <- renderDT(dt(recon_sae()[recon_sae()$status != "Match", ], page = 8))

  observe({
    p <- f(res()$integrated$patients)
    p <- p[!is.na(p$randomization_date), ]
    ids <- sort(p$patient_id)
    cur <- isolate(input$patient)
    updateSelectInput(session, "patient", choices = ids,
                      selected = if (!is.null(cur) && cur %in% ids) cur else ids[1])
  })
  output$patient_info <- renderTable({
    req(input$patient)
    p <- res()$integrated$patients
    p <- p[p$patient_id == input$patient, ][1, ]
    data.frame(Field = c("Site", "Arm", "Age", "Sex", "Stage", "Status",
                         "Randomized", "Discontinued", "Reason"),
               Value = c(p$site_id, p$arm, p$age, p$sex, p$stage, p$status,
                         format(p$randomization_date), format(p$discontinuation_date),
                         p$discontinuation_reason))
  })
  output$lab_plot <- renderPlotly({
    req(input$patient)
    l <- res()$integrated$labs
    l <- l[l$patient_id == input$patient & !is.na(l$result) & !is.na(l$lab_date), ]
    req(nrow(l) > 0)
    l$text <- sprintf("%s %s<br>%s: %s %s", l$visit, format(l$lab_date),
                      l$test_code, l$result, ifelse(is.na(l$unit), "", l$unit))
    p <- ggplot(l, aes(lab_date, result, group = test_code, text = text)) +
      geom_line(colour = bar_blue, linewidth = 0.6) +
      geom_point(colour = bar_blue, size = 2) +
      facet_wrap(~test_code, scales = "free_y", ncol = 3) +
      labs(x = NULL, y = NULL) + theme_monitor()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  output$patient_ae <- renderDT({
    req(input$patient)
    a <- res()$integrated$adverse_events
    a <- a[a$patient_id == input$patient,
           c("ae_seq", "ae_term", "start_date", "end_date", "grade", "serious", "related", "outcome")]
    datatable(a, rownames = FALSE, options = list(dom = "tp", pageLength = 8))
  })
  output$patient_queries <- renderDT({
    req(input$patient)
    q <- res()$queries
    q <- q[!is.na(q$patient_id) & q$patient_id == input$patient,
           c("query_id", "dataset", "visit", "field", "value", "message")]
    datatable(q, rownames = FALSE, options = list(dom = "tp", pageLength = 8))
  })

  output$download <- downloadHandler(
    filename = function() paste0(input$dataset, "_", format(input$as_of), ".csv"),
    content = function(file) {
      d <- as.data.frame(f(res()$integrated[[input$dataset]]))
      utils::write.csv(d, file, row.names = FALSE, na = "")
    }
  )
  output$data_table <- renderDT({
    d <- res()$integrated[[input$dataset]]
    dt(f(d))
  })
}

shinyApp(ui, server)
