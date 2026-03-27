# CDC PLACES Health Dashboard
# Posit Demo | Author: Raj Ravi
# Data: CDC PLACES 2023 via data.cdc.gov

# Required packages:
install.packages(c("shiny", "bslib", "bsicons", "leaflet", "plotly","dplyr", "jsonlite", "sf", "tigris"))

library(shiny)
library(bslib)
library(bsicons)
library(leaflet)
library(plotly)
library(dplyr)
library(jsonlite)
library(sf)
library(tigris)

options(tigris_use_cache = TRUE)

# ── Constants ──────────────────────────────────────────────────────────────────
CDC_API <- "https://data.cdc.gov/resource/swc5-untb.json"
YEAR    <- "2023"
DV_TYPE <- "CrdPrv"  # Crude prevalence

# ── Helper functions ───────────────────────────────────────────────────────────
fetch_measures <- function() {
  url <- paste0(
    CDC_API,
    "?$select=category,categoryid,measure,measureid,short_question_text",
    "&$group=category,categoryid,measure,measureid,short_question_text",
    "&year=", YEAR,
    "&datavaluetypeid=", DV_TYPE,
    "&$limit=200"
  )
  tryCatch(
    fromJSON(url) |> arrange(category, measure),
    error = function(e) { warning("Failed to fetch measures: ", e$message); NULL }
  )
}

fetch_county_data <- function(measureid) {
  where <- URLencode(paste0(
    "measureid='", measureid, "'",
    " AND datavaluetypeid='", DV_TYPE, "'",
    " AND year='", YEAR, "'"
  ))
  url <- paste0(
    CDC_API,
    "?$where=", where,
    "&$select=stateabbr,statedesc,locationname,locationid,",
    "data_value,low_confidence_limit,high_confidence_limit,totalpopulation",
    "&$limit=4000"
  )
  tryCatch({
    df <- fromJSON(url)
    df$data_value            <- as.numeric(df$data_value)
    df$low_confidence_limit  <- as.numeric(df$low_confidence_limit)
    df$high_confidence_limit <- as.numeric(df$high_confidence_limit)
    df$totalpopulation       <- as.numeric(df$totalpopulation)
    df
  }, error = function(e) { warning("Failed to fetch data: ", e$message); NULL })
}

# Load county geometries once at startup (lightweight cartographic boundaries)
message("Loading U.S. county geometries...")
county_geo <- counties(cb = TRUE, resolution = "20m", year = 2022) |>
  st_transform(4326) |>
  select(GEOID, geometry)
message("County geometries ready.")

# ── UI ─────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  title = "CDC PLACES Health Dashboard",
  theme = bs_theme(
    bootswatch  = "flatly",
    primary     = "#003087",
    secondary   = "#005ea2",
    base_font   = font_google("Inter"),
    "navbar-bg" = "#003087",
    "navbar-light-color" = "#ffffff",
    "navbar-light-brand-color" = "#ffffff",
    "navbar-light-hover-color" = "#cce0f5"
  ),
  fillable = TRUE,

  # ── Tab 1: Explore ────────────────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("map-fill"), " Explore"),
    layout_sidebar(
      fillable = TRUE,
      sidebar = sidebar(
        width = 285,
        title = "Filters",

        selectInput("category", "Health Category", choices = NULL),
        selectInput("measure",  "Health Measure",  choices = NULL),
        hr(),
        selectInput("state", "Filter by State",
                    choices  = c("All States" = "All"),
                    selected = "All"),
        hr(),
        uiOutput("measure_meta"),
        hr(),
        tags$p(
          tags$b("Data:"),   " CDC PLACES 2023", tags$br(),
          tags$b("Source:"), tags$a("data.cdc.gov",
                                    href = "https://data.cdc.gov",
                                    target = "_blank"),
          class = "text-muted",
          style = "font-size: 0.8rem;"
        )
      ),

      # Value boxes
      layout_columns(
        fill = FALSE,
        value_box(
          title    = "National Average",
          value    = uiOutput("vb_national"),
          showcase = bs_icon("heart-pulse-fill"),
          theme    = "primary"
        ),
        value_box(
          title    = "State Average",
          value    = uiOutput("vb_state"),
          showcase = bs_icon("geo-alt-fill"),
          theme    = "info"
        ),
        value_box(
          title    = "Highest County",
          value    = uiOutput("vb_max"),
          showcase = bs_icon("arrow-up-circle-fill"),
          theme    = "danger"
        ),
        value_box(
          title    = "Lowest County",
          value    = uiOutput("vb_min"),
          showcase = bs_icon("arrow-down-circle-fill"),
          theme    = "success"
        )
      ),

      # Map + rankings
      layout_columns(
        col_widths = c(7, 5),
        card(
          full_screen = TRUE,
          card_header(
            tagList(bs_icon("map"), " County-Level Prevalence Map"),
            class = "bg-light"
          ),
          leafletOutput("map", height = "480px")
        ),
        card(
          full_screen = TRUE,
          card_header(
            tagList(bs_icon("bar-chart-fill"), " County Rankings"),
            class = "bg-light"
          ),
          plotlyOutput("ranking_chart", height = "480px")
        )
      )
    )
  ),

  # ── Tab 2: Compare States ─────────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("bar-chart"), " Compare States"),
    card(
      full_screen = TRUE,
      card_header(
        tagList(bs_icon("bar-chart-steps"), " State-Level Comparison"),
        class = "bg-light"
      ),
      plotlyOutput("state_chart", height = "600px")
    )
  ),

  # ── Tab 3: About ──────────────────────────────────────────────────────────────
  nav_panel(
    title = tagList(bs_icon("info-circle"), " About"),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("About CDC PLACES"),
        card_body(
          tags$h5("What is CDC PLACES?"),
          tags$p(
            "CDC PLACES (Population Level Analysis and Community Estimates) ",
            "provides model-based health data for small areas across the United States. ",
            "It enables local health departments to understand the burden and geographic ",
            "distribution of health measures and plan public health interventions."
          ),
          tags$h5("Data Coverage"),
          tags$ul(
            tags$li("40+ health measures across 5 topic categories"),
            tags$li("County, place, census tract, and ZIP code levels"),
            tags$li("~3,000 U.S. counties represented"),
            tags$li("Updated annually using Behavioral Risk Factor Surveillance System (BRFSS) data")
          ),
          tags$h5("Health Categories"),
          tags$ul(
            tags$li(tags$b("Health Outcomes: "),
                    "Arthritis, Cancer, COPD, Diabetes, Heart Disease, Stroke, etc."),
            tags$li(tags$b("Prevention: "),
                    "Cancer screenings, cholesterol checks, dental visits, flu vaccines"),
            tags$li(tags$b("Health Risk Behaviors: "),
                    "Smoking, obesity, binge drinking, physical inactivity, sleep"),
            tags$li(tags$b("Disability: "),
                    "Any disability, cognitive, hearing, mobility, self-care, vision"),
            tags$li(tags$b("Health Status: "),
                    "General health, mental health, physical health")
          )
        )
      ),
      card(
        card_header("Built With"),
        card_body(
          tags$ul(
            tags$li(tags$b("R Shiny"), " — reactive web framework"),
            tags$li(tags$b("bslib"), " — Bootstrap 5 theming & layouts"),
            tags$li(tags$b("leaflet"), " — interactive choropleth maps"),
            tags$li(tags$b("plotly"), " — interactive charts"),
            tags$li(tags$b("tigris"), " — U.S. census county geometries"),
            tags$li(tags$b("CDC PLACES API"), " — live data via Socrata")
          ),
          tags$hr(),
          tags$p(
            "Built for the Posit Demo using the ",
            tags$a("CDC PLACES Open Data API",
                   href   = "https://data.cdc.gov/resource/swc5-untb.json",
                   target = "_blank"),
            "."
          ),
          tags$p(
            tags$b("Author:"), " Raj Ravi", tags$br(),
            tags$b("Year:"), " 2026"
          )
        )
      )
    )
  ),

  nav_spacer()
)

# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Load all available measures (cached for session)
  measures <- reactive({
    withProgress(message = "Loading health measures...", fetch_measures())
  }) |> bindCache("measures_all")

  # Populate category selector
  observe({
    req(measures())
    cats <- sort(unique(measures()$category))
    updateSelectInput(session, "category",
                      choices  = cats,
                      selected = "Health Risk Behaviors")
  })

  # Update measure choices when category changes
  observe({
    req(measures(), input$category)
    m       <- measures() |> filter(category == input$category)
    choices <- setNames(m$measureid, m$measure)
    default <- if ("OBESITY" %in% m$measureid) "OBESITY" else m$measureid[[1]]
    updateSelectInput(session, "measure", choices = choices, selected = default)
  })

  # Current measure metadata
  cur_measure <- reactive({
    req(measures(), input$measure)
    measures() |> filter(measureid == input$measure)
  })

  output$measure_meta <- renderUI({
    req(cur_measure())
    tags$div(
      tags$small(tags$b("ID: "), cur_measure()$measureid),
      tags$br(),
      tags$small(tags$b("Short name: "), cur_measure()$short_question_text),
      class = "text-muted"
    )
  })

  # Fetch county data for selected measure (cached per measureid)
  raw_data <- reactive({
    req(input$measure)
    withProgress(message = "Fetching CDC data...", fetch_county_data(input$measure))
  }) |> bindCache(input$measure)

  # Populate state selector from fetched data
  observe({
    req(raw_data())
    states <- sort(unique(raw_data()$stateabbr))
    updateSelectInput(session, "state",
                      choices  = c("All States" = "All", setNames(states, states)),
                      selected = "All")
  })

  # Filter by state
  filtered_data <- reactive({
    req(raw_data())
    df <- raw_data()
    if (!is.null(input$state) && input$state != "All")
      df <- df |> filter(stateabbr == input$state)
    df
  })

  # Join with spatial geometries
  map_sf <- reactive({
    req(filtered_data())
    county_geo |> inner_join(filtered_data(), by = c("GEOID" = "locationid"))
  })

  # ── Value boxes ──────────────────────────────────────────────────────────────
  output$vb_national <- renderUI({
    req(raw_data())
    avg <- mean(raw_data()$data_value, na.rm = TRUE)
    tags$span(paste0(round(avg, 1), "%"),
              style = "font-size: 1.6rem; font-weight: 700;")
  })

  output$vb_state <- renderUI({
    req(filtered_data(), input$state)
    if (input$state == "All") {
      tags$span("Select a state", style = "font-size: 0.95rem; color: #aaa;")
    } else {
      avg <- mean(filtered_data()$data_value, na.rm = TRUE)
      tags$span(paste0(round(avg, 1), "%"),
                style = "font-size: 1.6rem; font-weight: 700;")
    }
  })

  output$vb_max <- renderUI({
    req(filtered_data())
    df  <- filtered_data() |> filter(!is.na(data_value))
    row <- df[which.max(df$data_value), ]
    if (nrow(row) == 0) return(tags$span("N/A"))
    tags$div(
      tags$span(paste0(round(row$data_value, 1), "%"),
                style = "font-size: 1.6rem; font-weight: 700;"),
      tags$br(),
      tags$small(paste0(row$locationname, ", ", row$stateabbr))
    )
  })

  output$vb_min <- renderUI({
    req(filtered_data())
    df  <- filtered_data() |> filter(!is.na(data_value))
    row <- df[which.min(df$data_value), ]
    if (nrow(row) == 0) return(tags$span("N/A"))
    tags$div(
      tags$span(paste0(round(row$data_value, 1), "%"),
                style = "font-size: 1.6rem; font-weight: 700;"),
      tags$br(),
      tags$small(paste0(row$locationname, ", ", row$stateabbr))
    )
  })

  # ── Choropleth map ────────────────────────────────────────────────────────────
  output$map <- renderLeaflet({
    req(map_sf())
    sf_data <- map_sf()
    label   <- if (nrow(cur_measure()) > 0) cur_measure()$short_question_text else "Prevalence"

    pal <- colorNumeric("YlOrRd", domain = sf_data$data_value, na.color = "#d3d3d3")

    m <- leaflet(sf_data) |>
      addProviderTiles(providers$CartoDB.Positron) |>
      addPolygons(
        fillColor    = ~pal(data_value),
        fillOpacity  = 0.8,
        color        = "#FFFFFF",
        weight       = 0.5,
        smoothFactor = 0.5,
        popup = ~paste0(
          "<div style='font-family:Inter,sans-serif;min-width:160px'>",
          "<b>", locationname, " County</b><br>",
          "<span style='color:#666'>", statedesc, "</span>",
          "<hr style='margin:5px 0'>",
          "<b>", label, ":</b> ", round(data_value, 1), "%<br>",
          "<small>95% CI: ", round(low_confidence_limit, 1), "–",
          round(high_confidence_limit, 1), "%</small><br>",
          "<small>Population: ", format(totalpopulation, big.mark = ","), "</small>",
          "</div>"
        ),
        highlight = highlightOptions(
          weight       = 2,
          color        = "#444",
          fillOpacity  = 0.95,
          bringToFront = TRUE
        )
      ) |>
      addLegend(
        pal      = pal,
        values   = ~data_value,
        title    = paste0(label, " (%)"),
        position = "bottomright",
        opacity  = 0.9
      )

    # Zoom to state if filtered
    if (!is.null(input$state) && input$state != "All") {
      bb <- st_bbox(sf_data)
      m  <- m |> fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
    }
    m
  })

  # ── County rankings chart ─────────────────────────────────────────────────────
  output$ranking_chart <- renderPlotly({
    req(filtered_data())
    label <- if (nrow(cur_measure()) > 0) cur_measure()$short_question_text else "Prevalence"

    df <- filtered_data() |>
      filter(!is.na(data_value)) |>
      arrange(data_value) |>
      mutate(county_label = paste0(locationname, ", ", stateabbr))

    n      <- nrow(df)
    n_show <- min(10, floor(n / 2))

    combined <- bind_rows(
      head(df, n_show) |> mutate(group = "Lowest"),
      tail(df, n_show) |> mutate(group = "Highest")
    ) |>
      mutate(county_label = factor(county_label, levels = county_label))

    plot_ly(
      combined,
      x            = ~data_value,
      y            = ~county_label,
      color        = ~group,
      colors       = c("Highest" = "#c0392b", "Lowest" = "#2980b9"),
      type         = "bar",
      orientation  = "h",
      text         = ~paste0(round(data_value, 1), "%"),
      textposition = "outside",
      hovertemplate = paste0("<b>%{y}</b><br>", label, ": %{x:.1f}%<extra></extra>")
    ) |>
      layout(
        xaxis  = list(title = "Crude Prevalence (%)", zeroline = FALSE),
        yaxis  = list(title = "", automargin = TRUE),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15),
        margin = list(l = 5, r = 50),
        plot_bgcolor  = "white",
        paper_bgcolor = "white",
        font = list(family = "Inter, sans-serif", size = 12)
      )
  })

  # ── State comparison chart ────────────────────────────────────────────────────
  output$state_chart <- renderPlotly({
    req(raw_data())
    label  <- if (nrow(cur_measure()) > 0) cur_measure()$short_question_text else "Prevalence"
    nat_avg <- mean(raw_data()$data_value, na.rm = TRUE)

    state_df <- raw_data() |>
      filter(!is.na(data_value)) |>
      group_by(stateabbr, statedesc) |>
      summarise(
        avg_value  = mean(data_value, na.rm = TRUE),
        n_counties = n(),
        .groups    = "drop"
      ) |>
      arrange(avg_value) |>
      mutate(stateabbr = factor(stateabbr, levels = stateabbr))

    plot_ly(
      state_df,
      x    = ~stateabbr,
      y    = ~avg_value,
      type = "bar",
      marker = list(
        color      = ~avg_value,
        colorscale = list(c(0, "#ffffd4"), c(0.5, "#fe9929"), c(1, "#993404")),
        showscale  = TRUE,
        colorbar   = list(title = "%")
      ),
      hovertemplate = paste0(
        "<b>%{x}</b> (%{customdata})<br>",
        label, ": %{y:.1f}%<br>",
        "Counties: ", state_df$n_counties,
        "<extra></extra>"
      ),
      customdata = ~statedesc
    ) |>
      add_lines(
        x    = ~stateabbr,
        y    = rep(nat_avg, nrow(state_df)),
        name = paste0("National avg (", round(nat_avg, 1), "%)"),
        line = list(color = "#003087", dash = "dash", width = 2),
        inherit    = FALSE,
        hoverinfo  = "skip"
      ) |>
      layout(
        title  = paste0(label, ": Average Prevalence by State"),
        xaxis  = list(title = "State", tickangle = -45),
        yaxis  = list(title = "Avg. Crude Prevalence (%)"),
        showlegend    = TRUE,
        plot_bgcolor  = "white",
        paper_bgcolor = "white",
        font = list(family = "Inter, sans-serif")
      )
  })
}

shinyApp(ui, server)
