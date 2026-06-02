# app.R — Conflict of Interest survey: respondent demographics map
# ------------------------------------------------------------------
# World choropleth of where respondents work/study (or their
# nationality), with demographic filters. Built for iframe embedding.
#
# Cleaning applied to every load:
#   - drop Survey Preview / Survey Test responses
#   - keep only respondents who gave ALL required consent boxes

library(shiny)
library(dplyr)
library(countrycode)
library(leaflet)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)   # data backend for ne_countries(); declare so rsconnect deploys it
library(qualtRics)
library(bslib)

# ---- 1. Config ----------------------------------------------------
SURVEY_ID <- "SV_2c5MCHQLkgFlvQa"   # from your QSF

USE_API   <- FALSE                  # API is disabled for this org -> keep FALSE
DATA_FILE <- "map_data.csv"         # de-identified file produced by prepare_data.R
CACHE_MIN <- 10                     # minutes to reuse a live API pull (if ever enabled)

# Map column. Verify the name with names(load_responses()) on first run.
#   QID1218267404 "Which country do you work/study in?"  (export tag "Q1")
COUNTRY_COL <- "Q1"    # <-- verify this name

# Demographic filters: friendly label -> column. All single columns in
# this export (multi-answer choices are comma-joined within one cell).
FILTERS <- c(
  "Gender"       = "Q3",
  "Occupation"   = "Q6",
  "Discipline"   = "Q8",
  "Career stage" = "Q9"
)

# COI interest types (Q15). prepare_data.R writes the Yes/No "Do you think
# this constitutes a COI?" answers as coi_1 .. coi_8, in this order.
# Labels are verbatim from the survey question.
COI_COLS   <- paste0("coi_", 1:8)
COI_LABELS <- c(
  "Financial (e.g., Funding by company to research effectiveness of product; Financial bonus for publishing an article)",
  "Anticipatory Financial (e.g., Publishing in hopes of securing future consulting roles, book deals, or keynote invitations)",
  "Professional Advancement (e.g., Publishing to secure promotion, tenure, funding, or complete PhD requirements)",
  "Relational (e.g., Publishing to support collaborators\u2019 careers, for example, students or junior staff)",
  "Editorial Position (e.g., Publishing in a journal where one holds an editorial position)",
  "Intellectual (e.g., Strong commitment to a theory or prior work influencing interpretation or reporting)",
  "Public Advocacy (e.g., Publicly supporting a policy position related to the research area)",
  "Collective (Ideological) (e.g., Operating within dominant paradigms or side-taking in controversial issues)"
)
MIN_N <- 1   # default minimum n; the sidebar slider overrides this at runtime

# Consent (QID2) is one comma-joined column. "Both required" -> the cell
# must contain BOTH option phrases. We match on a distinctive substring
# of each, because the labels themselves contain commas.
CONSENT_COL      <- "Q2"
CONSENT_REQUIRED <- c("Sharing of data outside the EEA",
                      "Use for educational purposes")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- 2. Load + clean ----------------------------------------------
# The Qualtrics export API is async (request -> poll -> download), so a
# public embed must not refetch on every page view. Cache the pull for
# CACHE_MIN minutes, shared across all sessions in this process.
.cache <- new.env(parent = emptyenv())

load_responses <- function() {
  if (USE_API) {
    stale <- is.null(.cache$ts) ||
      as.numeric(difftime(Sys.time(), .cache$ts, units = "mins")) > CACHE_MIN
    if (stale) {
      .cache$data <- fetch_survey(surveyID = SURVEY_ID, label = TRUE,
                                  convert = TRUE, force_request = TRUE,
                                  verbose = FALSE)
      .cache$ts <- Sys.time()
    }
    .cache$data
  } else {
    if (!file.exists(DATA_FILE))
      stop("Can't find '", DATA_FILE, "' in ", getwd(),
           ". Run prepare_data.R on your Qualtrics export first.")
    readr::read_csv(DATA_FILE, show_col_types = FALSE)  # already de-identified + cleaned
  }
}

# Preview / test responses ---------------------------------------------------
is_preview <- function(df) {
  prev <- rep(FALSE, nrow(df))
  if ("DistributionChannel" %in% names(df))
    prev <- prev | tolower(as.character(df$DistributionChannel)) %in% c("preview", "test")
  if ("Status" %in% names(df)) {
    s <- as.character(df$Status)
    prev <- prev | s %in% c("Survey Preview", "Survey Test") | s %in% c("1", "8")
  }
  prev
}

# Consent. Two possible export shapes:
#   (a) one comma-joined column (CONSENT_COL): require both option phrases.
#   (b) split columns Q2_1, Q2_2 (one per box): require all of them filled.
# We can't risk failing open, so we detect whichever shape is present.
has_consent <- function(df) {
  if (CONSENT_COL %in% names(df)) {
    v <- as.character(df[[CONSENT_COL]]); v[is.na(v)] <- ""
    return(Reduce(`&`, lapply(CONSENT_REQUIRED,
                              function(p) grepl(p, v, fixed = TRUE))))
  }
  split_cols <- grep(paste0("^", CONSENT_COL, "_[0-9]+$"), names(df), value = TRUE)
  if (length(split_cols)) {
    return(apply(df[split_cols], 1,
                 function(r) all(!is.na(r) & nzchar(as.character(r)))))
  }
  warning("No consent column ('", CONSENT_COL, "' or '", CONSENT_COL,
          "_n'); not filtering on consent — VERIFY column names.")
  rep(TRUE, nrow(df))
}

clean_responses <- function() {
  df <- load_responses()
  if (!USE_API) return(df)   # prepared file is already cleaned + de-identified
  # API path returns raw rows -> apply the same rules prepare_data.R uses.
  if ("ResponseId" %in% names(df))
    df <- df[grepl("^R_", as.character(df$ResponseId)), , drop = FALSE]
  df[!is_preview(df) & has_consent(df), , drop = FALSE]
}

world <- ne_countries(scale = "medium", returnclass = "sf") |>
  dplyr::select(iso_a3, name)

# ---- 3. UI --------------------------------------------------------
# Matches the host page (verheyen-steven.github.io/coi-project-page):
# white bg, ink #0b1220, accent #0b57d0, system font stack, 16px radius,
# hairline borders, near-flat shadows. No title bar so it embeds cleanly.
SYS_FONT <- 'ui-sans-serif, system-ui, -apple-system, "Segoe UI", Roboto, Helvetica, Arial, sans-serif'

theme <- bs_theme(
  version             = 5,
  bg                  = "#ffffff",
  fg                  = "#0b1220",
  primary             = "#0b57d0",
  "font-family-base"  = SYS_FONT,
  "headings-font-family" = SYS_FONT,
  "border-radius"     = "16px",
  "border-radius-sm"  = "12px",
  "border-radius-lg"  = "16px",
  "border-color"      = "rgba(16,24,40,0.12)",
  "card-border-color" = "rgba(16,24,40,0.12)",
  "card-cap-bg"       = "#f6f8fb",
  "link-decoration"   = "underline"
) |>
  bs_add_rules("
    .sidebar { background-color: #f6f8fb; }
    .card { box-shadow: 0 1px 0 rgba(16,24,40,0.04); }
    .card-header { font-weight: 650; letter-spacing: -0.01em; }
    a { text-underline-offset: 3px; text-decoration-thickness: 2px; }
    a:focus-visible, button:focus-visible {
      outline: 3px solid #0b57d0; outline-offset: 3px;
    }
    /* clickable 'Map shows' list */
    #metric .form-check { padding: .45rem .55rem; border-radius: 10px;
      margin-bottom: 2px; cursor: pointer; }
    #metric .form-check:hover { background: #eaf0f9; }
    #metric .form-check-label { cursor: pointer; }
    #metric .ct-name { display: block; font-weight: 600; line-height: 1.25; }
    #metric .ct-ex { display: block; font-size: .78rem; color: #5b6472;
      line-height: 1.25; margin-top: 1px; }
    #metric .form-check-input:checked ~ .form-check-label .ct-name { color: #0b57d0; }
  ")

map_choice_label <- function(full) {
  parts <- strsplit(full, " \\(e\\.g\\.,", perl = TRUE)[[1]]
  nm <- parts[1]
  ex <- if (length(parts) > 1) paste0("e.g.,", sub("\\)\\s*$", "", parts[2])) else ""
  tags$span(
    tags$span(class = "ct-name", nm),
    if (nzchar(ex)) tags$span(class = "ct-ex", ex)
  )
}

ui <- page_fillable(
  theme   = theme,
  padding = 12,
  layout_sidebar(
    sidebar = sidebar(
      title = "Map shows",
      width = 340,
      radioButtons(
        "metric", NULL,
        choiceValues = c("__count__", COI_COLS),
        choiceNames  = c(
          list(tags$span(
            tags$span(class = "ct-name", "Respondent locations"),
            tags$span(class = "ct-ex", "count of respondents"))),
          lapply(COI_LABELS, map_choice_label)
        ),
        selected = "__count__"
      ),
      sliderInput("min_n", "Show countries with \u2265 n respondents",
                  min = 1, max = 10, value = MIN_N, step = 1,
                  ticks = FALSE, width = "100%"),
      accordion(
        open = FALSE,
        accordion_panel(
          "Filter respondents",
          uiOutput("filters"),
          actionLink("reset", "Reset filters")
        )
      )
    ),
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        textOutput("map_title", inline = TRUE),
        tags$small(class = "text-muted fw-normal",
                   textOutput("n_compact", inline = TRUE))
      ),
      card_body(padding = 0, leafletOutput("map", height = "100%"))
    )
  )
)

# ---- 4. Server ----------------------------------------------------
server <- function(input, output, session) {
  
  cleaned <- reactive({
    out <- tryCatch(clean_responses(), error = function(e) e)
    if (inherits(out, "error")) {
      message("clean_responses() failed: ", conditionMessage(out))
      validate(need(FALSE, paste("Data problem:", conditionMessage(out))))
    }
    out
  })
  
  # Build one multi-select per filter, populated from the cleaned data.
  # Empty selection = no filtering on that field ("All"). Selected options
  # leave the dropdown and show as pills; remove them via the pill's x.
  output$filters <- renderUI({
    df <- cleaned()
    tagList(lapply(names(FILTERS), function(lbl) {
      col <- FILTERS[[lbl]]
      if (!col %in% names(df)) return(NULL)
      vals <- sort(unique(df[[col]][!is.na(df[[col]]) & nzchar(as.character(df[[col]]))]))
      selectizeInput(paste0("flt_", col), lbl, choices = vals,
                     multiple = TRUE, width = "100%",
                     options = list(
                       placeholder      = "All",
                       plugins          = list("remove_button"),
                       hideSelected     = TRUE,
                       closeAfterSelect = FALSE
                     ))
    }))
  })
  
  # Clear every filter's selection back to "All".
  observeEvent(input$reset, {
    for (col in FILTERS)
      updateSelectizeInput(session, paste0("flt_", col), selected = character(0))
  })
  
  filtered <- reactive({
    df <- cleaned()
    for (col in FILTERS) {
      sel <- input[[paste0("flt_", col)]]
      if (!is.null(sel) && length(sel) && col %in% names(df)) {
        df <- df[!is.na(df[[col]]) & df[[col]] %in% sel, , drop = FALSE]
      }
    }
    df
  })
  
  is_pct <- reactive((input$metric %||% "__count__") != "__count__")
  
  # Per-country values: respondent count, or % who consider the selected
  # interest type a COI. Returns columns iso_a3, value, n.
  counts <- reactive({
    df  <- filtered()
    m   <- input$metric %||% "__count__"
    cc  <- COUNTRY_COL
    min_n <- input$min_n %||% MIN_N
    validate(need(cc %in% names(df),
                  paste0("Column '", cc, "' not found in the data.")))
    base <- df |>
      filter(!is.na(.data[[cc]]), .data[[cc]] != "") |>
      mutate(iso_a3 = countrycode(.data[[cc]], "country.name", "iso3c", warn = FALSE)) |>
      filter(!is.na(iso_a3))
    
    if (!is_pct()) {
      base |> count(iso_a3, name = "value") |> mutate(n = value) |>
        filter(n >= min_n)
    } else {
      validate(need(m %in% names(df), paste0(
        "Column '", m, "' is not in the data. Re-run prepare_data.R ",
        "(updated) to include the COI columns, then redeploy.")))
      base |>
        filter(!is.na(.data[[m]]), .data[[m]] != "") |>
        group_by(iso_a3) |>
        summarise(n = dplyr::n(),
                  value = 100 * sum(.data[[m]] == "Yes") / dplyr::n(),
                  .groups = "drop") |>
        filter(n >= min_n)
    }
  })
  
  # Keep the slider's ceiling in step with the data: the largest number of
  # respondents any single country has (so the max is never unreachable).
  observeEvent(cleaned(), {
    df <- cleaned(); cc <- COUNTRY_COL
    mx <- if (cc %in% names(df)) {
      v <- df[[cc]]; v <- v[!is.na(v) & nzchar(as.character(v))]
      if (length(v)) max(table(v)) else 1
    } else 1
    updateSliderInput(session, "min_n", max = max(as.integer(mx), 1))
  })
  
  output$map_title <- renderText({
    m <- input$metric %||% "__count__"
    if (!is_pct()) "Where respondents work or study"
    else paste0(sub(" \\(e\\.g\\.,.*$", "", COI_LABELS[match(m, COI_COLS)]),
                " \u2014 considered a COI")
  })
  
  output$n_compact <- renderText(
    paste0(nrow(filtered()), " of ", nrow(cleaned()), " responses")
  )
  
  output$map <- renderLeaflet({
    dat <- world |> left_join(counts(), by = "iso_a3")
    
    if (is_pct()) {
      # Percentage view: fixed 0-100 scale.
      blues <- c("#DCE9FB", "#9DBCEE", "#5E92E2", "#2E6BD6", "#0B57D0")
      pal   <- colorBin(blues, domain = c(0, 100),
                        bins = c(0, 20, 40, 60, 80, 100), na.color = "#E4E8EE")
      labels <- ~ifelse(is.na(value), name,
                        sprintf("%s: %.0f%% (n=%.0f)", name, value, n))
      legend_title <- "% who consider it a COI"
      legend_fmt   <- labelFormat(suffix = "%")
    } else {
      # Count view: count-aware breaks that adapt to the max; 0/no-data grey.
      mx   <- suppressWarnings(max(dat$value, na.rm = TRUE))
      if (!is.finite(mx)) mx <- 1
      cuts <- c(0.5, 1.5, 2.5, 4.5, 9.5, 19.5, 49.5)
      bins <- sort(unique(c(cuts[cuts < mx], mx + 0.5)))
      if (length(bins) < 2) bins <- c(0.5, mx + 0.5)
      pal   <- colorBin(
        palette = colorRampPalette(c("#BBD4F5", "#4E86DC", "#0B57D0", "#08316E"))(length(bins) - 1),
        domain  = dat$value, bins = bins, na.color = "#E4E8EE")
      labels <- ~ifelse(is.na(value), name, paste0(name, ": ", value))
      legend_title <- "Respondents"
      legend_fmt   <- function(type, cuts, p) {
        k <- length(cuts); lo <- ceiling(cuts[-k]); hi <- floor(cuts[-1])
        ifelse(lo == hi, as.character(lo), paste0(lo, "\u2013", hi))
      }
    }
    
    leaflet(dat, options = leafletOptions(zoomControl = TRUE, attributionControl = TRUE)) |>
      addProviderTiles("CartoDB.PositronNoLabels") |>
      setView(lng = 10, lat = 25, zoom = 1.5) |>
      addPolygons(
        fillColor = ~pal(value), fillOpacity = 0.9,
        weight = 0.6, color = "#FFFFFF",
        label = labels,
        highlightOptions = highlightOptions(weight = 1.5, color = "#073A8C",
                                            fillOpacity = 1, bringToFront = TRUE)
      ) |>
      addLegend("bottomright", pal = pal, values = ~value,
                title = legend_title, opacity = 0.9,
                labFormat = legend_fmt, na.label = "0")
  })
}

shinyApp(ui, server)