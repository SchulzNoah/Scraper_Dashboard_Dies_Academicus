# ============================================================================
#  Die besten Absolventen der Universität Duisburg-Essen (Dies Academicus)
#  Scraper + Geschlechtsklassifikation + Shiny-Dashboard
#  Autor: Noah Schulz
# ============================================================================

# -------------------- Pakete --------------------
# Fehlende CRAN-Pakete werden einmalig lokal installiert. Die expliziten
# library()-Aufrufe unten braucht rsconnect, um die Abhängigkeiten beim Deploy
# zu erkennen.
local({
  pakete  <- c("rvest", "shiny", "bslib", "plotly", "dplyr", "tidyr", "purrr",
               "stringr", "stringi", "readr", "httr", "jsonlite")
  fehlend <- setdiff(pakete, rownames(installed.packages()))
  if (length(fehlend) > 0) install.packages(fehlend)
})

library(rvest)     # Scraping
library(shiny)     # Dashboard
library(bslib)     # Theme
library(plotly)    # Interaktive Plots
library(dplyr)     # Datenaufbereitung
library(tidyr)
library(purrr)
library(stringr)
library(stringi)   # Transliteration (é -> e) für die Namenssuche
library(readr)
library(httr)      # Fallback-API genderize.io
library(jsonlite)


# -------------------- Konfiguration --------------------
ERSTES_JAHR     <- 2013
LEXIKON_DATEI   <- "data/vornamen_gender.csv"  # offline, ~39.000 Vornamen (nam_dict, J. Michael)
API_CACHE_DATEI <- "data/genderize_cache.csv"  # Antworten von genderize.io (nur Restnamen)

# Manuelle Zuordnung für Vornamen, die weder Lexikon noch API kennen.
# Bei einer Meldung "Nicht klassifiziert: ..." hier ergänzen.
MANUELLE_KORREKTUREN <- tribble(
  ~vorname,     ~gender,
  "Kaja-Nina",  "female",
  "Sven-Arvid", "male"
)

FARBEN <- c(
  "Bachelor"  = "#004B93", "Master"   = "#009EE3", "Promotion" = "#FFCC00",
  "Weiblich"  = "#E69F00", "Männlich" = "#56B4E9", "Unbekannt" = "#B0B0B0"
)


# -------------------- Scraper --------------------
scrape_year <- function(year) {
  url  <- paste0("https://www.uni-due.de/de/absolventenehrung/fak", year, ".php")
  page <- tryCatch(read_html(url), error = function(e) NULL)
  if (is.null(page)) return(NULL)

  node <- html_element(page, "#content__standard__main")
  if (inherits(node, "xml_missing")) return(NULL)

  lines <- html_text2(node) %>%
    str_split("\n") %>% pluck(1) %>%
    str_trim() %>% discard(~ .x == "")
  if (length(lines) == 0) return(NULL)

  # Zeilen ohne ":" und ohne Fußnote sind Fakultätsüberschriften -> nach unten auffüllen
  ist_fakultaet <- !str_detect(lines, ":") & !str_detect(lines, "¹|²|³|⁴")

  df <- tibble(line = lines, faculty = if_else(ist_fakultaet, lines, NA_character_)) %>%
    fill(faculty) %>%
    filter(str_detect(line, ":")) %>%
    transmute(
      degree = str_extract(line, "^[^:]+"),
      Name = str_remove(line, "^[^:]+:") %>%
        str_remove_all("\\s*\\(.*?\\)") %>%
        str_trim() %>%
        str_remove("^(Dipl\\.-[A-Za-zäöüÄÖÜ]+\\.?|B\\.A\\.|B\\.Sc\\.|M\\.A\\.|M\\.Sc\\.|M\\.Ed\\.|M\\.Eng\\.|M\\.Phil\\.|Staatsexamen)\\s*"),
      # verbleibende Titel (z. B. "Dr.") abschneiden
      Name = str_squish(if_else(str_detect(Name, "\\."), str_remove(Name, "^.*\\.\\s+"), Name)),
      Fakultät = case_when(
        str_detect(faculty, "Betriebswirtschaft") ~ "Betriebswirtschaftslehre",
        TRUE ~ str_replace(faculty, "MSM / |Lehramt,\\s*Master of Education", "Lehramt")
      ) %>% str_remove("\\s*\\(Foto\\)"),
      # alte Studiengangsbezeichnungen (Diplom, Magister, Staatsexamen) -> Master
      Abschluss = case_when(
        str_detect(degree, "Promotion") ~ "Promotion",
        str_detect(degree, "Master|Magister|Diplom|Staatsexamen|Staatsprüfung|LA ") ~ "Master",
        TRUE ~ "Bachelor"
      ),
      Jahr = year
    ) %>%
    select(-degree)

  if (nrow(df) == 0) NULL else df
}

aktuelles_jahr <- as.integer(format(Sys.Date(), "%Y"))

champs <- map(ERSTES_JAHR:aktuelles_jahr, scrape_year) %>%
  list_rbind() %>%
  # Ein Eintrag wird beim Titel-Cleaning falsch geschnitten
  mutate(Name = if_else(Name == "Sc.", "Kathrin Benkel", Name))

if (is.null(champs) || nrow(champs) == 0) {
  stop("Keine Daten von uni-due.de geladen - Internetverbindung oder Seitenstruktur prüfen.")
}

first_year  <- min(champs$Jahr)
latest_year <- max(champs$Jahr)


# -------------------- Geschlechtsklassifikation --------------------
# Strategie (der Großteil braucht kein API-Kontingent):
#   1. Manuelle Korrekturen
#   2. Offline-Lexikon (deutsche Häufigkeit hat Vorrang). Geprüft werden nacheinander:
#      1. Vorname, dessen Bindestrich-Teile, weitere Vornamen, jeweils auch ohne Akzente
#   3. genderize.io nur für den kleinen Rest, mit lokalem Cache

lexikon <- read_csv(LEXIKON_DATEI, col_types = "cc")

# Kandidaten in Prüfreihenfolge, z. B. "Anna-Lena Marie Müller" -> anna-lena, anna, lena, marie
vornamen_kandidaten <- function(name) {
  token    <- str_split_1(name, " ")
  vornamen <- if (length(token) > 1) head(token, -1) else token
  k <- str_to_lower(c(vornamen[1], str_split_1(vornamen[1], "-"), vornamen[-1]))
  unique(c(rbind(k, stri_trans_general(k, "Latin-ASCII"))))
}

genderize <- function(vornamen, cache_datei = API_CACHE_DATEI,
                      api_key = Sys.getenv("GENDERIZE_API_KEY")) {
  cache <- if (file.exists(cache_datei)) {
    read_csv(cache_datei, col_types = "cc")
  } else {
    tibble(vorname = character(), gender = character())
  }

  offen <- setdiff(unique(vornamen), cache$vorname)
  for (batch in split(offen, ceiling(seq_along(offen) / 10))) {
    query <- c(setNames(as.list(batch), rep("name[]", length(batch))),
               if (nzchar(api_key)) list(apikey = api_key))
    resp  <- tryCatch(GET("https://api.genderize.io", query = query, timeout(15)),
                      error = function(e) NULL)
    if (is.null(resp) || status_code(resp) != 200) {
      message("genderize.io nicht verfügbar (",
              if (is.null(resp)) "keine Verbindung" else paste("HTTP", status_code(resp)),
              "), Restnamen bleiben offen.")
      break
    }
    antwort <- fromJSON(content(resp, as = "text", encoding = "UTF-8"))
    cache <- bind_rows(cache, tibble(vorname = batch, gender = as.character(antwort$gender)))
  }

  if (length(offen) > 0) {
    dir.create(dirname(cache_datei), showWarnings = FALSE)
    try(write_csv(distinct(cache, vorname, .keep_all = TRUE), cache_datei), silent = TRUE)
  }
  filter(cache, vorname %in% vornamen)
}

klassifiziere_geschlecht <- function(namen) {
  personen <- tibble(Name = unique(namen), vorname = word(Name, 1))

  lexikon_treffer <- personen %>%
    mutate(kandidat = map(Name, vornamen_kandidaten)) %>%
    unnest_longer(kandidat, indices_to = "rang") %>%
    inner_join(lexikon, by = c("kandidat" = "name")) %>%
    slice_min(rang, n = 1, by = Name) %>%
    select(Name, gender_lexikon = gender)

  rest <- personen %>%
    anti_join(lexikon_treffer, by = "Name") %>%
    anti_join(MANUELLE_KORREKTUREN, by = "vorname")
  api_treffer <- if (nrow(rest) > 0) {
    genderize(rest$vorname)
  } else {
    tibble(vorname = character(), gender = character())
  }

  ergebnis <- personen %>%
    left_join(rename(MANUELLE_KORREKTUREN, gender_manuell = gender), by = "vorname") %>%
    left_join(lexikon_treffer, by = "Name") %>%
    left_join(rename(api_treffer, gender_api = gender), by = "vorname") %>%
    mutate(Geschlecht = case_match(coalesce(gender_manuell, gender_lexikon, gender_api),
                                   "female" ~ "Weiblich",
                                   "male"   ~ "Männlich",
                                   .default = "Unbekannt"))

  unbekannt <- filter(ergebnis, Geschlecht == "Unbekannt")
  message(sprintf(
    "Geschlecht: %d Personen | %d manuell, %d Lexikon, %d API | %d unbekannt",
    nrow(ergebnis),
    sum(!is.na(ergebnis$gender_manuell)),
    sum(is.na(ergebnis$gender_manuell) & !is.na(ergebnis$gender_lexikon)),
    sum(is.na(ergebnis$gender_manuell) & is.na(ergebnis$gender_lexikon) & !is.na(ergebnis$gender_api)),
    nrow(unbekannt)
  ))
  if (nrow(unbekannt) > 0) {
    message("Nicht klassifiziert (bitte in MANUELLE_KORREKTUREN ergänzen): ",
            paste(unique(unbekannt$vorname), collapse = ", "))
  }

  select(ergebnis, Name, Geschlecht)
}

champs_final <- champs %>%
  left_join(klassifiziere_geschlecht(champs$Name), by = "Name") %>%
  select(Name, Fakultät, Abschluss, Jahr, Geschlecht)


# -------------------- Analyse-Modi --------------------
# Promotionspreise werden pro Fakultät und Jahr genau einmal vergeben. Ihr Anteil
# ist also fix und im Abschluss-Vergleich nicht aussagekräftig -> dort nur
# Bachelor vs. Master. In den Geschlechter-Analysen bleiben Promotionen enthalten.
MODI <- list(
  Abschluss = list(
    label = "Bachelor vs. Master", fill = "Abschluss", zeilen = "Fakultät",
    daten = function(df) filter(df, Abschluss != "Promotion"),
    hinweis = "Promotionspreise sind ausgeblendet: Sie werden pro Fakultät und Jahr genau einmal vergeben."
  ),
  Geschlecht = list(
    label = "nach Geschlecht", fill = "Geschlecht", zeilen = "Fakultät",
    daten = identity, hinweis = NULL
  ),
  gender_by_degree = list(
    label = "Geschlecht nach Abschluss", fill = "Geschlecht", zeilen = "Abschluss",
    daten = identity, hinweis = NULL
  )
)


# -------------------- UI --------------------
ui <- fluidPage(
  title = "Beste Absolventen UDE",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$style(HTML("
    body { background-color: #f4f7f6; font-family: 'Roboto', sans-serif; }

    .header-container { display: flex; justify-content: space-between; align-items: center; padding: 15px; }
    .header-right     { display: flex; align-items: center; gap: 20px; }
    .main-title { font-size: 1.8rem; font-weight: bold; color: #2c3e50; margin-bottom: 5px; }
    .sub-title  { font-size: 1.3rem; color: #2c3e50; }

    /* Goldener Pokal oben rechts */
    .trophy {
      font-size: 64px; line-height: 1;
      background: linear-gradient(135deg, #FFF6A8 0%, #FFD700 30%, #D4AF37 55%, #B8860B 80%, #FFE066 100%);
      -webkit-background-clip: text; background-clip: text; -webkit-text-fill-color: transparent;
      filter: drop-shadow(0 3px 4px rgba(184, 134, 11, 0.45));
      transition: transform 0.3s ease;
    }
    .trophy:hover { transform: rotate(-8deg) scale(1.08); }

    .sidebar, .main-card {
      background: white; padding: 20px; margin-top: 12px;
      box-shadow: 0 4px 12px rgba(0,0,0,0.05); border-radius: 10px; border: 1px solid black;
    }
    .main-card { margin-bottom: 20px; }
    .sidebar h5 { color: #2c3e50; font-size: 1.3rem; font-weight: 500; margin: 5px 0 15px; }
    .sidebar h6 { font-size: 1.1rem; color: #34495e; margin-top: 10px; }
    .sidebar .control-label { font-size: 1rem; color: #444; font-weight: normal; }

    .section-title { font-size: 1.4rem; font-weight: 500; margin-bottom: 15px; color: #2c3e50; }
    .hinweis { color: #6c757d; font-size: 0.9rem; margin-top: -8px; margin-bottom: 12px; }

    .author-box { position: fixed; bottom: 20px; left: 20px; background: rgba(255,255,255,0.9);
                  padding: 15px; border-radius: 10px; border: 1px solid black; z-index: 1000; }
  "))),

  div(class = "header-container",
      div(
        div(class = "main-title", "Die besten Absolventen der Universität Duisburg-Essen"),
        div(class = "sub-title",
            paste0("Eine Analyse der Gewinner des Dies Academicus von ", first_year, "-", latest_year))
      ),
      div(class = "header-right",
          tags$img(src = "https://upload.wikimedia.org/wikipedia/commons/8/86/Uni-duisburg-essen-logo-2022.jpg",
                   height = "70px"),
          icon("trophy", class = "trophy", title = "Dies Academicus"))
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3, class = "sidebar",
      h5("Analyse-Parameter"),
      hr(),
      selectInput("modus", "Analyse-Fokus:",
                  choices = c("Bachelor vs. Master"       = "Abschluss",
                              "Nach Geschlecht"           = "Geschlecht",
                              "Geschlecht nach Abschluss" = "gender_by_degree")),
      selectInput("zeitraum", "Zeitraum:",
                  choices = c("Gesamter Zeitraum" = "all", "Einzeljahr" = "single")),
      conditionalPanel(
        "input.zeitraum == 'single'",
        selectInput("jahr_input", "Jahr wählen:",
                    choices = sort(unique(champs_final$Jahr), decreasing = TRUE),
                    selected = latest_year)
      ),
      conditionalPanel(
        "input.zeitraum == 'all'",
        hr(),
        h6("Vergleich der Fakultäten"),
        selectizeInput("fakultaeten", "Fakultäten wählen:",
                       choices = sort(unique(champs_final$Fakultät)), multiple = TRUE,
                       options = list(placeholder = "Wählen..."))
      )
    ),

    mainPanel(
      width = 9,
      div(class = "main-card", plotlyOutput("main_plot", height = "480px")),
      div(class = "main-card",
          div(class = "section-title", "Kennzahlen im Überblick"),
          uiOutput("hinweis"),
          uiOutput("summary_table_html"))
    )
  ),

  div(class = "author-box",
      HTML("<strong>Autor: Noah Schulz</strong><br>"),
      tags$a(href = "https://www.linkedin.com/in/noah-schulz-971031301/", target = "_blank",
             icon("linkedin", style = "color:#0077b5; font-size:20px; margin-right:10px;")),
      tags$a(href = "https://github.com/SchulzNoah", target = "_blank",
             icon("github", style = "color:black; font-size:20px;")))
)


# -------------------- Server --------------------
server <- function(input, output, session) {

  modus <- reactive(MODI[[input$modus]])

  filtered_data <- reactive({
    df <- modus()$daten(champs_final)
    if (input$zeitraum == "single") {
      filter(df, Jahr == input$jahr_input)
    } else if (length(input$fakultaeten) > 0) {
      filter(df, Fakultät %in% input$fakultaeten)
    } else {
      df
    }
  })

  # x-Achse: Abschlüsse (Modus 3), sonst Fakultäten (Einzeljahr/Auswahl) oder Jahre
  x_var <- reactive({
    if (input$modus == "gender_by_degree") "Abschluss"
    else if (input$zeitraum == "single" || length(input$fakultaeten) > 0) "Fakultät"
    else "Jahr"
  })

  output$hinweis <- renderUI({
    if (!is.null(modus()$hinweis)) div(class = "hinweis", icon("circle-info"), modus()$hinweis)
  })

  output$main_plot <- renderPlotly({
    data <- filtered_data()
    req(nrow(data) > 0)
    fill <- modus()$fill
    xv   <- x_var()

    plot_data <- data %>%
      transmute(x = as.character(.data[[xv]]), gruppe = .data[[fill]]) %>%
      count(x, gruppe) %>%
      mutate(gruppe = factor(gruppe, levels = intersect(names(FARBEN), unique(gruppe))))

    zeit <- if (input$zeitraum == "single") {
      paste("im Jahr", input$jahr_input)
    } else {
      paste0("(", first_year, "-", latest_year, ")")
    }

    plot_ly(plot_data, x = ~x, y = ~n, color = ~gruppe, colors = FARBEN, type = "bar",
            hovertemplate = "%{fullData.name}<br>Häufigkeit: %{y}<extra></extra>") %>%
      layout(
        barmode = "stack",
        title = list(text = paste("Verteilung der Gewinner:", modus()$label, zeit),
                     font = list(family = "Roboto, sans-serif", size = 22, color = "#2c3e50"),
                     x = 0, xanchor = "left", y = 0.98),
        xaxis = list(title = xv, type = "category"),
        yaxis = list(title = "Häufigkeit"),
        legend = list(title = list(text = fill)),
        margin = list(t = 70, l = 0),
        hoverlabel = list(bgcolor = "white")
      )
  })

  # Tabelle: Anteile je Zeile (z. B. Bachelor/Master-Anteil je Fakultät) + Gesamtzeile
  output$summary_table_html <- renderUI({
    data <- filtered_data()
    req(nrow(data) > 0)
    zeilen  <- modus()$zeilen
    spalten <- modus()$fill

    tab <- data %>%
      count(.data[[zeilen]], .data[[spalten]]) %>%
      pivot_wider(names_from = all_of(spalten), values_from = n, values_fill = 0)
    kategorien <- intersect(names(FARBEN), names(tab))
    tab <- tab %>%
      select(all_of(c(zeilen, kategorien))) %>%
      arrange(.data[[zeilen]])
    tab <- bind_rows(tab, summarise(tab, across(all_of(kategorien), sum), !!zeilen := "Gesamt"))

    zelle <- function(n, total) {
      pct <- if (total > 0) round(100 * n / total) else 0
      tags$td(tags$strong(n), tags$br(), tags$small(style = "color:#888;", paste0(pct, "%")))
    }

    zeile_html <- function(i) {
      werte <- unlist(tab[i, kategorien])
      tags$tr(
        style = if (i == nrow(tab)) "border-top: 3px solid #333; font-weight: bold; background-color: #f8f9fa;",
        tags$td(tab[[zeilen]][i]),
        map(werte, zelle, total = sum(werte)),
        tags$td(style = "color:#555;", sum(werte))
      )
    }

    tags$table(class = "table table-hover", style = "background-color: white;",
               tags$thead(tags$tr(map(c(zeilen, kategorien, "Summe"), tags$th))),
               tags$tbody(map(seq_len(nrow(tab)), zeile_html)))
  })
}


# -------------------- Start --------------------
shinyApp(ui, server)
