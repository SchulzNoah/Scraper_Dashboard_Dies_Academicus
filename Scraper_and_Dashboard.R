# -------------------- Laden relevanter Packages --------------------

if (!require("genderdata")) {
  if (!require("remotes")) install.packages("remotes")
  remotes::install_github("lmullen/genderdata", upgrade = "never")
}

library(rvest)     # Scraping
library(shiny)     # Dashboard
library(plotly)    # Interaktiver Plot
library(gender)    # Klassifikation der Namen
library(bslib)     # Verzierungen Dashboard
library(tidyverse) # Pipes, Data Cleaning


# -------------------- Scraper --------------------

scrape_year <- function(year) {

  # Basis URL
  url <- paste0("https://www.uni-due.de/de/absolventenehrung/fak", year, ".php")
  # Laden der Webseite
  page <- tryCatch(read_html(url), error = function(e) return(NULL))
  if (is.null(page)) return(NULL)

  # Extraktion der Daten (Seite ohne erwarteten Inhalt -> Jahr überspringen)
  node <- html_node(page, "#content__standard__main")
  if (inherits(node, "xml_missing")) return(NULL)

  raw <- html_text2(node)
  if (is.na(raw) || !nzchar(raw)) return(NULL)

  lines <- str_split(raw, "\n")[[1]] %>% str_trim() %>% discard(~ .x == "")
  if (length(lines) == 0) return(NULL)

  # Extraktion der Fakultät
  is_faculty <- function(x) !str_detect(x, ":") && !str_detect(x, "¹|²|³|⁴")

  faculty_vec <- character(length(lines))
  current_faculty <- NA
  for (i in seq_along(lines)) {
    if (is_faculty(lines[i])) current_faculty <- lines[i]
    faculty_vec[i] <- current_faculty
  }

  # Aufbau Dataframe
  df <- tibble(faculty = faculty_vec, line = lines) %>%
    filter(str_detect(line, ":")) %>%
    mutate(
      degree = str_extract(line, "^[^:]+"),

      # Cleanen der Namen (Titel raus)
      name_raw = str_trim(str_remove(line, "^[^:]+:")),
      name_clean = str_remove_all(name_raw, "\\s*\\(.*?\\)"),
      name_clean = str_remove(name_clean, "^(Dipl\\.-[A-Za-zäöüÄÖÜ]+\\.?|B\\.A\\.|B\\.Sc\\.|M\\.A\\.|M\\.Sc\\.|M\\.Ed\\.|M\\.Eng\\.|M\\.Phil\\.|Staatsexamen)\\s*"),
      Name = ifelse(str_detect(name_clean, "\\."), str_remove(name_clean, "^.*\\.\\s+"), name_clean),
      # Betriebswirtschaft (neue Bezeichnung) und BWL zu einer Fakultät
      Fakultät = case_when(
        str_detect(faculty, "Betriebswirtschaft") ~ "Betriebswirtschaftslehre",
        TRUE ~ str_replace(faculty, "MSM / |Lehramt,\\s*Master of Education", "Lehramt")
      ),
      Fakultät = str_remove(Fakultät, "\\s*\\(Foto\\)"),
      # alte Studiengangsbezeichnungen in Master umändern
      Abschluss = case_when(
        str_detect(degree, "Promotion") ~ "Promotion",
        str_detect(degree, "Master|Magister|Diplom|Staatsexamen|Staatsprüfung|LA ") ~ "Master",
        TRUE ~ "Bachelor"
      ),
      Jahr = year
    ) %>%
    select(Name, Fakultät, Abschluss, Jahr)

  # Jahre ohne verwertbare Einträge überspringen
  if (nrow(df) == 0) return(NULL)

  return(df)
}

# Aufstellen des Meta-Datensatzes (Iteration über alle Jahre bis zum aktuellen Jahr)
current_year <- as.integer(format(Sys.Date(), "%Y"))

champs <- map_dfr(2013:current_year, scrape_year) %>%
  mutate(Name = ifelse(Name == "Sc.", "Kathrin Benkel", Name))

# Erstes und neuestes Jahr mit tatsächlich vorhandenen Daten
first_year  <- min(champs$Jahr)
latest_year <- max(champs$Jahr)

# Extraktion des Geschlechts aus Namen
unique_names <- tibble(firstname = unique(str_extract(champs$Name, "^\\S+")))
gender_local <- gender(unique_names$firstname, method = "ssa") %>%
  select(name, gender_ssa = gender)

# Fehlende Geschlechtszuordnungen
missing_names <- unique_names %>%
  left_join(gender_local, by = c("firstname" = "name")) %>%
  filter(is.na(gender_ssa)) %>%
  pull(firstname)

# -------------------- Geschlechtsklassifikation über genderize.io --------------------
# Die kostenlose genderize.io-API erlaubt nur 100 Namen pro Tag (max. 10 Namen pro Anfrage).
# Bei Überschreitung antwortet sie mit HTTP 429 und die Namen blieben bisher stillschweigend
# "Unbekannt". Daher:
#   1. Ergebnisse werden lokal gecacht (gender_cache.csv) -> jeder Name wird nur einmal abgefragt
#   2. Rate-Limit-Header werden ausgewertet, bei erschöpftem Kontingent wird sauber abgebrochen
#   3. Optionaler API-Key über die Umgebungsvariable GENDERIZE_API_KEY (höheres Limit)
#   4. Namen werden korrekt URL-kodiert (Umlaute, Akzente, Bindestriche)
gender_cache_file <- "gender_cache.csv"

read_gender_cache <- function(path) {
  leer <- tibble(name = character(), gender_api = character())
  if (!file.exists(path)) return(leer)
  tryCatch(
    read_csv(path, col_types = cols(name = col_character(), gender_api = col_character())),
    error = function(e) leer
  )
}

get_gender_api <- function(names_vec,
                           cache_file = gender_cache_file,
                           api_key = Sys.getenv("GENDERIZE_API_KEY"),
                           batch_size = 10) {
  names_vec <- unique(na.omit(names_vec))
  cache <- read_gender_cache(cache_file)

  # Nur Namen abfragen, die noch nicht im Cache sind
  to_query <- setdiff(names_vec, cache$name)

  if (length(to_query) > 0) {
    batches <- split(to_query, ceiling(seq_along(to_query) / batch_size))
    new_results <- list()

    for (batch in batches) {
      query <- setNames(as.list(batch), rep("name[]", length(batch)))
      if (nzchar(api_key)) query$apikey <- api_key

      resp <- tryCatch(
        httr::GET("https://api.genderize.io", query = query, httr::timeout(15)),
        error = function(e) { message("genderize.io nicht erreichbar: ", conditionMessage(e)); NULL }
      )
      if (is.null(resp)) break

      status <- httr::status_code(resp)
      if (status == 429) {
        reset <- suppressWarnings(as.integer(httr::headers(resp)[["x-rate-limit-reset"]]))
        message("genderize.io: Tageslimit erreicht",
                if (!is.na(reset)) paste0(" (Reset in ca. ", round(reset / 3600, 1), " h)") else "",
                ". ", length(to_query) - sum(map_int(new_results, nrow)),
                " Namen bleiben vorerst unklassifiziert und werden beim nächsten Lauf abgefragt.")
        break
      }
      if (status != 200) {
        message("genderize.io: HTTP ", status, " - Batch übersprungen.")
        next
      }

      parsed <- tryCatch(
        jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8")),
        error = function(e) NULL
      )
      if (is.data.frame(parsed) && nrow(parsed) > 0) {
        new_results[[length(new_results) + 1]] <- tibble(
          name       = as.character(parsed$name),
          gender_api = as.character(parsed$gender)
        )
      }

      # Verbleibendes Kontingent prüfen, bevor die nächste Anfrage geschickt wird
      remaining <- suppressWarnings(as.integer(httr::headers(resp)[["x-rate-limit-remaining"]]))
      if (!is.na(remaining) && remaining <= 0) {
        message("genderize.io: Kontingent aufgebraucht - weitere Namen beim nächsten Lauf.")
        break
      }
      Sys.sleep(0.2)
    }

    # Neue Ergebnisse (auch "null"-Antworten = Name unbekannt) im Cache sichern
    if (length(new_results) > 0) {
      cache <- bind_rows(cache, bind_rows(new_results)) %>% distinct(name, .keep_all = TRUE)
      tryCatch(write_csv(cache, cache_file),
               error = function(e) message("Gender-Cache konnte nicht geschrieben werden: ", conditionMessage(e)))
    }
  }

  cache %>% filter(name %in% names_vec)
}

# API-Abfrage (nur für Namen ohne SSA-Treffer)
gender_api_results <- get_gender_api(missing_names)

# Manuelle Kodierung von zwei Namen, die nicht zugeordnet werden konnten
manual_corrections <- tibble(
  name = c("Kaja-Nina", "Sven-Arvid"),
  gender_manual = c("female", "male"))

# Zusammenführen in finalen Datensatz
champs_final <- champs %>%
  mutate(firstname = str_extract(Name, "^\\S+")) %>%
  left_join(gender_local, by = c("firstname" = "name")) %>%
  left_join(gender_api_results, by = c("firstname" = "name")) %>%
  left_join(manual_corrections, by = c("firstname" = "name")) %>%
  # Priorität: manuelle Korrektur > SSA-Daten > genderize.io
  mutate(
    gender_final = coalesce(gender_manual, gender_ssa, gender_api),
    Geschlecht = case_when(
      gender_final == "female" ~ "Weiblich",
      gender_final == "male"   ~ "Männlich",
      TRUE ~ "Unbekannt")) %>%
  select(Name, Fakultät, Abschluss, Jahr, Geschlecht)


# -------------------- UI --------------------

ui <- fluidPage(
  # Titel Webseite
  title = "Beste Absolventen UDE",
  # Customizing der Page
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(
    tags$style(HTML("
      body { background-color: #f4f7f6; font-family: 'Roboto', sans-serif; }

      /* Flexbox-Container für Titel und Logo */
      .header-container {
        display: flex;
        justify-content: space-between;
        align-items: center;
        padding: 15px;
      }

      .main-title { font-size: 1.8rem; font-weight: bold; color: #2c3e50; margin-bottom: 5px; }
      .sub-title { font-size: 1.3rem; color: #2c3e50; }


      .sidebar {
        background-color: white;
        padding: 20px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.05);
        margin-top: 12px;
        border-radius: 10px;
        border: 1px solid black;
      }

      .sidebar h5 {
        color: #2c3e50;
        font-size: 1.3rem;
        font-weight: 500;
        margin-top: 5px;
        margin-bottom: 15px;
      }

      .sidebar h6 {
        font-size: 1.1rem;
        color: #34495e;
        margin-top: 10px;
      }

      .sidebar .control-label {
        font-size: 1rem;
        color: #444;
        font-weight: normal;
      }

      .main-card {
        background: white;
        padding: 20px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.05);
        margin-bottom: 20px;
        margin-top: 12px;
        border-radius: 10px;
        border: 1px solid black;
      }

      /* Goldener Pokal oben rechts */
      .header-right { display: flex; align-items: center; gap: 20px; }
      .trophy {
        font-size: 64px;
        line-height: 1;
        background: linear-gradient(135deg, #FFF6A8 0%, #FFD700 30%, #D4AF37 55%, #B8860B 80%, #FFE066 100%);
        -webkit-background-clip: text;
        background-clip: text;
        -webkit-text-fill-color: transparent;
        filter: drop-shadow(0 3px 4px rgba(184, 134, 11, 0.45));
        transition: transform 0.3s ease;
      }
      .trophy:hover { transform: rotate(-8deg) scale(1.08); }

      .section-title { font-size: 1.4rem; font-weight: 500; margin-bottom: 15px; color: #2c3e50; }

      .author-box { position: fixed; bottom: 20px; left: 20px; background: rgba(255,255,255,0.9); padding: 15px; border-radius: 10px; border: 1px solid black; z-index: 1000; }
    "))
  ),

  # Titelbereich mit Logo
  div(class = "header-container",
      div(
        div(class = "main-title", "Die besten Absolventen der Universität Duisburg-Essen"),
        div(class = "sub-title",
            paste0("Eine Analyse der Gewinner des Dies Academicus von ", first_year, "-", latest_year))
      ),
      div(class = "header-right",
          div(class = "uni-logo-box",
              tags$img(src = "https://upload.wikimedia.org/wikipedia/commons/8/86/Uni-duisburg-essen-logo-2022.jpg",
                       height = "70px")
          ),
          icon("trophy", class = "trophy", title = "Dies Academicus")
      )
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3, class = "sidebar",
      h5("Analyse-Parameter"),
      hr(),
      selectInput("modus", "Analyse-Fokus:",
                  choices = c("Nach Abschluss" = "Abschluss",
                              "Nach Geschlecht" = "Geschlecht",
                              "Geschlecht nach Abschluss" = "gender_by_degree")),

      selectInput("zeitraum", "Zeitraum:", choices = c("Gesamter Zeitraum" = "all", "Einzeljahr" = "single")),

      conditionalPanel(
        condition = "input.zeitraum == 'single'",
        selectInput("jahr_input", "Jahr wählen:",
                    choices  = sort(unique(champs_final$Jahr), decreasing = TRUE),
                    selected = latest_year)
      ),

      conditionalPanel(
        condition = "input.zeitraum == 'all'",
        hr(),
        h6("Vergleich der Fakultäten"),
        selectizeInput("fakultaeten", "Fakultäten wählen:", choices = NULL, multiple = TRUE, options = list(placeholder = 'Wählen...'))
      )
    ),

    mainPanel(
      width = 9,
      div(class = "main-card", plotlyOutput("main_plot", height = "480px")),
      div(class = "main-card",
          div(class = "section-title", "Kennzahlen im Überblick"),
          uiOutput("summary_table_html"))
    )
  ),

  div(class = "author-box",
      HTML("<strong>Autor: Noah Schulz</strong><br>"),
      tags$a(href = "https://www.linkedin.com/in/noah-schulz-971031301/", target = "_blank", icon("linkedin", style = "color:#0077b5; font-size:20px; margin-right:10px;")),
      tags$a(href = "https://github.com/SchulzNoah", target = "_blank", icon("github", style = "color:black; font-size:20px;"))
  )
)

# -------------------- Server --------------------

server <- function(input, output, session) {
  # Auswahl der Fakultäten
  updateSelectizeInput(session, "fakultaeten", choices = sort(unique(champs_final$Fakultät)), server = TRUE)

  filtered_data <- reactive({
    df <- champs_final
    if (input$zeitraum == "all") {
      if (length(input$fakultaeten) > 0) df <- df %>% filter(Fakultät %in% input$fakultaeten)
    } else {
      df <- df %>% filter(Jahr == input$jahr_input)
    }
    df
  })

  # Erstellung interaktiver Barplot
  output$main_plot <- renderPlotly({
    data <- filtered_data()
    req(nrow(data) > 0)

    # Umbenennung der 3 Panel-Modi
    label_modus <- case_when(
      input$modus == "Abschluss" ~ "nach Abschluss",
      input$modus == "Geschlecht" ~ "nach Geschlecht",
      input$modus == "gender_by_degree" ~ "Geschlecht nach Abschluss"
    )
    label_zeit <- if (input$zeitraum == "single") {
      paste("im Jahr", input$jahr_input)
    } else {
      paste0("(", first_year, "-", latest_year, ")")
    }
    full_title <- paste("Verteilung der Gewinner", label_modus, label_zeit)

    x_var_name <- if (input$modus == "gender_by_degree") "Abschluss" else {
      if (input$zeitraum == "all" && length(input$fakultaeten) > 0) "Fakultät" else "Jahr"
    }
    fill_var <- if (input$modus == "gender_by_degree") "Geschlecht" else input$modus

    # Erstellung des Plots
    p <- ggplot(data, aes(x = factor(.data[[x_var_name]]), fill = .data[[fill_var]])) +
      geom_bar(position = "stack") +
      scale_fill_manual(values = c("Bachelor" = "#004B93", "Master" = "#009EE3", "Promotion" = "#FFCC00",
                                   "Weiblich" = "#E69F00", "Männlich" = "#56B4E9",
                                   "Unbekannt" = "#B0B0B0")) +
      theme_minimal() +
      labs(y = "Häufigkeit", x = if (x_var_name == "Jahr") "Jahr" else if (x_var_name == "Abschluss") "Abschluss" else "Fakultät", fill = fill_var) +
      theme(plot.title = element_blank())

    # Plot wird mit plotly interaktiv gemacht
    gp <- ggplotly(p, tooltip = c("fill", "count")) %>%
      layout(
        title = list(
          text = full_title,
          # Einheitlicher Titel
          font = list(family = "Roboto, sans-serif", size = 22, color = "#2c3e50", weight = 500),
          x = 0,
          xanchor = "left",
          y = 0.98
        ),
        margin = list(t = 70, l = 0),
        hoverlabel = list(bgcolor = "white")
      )

    # Umbenennung des Hover-Texts
    for (i in seq_along(gp$x$data)) {
      if (!is.null(gp$x$data[[i]]$text)) {
        gp$x$data[[i]]$text <- gsub("count:", "Häufigkeit:", gp$x$data[[i]]$text)
        gp$x$data[[i]]$text <- gsub("factor\\(.*?\\):.*?<br />", "", gp$x$data[[i]]$text)
        gp$x$data[[i]]$text <- gsub("Jahr:.*?<br />", "", gp$x$data[[i]]$text)
        gp$x$data[[i]]$text <- gsub("Fakultät:.*?<br />", "", gp$x$data[[i]]$text)
        gp$x$data[[i]]$text <- gsub("Abschluss:.*?<br />", "", gp$x$data[[i]]$text)
      }
    }

    if (input$zeitraum == "single" && input$modus != "gender_by_degree") {
      gp <- gp %>% layout(xaxis = list(showticklabels = FALSE, title = ""))
    }

    gp
  })


  # Erstellung der interaktiven Tabelle
  output$summary_table_html <- renderUI({
    data <- filtered_data()
    req(nrow(data) > 0)

    group_var <- if (input$modus == "gender_by_degree") "Abschluss" else "Fakultät"
    col_var <- if (input$modus == "gender_by_degree") "Geschlecht" else input$modus

    # Haupttabelle (ohne Gesamt) erstellen
    tab_raw <- data %>% group_by(!!sym(group_var), !!sym(col_var)) %>%
      summarise(n = n(), .groups = "drop") %>%
      pivot_wider(names_from = !!sym(col_var), values_from = n, values_fill = 0)

    # Spaltennamen extrahieren
    col_names <- colnames(tab_raw)[-1]

    # Summen berechnen (basierend auf Spaltennamen der Tabelle)
    summary_values <- map_dbl(col_names, function(cn) {
      sum(tab_raw[[cn]], na.rm = TRUE)
    })
    total_n <- sum(summary_values)

    format_cell_html <- function(n, total) {
      pct <- if (total > 0) round((n / total) * 100) else 0
      HTML(paste0("<strong>", n, "</strong><br><small style='color: #888;'>", pct, "%</small>"))
    }

    # Formatierung
    tags$table(class = "table table-hover", style = "background-color: white;",
               tags$thead(tags$tr(lapply(colnames(tab_raw), tags$th))),
               tags$tbody(
                 # Daten-Zeilen
                 lapply(1:nrow(tab_raw), function(i) {
                   row_total <- sum(as.numeric(tab_raw[i, -1]))
                   tags$tr(
                     tags$td(as.character(tab_raw[i, 1])),
                     lapply(as.numeric(tab_raw[i, -1]), function(val) tags$td(format_cell_html(val, row_total)))
                   )
                 }),
                 # Gesamt-Zeile
                 tags$tr(style = "border-top: 3px solid #333; font-weight: bold; background-color: #f8f9fa;",
                         tags$td("Gesamt"),
                         lapply(summary_values, function(val) tags$td(format_cell_html(val, total_n)))
                 )
               )
    )
  })
}

# -------------------- Starten der App --------------------
shinyApp(ui, server)



