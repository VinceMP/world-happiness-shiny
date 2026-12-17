#  Dashboard Shiny : Quels aspects améliorer pour augmenter
#  le bonheur d'une population ? (World Happiness Report)
# Une parti du code a été fait par IA je précise lesquels
# certains bout de code ont aussi était trouvé sur Github cela s'appuient sur
# des exemples trouvés sur GitHub et la documentation de Shiny/Plotly. Elles ont été adaptées au jeu de données du World Happiness Report.

library(shiny)
library(dplyr)
library(readr)
library(plotly)

# Données 
# Fichier nettoyé regroupant 2015 à 2019 : bonheur_2015_2019.csv


chemin_csv <- "bonheur_2015_2019.csv"

if (is.null(chemin_csv)) {
  trouves <- list.files(c(".", "data"), pattern = "^bonheur.*\\.csv$",
                        full.names = TRUE, ignore.case = TRUE)
  if (length(trouves) == 0) {
    stop("Fichier bonheur_2015_2019.csv introuvable dans : ", getwd(),
         "\nMets-le dans ce dossier, ou renseigne `chemin_csv` en haut d'app.R.")
  }
  chemin_csv <- trouves[1]
}

df_all <- read_csv(chemin_csv, show_col_types = FALSE) %>%
  distinct(year, country, .keep_all = TRUE)
annees <- sort(unique(df_all$year))
annee_defaut <- max(annees)

message("Fichier lu : ", chemin_csv, " | années : ", paste(annees, collapse = ", "))

regions_fr <- c(
  "Australia and New Zealand"       = "Australie et Nouvelle-Zélande",
  "Central and Eastern Europe"      = "Europe centrale et orientale",
  "Eastern Asia"                    = "Asie de l'Est",
  "Latin America and Caribbean"     = "Amérique latine et Caraïbes",
  "Middle East and Northern Africa" = "Moyen-Orient et Afrique du Nord",
  "North America"                   = "Amérique du Nord",
  "Southeastern Asia"               = "Asie du Sud-Est",
  "Southern Asia"                   = "Asie du Sud",
  "Sub-Saharan Africa"              = "Afrique subsaharienne",
  "Western Europe"                  = "Europe de l'Ouest"
)

# Palette (thème sombre) 
col <- list(
  bg = "#0B1220", card = "#151E32", text = "#E5E7EB", muted = "#94A3B8",
  teal = "#2DD4BF", amber = "#FBBF24", coral = "#FB7185",
  violet = "#A78BFA", blue = "#60A5FA", pink = "#F472B6", slate = "#64748B",
  grid = "#243049"
)
# IA début 
components <- tibble::tribble(
  ~var,         ~label,       ~color,
  "gdp",        "PIB",        col$teal,
  "health",     "Santé",      col$violet,
  "family",     "Famille",    col$amber,
  "freedom",    "Liberté",    col$blue,
  "trust",      "Confiance",  col$coral,
  "generosity", "Générosité", col$pink,
  "residual",   "Résiduel",   col$slate
)
# IA Fin
fr <- function(x, d = 2) format(round(x, d), nsmall = d, decimal.mark = ",")

pl_theme <- function(p, ...) {
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = col$text, family = "Inter, sans-serif"), ...
    ) %>%
    config(displayModeBar = FALSE, responsive = TRUE)
}
#Tous le cot design a été fait pas IA
# CSS
css <- "
  html, body { height:100%; margin:0; background:@BG@; color:@TEXT@;
               font-family:'Inter', sans-serif; }
  .container-fluid { height:100%; padding:16px 24px; }
  .page { height:100%; min-height:800px; display:flex; flex-direction:column; gap:14px; }

  .entete { display:flex; justify-content:space-between; align-items:flex-start; flex:0 0 auto; }
  h1.titre { font-weight:800; font-size:clamp(20px, 2.1vw, 32px); margin:0 0 2px 0;
             background:linear-gradient(90deg,@TEAL@,@VIOLET@);
             -webkit-background-clip:text; -webkit-text-fill-color:transparent; }
  .sous-titre { color:@MUTED@; font-size:13px; }
  .filtres { display:flex; gap:12px; }
  .filtres .form-group { margin:0; }
  .annee-box { width:110px; }
  .pays-box  { width:260px; }
  .rang-box  { width:90px; }
  .filtres-wrap { position:relative; }
  .msg-erreur { position:absolute; top:100%; right:0; z-index:10; white-space:nowrap;
                background:@CARD@; color:@CORAL@; border:1px solid @CORAL@; border-radius:8px;
                padding:4px 10px; font-size:12px; margin-top:2px; }
  input[type=number].form-control { background:@CARD@; color:@TEXT@; border:1px solid @GRID@; }

  .kpis { display:grid; grid-template-columns:repeat(4, 1fr); gap:14px; flex:0 0 auto; }
  .kpi-label { color:@MUTED@; font-size:13px; font-weight:600; text-align:center; }
  .kpi-val   { font-size:clamp(28px, 2.8vw, 42px); font-weight:800; text-align:center; line-height:1.15; }
  .kpi-sub   { color:@MUTED@; font-size:12px; text-align:center; }

  .main { flex:1; min-height:0; display:grid; grid-template-columns:1.45fr 1fr; gap:14px; }
  .col  { display:flex; flex-direction:column; gap:14px; min-height:0; min-width:0; }
  .row2 { display:grid; grid-template-columns:1fr 1.3fr; gap:14px; flex:2.4; min-height:0; }
  .sc-row { flex:1; min-height:0; display:grid; grid-template-columns:1fr 1fr; gap:8px; }

  .carte { background:@CARD@; border-radius:16px; padding:12px 16px; min-height:0; min-width:0;
           display:flex; flex-direction:column; box-shadow:0 4px 18px rgba(0,0,0,.35); }
  .carte h4 { font-size:14px; font-weight:600; color:@MUTED@; margin:0 0 4px 0; flex:0 0 auto; }
  .carte .note { font-size:11px; color:@MUTED@; margin:-2px 0 4px 0; flex:0 0 auto; }

  /* zone graphique : prend toute la place restante de la carte */
  .graph { flex:1; min-height:0; position:relative; }
  .graph .html-widget, .graph .plotly {
    position:absolute; top:0; left:0; width:100% !important; height:100% !important; }

  .selectize-input, .selectize-dropdown { background:@CARD@ !important; color:@TEXT@ !important;
           border:1px solid @GRID@ !important; }
  .control-label { color:@MUTED@; }
"
vals <- c(CORAL = col$coral, BG = col$bg, TEXT = col$text, TEAL = col$teal, VIOLET = col$violet,
          MUTED = col$muted, CARD = col$card, GRID = col$grid)
for (nom in names(vals)) {
  css <- gsub(paste0("@", nom, "@"), vals[[nom]], css, fixed = TRUE)
}

# Helpers UI 
kpi <- function(label, value_id, sub_id, color) {
  div(class = "carte",
      div(class = "kpi-label", label),
      div(class = "kpi-val", style = paste0("color:", color), textOutput(value_id, inline = TRUE)),
      div(class = "kpi-sub", textOutput(sub_id, inline = TRUE)))
}

carte_graph <- function(titre, ..., note = NULL, style = NULL) {
  div(class = "carte", style = style,
      h4(titre),
      if (!is.null(note)) div(class = "note", note),
      div(class = "graph", ...))
}

pays_init <- sort(df_all$country[df_all$year == annee_defaut])
pays_defaut <- if ("France" %in% pays_init) "France" else pays_init[1]
rang_init <- df_all$rank[df_all$year == annee_defaut & df_all$country == pays_defaut]

# UI 
ui <- fluidPage(
  tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;800&display=swap"),
    tags$style(HTML(css))
  ),
  div(class = "page",
      
      div(class = "entete",
          div(h1(class = "titre", "Quels aspects améliorer pour augmenter le bonheur d'une population ?"),
              div(class = "sous-titre", textOutput("sous_titre", inline = TRUE))),
          div(class = "filtres-wrap",
              div(class = "filtres",
                  div(class = "annee-box",
                      selectInput("annee", "Année", choices = annees, selected = annee_defaut)),
                  div(class = "rang-box",
                      numericInput("rang", "Rang", value = rang_init, step = 1, width = "100%")),
                  div(class = "pays-box",
                      selectInput("pays", "Pays", choices = pays_init, selected = pays_defaut))),
              uiOutput("msg_rang"))
      ),
      
      div(class = "kpis",
          kpi("Score de bonheur moyen (global)", "k1", "k1s", col$teal),
          kpi("Région la plus malheureuse",      "k2", "k2s", col$coral),
          kpi("Région la plus heureuse",         "k3", "k3s", col$amber),
          kpi("Pays sélectionné",                "k4", "k4s", col$violet)
      ),
      
      div(class = "main",
          div(class = "col",
              div(class = "carte", style = "flex:1;",
                  h4(textOutput("t_decomp", inline = TRUE)),
                  div(class = "graph", plotlyOutput("decomp", height = "100%"))),
              div(class = "row2",
                  carte_graph("Répartition des scores de bonheur",
                              plotlyOutput("hist", height = "100%"),
                              note = "Barre jaune = classe du pays sélectionné"),
                  carte_graph("Top 5 et Flop 5 des pays",
                              plotlyOutput("topflop", height = "100%")))
          ),
          div(class = "col",
              carte_graph("Carte du monde par score de bonheur",
                          plotlyOutput("carte", height = "100%"),
                          note = "Clique sur un pays pour le sélectionner",
                          style = "flex:1.1;"),
              div(class = "carte", style = "flex:1;",
                  h4("Les deux variables les plus corrélées au bonheur"),
                  div(class = "note",
                      "Chaque point = un pays · point blanc = pays sélectionné · pointillés = tendance"),
                  div(class = "sc-row",
                      div(class = "graph", plotlyOutput("sc_gdp", height = "100%")),
                      div(class = "graph", plotlyOutput("sc_fam", height = "100%"))))
          )
      )
  )
)

# Serveur 
server <- function(input, output, session) {
  
  # données de l'année choisie
  d <- reactive({
    req(input$annee)
    df_all %>% filter(year == as.integer(input$annee))
  })
  
  # la liste des pays dépend de l'année (quelques pays diffèrent entre 2015 et 2016)
  observeEvent(input$annee, {
    pays <- sort(d()$country)
    actuel <- isolate(input$pays)
    choix <- if (!is.null(actuel) && actuel %in% pays) actuel
    else if ("France" %in% pays) "France" else pays[1]
    updateSelectInput(session, "pays", choices = pays, selected = choix)
  })
  
  sel <- reactive({
    req(input$pays)
    s <- d() %>% filter(country == input$pays)
    req(nrow(s) == 1)
    s
  })
  
  # Filtre par rang fait par IA
  rang_valide <- function(r) {
    !is.null(r) && !is.na(r) && r == round(r) && r >= 1 && r <= nrow(d())
  }
  
  # message d'erreur si le rang saisi n'existe pas
  output$msg_rang <- renderUI({
    r <- input$rang
    if (is.null(r) || is.na(r)) return(NULL)
    if (!rang_valide(r)) {
      div(class = "msg-erreur",
          sprintf("Rang invalide : choisis un entier entre 1 et %d.", nrow(d())))
    }
  })
  
  # rang valide -> sélectionne directement le pays correspondant
  observeEvent(input$rang, {
    r <- input$rang
    if (!rang_valide(r)) return()
    p <- d()$country[d()$rank == r][1]
    if (!is.na(p) && !identical(p, input$pays)) {
      updateSelectInput(session, "pays", selected = p)
    }
  }, ignoreInit = TRUE)
  
  # pays choisi (menu, carte ou changement d'année) -> met à jour le rang affiché fait par IA
  observeEvent(sel(), {
    r <- sel()$rank
    if (is.null(input$rang) || is.na(input$rang) || input$rang != r) {
      updateNumericInput(session, "rang", value = r)
    }
  })
  
  reg <- reactive(d() %>% group_by(region) %>% summarise(moy = mean(score), .groups = "drop"))
  reg_min <- reactive(reg() %>% slice_min(moy, n = 1))
  reg_max <- reactive(reg() %>% slice_max(moy, n = 1))
  
  output$sous_titre <- renderText(
    sprintf("World Happiness Report %s · %d pays", input$annee, nrow(d())))
  
  # KPI
  output$k1  <- renderText(fr(mean(d()$score)))
  output$k1s <- renderText(paste("écart-type de", fr(sd(d()$score))))
  output$k2  <- renderText(fr(reg_min()$moy))
  output$k2s <- renderText(regions_fr[[reg_min()$region]])
  output$k3  <- renderText(fr(reg_max()$moy))
  output$k3s <- renderText(regions_fr[[reg_max()$region]])
  output$k4  <- renderText(fr(sel()$score, 3))
  output$k4s <- renderText(sprintf("%s · rang %d / %d", sel()$country, as.integer(sel()$rank), nrow(d())))
  
  # Décomposition du score
  output$t_decomp <- renderText(paste0("Décomposition du score de bonheur, ", sel()$country,
                                       " (", input$annee, ")"))
# IA Début   
  output$decomp <- renderPlotly({
    s <- sel()
    p <- plot_ly()
    for (i in seq_len(nrow(components))) {
      v <- dplyr::coalesce(s[[components$var[i]]], 0)
      pct <- v / s$score * 100
      p <- add_trace(
        p, x = pct, y = s$country, type = "bar", orientation = "h",
        name = components$label[i], marker = list(color = components$color[i]),
        text = ifelse(pct >= 4, paste0(fr(pct, 1), " %"), ""),
        textposition = "inside", insidetextanchor = "middle",
        textfont = list(color = "#0B1220", size = 13),
        hovertemplate = paste0(components$label[i], " : ", fr(v, 3),
                               " (", fr(pct, 1), " %)<extra></extra>")
      )
#IA Fin
    }
    p %>% pl_theme(
      barmode = "stack", bargap = 0.15,
      xaxis = list(visible = FALSE, range = c(0, 100)),
      yaxis = list(visible = FALSE),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.02,
                    traceorder = "normal"),
      margin = list(l = 0, r = 0, t = 0, b = 30)
    )
  })
  
  # Histogramme
  output$hist <- renderPlotly({
    brks <- seq(2.5, 8, by = 0.5)
    labs <- paste0(fr(head(brks, -1), 1), "–", fr(brks[-1], 1))
    dd <- d() %>%
      mutate(classe = cut(score, brks, labels = labs, right = FALSE)) %>%
      count(classe, .drop = FALSE)
    cl_sel <- as.character(cut(sel()$score, brks, labels = labs, right = FALSE))
    dd$fill <- ifelse(dd$classe == cl_sel, col$amber, col$teal)
    plot_ly(dd, x = ~classe, y = ~n, type = "bar", marker = list(color = ~fill),
            hovertemplate = "%{x} : %{y} pays<extra></extra>") %>%
      pl_theme(xaxis = list(title = "Score de bonheur", tickangle = -45),
               yaxis = list(title = "Nombre de pays", gridcolor = col$grid),
               margin = list(t = 5, b = 60))
  })
  
  # Top 5 / Flop 5
  output$topflop <- renderPlotly({
    dd <- bind_rows(
      d() %>% slice_max(score, n = 5) %>% mutate(g = "Top 5"),
      d() %>% slice_min(score, n = 5) %>% mutate(g = "Flop 5")
    ) %>% arrange(desc(score))
    dd$country <- factor(dd$country, levels = rev(dd$country))
    dd$g <- factor(dd$g, levels = c("Top 5", "Flop 5"))
    plot_ly(dd, x = ~score, y = ~country, type = "bar", orientation = "h",
            color = ~g, colors = c("Top 5" = col$teal, "Flop 5" = col$coral),
            text = ~fr(score, 2), textposition = "outside",
            hovertemplate = "%{y} : %{x:.3f}<extra></extra>") %>%
      pl_theme(xaxis = list(title = "Score de bonheur", range = c(0, 9), gridcolor = col$grid),
               yaxis = list(title = ""),
               legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2),
               margin = list(t = 5))
  })
  
  # Carte
  output$carte <- renderPlotly({
    cs <- list(c(0, "#FB7185"), c(0.5, "#FBBF24"), c(1, "#2DD4BF"))
    s <- sel()
    plot_geo(d(), source = "carte") %>%
      add_trace(type = "choropleth", locations = ~country, locationmode = "country names",
                z = ~score, zmin = 2.5, zmax = 7.8, colorscale = cs,
                text = ~paste0(country, "<br>Score : ", score), hoverinfo = "text",
                colorbar = list(title = "Score", len = 0.8, thickness = 10)) %>%
      add_trace(data = s, type = "choropleth", locations = ~country, locationmode = "country names",
                z = ~score, zmin = 2.5, zmax = 7.8, colorscale = cs, showscale = FALSE,
                marker = list(line = list(color = "#FFFFFF", width = 2.5)),
                text = ~paste0(country, "<br>Score : ", score), hoverinfo = "text") %>%
      pl_theme(
        geo = list(bgcolor = "rgba(0,0,0,0)", showframe = FALSE, showcoastlines = FALSE,
                   showland = TRUE, landcolor = "#1E293B",
                   projection = list(type = "natural earth"),
                   lataxis = list(range = c(-58, 85)),
                   domain = list(x = c(0, 1), y = c(0, 1))),
        margin = list(l = 0, r = 0, t = 0, b = 0)
      ) %>% hide_legend() %>% event_register("plotly_click")
  })
  
  # Clic sur un pays de la carte -> met à jour le filtre Pays
  observeEvent(event_data("plotly_click", source = "carte"), {
    clic <- event_data("plotly_click", source = "carte")
    
    if (!is.null(clic$curveNumber) && clic$curveNumber == 0) {
      pays_clic <- d()$country[clic$pointNumber + 1]   # pointNumber commence à 0
      if (length(pays_clic) == 1 && !is.na(pays_clic)) {
        updateSelectInput(session, "pays", selected = pays_clic)
      }
    }
  })
  
  # Nuages de points
  scatter <- function(xvar, titre, xlab, couleur, ylab = TRUE) {
    dd <- d() %>% mutate(x = .data[[xvar]]) %>% arrange(x)
    dd$pred <- predict(lm(score ~ x, data = dd))
    s <- dd %>% filter(country == sel()$country)
    
    plot_ly() %>%
      add_trace(data = dd, x = ~x, y = ~score, type = "scatter", mode = "markers",
                marker = list(color = couleur, size = 7, opacity = 0.75),
                text = ~country,
                hovertemplate = "%{text}<br>x : %{x:.2f}<br>Score : %{y:.2f}<extra></extra>") %>%
      add_trace(data = dd, x = ~x, y = ~pred, type = "scatter", mode = "lines",
                line = list(color = col$muted, dash = "dot", width = 1.5),
                hoverinfo = "skip") %>%
      add_trace(data = s, x = ~x, y = ~score, type = "scatter", mode = "markers+text",
                text = ~country, textposition = "top center",
                textfont = list(color = "#FFFFFF", size = 13),
                marker = list(color = "#FFFFFF", size = 15,
                              line = list(color = couleur, width = 3)),
                hovertemplate = "%{text}<br>x : %{x:.2f}<br>Score : %{y:.2f}<extra></extra>") %>%
      pl_theme(
        title = list(text = sprintf("%s (r = %s)", titre, fr(cor(dd$x, dd$score))),
                     font = list(size = 12), x = 0.5),
        xaxis = list(title = xlab, gridcolor = col$grid),
        yaxis = list(title = if (ylab) "Score de bonheur" else "", gridcolor = col$grid),
        showlegend = FALSE, margin = list(t = 35, b = 40)
      )
  }
  output$sc_gdp <- renderPlotly(scatter("gdp",    "PIB vs bonheur",     "PIB par habitant (indice)", col$teal))
  output$sc_fam <- renderPlotly(scatter("family", "Famille vs bonheur", "Famille (indice)",           col$amber, ylab = FALSE))
}

shinyApp(ui, server)

