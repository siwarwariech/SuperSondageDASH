library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(readxl)
library(shinythemes)
library(tidyr)
library(purrr)
library(leaflet)
library(sf)


ui <- fluidPage(
  theme = shinytheme("flatly"),
  tags$head(
    tags$style(HTML("
    body {
      background-image: url('images.jpg');
      background-size: cover;
      background-repeat: no-repeat;
      background-attachment: fixed;
      background-position: center;
    }

    .panel, .tab-content, .form-control, .dataTables_wrapper, .well, .shiny-input-container {
      background-color: rgba(255, 255, 255, 0.9) !important;
      border-radius: 8px;
    }
 
  
    .well {
      background-color: white !important;
      border: 1px solid #ddd;
      border-radius: 8px;
    }
    .btn-primary {
      background-color: #2980b9 !important;
      border-color: #2980b9 !important;
    }
    .btn-primary:hover {
      background-color: #21618c !important;
      border-color: #21618c !important;
    }
    .shiny-input-container {
      margin-bottom: 15px;
    }
    .dataTables_wrapper {
      background-color: white;
      padding: 10px;
      border-radius: 6px;
      box-shadow: 0px 0px 5px rgba(0,0,0,0.1);
    }
    table.dataTable {
      font-size: 14px;
    }
    .tabbable > .nav-tabs > li > a {
      color: #3498db;
      font-weight: bold;
    }
    .nav-pills > li.active > a {
      background-color: #3498db !important;
      color: white !important;
    }
  "))
  ),
  
  
  titlePanel(
    div(
      tagList(
        img(src = "logo.PNG", height = "40px", style = "margin-right:15px;"),
        span("SuperSondage", style = "color:#3498db;font-weight:bold;font-size:28px")
      )
    )
  ),
  
  sidebarLayout(
    sidebarPanel(
      style = "background-color:#f8f9fa;padding:20px;",
      h4("📤 Importation des données"),
      fileInput("file_upload", NULL, accept = c(".csv", ".xlsx")),
      
      selectInput("methode", "Méthode d'échantillonnage:",
                  choices = c("Aléatoire Simple (SAS)", "Stratification Proportionnelle")),
      numericInput("marge_erreur", "Marge d'erreur (%) :", value = 5, min = 1, max = 20),
      
      htmlOutput("taille_min_calculee"),
      numericInput("taille_echantillon", "Taille de l'échantillon (n):", 100),
      
      conditionalPanel(
        condition = "input.methode == 'Aléatoire Simple (SAS)'",
        uiOutput("var_comparative_ui")
      ),
      conditionalPanel(
        condition = "input.methode == 'Stratification Proportionnelle'",
        uiOutput("var_stratification_ui"),
        uiOutput("var_auxiliaire_ui")
      ),
      actionButton("tirer", "Générer l'échantillon", class = "btn-primary"),
      downloadButton("download_data", "Télécharger les résultats"),
      actionButton("help", "ℹ️ Aide", class = "btn-info"),
      
    ),
    
    mainPanel(
      uiOutput("tabs_ui")
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$help, {
    showModal(modalDialog(
      title = "À propos de l'application",
      withMathJax(HTML("
      <p><strong>SuperSondage</strong> est une application Shiny qui permet de :</p>
      <ul>
        <li>Importer un fichier de données (cadre d'enquête)</li>
        <li>Générer un échantillon aléatoire simple ou stratifié</li>
        <li>Calculer la taille minimale recommandée selon une marge d'erreur</li>
        <li>Analyser statistiquement l'échantillon</li>
        <li>Comparer les distributions entre population et échantillon</li>
        <li>Visualiser les allocations par strate</li>
      </ul>
      <p>Deux méthodes d'échantillonnage sont proposées :</p>
      <ul>
        <li><strong>Aléatoire Simple (SAS)</strong> : tirage au hasard sans stratification</li>
        <li><strong>Stratification Proportionnelle</strong> : répartition de l'échantillon selon des strates</li>
      </ul>
      <p>La taille minimale de l'échantillon est calculée avec la formule suivante :</p>
      <p>$$n = \\left\\lceil \\frac{N \\cdot z^2 \\cdot p(1 - p)}{e^2 (N - 1) + z^2 \\cdot p(1 - p)} \\right\\rceil$$</p>
      <p>où :</p>
      <ul>
        <li><strong>N</strong> : taille de la population</li>
        <li><strong>z</strong> : score z pour le niveau de confiance (1.96 pour 95%)</li>
        <li><strong>p</strong> : proportion estimée (souvent 0.5 si inconnue)</li>
        <li><strong>e</strong> : marge d'erreur (par exemple 0.05 pour 5%)</li>
      </ul>
    ")),
      easyClose = TRUE,
      footer = modalButton("Fermer")
    ))
  })
  
  
  data <- reactive({
    req(input$file_upload)
    ext <- tools::file_ext(input$file_upload$name)
    if (ext == "csv") {
      read.csv(input$file_upload$datapath)
    } else if (ext == "xlsx") {
      read_excel(input$file_upload$datapath)
    } else {
      validate(need(FALSE, "Fichier non supporté."))
    }
  })
  
  
  
  taille_minimale <- reactive({
    N <- nrow(data())
    e <- input$marge_erreur / 100  # marge d’erreur en proportion
    z <- 1.96  # pour 95% de confiance
    p <- 0.5   # cas le plus défavorable
    
    n <- (N * z^2 * p * (1 - p)) / ((e^2 * (N - 1)) + z^2 * p * (1 - p))
    ceiling(n)  # on arrondit au supérieur
  })
  output$taille_min_calculee <- renderText({
    req(input$marge_erreur)
    paste0("<strong style='color:#2c3e50;'> Taille minimale recommandée :</strong> ",
           "<span style='color:#2980b9;font-weight:bold;'>", taille_minimale(), "</span>")
  })
  
  output$tabs_ui <- renderUI({
    if (input$methode == "Aléatoire Simple (SAS)") {
      tabsetPanel(
        id = "mainPanelTabs",
        type = "pills",
        tabPanel("Données brutes", DTOutput("raw_data")),
        tabPanel("Échantillon", DTOutput("echantillon_sas")),
        tabPanel("Statistiques", 
                 fluidRow(
                   column(6, verbatimTextOutput("stats_sas")),
                   column(6, plotOutput("graphique_sas"))
                 )
        ),
        tabPanel("Comparaisons", 
                 fluidRow(
                   column(12, h4("Tableau comparatif"), DTOutput("tableau_comparatif")),
                   column(12, h4("Visualisation comparative"), plotOutput("graph_comparatif"))
                 )
        )
      )
    } else {
      tabsetPanel(
        id = "mainPanelTabs",
        type = "pills",
        tabPanel("Données brutes", DTOutput("raw_data")),
        tabPanel("Échantillon", DTOutput("echantillon_strat")),
        tabPanel("Statistiques", 
                 fluidRow(
                   column(12, h4("Statistiques par strate"), DTOutput("stats_strat"))
                 )
        ),
        tabPanel("Allocation", 
                 fluidRow(
                   column(12, h4("Tableau d'allocation"), DTOutput("tableau_allocation")),
                   column(12, h4("Visualisation"), plotOutput("graph_allocation"))
                 )
        )
      )
    }
  })
  
  
  # UI Elements
  output$var_comparative_ui <- renderUI({
    df <- data()
    vars <- names(df)[sapply(df, function(col) !is.numeric(col))]  # ❌ Exclure les variables continues
    vars <- vars[!grepl("^CODE", vars)]  # ❌ Exclure les variables de type CODE
    selectInput("var_comparative", "Variable comparative:", choices = vars)
  })
  
  
  output$var_stratification_ui <- renderUI({
    vars <- names(data())
    vars <- vars[!grepl("^CODE", vars)]
    selectInput("var_stratification", "Variable de stratification:", choices = vars)
  })
  
  output$var_auxiliaire_ui <- renderUI({
    vars <- names(data())
    vars <- vars[!grepl("^CODE", vars)]
    selectInput("var_auxiliaire", "Variable auxiliaire:", choices = vars)
  })
  
  # Sampling functions
  echantillon_sas <- eventReactive(input$tirer, {
    req(input$methode == "Aléatoire Simple (SAS)")
    sample_n(data(), min(input$taille_echantillon, nrow(data())))
  })
  
  echantillon_strat <- eventReactive(input$tirer, {
    req(input$methode == "Stratification Proportionnelle")
    req(input$var_stratification, input$var_auxiliaire)
    
    df <- data()
    strat_var <- input$var_stratification
    aux_var <- input$var_auxiliaire
    
    # Create combined strata
    df <- df %>%
      mutate(Strate = interaction(!!sym(strat_var), !!sym(aux_var), sep = " - "))
    
    # Calculate sample sizes per stratum
    stratum_sizes <- df %>%
      count(Strate, name = "Population") %>%
      mutate(
        Proportion = Population / sum(Population),
        Sample_Size = pmax(1, round(Proportion * input$taille_echantillon))
      )
    
    # Perform stratified sampling
    sampled_data <- df %>%
      group_by(Strate) %>%
      nest() %>%
      left_join(stratum_sizes, by = "Strate") %>%
      mutate(
        Sample = map2(data, Sample_Size, ~ {
          if(nrow(.x) == 0) return(NULL)
          sample_n(.x, size = min(.y, nrow(.x)))
        })
      ) %>%
      select(Strate, Sample) %>%
      unnest(Sample)
    
    sampled_data
  })
  
  allocations <- reactive({
    req(input$methode == "Stratification Proportionnelle")
    req(input$var_stratification, input$var_auxiliaire)
    
    df <- data()
    strat_var <- input$var_stratification
    aux_var <- input$var_auxiliaire
    
    df %>%
      mutate(Strate = interaction(!!sym(strat_var), !!sym(aux_var), sep = " - ")) %>%
      count(Strate, name = "Population") %>%
      mutate(
        Proportion = round(Population / sum(Population) * 100, 1),
        Sample_Size = pmax(1, round(Proportion * input$taille_echantillon / 100)),
        Sample_Proportion = paste0(round(Sample_Size / input$taille_echantillon * 100, 1), "%")
      ) %>%
      select(Strate, Population, Proportion, Sample_Size, Sample_Proportion)
  })
  # Function to show the welcome message modal
  showWelcomeMessage <- function() {
    showModal(modalDialog(
      title = "Bienvenue dans mon application!",
      HTML("Merci d'utiliser mon application !😊"),
      footer = NULL
    ))
    # Close the modal after 2 seconds
    Sys.sleep(1)
    removeModal()  # Close the modal
  }
  
  # Call the function to show the welcome message when the app is loaded
  shinyjs::runjs(showWelcomeMessage())
  
  # Comparative analysis functions for SAS
  is_quantitative <- reactive({
    req(input$var_comparative)
    is.numeric(data()[[input$var_comparative]])
  })
  
  quantitative_breaks <- reactive({
    req(input$var_comparative)
    if (is_quantitative()) {
      var_values <- data()[[input$var_comparative]]
      pretty(range(var_values, na.rm = TRUE), n = 5)
    } else {
      NULL
    }
  })
  
  # Output renderers
  output$raw_data <- renderDT({
    datatable(data(), options = list(scrollX = TRUE))
  })
  
  output$echantillon_sas <- renderDT({
    df <- echantillon_sas()
    df <- df[, !grepl("^CODE", names(df))]  # Supprimer les colonnes qui commencent par "CODE"
    datatable(df, options = list(scrollX = TRUE))
  })
  
  
  output$echantillon_strat <- renderDT({
    datatable(echantillon_strat(), options = list(scrollX = TRUE))
  })
  
  output$stats_sas <- renderPrint({
    summary(echantillon_sas())
  })
  
  output$stats_strat <- renderDT({
    req(echantillon_strat())
    
    stats <- echantillon_strat() %>%
      group_by(Strate) %>%
      summarise(
        Count = n(),
        across(where(is.numeric), list(mean = mean, sd = sd), na.rm = TRUE),
        .groups = "drop"
      )
    
    datatable(stats, options = list(scrollX = TRUE))
  })
  
  output$graphique_sas <- renderPlot({
    req(input$var_comparative)
    ggplot(echantillon_sas(), aes_string(x = input$var_comparative)) +
      geom_bar(fill = "#3498db") +
      labs(title = "Distribution (SAS)", x = input$var_comparative, y = "Fréquence") +
      theme_minimal()
  })
  
  output$tableau_comparatif <- renderDT({
    req(input$var_comparative)
    
    # Recoder si variable quantitative
    pop <- if (is_quantitative()) {
      cut(data()[[input$var_comparative]], breaks = quantitative_breaks(), include.lowest = TRUE)
    } else {
      data()[[input$var_comparative]]
    }
    
    ech <- if (is_quantitative()) {
      cut(echantillon_sas()[[input$var_comparative]], breaks = quantitative_breaks(), include.lowest = TRUE)
    } else {
      echantillon_sas()[[input$var_comparative]]
    }
    
    # Table de fréquences absolues
    pop_freq <- as.data.frame(table(pop))
    ech_freq <- as.data.frame(table(ech))
    
    colnames(pop_freq) <- c("Modalité", "Effectif_Population")
    colnames(ech_freq) <- c("Modalité", "Effectif_Échantillon")
    
    # Table de proportions
    pop_prop <- prop.table(table(pop))
    ech_prop <- prop.table(table(ech))
    
    # Fusion
    df <- full_join(pop_freq, ech_freq, by = "Modalité") %>%
      mutate(
        Effectif_Population = replace_na(Effectif_Population, 0),
        Effectif_Échantillon = replace_na(Effectif_Échantillon, 0),
        Proportion_Population = round(Effectif_Population / sum(Effectif_Population) * 100, 1),
        Proportion_Échantillon = round(Effectif_Échantillon / sum(Effectif_Échantillon) * 100, 1)
      )
    
    # Affichage
    datatable(df, options = list(scrollX = TRUE), rownames = FALSE)
  })
  
  
  output$graph_comparatif <- renderPlot({
    req(input$var_comparative)
    
    pop <- if (is_quantitative()) {
      cut(data()[[input$var_comparative]], breaks = quantitative_breaks(), include.lowest = TRUE)
    } else {
      data()[[input$var_comparative]]
    }
    
    ech <- if (is_quantitative()) {
      cut(echantillon_sas()[[input$var_comparative]], breaks = quantitative_breaks(), include.lowest = TRUE)
    } else {
      echantillon_sas()[[input$var_comparative]]
    }
    
    df_pop <- as.data.frame(prop.table(table(pop)))
    df_ech <- as.data.frame(prop.table(table(ech)))
    
    colnames(df_pop) <- c("Modalité", "Population")
    colnames(df_ech) <- c("Modalité", "Échantillon")
    
    df <- full_join(df_pop, df_ech, by = "Modalité") %>%
      pivot_longer(cols = c("Population", "Échantillon"), names_to = "Type", values_to = "Proportion")
    
    ggplot(df, aes(x = Modalité, y = Proportion, fill = Type)) +
      geom_bar(stat = "identity", position = "dodge") +
      labs(title = "Comparaison des proportions", y = "Proportion (%)") +
      theme_minimal()
  })
  
  output$tableau_allocation <- renderDT({
    datatable(allocations(), options = list(scrollX = TRUE))
  })
  
  output$graph_allocation <- renderPlot({
    req(allocations())
    ggplot(allocations(), aes(x = Strate, y = Sample_Size, fill = Strate)) +
      geom_col() +
      geom_text(aes(label = Sample_Size), vjust = -0.5) +
      labs(title = "Allocation par strate", x = "Strate", y = "Taille d'échantillon") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("super_sondage_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip")
    },
    content = function(file) {
      tmpdir <- tempdir()
      setwd(tmpdir)
      
      if (input$methode == "Aléatoire Simple (SAS)") {
        write.csv(echantillon_sas(), "echantillon.csv", row.names = FALSE)
        capture.output(summary(echantillon_sas()), file = "statistiques.txt")
        files <- c("echantillon.csv", "statistiques.txt")
      } else {
        write.csv(echantillon_strat(), "echantillon_stratifie.csv", row.names = FALSE)
        write.csv(allocations(), "allocations.csv", row.names = FALSE)
        capture.output(
          echantillon_strat() %>% 
            group_by(Strate) %>% 
            summarise(across(where(is.numeric), mean, na.rm = TRUE)),
          file = "statistiques.txt"
        )
        files <- c("echantillon_stratifie.csv", "allocations.csv", "statistiques.txt")
      }
      
      zip(file, files)
    }
  )
  
  # Error checking
  observeEvent(input$tirer, {
    if (input$methode == "Stratification Proportionnelle") {
      req(input$var_stratification, input$var_auxiliaire)
      
      alloc <- data() %>%
        count(!!sym(input$var_stratification), !!sym(input$var_auxiliaire)) %>%
        mutate(taille_ech = pmax(1, round(n/sum(n) * input$taille_echantillon)))
      
      if(sum(alloc$taille_ech) != input$taille_echantillon) {
        showNotification(
          paste("Ajustement: Taille totale =", sum(alloc$taille_ech), 
                "au lieu de", input$taille_echantillon),
          type = "warning", duration = 10)
      }
    }
    
    updateTabsetPanel(session, inputId = "mainPanelTabs", selected = "Échantillon")
  })
}

shinyApp(ui, server)