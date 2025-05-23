library(shiny)
library(DT)
library(dplyr)
library(shinyjs)
library(writexl)

# Funzione per creare ID validi
gto_clean_id <- function(step) {
  gsub("[^A-Za-z0-9_]", "_", step)
}

# Definizione delle fasi GTO
gto_steps <- c(
  "1: Problem Definition", "2: Goal Definition", "3: Definition of actions", 
  "4: Definition of expected results", "5: Definition of roles and responsibilities", 
  "6: Definition of processes", "7: Definition of resources", 
  "8: Monitoring and evaluation", "9: Adaptation", "10: Dissemination of results"
)

# Domande guida per ciascuna fase GTO
domande_per_fase <- list(
  "1: Problem Definition" = list(
    list(domanda = "La problematica è chiara o va esplorata?", input_id = "prob_def_chiarezza", tipo = "select", scelte = c("Chiara", "Da esplorare")),
    list(domanda = "Qual è la fonte principale del problema?", input_id = "prob_def_fonte", tipo = "select", scelte = c("Interna", "Esterna", "Mista"))
  ),
  "2: Goal Definition" = list(
    list(domanda = "Gli obiettivi sono condivisi tra tutti gli stakeholder?", input_id = "goal_condivisi", tipo = "select", scelte = c("Sì", "Parzialmente", "No")),
    list(domanda = "Gli obiettivi sono misurabili?", input_id = "goal_misurabili", tipo = "select", scelte = c("Sì", "No"))
  ),
  "3: Definition of actions" = list(
    list(domanda = "Le azioni sono già definite o vanno co-progettate?", input_id = "actions_definizione", tipo = "select", scelte = c("Definite", "Da co-progettare"))
  ),
  "4: Definition of expected results" = list(
    list(domanda = "I risultati attesi sono quantitativi o qualitativi?", input_id = "results_tipo", tipo = "select", scelte = c("Quantitativi", "Qualitativi"))
  ),
  "5: Definition of roles and responsibilities" = list(
    list(domanda = "I ruoli sono già assegnati?", input_id = "ruoli_assegnati", tipo = "select", scelte = c("Sì", "In parte", "No"))
  ),
  "6: Definition of processes" = list(
    list(domanda = "I processi sono documentati?", input_id = "processi_documentati", tipo = "select", scelte = c("Sì", "Parzialmente", "No"))
  ),
  "7: Definition of resources" = list(
    list(domanda = "Risorse sufficienti disponibili?", input_id = "risorse_disponibili", tipo = "select", scelte = c("Sì", "Parzialmente", "No"))
  ),
  "8: Monitoring and evaluation" = list(
    list(domanda = "Monitoraggio interno o esterno?", input_id = "monitoraggio_tipo", tipo = "select", scelte = c("Interno", "Esterno"))
  ),
  "9: Adaptation" = list(
    list(domanda = "Sono previsti momenti di revisione periodica?", input_id = "revisione_periodica", tipo = "select", scelte = c("Sì", "No"))
  ),
  "10: Dissemination of results" = list(
    list(domanda = "Quali canali di disseminazione si intendono usare?", input_id = "canali_disseminazione", tipo = "select", scelte = c("Online", "Eventi fisici", "Pubblicazioni", "Misto"))
  )
)

ui <- fluidPage(
  useShinyjs(),
  titlePanel("GTO Project Manager con domande guida complete"),
  sidebarLayout(
    sidebarPanel(
      textInput("project_name", "Nome progetto:"),
      selectInput("approccio", "Approccio:", c("Top-Down", "Bottom-Up", "Bi-direzionale")),
      selectizeInput("stakeholders", "Stakeholder coinvolti:", 
                     choices = c("Citizens", "Academics", "Private Sector", "Local Authorities", "Policy Makers"), multiple = TRUE),
      actionButton("start_plan", "Crea Piano con domande guida"),
      br(), br(),
      uiOutput("progress_global")
    ),
    mainPanel(
      uiOutput("tabs_ui")
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$start_plan, {
    fase_ui_list <- lapply(gto_steps, function(step) {
      step_id <- gto_clean_id(step)
      
      domande_ui <- lapply(domande_per_fase[[step]], function(dq) {
        selectInput(dq$input_id, dq$domanda, choices = dq$scelte)
      })
      
      tabPanel(step,
               h4(paste("Fase:", step)),
               tagList(domande_ui),
               h5("Metodi suggeriti (in futuro basati sulle risposte):"),
               uiOutput(paste0("suggerimenti_", step_id)),
               selectizeInput(paste0("metodi_", step_id), "Metodi selezionati:",
                              choices = c("Interviste strutturate", "Workshop partecipativi", "Analisi costi-benefici", "Questionari Likert"), multiple = TRUE),
               dateInput(paste0("start_", step_id), "Data inizio:"),
               dateInput(paste0("end_", step_id), "Data fine:"),
               selectInput(paste0("status_", step_id), "Stato:", c("Non iniziata", "In corso", "Completata")),
               textAreaInput(paste0("notes_", step_id), "Osservazioni:"),
               fileInput(paste0("upload_", step_id), "Allega documenti")
      )
    })
    
    output$tabs_ui <- renderUI({
      do.call(tabsetPanel, fase_ui_list)
    })
  })
  
  output$progress_global <- renderUI({
    completed <- sum(sapply(gto_steps, function(step) {
      status_val <- input[[paste0("status_", gto_clean_id(step))]]
      if (!is.null(status_val) && status_val == "Completata") 1 else 0
    }))
    progress <- round((completed / length(gto_steps)) * 100)
    tags$div(style = "margin-top:20px; font-weight:bold;", paste("Avanzamento complessivo:", progress, "%"))
  })
}

shinyApp(ui = ui, server = server)



