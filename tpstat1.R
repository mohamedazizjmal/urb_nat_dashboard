library(shiny)
library(shinythemes)
library(ggplot2)
library(readr)
library(dplyr)

# Read your data
data <- read.csv("C:/Users/azizj/Documents/rprojecttej/don_mls.csv")

# Create linear model
lm1 <- lm(Taux_Nat ~ Taux_Urb, data = data)

# Prediction data
data2 <- data.frame(Taux_Urb = c(68, 19))
data2$new_point <- predict(lm1, data2)

# Define UI
ui <- fluidPage(
  theme = shinytheme("cyborg"),
  titlePanel("Analyse des Taux de Natalité et d'Urbanisation"),
  
  navbarPage(
    "Tp statistique",
    
    # Tab 1: Menu 
    tabPanel("Menu",
             sidebarPanel(
               tags$h3("Informations personnelles:"),
               textInput("txt1", "Nom:", ""),
               textInput("txt2", "Prénom:", ""),
               actionButton("submit", "Soumettre", class = "btn-primary")
             ), 
             mainPanel(
               h3("Bienvenue dans l'application d'analyse"),
               hr(),
               h4("Informations entrées:"),
               verbatimTextOutput("user_info"),
               br(),
               h4("Description de l'application:"),
               p("Cette application permet d'analyser la relation entre:"),
               tags$ul(
                 tags$li("Taux de natalité (Taux_Nat)"),
                 tags$li("Taux d'urbanisation (Taux_Urb)")
               ),
               p("Utilisez l'onglet 'Interpretation' pour visualiser les graphiques.")
             ) 
    ), 
    
    # Tab 2: Interpretation (ALL GRAPHS GO HERE)
    tabPanel("Interpretation",
             h3("Visualisation et Analyse des Données"),
             br(),
             
             # Tabset for different visualizations
             tabsetPanel(
               tabPanel("1. Nuage de points basique",
                        plotOutput("basic_scatter", height = "500px"),
                        hr(),
                        h4("Description:"),
                        p("Nuage de points montrant la relation entre Taux_Urb et Taux_Nat")
               ),
               
               # Ancien 2. supprimé
               
               tabPanel("2. Régression linéaire",
                        plotOutput("regression_plot", height = "500px"),
                        hr(),
                        h4("Description:"),
                        p("Graphique de régression linéaire avec la ligne de tendance")
               ),
               
               tabPanel("3. Comparaison données/modèle",
                        plotOutput("comparison_plot", height = "500px"),
                        hr(),
                        h4("Description:"),
                        p("Points bleus: Données réelles | Points rouges: Valeurs prédites par le modèle")
               ),
               
               tabPanel("4. Prédictions",
                        fluidRow(
                          column(8, plotOutput("prediction_plot", height = "500px")),
                          column(4,
                                 h4("Nouvelles prédictions:"),
                                 tableOutput("prediction_table"),
                                 hr(),
                                 h4("Entrer de nouvelles valeurs:"),
                                 numericInput("new_urb1", "Taux_Urb 1:", value = 68, min = 0, max = 100),
                                 numericInput("new_urb2", "Taux_Urb 2:", value = 19, min = 0, max = 100),
                                 actionButton("update_pred", "Mettre à jour les prédictions")
                          )
                        )
               )
               
               # Ancien 6. supprimé
             )
    ),
    
    # Tab 3: Prediction avec résumé du modèle
    tabPanel("Prédiction",
             sidebarLayout(
               sidebarPanel(
                 h4("Prédiction du taux de natalité:"),
                 numericInput("urb_value", "Entrer le taux d'urbanisation (%):", 
                              value = 50, min = 0, max = 100, step = 0.1),
                 actionButton("predict_btn", "Calculer la prédiction", class = "btn-success"),
                 hr(),
                 h4("Statistiques descriptives:"),
                 verbatimTextOutput("data_stats")
               ),
               mainPanel(
                 h3("Prédiction et Résumé du Modèle"),
                 
                 # Section 1: Résultat de prédiction
                 h4("Résultat de la prédiction:"),
                 verbatimTextOutput("prediction_result"),
                 br(),
                 
                 # Section 2: Résumé du modèle (déplacé de l'onglet Interpretation)
                 h4("Résumé complet du modèle de régression:"),
                 verbatimTextOutput("model_summary"),
                 br(),
                 
                 # Section 3: Coefficients du modèle
                 h4("Coefficients du modèle:"),
                 tableOutput("coef_table"),
                 br(),
                 
                 # Section 4: Interprétation
                 h4("Interprétation:"),
                 uiOutput("interpretation"),
                 br(),
                 
                 # Section 5: Équation du modèle
                 h4("Équation du modèle:"),
                 verbatimTextOutput("model_equation")
               )
             )
    )
  )
)

# Define server function  
server <- function(input, output, session) {
  
  # Reactive values
  pred_data <- reactiveValues(data = data2)
  
  # Tab 1 outputs
  output$user_info <- renderText({
    paste("Nom:", input$txt1, "\nPrénom:", input$txt2)
  })
  
  # Tab 2 outputs - GRAPHES SEULEMENT
  
  # 1. Basic scatter plot
  output$basic_scatter <- renderPlot({
    plot(data$Taux_Urb, data$Taux_Nat,
         xlab = "Taux d'Urbanisation (%)",
         ylab = "Taux de Natalité (%)",
         main = "Relation entre Urbanisation et Natalité",
         pch = 19, col = "cyan", cex = 1.5)
    grid()
  })
  
  # 2. Regression plot (anciennement 3)
  output$regression_plot <- renderPlot({
    plot(data$Taux_Urb, data$Taux_Nat,
         xlab = "Taux d'Urbanisation (%)",
         ylab = "Taux de Natalité (%)",
         main = "Régression Linéaire",
         pch = 19, col = "cyan", cex = 1.5)
    abline(lm1, col = "red", lwd = 2)
    grid()
    legend("topright", legend = c("Données", "Régression"), 
           col = c("cyan", "red"), pch = c(19, NA), lty = c(NA, 1))
  })
  
  # 3. Comparison plot (anciennement 4)
  output$comparison_plot <- renderPlot({
    ggplot(data, aes(x = Taux_Urb)) +
      geom_point(aes(y = Taux_Nat), color = "blue", size = 3, alpha = 0.7) +
      geom_point(aes(y = fitted(lm1)), color = 'red', size = 2) +
      labs(title = "Comparaison: Données réelles vs Prédictions",
           x = "Taux d'Urbanisation (%)",
           y = "Taux de Natalité (%)") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = "#222222"),
            panel.background = element_rect(fill = "#333333"),
            text = element_text(color = "white")) +
      annotate("text", x = 70, y = 45, 
               label = "Bleu: Données réelles\nRouge: Prédictions", 
               color = "white", hjust = 0)
  })
  
  # 4. Prediction plot (anciennement 5)
  output$prediction_plot <- renderPlot({
    ggplot(data, aes(x = Taux_Urb)) +
      geom_point(aes(y = Taux_Nat), color = "blue", size = 3, alpha = 0.7) +
      geom_point(aes(y = fitted(lm1)), color = 'red', size = 2) +
      geom_point(data = pred_data$data, 
                 aes(x = Taux_Urb, y = new_point), 
                 color = 'green', size = 6, shape = 18) +
      labs(title = "Prédictions pour de nouvelles valeurs",
           x = "Taux d'Urbanisation (%)",
           y = "Taux de Natalité (%)") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = "#222222"),
            panel.background = element_rect(fill = "#333333"),
            text = element_text(color = "white"))
  })
  
  output$prediction_table <- renderTable({
    pred_data$data
  })
  
  observeEvent(input$update_pred, {
    new_data <- data.frame(Taux_Urb = c(input$new_urb1, input$new_urb2))
    new_data$new_point <- predict(lm1, new_data)
    pred_data$data <- new_data
  })
  
  # Tab 3 outputs
  
  # Statistiques descriptives
  output$data_stats <- renderPrint({
    cat("Statistiques descriptives:\n")
    cat("=========================\n")
    cat("Taux_Nat:\n")
    print(summary(data$Taux_Nat))
    cat("\nTaux_Urb:\n")
    print(summary(data$Taux_Urb))
    cat("\nCorrélation:", round(cor(data$Taux_Nat, data$Taux_Urb), 4))
  })
  
  # Résultat de prédiction
  output$prediction_result <- renderText({
    input$predict_btn
    urb_value <- isolate(input$urb_value)
    
    prediction <- predict(lm1, newdata = data.frame(Taux_Urb = urb_value))
    conf_int <- predict(lm1, newdata = data.frame(Taux_Urb = urb_value), 
                        interval = "confidence", level = 0.95)
    
    paste("Pour un taux d'urbanisation de", round(urb_value, 1), "%,\n",
          "le taux de natalité prédit est de", round(prediction, 2), "%\n",
          "Intervalle de confiance à 95%: [", round(conf_int[2], 2), 
          "%, ", round(conf_int[3], 2), "%]")
  })
  
  # Résumé du modèle (déplacé de l'onglet Interpretation)
  output$model_summary <- renderPrint({
    summary(lm1)
  })
  
  # Table des coefficients
  output$coef_table <- renderTable({
    coef_df <- as.data.frame(summary(lm1)$coefficients)
    colnames(coef_df) <- c("Estimation", "Erreur Standard", "t-value", "p-value")
    coef_df
  }, rownames = TRUE, digits = 4)
  
  # Interprétation
  output$interpretation <- renderUI({
    coef <- coef(lm1)
    summary_model <- summary(lm1)
    
    tagList(
      p("L'équation de régression suggère que:"),
      tags$ul(
        tags$li(paste("Lorsque le taux d'urbanisation est à 0%, le taux de natalité est de", 
                      round(coef[1], 2), "% (ordonnée à l'origine)")),
        tags$li(paste("Pour chaque augmentation de 1% du taux d'urbanisation,",
                      "le taux de natalité change de", round(coef[2], 3), "%"))
      ),
      p(strong("Qualité du modèle:")),
      tags$ul(
        tags$li(paste("R² ajusté:", round(summary_model$adj.r.squared, 4))),
        tags$li(paste("Erreur résiduelle standard:", round(summary_model$sigma, 3))),
        tags$li(paste("p-value globale:", format.pval(summary_model$fstatistic[1], 
                                                      digits = 4)))
      ),
      p(strong("Significativité:"), 
        ifelse(summary_model$coefficients[2,4] < 0.05, 
               "La relation entre urbanisation et natalité est statistiquement significative.",
               "La relation entre urbanisation et natalité n'est pas statistiquement significative."),
        " (p-value =", round(summary_model$coefficients[2,4], 4), ")")
    )
  })
  
  # Équation du modèle
  output$model_equation <- renderText({
    coef <- coef(lm1)
    paste("Équation de régression linéaire:\n",
          "Taux_Nat = ", round(coef[1], 2), " + (", round(coef[2], 3), " × Taux_Urb)")
  })
}

# Create Shiny object
shinyApp(ui = ui, server = server)
