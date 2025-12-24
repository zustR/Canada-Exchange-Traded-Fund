
# =========================
# LIBRAIRIES
# =========================
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(shinycssloaders)
library(forecast)
library(ggplot2)
library(dplyr)
library(quantmod)
library(xts)
library(shinythemes)



# =========================
# TÉLÉCHARGEMENT DES DONNÉES ETF
# =========================
symbols <- c("ZAG.TO", "XEQT.TO", "XIC.TO", "XIU.TO")

prices_list <- list()
tryCatch({
  suppressWarnings(getSymbols(symbols, src = "yahoo", from = "2010-01-01", auto.assign = TRUE))
  prices_list <- list(
    "ZAG (Obligations)" = Cl(ZAG.TO),
    "XEQT (Actions mondiales)" = Cl(XEQT.TO),
    "XIC (Marché canadien large)" = Cl(XIC.TO),
    "XIU (60 grandes entreprises canadiennes)" = Cl(XIU.TO)
  )
}, error = function(e) {
  message("Erreur Yahoo Finance, utilisation de données simulées.")
  set.seed(123)
  dates <- seq(as.Date("2015-01-01"), Sys.Date(), by = "day")
  prices_list <- list(
    "ZAG (Obligations)" = xts(runif(length(dates), 10, 15), order.by = dates),
    "XEQT (Actions mondiales)" = xts(runif(length(dates), 20, 30), order.by = dates),
    "XIC (Marché canadien large)" = xts(runif(length(dates), 15, 25), order.by = dates),
    "XIU (60 grandes entreprises canadiennes)" = xts(runif(length(dates), 18, 28), order.by = dates)
  )
})

# =========================
# FONCTION simulate_dca
# =========================
simulate_dca <- function(prices, investment, freq = "months", years = "5") {
  prices <- na.omit(prices)
  if (years != "all") {
    start_date <- Sys.Date() - as.numeric(years) * 365
    prices <- prices[index(prices) >= start_date]
  }
  invest_dates <- seq(from = start(prices), to = end(prices), by = freq)
  invest_dates <- invest_dates[invest_dates %in% index(prices)]
  if (length(invest_dates) == 0) return(xts(0, order.by = Sys.Date()))
  units <- sum(sapply(invest_dates, function(d) investment / as.numeric(prices[d])))
  xts(units * as.numeric(last(prices)), order.by = Sys.Date())
}

# =========================
# UI
# =========================

ui <- dashboardPage(
  dashboardHeader(title = "Tableau de bord ETF"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Introduction", tabName = "intro", icon = icon("home")),
      menuItem("Comparatif ETF", tabName = "table", icon = icon("chart-bar")),
      menuItem("Simulateur", tabName = "simulateur", icon = icon("sliders")),
      menuItem("Visualisations avancées", tabName = "viz", icon = icon("chart-pie")),
      menuItem("Prévisions ARIMA", tabName = "arima", icon = icon("chart-line")),
      menuItem("Guide", tabName = "guide", icon = icon("info-circle"))
    )
  ),
  dashboardBody(

      # ========================TABS========================
      
    tabItems(
      # Introduction
      tabItem(tabName = "intro",
              fluidRow(
                box(width = 12, title = "Bienvenue dans votre tableau de bord ETF", status = "primary", solidHeader = TRUE,
                    HTML('
              <h3>Avantages :</h3>
              <ul>
                <li><b>Vue centralisée :</b> Comparez plusieurs ETF en un seul endroit.</li>
                <li><b>Analyse personnalisée :</b> Ajustez les paramètres pour simuler vos investissements.</li>
                <li><b>Décision éclairée :</b> Classement des ETF selon un score global basé sur rendement, risque et frais.</li>
                <li><b>Prévisions ARIMA :</b> Anticipez les tendances des prix à court terme.</li>
              </ul>
              <hr>
              <h3>Les 3 indicateurs clés :</h3>
              <ol>
                <li><b>Rendement :</b> ((Valeur finale / Total investi) - 1) × 100</li>
                <li><b>Volatilité :</b> Écart-type des rendements × √252 × 100</li>
                <li><b>Sharpe Ratio :</b> Rendement / Volatilité</li>
              </ol>
               <hr>
              <h3>CONTACT :</h3>
              <ol>
                <li><b>email :</b> bashelley@gmail.com</li>
              </ol>
              
              ')
                )
              )
      ),
      
      # Comparatif ETF
      tabItem(tabName = "table",
              fluidRow(
                box(width = 4, title = "Paramètres",
                    sliderInput("min_inv", "Montant min ($)", 10, 100, 20),
                    sliderInput("max_inv", "Montant max ($)", 50, 300, 150),
                    sliderInput("step_inv", "Pas ($)", 10, 50, 20),
                    checkboxGroupInput("etfs", "ETF", choices = names(prices_list), selected = names(prices_list)),
                    radioButtons("freq", "Fréquence", c("Mensuelle" = "months", "Hebdomadaire" = "weeks")),
                    radioButtons("years", "Période", c("5 ans" = "5", "10 ans" = "10", "Historique" = "all")),
                    sliderInput("frais_max", "Frais max (%)", 0.05, 1, 0.5, step = 0.05),
                    sliderInput("vol_max", "Volatilité max (%)", 5, 50, 30, step = 1),
                    downloadButton("download", "Télécharger CSV")
                ),
                box(width = 8, title = "Tableau comparatif",
                    DTOutput("table"),
                    tags$hr(),
                    plotlyOutput("plot"),
                    tags$hr(),
                    uiOutput("podium")
                )
              )
      ),
      
      # Simulateur
      tabItem(tabName = "simulateur",
              fluidRow(
                box(width = 4, title = "Paramètres de simulation",
                    sliderInput("sim_amount", "Montant mensuel ($)", 10, 500, 100),
                    sliderInput("sim_years", "Durée (années)", 1, 20, 10),
                    selectInput("sim_etf", "Choisir un ETF", choices = names(prices_list))
                ),
                box(width = 8, title = "Résultat de la simulation",
                    plotlyOutput("sim_plot"),
                    verbatimTextOutput("sim_details")
                )
              )
      ),
      
      # Visualisations avancées
      tabItem(tabName = "viz",
              fluidRow(
                box(width = 6, title = "Graphique Radar", plotlyOutput("radar_plot")),
                box(width = 6, title = "Heatmap des Scores", plotlyOutput("heatmap_plot"))
              )
      ),
      
      # Prévisions ARIMA
      tabItem(tabName = "arima",
              fluidRow(
                box(width = 4, title = "Paramètres ARIMA",
                    selectInput("etf_arima", "Choisir un ETF", choices = names(prices_list)),
                    sliderInput("h", "Horizon (heures)", 12, 72, 24, step = 6)
                ),
                box(width = 8, title = "Prévisions ARIMA",
                    withSpinner(plotOutput("arima_plot", height = "350px"), type = 6),
                    tags$hr(),
                    verbatimTextOutput("arima_summary")
                )
              )
      ),
      
      # Guide
      tabItem(tabName = "guide",
              fluidRow(
                box(width = 12, title = "Guide d'interprétation", status = "info", solidHeader = TRUE,
                    HTML('<h4>Explication des colonnes, Score global et ARIMA inclus.</h4>')
                )
              )
      )
    )
  )
)

# =========================
# SERVER
# =========================
server <- function(input, output, session) {
  
  # ---- Comparatif ETF ----
  results <- reactive({
    req(input$etfs)
    amounts <- seq(input$min_inv, input$max_inv, by = input$step_inv)
    res <- lapply(input$etfs, function(etf) {
      prices <- na.omit(prices_list[[etf]])
      lapply(amounts, function(a) {
        portfolio <- simulate_dca(prices, a, input$freq, input$years)
        total_invested <- a * 12 * ifelse(input$years == "all", 10, as.numeric(input$years))
        rendement <- (last(portfolio) / total_invested - 1) * 100
        volatilite <- sd(diff(log(prices)))
        volatilite <- ifelse(is.na(volatilite), 0, volatilite * sqrt(252) * 100)
        frais <- runif(1, 0.05, 0.5)
        sharpe <- ifelse(volatilite > 0, rendement / volatilite, NA)
        score <- (rendement * 0.5) - (volatilite * 0.3) - (frais * 20)
        data.frame(ETF = etf, Investissement = a,
                   Rendement = round(rendement, 2),
                   Volatilite = round(volatilite, 2),
                   Frais = round(frais, 2),
                   Sharpe = round(sharpe, 2),
                   Score = round(score, 2))
      })
    })
    df <- do.call(rbind, unlist(res, recursive = FALSE))
    df <- df[df$Frais <= input$frais_max & df$Volatilite <= input$vol_max, ]
    if (nrow(df) == 0) return(data.frame(Message = "Aucune donnée après filtrage"))
    df <- df[order(-df$Score), ]
    df$Choix <- ifelse(df$Score == max(df$Score), "⭐ Meilleur choix", "")
    df
  })
  
  output$table <- renderDT({ datatable(results()) })
  
  output$plot <- renderPlotly({
    df <- results()
    validate(need("Score" %in% names(df), "Pas de données pour le graphique"))
    df <- df[!is.na(df$Score), ]
    plot_ly(df, x = ~ETF, y = ~Score, type = 'bar', color = ~Score,
            text = ~paste("Rendement:", Rendement, "%<br>Volatilité:", Volatilite, "%<br>Frais:", Frais, "%"),
            hoverinfo = 'text+y') %>%
      layout(title = "Score global par ETF", yaxis = list(title = "Score"))
  })
  
  output$podium <- renderUI({
    df <- head(results()[order(-results()$Score), ], 3)
    HTML(paste0("<h4>🥇 ", df$ETF[1], " (Score: ", df$Score[1], ")</h4>",
                "<h4>🥈 ", df$ETF[2], " (Score: ", df$Score[2], ")</h4>",
                "<h4>🥉 ", df$ETF[3], " (Score: ", df$Score[3], ")</h4>"))
  })
  
  output$download <- downloadHandler(
    filename = function() paste("comparatif_", Sys.Date(), ".csv", sep = ""),
    content = function(file) write.csv(results(), file, row.names = FALSE)
  )
  
  # ---- Simulateur ----
  output$sim_plot <- renderPlotly({
    prices <- prices_list[[input$sim_etf]]
    portfolio <- simulate_dca(prices, input$sim_amount, freq = "months", years = input$sim_years)
    total_invested <- input$sim_amount * 12 * input$sim_years
    rendement <- (last(portfolio) / total_invested - 1) * 100
    plot_ly(x = c("Investissement", "Valeur finale"),
            y = c(total_invested, as.numeric(last(portfolio))),
            type = "bar", text = paste("Rendement:", round(rendement, 2), "%"))
  })
  
  output$sim_details <- renderPrint({
    prices <- prices_list[[input$sim_etf]]
    portfolio <- simulate_dca(prices, input$sim_amount, freq = "months", years = input$sim_years)
    total_invested <- input$sim_amount * 12 * input$sim_years
    rendement <- (last(portfolio) / total_invested - 1) * 100
    cat("ETF:", input$sim_etf, "\nTotal investi:", total_invested, "\nValeur finale:", round(as.numeric(last(portfolio)), 2), "\nRendement:", round(rendement, 2), "%")
  })
  
  # ---- Visualisations avancées ----
  output$radar_plot <- renderPlotly({
    df <- results()
    plot_ly(type = 'scatterpolar', fill = 'toself') %>%
      add_trace(r = c(mean(df$Rendement), mean(df$Volatilite), mean(df$Frais)),
                theta = c("Rendement", "Volatilité", "Frais"),
                name = "Moyenne ETF")
  })
  
  output$heatmap_plot <- renderPlotly({
    df <- results()
    plot_ly(df, x = ~ETF, y = ~Investissement, z = ~Score, type = "heatmap", colorscale = "Viridis")
  })
  
  # ---- Module ARIMA ----
  hourly_ts <- reactive({
    prices <- na.omit(prices_list[[input$etf_arima]])
    validate(need(NROW(prices) > 30, "Pas assez de données"))
    prices_df <- data.frame(date = as.Date(index(prices)), price = as.numeric(prices))
    hourly_index <- seq(from = as.POSIXct(min(prices_df$date)), to = as.POSIXct(max(prices_df$date)) + 23*3600, by = "hour")
    hourly_price <- approx(x = as.numeric(as.POSIXct(prices_df$date)), y = prices_df$price, xout = as.numeric(hourly_index))$y
    ts(hourly_price, frequency = 24)
  })
  
  arima_fit <- reactive({
    tryCatch({
      forecast::auto.arima(hourly_ts(), seasonal = FALSE)
    }, error = function(e) NULL)
  })
  
  arima_forecast <- reactive({
    req(arima_fit())
    forecast::forecast(arima_fit(), h = input$h)
  })
  
  output$arima_plot <- renderPlot({
    req(arima_forecast())
    autoplot(arima_forecast()) +
      ggtitle(paste("Prévisions ARIMA –", input$etf_arima)) +
      xlab("Heures") + ylab("Prix estimé") + theme_minimal(base_size = 14)
  })
  
  output$arima_summary <- renderPrint({
    req(arima_fit())
    summary(arima_fit())
  })
}

shinyApp(ui, server)
