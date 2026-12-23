library(shiny)
library(ggplot2)
library(ggExtra)
library(bslib)
library(shinyWidgets)
library(shinyjs)  # NEW

ui <- fluidPage(
  useShinyjs(),  # Enable shinyjs
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = font_google("Poppins"),
    primary = "#FC4E07",
    bg = "#f8f9fa",
    fg = "#212529"
  ),
  
  tags$head(
    tags$style(HTML("
      /* Remove up/down arrows from numeric input */
      input[type=number]::-webkit-inner-spin-button, 
      input[type=number]::-webkit-outer-spin-button { 
        -webkit-appearance: none; 
        margin: 0; 
      }
      input[type=number] {
        -moz-appearance: textfield;
      }
    "))
  ),
  
  tags$script(HTML("
  $(document).on('keydown', function(e) {
    if(e.key === 'Enter' && document.activeElement.id === 'guess') {
      $('#submit_guess').click();
      e.preventDefault();
    }
  });
")),
  
  titlePanel(div("🎯 Guess the Correlation Game", style = "text-align: center;")),
  
  br(),
  
  fluidRow(
    column(
      width = 4,
      actionBttn("simulate", "Simulate", style = "fill", color = "danger", size = "md"),
      br(), br(),
      numericInput("guess", "Enter your guess for the correlation (-1 to 1):", 
                   value = 0, min = -1, max = 1, step = 0.01),
      actionBttn("submit_guess", "Guess", style = "fill", color = "success", size = "md"),
      br(), br(),
      uiOutput("result_ui")
    ),
    
    column(
      width = 8,
      div(
        style = "box-shadow: 0 0 10px rgba(0,0,0,0.1); padding: 10px; background-color: white; border-radius: 8px;",
        plotOutput("scatterPlot", height = "400px")
      )
    )
  ),
  
  hr(),
  h4("Tracking Your Guess Accuracy", style = "text-align:center;"),
  plotOutput("scorePlot", height = "250px"),
  br()
)

server <- function(input, output, session) {
  values <- reactiveValues(
    data = NULL,
    true_cor = NULL,
    scores = numeric(),
    guesses = numeric(),
    trials = 0,
    show_result = FALSE,
    ready_for_guess = FALSE
  )
  
  # Control enabling/disabling buttons based on state
  observe({
    if (values$ready_for_guess) {
      enable("submit_guess")
      disable("simulate")
    } else {
      disable("submit_guess")
      enable("simulate")
    }
  })
  
  # Simulate new data
  observeEvent(input$simulate, {
    n <- sample(50:250, 1)
    true_r <- runif(1, -1, 1)
    
    x <- rnorm(n)
    y <- true_r * scale(x) + sqrt(1 - true_r^2) * rnorm(n)
    y <- as.numeric(scale(y))
    
    values$data <- data.frame(x = x, y = y)
    values$true_cor <- cor(x, y)
    
    values$show_result <- FALSE
    values$ready_for_guess <- TRUE
  })
  
  # Submit guess: calculate difference, update scores, change UI state
  observeEvent(input$submit_guess, {
    req(values$true_cor)
    
    guess <- input$guess
    if (!is.numeric(guess) || !is.finite(guess) || abs(guess) > 1) {
      showNotification("Enter a number between -1 and 1.", type = "error")
      return()
    }
    true_r <- values$true_cor
    diff <- guess - true_r
    
    values$guesses <- c(values$guesses, guess)
    values$scores <- c(values$scores, diff)
    values$trials <- values$trials + 1
    
    values$show_result <- TRUE
    values$ready_for_guess <- FALSE
  })
  
  # Scatter plot with optional linear fit and annotation
  output$scatterPlot <- renderPlot({
    req(values$data)
    
    suppressMessages({
      p <- ggplot(values$data, aes(x = x, y = y)) +
        geom_point(color = "#FC4E07", size = 2.5, alpha = 0.6) +
        theme_bw(base_family = "Poppins") +
        labs(title = "Guess the Correlation", x = "X", y = "Y")
      
      if (values$show_result) {
        p <- p + 
          geom_smooth(method = "lm", se = FALSE, color = "#198754", size = 1.2) +  # green line same as guess btn
          annotate(
            "text",
            x = min(values$data$x),
            y = max(values$data$y),
            label = sprintf("True correlation: %.2f", values$true_cor),
            hjust = 0, vjust = 1,
            size = 5,
            color = "#198754",
            fontface = "bold",
            family = "Poppins"
          )
      }
      
      ggMarginal(p, type = "boxplot", fill = "#FC4E07", alpha = 0.3)
    })
  })

    # Result text output with colored background based on accuracy
  output$result_ui <- renderUI({
    req(values$show_result)
    
    last_guess <- tail(values$guesses, 1)
    true_r <- values$true_cor
    last_diff <- tail(values$scores, 1)
    
    bg_color <- if (abs(last_diff) < 0.1) "#d4edda" else "#fff3cd"
    border_color <- if (abs(last_diff) < 0.1) "#28a745" else "#FC4E07"
    
    div(
      style = sprintf("background-color:%s; padding:10px; border-left:5px solid %s; font-size:16px;", 
                      bg_color, border_color),
      HTML(sprintf(
        "<strong>Your guess:</strong> %.2f<br>
         <strong>True correlation:</strong> %.2f<br>
         <strong>Difference:</strong> %.2f",
        last_guess, true_r, last_diff
      ))
    )
  })
  
  # Score tracking plot with colors and symmetric y-scale
  output$scorePlot <- renderPlot({
    req(values$trials > 0)
    
    df <- data.frame(
      Trial = seq_along(values$scores),
      Difference = values$scores
    )
    
    max_abs <- max(abs(df$Difference), na.rm = TRUE)
    y_lim <- c(-1, 1) * ceiling(max_abs * 10) / 10  # Round up to nearest 0.1 for symmetry
    
    ggplot(df, aes(x = Trial, y = Difference)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#198754", size = 1) +  # Green zero line
      {
        if (nrow(df) > 1) geom_line(color = "#FC4E07", size = 1) else NULL
      } +
      geom_point(color = "#FC4E07", size = 3) +
      scale_x_continuous(breaks = 1:nrow(df)) +
      ylim(y_lim) +
      theme_minimal(base_family = "Poppins") +
      labs(x = "Trial", y = "Guess - True Correlation")
  })
}

shinyApp(ui = ui, server = server)
