library(shiny)
library(pwr)
library(ggplot2)
library(shiny)
library(shinythemes)

# Define UI for application that draws a histogram
ui <- shinyUI(fluidPage(theme = shinytheme('flatly'),
  
  # Application title
  title = "P-Values Distribution",
  
  # siderbar inputs
  sidebarLayout(
    sidebarPanel(
      numericInput('nSims',
                   'Number of Simulations:',
                   min = 10,
                   max = 1e5,
                   value = 1e4, 
                   step = 10),
      numericInput('n',
                   'Enter the sample size:',
                   min = 4,
                   max = 100000,
                   value = 26,
                   step = 1),
      numericInput('M',
                   'Enter the mean difference:',
                   min = 0,
                   value = 6,
                   step  = 1
      ),
      numericInput('s',
                  'Enter the sd of the sample:',
                  min = 1,
                  value = 15,
                  step  = 1
      ),
      numericInput('alpha_level',
                  'Enter the alpha level (Type I error rate):',
                  min = 0.00000001,
                  max = 0.99999999,
                  value = 0.05,
                  step  = 0.001
                  ),
      sliderInput('bars',
                  'Set the number of bars for the histogram:',
                  min = 20,
                  max = 100,
                  value = 20,
                  step  = 10
      ),
      checkboxInput('zoom',
                  'Zoom graph to the p < 0.05 area.',
                  value = F
      )
      ,br()
      ),
    # Show a plot of the generated distribution
    mainPanel(
      br(),
       plotOutput("distPlot"),
      br(),
      textOutput("text1"),

  ))
))

server <- shinyServer(function(input, output) {
  output$distPlot <- renderPlot({
    sims <- input$nSims
    M    <- input$M
    SD   <- input$s
    a    <- input$alpha_level
    bars <- input$bars
    n    <- input$n
    validate(
      need(is.numeric(sims) && is.finite(sims) && sims >= 1 && sims <= 1e5, "Enter a number of simulations between 1 and 100000."),
      need(is.numeric(n) && is.finite(n) && n >= 2 && n <= 1e5, "Enter a sample size between 2 and 100000."),
      need(sims * n <= 1e8, "This combination of simulations and sample size takes too long. Lower one of the two."),
      need(is.numeric(M) && is.finite(M), "Enter a mean."),
      need(is.numeric(SD) && is.finite(SD) && SD > 0, "Enter a standard deviation larger than 0."),
      need(is.numeric(a) && is.finite(a) && a > 0 && a < 1, "Enter an alpha level between 0 and 1.")
    )
    p    <- numeric(sims) #set up empty variable to store all simulated p-values
    #Run simulation
    for(i in 1:sims){ #for each simulated experiment
      x<-rnorm(n = n, mean = M, sd = SD) #Simulate data with specified mean, standard deviation, and sample size
      z<-t.test(x, mu=0,conf.level = 1 - a) #perform the t-test against mu (set to value you want to test against)
      p[i]<-z$p.value #get the p-value and store it
    }
    
    #Check power by summing significant p-values and dividing by number of simulations
    x <- sum((p < a)/sims) #power
    #Calculate power formally by power analysis
    power<-pwr.t.test(d=(M)/SD, n=n,sig.level= a,type="one.sample",alternative="two.sided")$power 
    #determines M when power > 0. When power = 0, will set  M = 100.
    z <- input$zoom
    x_max <- 1
    y_max <- sims
    labels  <- seq(0,1,0.1)
    if( z ){
      x_max<-0.05
      y_max<-sims/5
      labels <- seq(0,1,0.01)
    }
    g <- ggplot(data = as.data.frame(p),aes(p))
    g <- g + geom_histogram(binwidth=1/bars,fill=rgb(1, 0, 0,0.5),col='black',boundary=0)
    g <- g + xlab('p-values') + ylab('Frequency of p-values')
    g <- g + coord_cartesian(xlim=c(0,x_max),ylim=c(0,y_max)) + theme_minimal(base_size = 18)
    g <- g + ggtitle(paste("P-value distribution for ",format(power*100, digits=3),"% power.",sep=""))
    g <- g + geom_hline(aes(yintercept = (a)*y_max), lwd = 1.2, lty = 2, show.legend = T) + theme(plot.title = element_text(hjust = 0.5), legend.title=element_blank(), legend.position = "top") 
    
    output$text1    <- renderText(
      paste('This code simulates one-sample two-sided t-tests where data generated from a sample with a specified mean and sd which is tested against the population mean of 0. The p-value distribution of the p-values is plotted. The power we get from the simulation is',toString(100*x),'%. The theoretical power is written in 
the title of the plot. The dashed line is the expected distribution of p-values if the null hypothesis was true.',sep = ' ')
    )
    g
    
    
  })
  
})

shinyApp(ui, server)

