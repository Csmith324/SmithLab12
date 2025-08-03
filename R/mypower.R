#' @importFrom stats pnorm qnorm quantile
#' @importFrom shiny reactive renderPlot renderPrint renderTable req

library(shiny)

ui <- fluidPage(
  titlePanel("mypower(): Power Function Explorer"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("n", "Sample size (n):", min = 1, max = 30, value = 10),
      numericInput("delta", "Delta (effect size):", value = 2),
      numericInput("sigma", "Sigma (standard deviation):", value = 2),
      sliderInput("alpha", "Alpha level:", min = 0.01, max = 0.2, value = 0.05, step = 0.01)
    ),
    mainPanel(
      plotOutput("powerPlot", click = "plot_click"),
      tableOutput("click_power"),
      verbatimTextOutput("results")
    )
  )
)

server <- function(input, output) {

  power_data <- reactive({
    z_crit <- qnorm(1 - input$alpha / 2)
    n_seq <- 1:30
    power_seq <- sapply(n_seq, function(x) {
      term <- (input$delta * sqrt(x)) / input$sigma
      pnorm(-z_crit + term) + pnorm(-z_crit - term)
    })
    data.frame(n = n_seq, power = power_seq)
  })

  output$powerPlot <- renderPlot({
    df <- power_data()
    plot(df$n, df$power, type = "l", lwd = 2,
         xlab = "Sample size (n)", ylab = "Power",
         main = paste0("Power vs Sample Size (alpha = ", input$alpha, ")"),
         ylim = c(0, 1))
  })

  output$click_power <- renderTable({
    req(input$plot_click)
    df <- power_data()
    click_x <- round(input$plot_click$x)
    if (click_x %in% df$n) {
      clicked_power <- round(df$power[df$n == click_x], 4)
      data.frame(SampleSize = click_x, Power = clicked_power)
    }
  })

  output$results <- renderPrint({
    term <- (input$delta * sqrt(input$n)) / input$sigma
    z_crit <- qnorm(1 - input$alpha / 2)
    power <- pnorm(-z_crit + term) + pnorm(-z_crit - term)
    beta <- 1 - power

    list(
      power = power,
      beta = beta,
      n = input$n,
      delta = input$delta,
      sigma = input$sigma,
      alpha = input$alpha
    )
  })
}

shinyApp(ui, server)
