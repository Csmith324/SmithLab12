#' @importFrom stats pnorm qnorm quantile
#' @importFrom shiny reactive renderPlot renderPrint renderTable req

library(shiny)

mylambda <- function(iter = 10000, y, alpha = 0.05) {
  n <- length(y)
  sam <- sample(y, size = n * iter, replace = TRUE)
  mat <- matrix(sam, nrow = n, ncol = iter)

  ybar <- colMeans(mat)
  xstat1 <- -n * (ybar^2) / 2
  xstat2 <- ybar

  loglamcut <- quantile(xstat1, probs = alpha)
  ybarcut <- quantile(xstat2, probs = 1 - alpha)
  ybarcutest <- sqrt(-2 * loglamcut / n)

  list(xstat1 = xstat1, xstat2 = xstat2,
       loglamcut = loglamcut, ybarcut = ybarcut,
       sam = sam, mat = mat,
       ybarcutest = ybarcutest)
}

ui <- fluidPage(
  titlePanel("Bootstrap Simulation of log(lambda) and Ybar"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("alpha", "Alpha Level (alpha):", min = 0.01, max = 0.20, value = 0.05, step = 0.01)
    ),
    mainPanel(
      plotOutput("loglambdaPlot"),
      plotOutput("ybarPlot"),
      verbatimTextOutput("cutoffs")
    )
  )
)

server <- function(input, output) {
  y <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)

  sim <- reactive({
    mylambda(iter = 10000, y = y, alpha = input$alpha)
  })

  output$loglambdaPlot <- renderPlot({
    x <- sim()
    hist1 <- hist(x$xstat1, plot = FALSE, breaks = 20)
    denscolor1 <- rgb(colorRamp(c("black", "yellow"))(hist1$density / max(hist1$density)), maxColorValue = 255)
    plot(hist1, col = denscolor1, freq = FALSE,
         main = "Distribution of log(lambda)", xlab = "log(lambda)")
    abline(v = x$loglamcut, col = "blue", lwd = 2)
  })

  output$ybarPlot <- renderPlot({
    x <- sim()
    hist2 <- hist(x$xstat2, plot = FALSE, breaks = 20)
    denscolor2 <- rgb(colorRamp(c("black", "yellow"))(hist2$density / max(hist2$density)), maxColorValue = 255)
    plot(hist2, col = denscolor2, freq = FALSE,
         main = "Distribution of Ybar", xlab = "Ybar")
    abline(v = x$ybarcut, col = "blue", lwd = 2)
  })

  output$cutoffs <- renderPrint({
    x <- sim()
    list(
      loglamcut = x$loglamcut,
      ybarcut = x$ybarcut,
      ybarcutest = x$ybarcutest
    )
  })
}

shinyApp(ui = ui, server = server)
