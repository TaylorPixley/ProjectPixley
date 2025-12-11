library(shiny)
library(ProjectPixley)

ui <- fluidPage(
  titlePanel("Madison Socioeconomic PCA Explorer"),

  sidebarLayout(
    sidebarPanel(
      checkboxInput(
        "scale",
        label = "Standardize variables (use correlation matrix)",
        value = TRUE
      ),
      sliderInput(
        "ncomp",
        label = "Number of principal components to display",
        min = 1,
        max = 5,
        value = 2,
        step = 1
      ),
      helpText(
        "This app uses the madisonSocio dataset.",
        "You can explore the scree plot, variance explained, and loadings."
      )
    ),

    mainPanel(
      tabsetPanel(
        tabPanel("Scree plot", plotOutput("screePlot")),
        tabPanel("Variance explained", tableOutput("varTable")),
        tabPanel("Loadings", tableOutput("loadingsTable")),
        tabPanel("Scores plot", plotOutput("scorePlot"))
      )
    )
  )
)

server <- function(input, output, session) {

  # Reactive PCA fit
  pca_fit <- reactive({
    data("madisonSocio", package = "ProjectPixley")
    prcomp(madisonSocio, scale. = input$scale)
  })

  # Scree plot
  output$screePlot <- renderPlot({
    fit <- pca_fit()
    eig <- fit$sdev^2
    plot(
      seq_along(eig),
      eig,
      type = "b",
      xlab = "Component",
      ylab = "Eigenvalue",
      main = "Scree plot for Madison PCA"
    )
  })

  # Table of variance explained
  output$varTable <- renderTable({
    fit <- pca_fit()
    eig <- fit$sdev^2
    prop <- eig / sum(eig)
    cumprop <- cumsum(prop)
    data.frame(
      Component = seq_along(eig),
      Eigenvalue = round(eig, 3),
      Proportion = round(prop, 3),
      Cumulative = round(cumprop, 3)
    )
  })

  # Loadings table (first k components)
  output$loadingsTable <- renderTable({
    fit <- pca_fit()
    k <- input$ncomp
    load <- fit$rotation[, 1:k, drop = FALSE]
    round(load, 3)
  }, rownames = TRUE)

  # Scores plot for first two components
  output$scorePlot <- renderPlot({
    fit <- pca_fit()
    scores <- fit$x

    if (ncol(scores) < 2) {
      plot(0, 0, type = "n",
           xlab = "", ylab = "",
           main = "Need at least 2 components for a score plot")
      return(invisible())
    }

    plot(
      scores[, 1],
      scores[, 2],
      xlab = "PC1 scores",
      ylab = "PC2 scores",
      main = "Scores on first two principal components"
    )
    abline(h = 0, v = 0, lty = 2)
  })
}

shinyApp(ui, server)
