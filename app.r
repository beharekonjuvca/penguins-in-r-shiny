library(shiny)
library(palmerpenguins)
library(ggplot2)
library(plotly)
library(DT)

penguins <- na.omit(penguins)

ui <- fluidPage(
  titlePanel("Palmer Penguins Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput("species", "Species", 
                  choices = c("All", unique(as.character(penguins$species))), 
                  selected = "All"),
      selectInput("island", "Island",
                  choices = c("All", unique(as.character(penguins$island))),
                  selected = "All"),
      sliderInput("bill_len", "Bill length (mm)", 
                  min = floor(min(penguins$bill_length_mm, na.rm=TRUE)),
                  max = ceiling(max(penguins$bill_length_mm, na.rm=TRUE)),
                  value = range(penguins$bill_length_mm, na.rm=TRUE)),
      sliderInput("bill_dep", "Bill depth (mm)", 
                  min = floor(min(penguins$bill_depth_mm, na.rm=TRUE)),
                  max = ceiling(max(penguins$bill_depth_mm, na.rm=TRUE)),
                  value = range(penguins$bill_depth_mm, na.rm=TRUE)),
      downloadButton("download", "Download filtered CSV")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Scatter",
                 plotlyOutput("scatter", height = 420),
                 verbatimTextOutput("summary")
        ),
        tabPanel("Boxplot", plotlyOutput("boxplot", height = 420)),
        tabPanel("Table", DTOutput("table"))
      ),
      br(),
      tags$small(HTML(
        'Data: <a href="https://cran.r-project.org/web/packages/palmerpenguins/index.html" target="_blank">palmerpenguins (CRAN)</a>'
      ))
    )
  )
)

server <- function(input, output, session) {
  filtered <- reactive({
    df <- penguins
    if (input$species != "All") df <- df[df$species == input$species, ]
    if (input$island  != "All") df <- df[df$island  == input$island, ]
    df <- df[df$bill_length_mm >= input$bill_len[1] & df$bill_length_mm <= input$bill_len[2], ]
    df <- df[df$bill_depth_mm  >= input$bill_dep[1] & df$bill_depth_mm  <= input$bill_dep[2], ]
    df
  })
  
  output$scatter <- renderPlotly({
    p <- ggplot(filtered(), aes(bill_length_mm, bill_depth_mm,
                                color = species, text = paste0(
                                  "Species: ", species,
                                  "<br>Island: ", island,
                                  "<br>Bill L/D: ", bill_length_mm, "/", bill_depth_mm,
                                  "<br>Flipper: ", flipper_length_mm, " mm",
                                  "<br>Body mass: ", body_mass_g, " g"))) +
      geom_point(alpha = 0.8, size = 2) +
      labs(x = "Bill length (mm)", y = "Bill depth (mm)", color = "Species") +
      theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  
  output$boxplot <- renderPlotly({
    p2 <- ggplot(filtered(), aes(species, body_mass_g, fill = species)) +
      geom_boxplot(alpha = 0.8) +
      labs(x = NULL, y = "Body mass (g)") +
      theme_minimal() +
      theme(legend.position = "none")
    ggplotly(p2)
  })
  
  output$table <- renderDT({
    datatable(filtered(), options = list(pageLength = 8), filter = "top")
  })
  
  output$summary <- renderPrint({
    df <- filtered()
    list(
      n_rows = nrow(df),
      by_species = aggregate(body_mass_g ~ species, df, function(x) c(n=length(x), mean=round(mean(x),1)))
    )
  })
  
  output$download <- downloadHandler(
    filename = function() paste0("penguins_filtered_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
