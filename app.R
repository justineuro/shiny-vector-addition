library(shiny)

ui <- fluidPage(
  
  titlePanel("Vector Addition Tool (2D)"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("n_vectors", "Number of vectors:", 
                   min = 2, max = 5, value = 2),
      
      uiOutput("vector_inputs"),
      
      actionButton("compute", "Compute Result")
    ),
    
    mainPanel(
      h3("Summary Table"),
      tableOutput("summary_table"),
      
      h3("Vector Diagram (All vectors from origin)"),
      plotOutput("vector_plot", height = "450px"),
      
      h3("Polygonal Method Sketch (Head-to-Tail)"),
      plotOutput("polygon_plot", height = "450px")
    )
  )
)

server <- function(input, output) {
  
  # Dynamically generate inputs for 2–5 vectors
  output$vector_inputs <- renderUI({
    n <- input$n_vectors
    
    lapply(1:n, function(i) {
      wellPanel(
        h4(paste("Vector", i)),
        textInput(paste0("label_", i), "Label:", paste("V", i)),
        numericInput(paste0("mag_", i), "Magnitude:", value = 1),
        numericInput(paste0("angle_", i), "Angle (degrees from +x axis):", value = 0)
      )
    })
  })
  
  # Compute table and plots
  observeEvent(input$compute, {
    
    n <- input$n_vectors
    
    # Extract vector attributes
    labels <- sapply(1:n, function(i) input[[paste0("label_", i)]])
    magnitudes <- sapply(1:n, function(i) input[[paste0("mag_", i)]])
    angles_deg <- sapply(1:n, function(i) input[[paste0("angle_", i)]])
    angles_rad <- angles_deg * pi / 180
    
    # Components
    horiz <- magnitudes * cos(angles_rad)
    vert  <- magnitudes * sin(angles_rad)
    
    # Resultant components
    R_x <- sum(horiz)
    R_y <- sum(vert)
    R_mag <- sqrt(R_x^2 + R_y^2)
    R_angle <- atan2(R_y, R_x) * 180 / pi
    
    # Summary table
    df <- data.frame(
      Label = c(labels, "Resultant"),
      Magnitude = c(magnitudes, R_mag),
      Angle_deg = c(angles_deg, R_angle),
      Horizontal = c(horiz, R_x),
      Vertical = c(vert, R_y)
    )
    
    output$summary_table <- renderTable(df, digits = 3)
    
    # Plot 1 – All vectors drawn from the origin
    output$vector_plot <- renderPlot({
      plot(0, 0,
           xlab = "X", ylab = "Y", asp = 1, pch = NA,
           xlim = c(min(0, horiz, R_x) - 1, max(0, horiz, R_x) + 1),
           ylim = c(min(0, vert, R_y) - 1, max(0, vert, R_y) + 1),
           main = "Vector Diagram (All from Origin)")
      
      arrows(0, 0, horiz, vert, length = 0.1, col = "blue", lwd = 2)
      text(horiz, vert, labels = labels, pos = 4, col = "blue")
      
      arrows(0, 0, R_x, R_y, length = 0.15, col = "red", lwd = 3)
      text(R_x, R_y, labels = "Resultant", pos = 4, col = "red")
      
      abline(h = 0, v = 0, col = "gray70")
    })
    
    # Plot 2 – Polygonal Head-to-Tail Method
    output$polygon_plot <- renderPlot({
      
      # compute cumulative head positions
      x_coords <- c(0, cumsum(horiz))
      y_coords <- c(0, cumsum(vert))
      
      # ranges
      xmin <- min(0, x_coords, R_x) - 1
      xmax <- max(0, x_coords, R_x) + 1
      ymin <- min(0, y_coords, R_y) - 1
      ymax <- max(0, y_coords, R_y) + 1
      
      plot(0, 0, xlim = c(xmin, xmax), ylim = c(ymin, ymax),
           xlab = "X", ylab = "Y", asp = 1, pch = NA,
           main = "Polygonal Method (Head-to-Tail)")
      
      # Draw each vector head-to-tail
      for(i in 1:n) {
        arrows(x_coords[i], y_coords[i], x_coords[i+1], y_coords[i+1],
               length = 0.1, col = "blue", lwd = 2)
        text(x_coords[i+1], y_coords[i+1], labels = labels[i], pos = 4, col = "blue")
      }
      
      # Resultant from origin to final head
      arrows(0, 0, R_x, R_y, length = 0.15, col = "red", lwd = 3)
      text(R_x, R_y, labels = "Resultant", pos = 4, col = "red")
      
      abline(h = 0, v = 0, col = "gray70")
    })
    
  })
}

shinyApp(ui = ui, server = server)
