library(shiny) # Helps create the app's look and feel
library(shinythemes)
library(dplyr) # Helps organize data
library(arules) # Helps find common item combinations

ui <- fluidPage(
  theme = shinytheme("cerulean"), # How the app should look
  tags$style(HTML("
     body {
       background-color:#f0f8ff ;
     }
   ")),
  titlePanel("Transaction Data Analysis"), # The title of the app
  sidebarLayout(
    sidebarPanel( # The part on the side where options go
      fileInput("file", "Open The File"), # Button to choose a data file
      sliderInput("centers", "Number of clusters:", min = 2, max = 4, value = 3, step = 1), # Slider to control customer groups
      numericInput("support", "Enter Minimum support from 0.001 --> 1:", value = 0.01), # Input for finding common items
      numericInput("confidence", "Enter Minimum confidence from 0.001 --> 1:", value = 0.01), # Another input for finding common items
      actionButton("run", "RUN THE PROGRAM") # Button to start the analysis
    ),
    mainPanel( # The main part where the results are displayed
      fluidRow( # A row for two charts
        column(width = 5, plotOutput("PaymentType_Plot")), # Chart of payment types
        column(width = 5, plotOutput("AgeTotal_Plot")) # Chart of age vs total spend
      ),
      fluidRow( # Another row for two more charts
        column(width = 5, plotOutput("CityTotal_Plot")), # Chart of city spend
        column(width = 5, plotOutput("TotalSpending_Distributions")) # Chart of total spend distribution
      ),
      textOutput("kmeans_text"), # A heading for grouping results
      dataTableOutput("kmeans"),  # Display customer grouping table
      textOutput("association_rules_text"),  # A heading for the common item results
      dataTableOutput("association_rules") # Display the item combinations
    )
  )
)

server <- function(input, output) {
  inFile <- reactiveVal(NULL) # Store the selected file
  
  observeEvent(input$file, { # When a file is selected
    inFile(input$file) # Save the file for later use
  })
  
  observeEvent(input$run, {  # When the "Run" button is clicked
    if (is.null(inFile())) # If no file was chosen, do nothing
      return(NULL)
    
    Data <- read.csv(inFile()$datapath) # Read the data from the file into R
    cleanedData <- unique(Data) # Remove duplicated items
    
    #Data Aggregation: Total spend per customer
    aggregateData <- ungroup(
      summarise(
        group_by(cleanedData, customer),
        totalSpend = sum(total),
        numPurchases = n()
      )
    )
    
    # Visualization
    output$PaymentType_Plot <- renderPlot({ # Creates the payment chart
      x <- table(cleanedData$paymentType) # Count cash and credit
      pie(x, labels = names(x), main = "Compare between credit and cash", col = c("#e6e6fa", "#6495ed")) # Draw a pie chart
    })
    
    output$AgeTotal_Plot <- renderPlot({ # Creates the age vs spend chart
      groupedData <- group_by(cleanedData, age) # Group the data by age
      summariseData <- summarise(groupedData, totalSpend = sum(total)) # Calculate sum of total spend for each age
      plot(summariseData$age, summariseData$totalSpend, main = "Compare between age and sum of total", xlab = "Age", ylab = "Total spending", col = "#6495ed") # Draw plot
    })
    
    output$CityTotal_Plot <- renderPlot({ # Creates the city vs spend chart
      groupData <- group_by(cleanedData, city) # Group the data by city
      summarydata <- summarise(groupData, totalSpend = sum(total)) # Calculate sum of total for each city
      summarydata <- summarydata[order(summarydata$totalSpend, decreasing = TRUE), ] # Order the city
      barplot(height = summarydata$totalSpend, names.arg = summarydata$city, col = "#ffb6c1", main = "Compare between city total spending", xlab = "City", ylab = "Total Spending") # Draw bar plot
    })
    
    output$TotalSpending_Distributions <- renderPlot({ # Creates the total spend chart
      hist(aggregateData$totalSpend, main = "Distributions of total spending", xlab = "Total spending", col = "#e6e6fa") # Draw a histogram
    })
    
    # K-Means
    output$kmeans <- renderDataTable({ # Creates a table for clusters
      kmenResult <- kmeans(aggregateData[, c("totalSpend")], centers = input$centers) # Group customers based on age and total spend
      aggregateData$cluster <- kmenResult$cluster # Add a cluster column to the aggregated data
      aggregateData # Display the table showing each customer and their group
    })
    
    # Association Rules
    split <- strsplit(cleanedData$items, ",") # Separate the items from the items column
    tdata <- as(split, "transactions") # Format items to the format that function needs
    rules <- apriori(tdata, parameter = list(support = input$support, confidence = input$confidence, minlen = 2)) # Find common item sets
    
    output$association_rules <- renderDataTable({ # Creates the rules table
      if (length(rules) == 0) {
        return(NULL) # If no rules, return nothing
      } else {
        rules_df <- as(rules, "data.frame") # Convert rules to a table
        return(rules_df) # Display the table
      }
    })
    
    output$kmeans_text <- renderText({
      " K-MEANS Clustering Result:" # Text to label clustering results
    })
    
    output$association_rules_text <- renderText({
      "Association Rule Mining:" # Text to label rule results
    })
  })
}
shinyApp(ui = ui, server = server)
