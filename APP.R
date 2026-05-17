library(shiny)
library(tidyverse)
library(plotly)
library(scales)
library(lubridate)

# Load Data
df <- read.csv("C:/Users/siphe/Downloads/Future intern projects/clean_data.csv")
df$InvoiceDate <- as.Date(df$InvoiceDate)
df$Month <- format(df$InvoiceDate, "%Y-%m")
df$Revenue <- df$Quantity * df$UnitPrice

# Summary Stats
total_revenue <- sum(df$Revenue, na.rm = TRUE)
total_orders <- n_distinct(df$InvoiceNo)
total_customers <- n_distinct(df$CustomerID)
avg_order <- mean(df$Revenue, na.rm = TRUE)

# UI
ui <- fluidPage(
  
  tags$div(
    style = "background:#2c3e50; padding:20px; margin-bottom:20px;",
    tags$h1("Sales Analysis Dashboard",
            style = "color:white; margin:0; font-size:28px;")
  ),
  
  fluidRow(
    column(3, wellPanel(
      tags$h4("Total Revenue"),
      tags$h2(paste0("£", format(round(total_revenue), big.mark=",")),
              style = "color:#27ae60; margin:0;")
    )),
    column(3, wellPanel(
      tags$h4("Total Orders"),
      tags$h2(format(total_orders, big.mark=","),
              style = "color:#2980b9; margin:0;")
    )),
    column(3, wellPanel(
      tags$h4("Total Customers"),
      tags$h2(format(total_customers, big.mark=","),
              style = "color:#8e44ad; margin:0;")
    )),
    column(3, wellPanel(
      tags$h4("Avg Order Value"),
      tags$h2(paste0("£", format(round(avg_order, 2), big.mark=",")),
              style = "color:#e67e22; margin:0;")
    ))
  ),
  
  fluidRow(
    column(3,
           selectInput("country", "Filter by Country:",
                       choices = c("All", sort(unique(df$Country))),
                       selected = "All")
    )
  ),
  
  fluidRow(
    column(12,
           plotlyOutput("revenue_trend", height = "350px")
    )
  ),
  
  br(),
  
  fluidRow(
    column(6,
           plotlyOutput("top_products", height = "400px")
    ),
    column(6,
           plotlyOutput("by_country", height = "400px")
    )
  )
)

# Server
server <- function(input, output) {
  
  filtered <- reactive({
    if (input$country == "All") df
    else df %>% filter(Country == input$country)
  })
  
  output$revenue_trend <- renderPlotly({
    data <- filtered() %>%
      group_by(Month) %>%
      summarise(Total_Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(data, x = ~Month, y = ~Total_Revenue,
            type = "scatter", mode = "lines+markers",
            line = list(color = "steelblue", width = 2),
            marker = list(color = "steelblue", size = 6)) %>%
      layout(title = "Monthly Revenue Trend",
             xaxis = list(title = "Month", tickangle = -45),
             yaxis = list(title = "Revenue"))
  })
  
  output$top_products <- renderPlotly({
    data <- filtered() %>%
      group_by(Description) %>%
      summarise(Total_Revenue = sum(Revenue, na.rm = TRUE)) %>%
      arrange(desc(Total_Revenue)) %>%
      head(10)
    
    plot_ly(data, x = ~Total_Revenue,
            y = ~reorder(Description, Total_Revenue),
            type = "bar", orientation = "h",
            marker = list(color = "darkorange")) %>%
      layout(title = "Top 10 Products",
             xaxis = list(title = "Revenue"),
             yaxis = list(title = ""))
  })
  
  output$by_country <- renderPlotly({
    data <- df %>%
      group_by(Country) %>%
      summarise(Total_Revenue = sum(Revenue, na.rm = TRUE)) %>%
      arrange(desc(Total_Revenue)) %>%
      head(10)
    
    plot_ly(data, x = ~Total_Revenue,
            y = ~reorder(Country, Total_Revenue),
            type = "bar", orientation = "h",
            marker = list(color = "steelblue")) %>%
      layout(title = "Revenue by Country",
             xaxis = list(title = "Revenue"),
             yaxis = list(title = ""))
  })
}

shinyApp(ui = ui, server = server)