library(shiny)
library(DBI)
library(RMySQL)
library(ggplot2)

# -------------------------------
# DATABASE CONNECTION
# -------------------------------
con <- dbConnect(
  MySQL(),
  dbname = "warehouse",
  host = "localhost",
  user = "root",
  password = "Root@123"
)

# -------------------------------
# UI
# -------------------------------
ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      body { background-color: #f5f7fa; }
      .box {
        background: white;
        padding: 15px;
        border-radius: 10px;
        box-shadow: 2px 2px 10px #ccc;
        margin-bottom: 15px;
      }
      .title {
        color: #2c3e50;
        font-weight: bold;
      }
    "))
  ),
  
  titlePanel("📦 Warehouse Inventory Dashboard"),
  
  tabsetPanel(
    
    # -------- DASHBOARD --------
    tabPanel("Dashboard",
             
             div(class="box",
                 h3("⚠ Low Stock Alert", class="title"),
                 uiOutput("alert_msg")
             ),
             
             div(class="box",
                 h3("📊 Stock Table", class="title"),
                 tableOutput("stock_table")
             ),
             
             div(class="box",
                 h3("📈 Top Products", class="title"),
                 plotOutput("stock_plot")
             )
    ),
    
    # -------- ORDER --------
    tabPanel("Order Processing",
             
             div(class="box",
                 h3("🛒 Place Order", class="title"),
                 
                 textInput("pname", "Product Name"),
                 numericInput("qty", "Quantity", 1),
                 
                 actionButton("order", "Place Order", 
                              style="background-color:#3498db;color:white"),
                 
                 br(), br(),
                 textOutput("order_msg")
             )
    ),
    
    # -------- ADD PRODUCT --------
    tabPanel("Add Product",
             
             div(class="box",
                 h3("➕ Add New Product", class="title"),
                 
                 numericInput("new_id", "Product ID", value = NA),
                 textInput("new_name", "Product Name"),
                 numericInput("new_qty", "Quantity", 0),
                 
                 actionButton("add_btn", "Add Product",
                              style="background-color:#27ae60;color:white"),
                 
                 br(), br(),
                 textOutput("add_msg")
             )
    ),
    
    # -------- LOW STOCK --------
    tabPanel("Low Stock",
             
             div(class="box",
                 h3("⚠ Low Stock Items", class="title"),
                 tableOutput("low_table")
             ),
             
             div(class="box",
                 plotOutput("low_plot")
             )
    )
  )
)

# -------------------------------
# SERVER (same logic)
# -------------------------------
server <- function(input, output, session){
  
  trigger <- reactiveVal(0)
  
  observe({
    invalidateLater(5000, session)
    
    low <- dbGetQuery(con, "
      SELECT name FROM products WHERE quantity < 20
    ")
    
    if(nrow(low) > 0){
      showNotification(
        paste("⚠ Low stock:", paste(low$name, collapse = ", ")),
        type = "error",
        duration = 5
      )
    }
  })
  
  stock_data <- reactive({
    trigger()
    dbGetQuery(con, "SELECT * FROM products")
  })
  
  output$stock_table <- renderTable({
    stock_data()
  })
  
  output$stock_plot <- renderPlot({
    data <- dbGetQuery(con, "
      SELECT name, quantity 
      FROM products 
      ORDER BY quantity DESC LIMIT 10
    ")
    
    ggplot(data, aes(x = reorder(name, quantity), y = quantity)) +
      geom_bar(stat = "identity", fill = "#3498db") +
      coord_flip()
  })
  
  output$alert_msg <- renderUI({
    low <- dbGetQuery(con, "
      SELECT name FROM products WHERE quantity < 20
    ")
    
    if(nrow(low) > 0){
      tags$h4(style = "color:red;",
              paste("⚠ Low Stock:", paste(low$name, collapse = ", ")))
    } else {
      tags$h4(style = "color:green;", "Stock levels are good")
    }
  })
  
  output$order_msg <- renderText({ "" })
  
  observeEvent(input$order, {
    
    result <- dbGetQuery(con, paste0(
      "SELECT * FROM products WHERE name LIKE '%", input$pname, "%'"
    ))
    
    if(nrow(result) == 0){
      output$order_msg <- renderText("Product not found!")
      return()
    }
    
    pid <- result$product_id[1]
    available <- result$quantity[1]
    
    if(available >= input$qty){
      
      dbExecute(con, paste0(
        "UPDATE products SET quantity = quantity - ",
        input$qty, " WHERE product_id = ", pid
      ))
      
      dbExecute(con, paste0(
        "INSERT INTO transactions (product_id, type, quantity) VALUES (",
        pid, ", 'OUT', ", input$qty, ")"
      ))
      
      output$order_msg <- renderText("✅ Order successful!")
      trigger(trigger() + 1)
      
    } else {
      output$order_msg <- renderText("❌ Not enough stock!")
    }
  })
  
  output$add_msg <- renderText({ "" })
  
  observeEvent(input$add_btn, {
    
    existing <- dbGetQuery(con, paste0(
      "SELECT * FROM products WHERE product_id = ", input$new_id
    ))
    
    if(nrow(existing) > 0){
      output$add_msg <- renderText("❌ Product ID exists!")
      return()
    }
    
    dbExecute(con, paste0(
      "INSERT INTO products VALUES (",
      input$new_id, ", '", input$new_name, "', ", input$new_qty, ")"
    ))
    
    output$add_msg <- renderText("✅ Product added!")
    trigger(trigger() + 1)
  })
  
  output$low_table <- renderTable({
    dbGetQuery(con, "SELECT * FROM products WHERE quantity < 20")
  })
  
  output$low_plot <- renderPlot({
    data <- dbGetQuery(con, "
      SELECT name, quantity 
      FROM products WHERE quantity < 20
    ")
    
    ggplot(data, aes(x = reorder(name, quantity), y = quantity)) +
      geom_bar(stat = "identity", fill = "#e74c3c") +
      coord_flip()
  })
}

shinyApp(ui = ui, server = server)