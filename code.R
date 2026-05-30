# -------------------------------
# LIBRARIES
# -------------------------------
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
# ADD PRODUCT
# -------------------------------
add_product <- function(){
  
  id <- as.numeric(readline("Enter Product ID: "))
  name <- readline("Enter Product Name: ")
  qty <- as.numeric(readline("Enter Quantity: "))
  
  existing <- dbGetQuery(con, paste0(
    "SELECT * FROM products WHERE product_id = ", id
  ))
  
  if(nrow(existing) > 0){
    print("Product ID already exists!")
  } else {
    dbExecute(con, paste0(
      "INSERT INTO products VALUES (",
      id, ", '", name, "', ", qty, ")"
    ))
    print("Product added successfully!")
  }
}

# -------------------------------
# STOCK IN
# -------------------------------
stock_in <- function(){
  
  pid <- as.numeric(readline("Enter Product ID: "))
  qty <- as.numeric(readline("Enter Quantity to ADD: "))
  
  dbExecute(con, paste0(
    "UPDATE products SET quantity = quantity + ",
    qty, " WHERE product_id = ", pid
  ))
  
  print("Stock updated (IN)")
}

# -------------------------------
# STOCK OUT (internal use)
# -------------------------------
stock_out <- function(pid, qty){
  
  current <- dbGetQuery(con, paste0(
    "SELECT quantity FROM products WHERE product_id = ", pid
  ))
  
  if(nrow(current) == 0){
    print("Product not found!")
    return(FALSE)
  }
  
  if(current$quantity >= qty){
    dbExecute(con, paste0(
      "UPDATE products SET quantity = quantity - ",
      qty, " WHERE product_id = ", pid
    ))
    print("Stock updated (OUT)")
    return(TRUE)
  } else {
    print("Not enough stock!")
    return(FALSE)
  }
}

# -------------------------------
# VIEW STOCK
# -------------------------------
view_stock <- function(){
  print(dbGetQuery(con, "SELECT * FROM products"))
}

# -------------------------------
# ORDER SYSTEM (NAME BASED)
# -------------------------------
process_order <- function(){
  
  pname <- readline("Enter Product Name: ")
  order_qty <- as.numeric(readline("Enter Order Quantity: "))
  
  result <- dbGetQuery(con, paste0(
    "SELECT * FROM products WHERE name LIKE '%", pname, "%'"
  ))
  
  if(nrow(result) == 0){
    print("Product not found!")
    return()
  }
  
  if(nrow(result) > 1){
    print("Multiple products found:")
    print(result)
    
    pid <- as.numeric(readline("Enter Product ID from above list: "))
    
    result <- result[result$product_id == pid, ]
    
    if(nrow(result) == 0){
      print("Invalid selection!")
      return()
    }
  }
  
  pid <- result$product_id
  available <- result$quantity
  
  cat("Selected Product:", result$name, "\n")
  cat("Available:", available, "\n")
  cat("Requested:", order_qty, "\n")
  
  if(available >= order_qty){
    
    choice <- readline("Accept order? (yes/no): ")
    
    if(choice == "yes"){
      
      success <- stock_out(pid, order_qty)
      
      if(success){
        dbExecute(con, paste0(
          "INSERT INTO transactions (product_id, type, quantity) VALUES (",
          pid, ", 'OUT', ", order_qty, ")"
        ))
        
        print("Order completed!")
      }
      
    } else {
      print("Order cancelled")
    }
    
  } else {
    print("Order rejected (insufficient stock)")
  }
}

# -------------------------------
# STOCK REPORT (TABLE + GRAPH)
# -------------------------------
stock_report_visual <- function(){
  
  data <- dbGetQuery(con, "
    SELECT product_id, name, quantity 
    FROM products
  ")
  
  print("TABULAR REPORT:")
  print(data)
  
  p <- ggplot(data, aes(x = name, y = quantity)) +
    geom_bar(stat = "identity") +
    theme(axis.text.x = element_text(angle = 90)) +
    ggtitle("Stock Report")
  
  print(p)
}

# -------------------------------
# LOW STOCK REPORT
# -------------------------------
low_stock_visual <- function(){
  
  data <- dbGetQuery(con, "
    SELECT product_id, name, quantity 
    FROM products WHERE quantity < 20
  ")
  
  print("LOW STOCK TABLE:")
  print(data)
  
  p <- ggplot(data, aes(x = name, y = quantity)) +
    geom_bar(stat = "identity") +
    theme(axis.text.x = element_text(angle = 90)) +
    ggtitle("Low Stock Alert")
  
  print(p)
}

# -------------------------------
# MENU SYSTEM (RENAMED FIX)
# -------------------------------
warehouse_menu <- function(){
  
  repeat{
    cat("\n----- Warehouse System Menu -----\n")
    cat("1. View Stock\n")
    cat("2. Add Product\n")
    cat("3. Stock In\n")
    cat("4. Process Order\n")
    cat("5. Stock Report\n")
    cat("6. Low Stock Report\n")
    cat("7. Exit\n")
    
    choice <- as.numeric(readline("Enter your choice: "))
    
    if(choice == 1){
      view_stock()
    } else if(choice == 2){
      add_product()
    } else if(choice == 3){
      stock_in()
    } else if(choice == 4){
      process_order()
    } else if(choice == 5){
      stock_report_visual()
    } else if(choice == 6){
      low_stock_visual()
    } else if(choice == 7){
      print("Exiting system...")
      break
    } else {
      print("Invalid choice!")
    }
  }
}

# -------------------------------
# RUN PROJECT
# -------------------------------
warehouse_menu()