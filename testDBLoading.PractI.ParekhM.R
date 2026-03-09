# ----------------------------------------------------------------------
# Program: CS5200 - Practicum 1 - Part F  

# Author: Parekh Mahip

# Date: March 4th, 2025

# Semester: 1

# ----------------------------------------------------------------------
if (!requireNamespace("RMySQL", quietly = TRUE)) {
  install.packages("RMySQL")
}
if (!requireNamespace("DBI", quietly = TRUE)) {
  install.packages("DBI")
}
if (!requireNamespace("testthat", quietly = TRUE)) {
  install.packages("testthat")
}
library(RMySQL)
library(DBI)
library(testthat)
connectToDatabase <- function(host, username, password, db_name, port) {
  conn <- dbConnect(RMySQL::MySQL(), dbname = db_name, host = host, user = username, password = password, port = 12356)
  return(conn)
}

# method to compute values from df
computeDfValues <- function(df) {
  # count the number of unique restaurants, customers, servers, and visits
  unique_restaurants <- unique(df[["Restaurant"]])
  count_unique_restaurants <- length(unique_restaurants)

  # using filter - df[[item]][<filter>], we can filter out empty strings
  unique_customers <- unique(df[["CustomerName"]][df[["CustomerName"]] != ""])
  count_unique_customers <- length(unique_customers)

  ################
  # There are a pair of two servers who share the same name. to avoid them, i had to filter out
  ################
  filtered_df <- df[!is.na(df$ServerEmpID) & df$ServerEmpID != "N/A", ]
  unique_servers <- unique(filtered_df[c("ServerName", "ServerEmpID")])
  count_unique_servers <- nrow(unique_servers)

  unique_visits <- unique(df[["VisitID"]])
  count_unique_visits <- length(unique_visits)

  # Sum up the total amount spent on food, alcohol, and tips in the CSV
  total_food_spent <- sum(df[["FoodBill"]], na.rm = TRUE)
  total_alcohol_spent <- sum(df[["AlcoholBill"]], na.rm = TRUE)
  total_tips <- sum(df[["TipAmount"]], na.rm = TRUE)


  return(list(count_unique_restaurants, count_unique_customers, count_unique_servers, count_unique_visits,
              total_food_spent, total_alcohol_spent, total_tips))
  
}

# method to calculate values from database
computeDbValues <- function(conn) {
  count_unique_restaurants <- dbGetQuery(conn, "
                                   SELECT COUNT(*) FROM Restaurants")
  count_unique_customers <- dbGetQuery(conn, "
                                       SELECT COUNT(*) FROM LoyaltyCustomers")

  count_unique_servers <- dbGetQuery(conn, "
                                     SELECT COUNT(*) FROM Servers")

  count_unique_visits <- dbGetQuery(conn, "
                                    SELECT COUNT(*) FROM Visits")

  total_food_spent <- dbGetQuery(conn, "
                                SELECT SUM(FoodBill) FROM Visits")
  
  total_tips <- dbGetQuery(conn, "
                          SELECT SUM(TipAmount) FROM Visits")
  
  total_alcohol_spent <- dbGetQuery(conn, "
                                   SELECT SUM(AlcoholBill) FROM Visits")
  
  return(list(count_unique_restaurants, count_unique_customers, count_unique_servers, count_unique_visits,
              total_food_spent, total_alcohol_spent, total_tips))
 
}

# tests for comparing values from dataframe and mysql database.
test_comparison <- function(df_metrics, db_metrics) {
  # unique restaurants
  # unique customers
  # unique servers
  # unique visits
  
  print("Comparing count of unique restaurants")
  test_that("Restaurant count matches", {
    expect_equal(df_metrics$count_unique_restaurants, db_metrics$count_unique_restaurants, 
                 info = "Mismatch in unique restaurant count")
  })
  
  print("Comparing count of unique customers")
  test_that("Customer count matches", {
    expect_equal(df_metrics$count_unique_customers, db_metrics$count_unique_customers, 
                 info = "Mismatch in unique customer count")
  })
  
  print("Comparing count of unique servers")
  test_that("Server count matches", {
    expect_equal(df_metrics$unique_servers, db_metrics$count_unique_servers, 
                 info = "Mismatch in unique server count")
  })
  
  print("Comparing count of unique visits")
  test_that("Visit count matches", {
    expect_equal(df_metrics$total_visits, db_metrics$total_visits, 
                 info = "Mismatch in total visit count")
  })
  
  print("Comparing sum of food bill")
  test_that("Food bill total matches", {
    expect_equal(df_metrics$total_food_spent, db_metrics$total_food_spent, 
                 info = "Mismatch in total food bill amount")
  })
  
  print("Comparing sum of alcohol bill")
  test_that("Alcohol bill total matches", {
    expect_equal(df_metrics$total_alcohol_spent, db_metrics$total_alcohol_spent, 
                 info = "Mismatch in total alcohol bill amount")
  })
  
  print("Comparing sum of total tip")
  test_that("Tip amount total matches", {
    expect_equal(df_metrics$total_tips_spent, db_metrics$total_tips_spent, 
                 info = "Mismatch in total tip amount")
  })
  
  print("All tests completed.")
  # total food bill
  # total tip
  # total alcohol bill
}

main <- function() {
  # load data from csv to dataframe
  data_url = "https://s3.us-east-2.amazonaws.com/artificium.us/datasets/restaurant-visits-139874.csv"
  tmp_datafile = "restaurant-visits-short.csv"
  df.orig = read.csv(
    tmp_datafile,
    header = T,
    stringsAsFactors = FALSE
  )
  
  host <- "mysql-cs5200-particum-1.d.aivencloud.com"
  username <- "avnadmin"
  password <- "REDACTED"
  db_name <- "defaultdb"
  port <- 12356
  conn <- connectToDatabase(host, username, password, db_name, port)
  
  # dbservers <- dbGetQuery(conn, "SELECT ServerName from Servers")
  # message(dbservers)
  # print("####")
  # dfservers <- list(df.orig[["ServerName"]][match(unique(df.orig[["ServerEmpID"]]), df.orig[["ServerEmpID"]])])
  # message(dfservers)
  # 
  # print("#####")
  # print(dbGetQuery(conn, "SELECT COUNT(DISTINCT ServerEmpID) FROM Servers"))
  # 
  
  # # check if connection is established
  if (dbIsValid(conn)) {
    print("connection established...")

    # compute values from df
    df_values <- computeDfValues(df.orig)

    # compute values from db
    db_values <- computeDbValues(conn)
    
    # test both values 
    test_comparison(df_values, db_values)

    dbDisconnect(conn)
  }
}

main()

