# ----------------------------------------------------------------------
# Program: CS5200 - Practicum 1 - Part D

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
library(DBI)
library(RMySQL)


connectToDatabase <- function(host, username, password, db_name, port) {
  conn <- dbConnect(RMySQL::MySQL(), dbname = db_name, host = host, user = username, password = password, port = 12356)
  return(conn)
}

# method to drop all tables
dropAllTables <- function(conn) {
  tables <- c(
    "PartyMembers",
    "Visits",
    "Meals",
    "Payments",
    "LoyaltyCustomers",
    "ServerRestaurants",
    "Servers",
    "Restaurants"
  )
  for (table in tables) {
    q = paste("DROP TABLE IF EXISTS", table)
    dbExecute(conn, q)
    cat("Dropped", table, "table.\n")
  }
}

main <- function() {
  host <- "mysql-cs5200-particum-1.d.aivencloud.com"
  username <- "avnadmin"
  password <- "REDACTED"
  db_name <- "newdb"
  port <- 12356
  conn <- connectToDatabase(host, username, password, db_name, port)
  
  # check if connection is established
  if (dbIsValid(conn)) {
    print("connection established...newdb")
  }
  
  # drop all tables
  dropAllTables(conn)
  
  dbDisconnect(conn);
  
}
main()

