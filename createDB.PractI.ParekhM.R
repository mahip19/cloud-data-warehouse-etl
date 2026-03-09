# ----------------------------------------------------------------------
# Program: CS5200 - Practicum 1 - Part C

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

connectToDatabase <- function(host, username, password, db_name, port) {
  conn <- dbConnect(RMySQL::MySQL(), dbname = db_name, host = host, user = username, password = password, port = 12356)
  return(conn)
}

executeQuery <- function(conn, query) {
  tryCatch({
    dbExecute(conn, query)
    cat("Successful execution.\n")
  }, error = function(e) {
    cat("Error executing:", query, "\n")
    cat("Error message:", e$message, "\n")
  })
}

# method to create Restaurants Table
createRestaurantsTable <- function(conn) {
  query <- "
  CREATE TABLE IF NOT EXISTS `Restaurants` (
    `RestaurantId` INT AUTO_INCREMENT PRIMARY KEY,
    `RestaurantName` VARCHAR(100) NOT NULL UNIQUE
  )"
  executeQuery(conn, query)
}

# method to create Servers table
createServersTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `Servers` (
    `ServerEmpID` VARCHAR(20) PRIMARY KEY,
    `ServerName` VARCHAR(100) NOT NULL,
    `StartDateHired` DATE NOT NULL,
    `EndDateHired` DATE,
    `HourlyRate` DECIMAL(10,2) NOT NULL CHECK (`HourlyRate` >= 0),
    `ServerBirthDate` DATE NULL,
    `ServerTIN` VARCHAR(11) NULL UNIQUE -- ssn has uniform format
  )"
  executeQuery(conn, query)
}

# method to create loyalty customers table
createLoyaltyCustomersTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `LoyaltyCustomers` (
    `CustomerPhone` VARCHAR(14) PRIMARY KEY,
    `CustomerName` VARCHAR(100) NOT NULL,
    `CustomerEmail` VARCHAR(100) NOT NULL,
    -- (xxx) xxx-xxxx phone number
    CHECK (LENGTH(CustomerPhone) = 14), 
    -- regex for a valid email
    CHECK (`CustomerEmail` REGEXP '^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$')
  )"
  executeQuery(conn, query)
}

# method to create visits table
createVisitsTable <- function(conn) {
  # fields: visitid, restid, serverid, visitdate, visittime, mealid, partysize,
  # waittime, custphone, loyaltymember, foodbill, tipamount, discountapp, 
  # paymentid, orderedalco, alcoholbill
  
  query = "
  CREATE TABLE IF NOT EXISTS `Visits` (
    `VisitID` INT AUTO_INCREMENT PRIMARY KEY,
    `RestaurantID` INT NOT NULL,
    `ServerEmpID` VARCHAR(20) NULL,
    `VisitDate` DATE NOT NULL DEFAULT (CURRENT_DATE),
    `VisitTime` TIME NOT NULL DEFAULT (CURRENT_TIME),
    `MealID` INT NOT NULL,
    `PartySize` INT NOT NULL CHECK (`PartySize` > 0),
    `WaitTime` INT NOT NULL CHECK (`WaitTime` >= 0),
    `CustomerPhone` VARCHAR(14) NULL,
    `LoyaltyMember` BOOLEAN NOT NULL,
    `FoodBill` DECIMAL(10, 2) NOT NULL CHECK (`FoodBill` >= 0),
    `TipAmount` DECIMAL(10, 2) DEFAULT 0 CHECK (`TipAmount` >= 0),
    `DiscountApplied` DECIMAL(10, 2) DEFAULT 0 CHECK (`DiscountApplied` >= 0),
    `PaymentID` INT NOT NULL,
    `orderedAlcohol` BOOLEAN DEFAULT FALSE,
    `AlcoholBill` DECIMAL(10,6) DEFAULT 0 CHECK (`AlcoholBill` >= 0),
    
    -- foreign keys:
    -- restid -> restaurants
    -- serverempid -> servers
    -- mealid -> meals
    -- customerphone -> loyaltycustomers
    -- paymentid -> payments
    
    FOREIGN KEY (`RestaurantID`) REFERENCES `Restaurants`(`RestaurantID`),
    FOREIGN KEY (`ServerEmpID`) REFERENCES `Servers`(`ServerEmpID`),
    FOREIGN KEY (`MealID`) REFERENCES `Meals`(`MealID`),
    FOREIGN KEY (`CustomerPhone`) REFERENCES `LoyaltyCustomers`(`CustomerPhone`),
    FOREIGN KEY (`PaymentID`) REFERENCES `Payments`(`PaymentID`) 
  )"
  executeQuery(conn, query)
  
  trigger_query <- "
    CREATE TRIGGER `Before_Insert_Visits`
    BEFORE INSERT ON `Visits`
    FOR EACH ROW
    BEGIN
        IF NEW.CustomerPhone IS NOT NULL AND NEW.CustomerPhone NOT REGEXP '^\\\\([0-9]{3}\\\\) [0-9]{3}-[0-9]{4}$' THEN
            SIGNAL SQLSTATE '45000'
            SET MESSAGE_TEXT = NEW.CustomerPhone;
        END IF;
    END;"
  
  executeQuery(conn, trigger_query)
  
}

# method to create party members table
createPartyMembersTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `PartyMembers` (
    `VisitID` INT NOT NULL,
    `MemberNumber` INT NOT NULL,
    `Gender` ENUM('m', 'f', 'u', 'n') NOT NULL,
    PRIMARY KEY (`VisitID`, `MemberNumber`),
    -- party should be deleted if a visit is deleted
    FOREIGN KEY (`VisitID`) REFERENCES `Visits`(`VisitID`) ON DELETE CASCADE
  )"
  executeQuery(conn, query)
}


# method to create Meals table
createMealsTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `Meals` (
    `MealID` INT AUTO_INCREMENT PRIMARY KEY,
    `Type` VARCHAR(20) NOT NULL UNIQUE
  )"
  executeQuery(conn, query)
}

# method to create Payments table
createPaymentsTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `Payments` (
    `PaymentID` INT AUTO_INCREMENT PRIMARY KEY,
    `Type` VARCHAR(20) NOT NULL UNIQUE
  )"
  executeQuery(conn, query)
}

# method to create server restaurant junction table
createServerRestaurantTable <- function(conn) {
  query = "
  CREATE TABLE IF NOT EXISTS `ServerRestaurants` (
    `ServerEmpID` VARCHAR(20) NOT NULL,
    `RestaurantID` INT NOT NULL,
    PRIMARY KEY (`ServerEmpID`, `RestaurantID`),
    FOREIGN KEY (`ServerEmpID`) REFERENCES `Servers`(`ServerEmpID`) ON DELETE CASCADE,
    FOREIGN KEY (`RestaurantID`) REFERENCES `Restaurants`(`RestaurantID`) ON DELETE CASCADE
  )"
  executeQuery(conn, query)
}

main <- function() {
  # host <- "mysql-cs5200-particum-1.d.aivencloud.com"
  # username <- "avnadmin"
  # password <- "REDACTED"
  # db_name <- "defaultdb"
  # port <- 12356
  
  
  host <- "127.0.0.1"
  username <- "jobportal"
  password <- "jobportal"
  db_name <- "student_tracker"
  port <- 3306
  
    conn <- connectToDatabase(host, username, password, db_name, port)
  
  # check if connection is established
  if (dbIsValid(conn)) {
    print("connection established...")
  }
  

  # create tables for  
  # restaurants
  createRestaurantsTable(conn)
  # servers
  createServersTable(conn)
  # loyalty customers
  createLoyaltyCustomersTable(conn)
  # meals
  createMealsTable(conn)
  # payments
  createPaymentsTable(conn)
  # visits
  createVisitsTable(conn)
  # party members
  createPartyMembersTable(conn)
  # servers-restaurants junction table
  createServerRestaurantTable(conn)
  
  # disconnect db
  dbDisconnect(conn)
}

main()