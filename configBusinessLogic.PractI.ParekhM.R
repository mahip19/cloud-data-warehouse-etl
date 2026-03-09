# ----------------------------------------------------------------------
# Program: CS5200 - Practicum 1 - Part H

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
library(RMySQL)
library(DBI)

connectToDatabase <- function(host, username, password, db_name, port) {
  conn <- dbConnect(RMySQL::MySQL(), dbname = db_name, host = host, user = username, password = password, port = 12356)
  return(conn)
}

createStoredProcedure <- function(conn) {
  query = "

          CREATE IF NOT EXISTS PROCEDURE storeVisit(
              IN 'p_RestaurantID' INT,
              IN 'p_ServerEmpID' VARCHAR(20),
              IN p_CustomerPhone VARCHAR(14),
              IN p_VisitDate DATE,
              IN p_VisitTime TIME,
              IN p_MealID INT,
              IN p_PartySize INT,
              IN p_WaitTime INT,
              IN p_LoyaltyMember BOOLEAN,
              IN p_FoodBill DECIMAL(10, 2),
              IN p_TipAmount DECIMAL(10, 2),
              IN p_DiscountApplied DECIMAL(10, 2),
              IN p_PaymentID INT,
              IN p_orderedAlcohol BOOLEAN,
              IN p_AlcoholBill DECIMAL(10, 2)
          )
          BEGIN
              -- Insert the new visit into the Visits table
              INSERT INTO Visits (
                  RestaurantID,
                  ServerEmpID,
                  CustomerPhone,
                  VisitDate,
                  VisitTime,
                  MealID,
                  PartySize,
                  WaitTime,
                  LoyaltyMember,
                  FoodBill,
                  TipAmount,
                  DiscountApplied,
                  PaymentID,
                  orderedAlcohol,
                  AlcoholBill
              ) VALUES (
                  p_RestaurantID,
                  p_ServerEmpID,
                  p_CustomerPhone,
                  p_VisitDate,
                  p_VisitTime,
                  p_MealID,
                  p_PartySize,
                  p_WaitTime,
                  p_LoyaltyMember,
                  p_FoodBill,
                  p_TipAmount,
                  p_DiscountApplied,
                  p_PaymentID,
                  p_orderedAlcohol,
                  p_AlcoholBill
              );
          
              -- Return the newly inserted VisitID
              SELECT LAST_INSERT_ID() AS NewVisitID;
          END "
  res <- dbGetQuery(conn, query)
  message(res)
}

main <- function() {
  host <- "mysql-cs5200-particum-1.d.aivencloud.com"
  username <- "avnadmin"
  password <- "REDACTED"
  db_name <- "defaultdb"
  port <- 12356
  conn <- connectToDatabase(host, username, password, db_name, port)
  
  # check if connection is established
  if (dbIsValid(conn)) {
    print("connection established...")
  }
  
  create_procedure_query <- "
CREATE PROCEDURE storeVisit(
    IN p_RestaurantID INT,
    IN p_ServerEmpID VARCHAR(20),
    IN p_CustomerPhone VARCHAR(14),
    IN p_VisitDate DATE,
    IN p_VisitTime TIME,
    IN p_MealID INT,
    IN p_PartySize INT,
    IN p_WaitTime INT,
    IN p_LoyaltyMember BOOLEAN,
    IN p_FoodBill DECIMAL(10, 2),
    IN p_TipAmount DECIMAL(10, 2),
    IN p_DiscountApplied DECIMAL(10, 2),
    IN p_PaymentID INT,
    IN p_orderedAlcohol BOOLEAN,
    IN p_AlcoholBill DECIMAL(10, 2)
)  
BEGIN
    -- insert the new visit into the Visits table
    INSERT INTO Visits (
        RestaurantID,
        ServerEmpID,
        CustomerPhone,
        VisitDate,
        VisitTime,
        MealID,
        PartySize,
        WaitTime,
        LoyaltyMember,
        FoodBill,
        TipAmount,
        DiscountApplied,
        PaymentID,
        orderedAlcohol,
        AlcoholBill
    ) VALUES (
        p_RestaurantID,
        p_ServerEmpID,
        p_CustomerPhone,
        p_VisitDate,
        p_VisitTime,
        p_MealID,
        p_PartySize,
        p_WaitTime,
        p_LoyaltyMember,
        p_FoodBill,
        p_TipAmount,
        p_DiscountApplied,
        p_PaymentID,
        p_orderedAlcohol,
        p_AlcoholBill
    );
    -- return the newly inserted VisitID
    SELECT LAST_INSERT_ID() AS NewVisitID;
END;
"
  
  dbExecute(conn, "DROP PROCEDURE IF EXISTS storeVisit;")  # Drop the procedure if it already exists
  dbExecute(conn, create_procedure_query)
  message("Stored procedure 'storeVisit' created successfully.")
  
  # shows that stored procedure works
  call_procedure_query <- "
                          CALL storeVisit(
                              15,                          -- p_RestaurantID
                              '3333',                     -- p_ServerEmpID
                              '(762) 542-4542',           -- p_CustomerPhone
                              '2023-10-01',               -- p_VisitDate
                              '12:30:00',                 -- p_VisitTime
                              1,                          -- p_MealID
                              4,                          -- p_PartySize
                              10,                         -- p_WaitTime
                              TRUE,                       -- p_LoyaltyMember
                              50.00,                      -- p_FoodBill
                              10.00,                      -- p_TipAmount
                              5.00,                       -- p_DiscountApplied
                              1,                          -- p_PaymentID
                              TRUE,                       -- p_orderedAlcohol
                              15.00                       -- p_AlcoholBill
                          );
                          "
  result <- dbGetQuery(conn, call_procedure_query)
  message("Stored procedure called successfully.")
  print(result)
  
  # Drop existing procedure if it exists
  dbExecute(conn, "DROP PROCEDURE IF EXISTS storeNewVisit;")
  
  # Create new stored procedure
  create_new_visit_proc <- "
  CREATE PROCEDURE storeNewVisit(
      IN p_RestaurantName VARCHAR(255),
      IN p_CustomerPhone VARCHAR(14),
      IN p_ServerEmpID VARCHAR(20),
      IN p_VisitDate DATE,
      IN p_VisitTime TIME,
      IN p_MealID INT,
      IN p_PartySize INT,
      IN p_WaitTime INT,
      IN p_LoyaltyMember BOOLEAN,
      IN p_FoodBill DECIMAL(10,2),
      IN p_TipAmount DECIMAL(10,2),
      IN p_DiscountApplied DECIMAL(10,2),
      IN p_PaymentID INT,
      IN p_OrderedAlcohol BOOLEAN,
      IN p_AlcoholBill DECIMAL(10,2)
  )  
  BEGIN
      DECLARE v_RestaurantID INT;
      DECLARE v_CustomerID VARCHAR(14);
      DECLARE v_ServerID INT;
      
      -- Check if Restaurant exists, else insert
      SELECT RestaurantID INTO v_RestaurantID FROM Restaurants WHERE RestaurantName = p_RestaurantName;
      IF v_RestaurantID IS NULL THEN
          INSERT INTO Restaurants (RestaurantName) VALUES (p_RestaurantName);
          SET v_RestaurantID = LAST_INSERT_ID();
      END IF;
      
      -- Check if Customer exists, else insert
      SELECT CustomerPhone INTO v_CustomerID FROM LoyaltyCustomers WHERE CustomerPhone = p_CustomerPhone;
      IF v_CustomerID IS NULL THEN
          INSERT INTO LoyaltyCustomers (CustomerPhone) VALUES (p_CustomerPhone);
          SET v_CustomerID = LAST_INSERT_ID();
      END IF;
      
      -- Insert visit record
      INSERT INTO Visits (
          RestaurantID, ServerEmpID, CustomerPhone, VisitDate, VisitTime, MealID,
          PartySize, WaitTime, LoyaltyMember, FoodBill, TipAmount, DiscountApplied,
          PaymentID, OrderedAlcohol, AlcoholBill
      ) VALUES (
          v_RestaurantID, p_ServerEmpID, v_CustomerID, p_VisitDate, p_VisitTime,
          p_MealID, p_PartySize, p_WaitTime, p_LoyaltyMember, p_FoodBill,
          p_TipAmount, p_DiscountApplied, p_PaymentID, p_OrderedAlcohol, p_AlcoholBill
      );
      
      -- Return the new VisitID
      SELECT LAST_INSERT_ID() AS NewVisitID;
  END;"
  
  dbExecute(conn, create_new_visit_proc)
  message("Stored procedure 'storeNewVisit' created successfully.")
  
  # Call stored procedure with test data
  call_procedure_query <- "
  CALL storeNewVisit(
      'Priya Diner',
      '(762) 542-4542',
      '3333',
      '2023-10-01',
      '12:30:00',
      1,
      4,
      10,
      TRUE,
      50.00,
      10.00,
      5.00,
      1,
      TRUE,
      15.00
  );"
  
  result <- dbGetQuery(conn, call_procedure_query)
  message("Stored procedure 'storeNewVisit' executed successfully.")
  print(result)
  dbDisconnect(conn)
}

main()
