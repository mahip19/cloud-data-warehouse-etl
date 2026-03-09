# ----------------------------------------------------------------------
# Program: CS5200 - Practicum 1 - Part E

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


# method to handle missing values
handleMissingValues <- function(df) {
  df$ServerName[df$ServerName == "N/A"] <- NA
  df$PartySize[df$PartySize == 99] <- nchar(df$Genders[df$PartySize == 99])
  df$StartDateHired[df$StartDateHired == "0000-00-00"] <- NA
  df$EndDateHired[df$EndDateHired == "0000-00-00"] <- NA
  df$ServerBirthDate[df$ServerBirthDate == "0000-00-00"] <- NA
  df$CustomerEmail[df$CustomerEmail == ""] <- NA
  df$ServerBirthDate[df$ServerBirthDate == ""] <- NA
  df$ServerTIN[df$ServerTIN == ""] <- NA
  df$CustomerPhone[df$CustomerPhone == ""] <- NA
  df$WaitTime[df$WaitTime < 0] <- 0
  df$FoodBill[df$FoodBill < 0] <- 0
  df$TipAmount[df$TipAmount < 0] <- 0
  df$DiscountApplied[df$DiscountApplied < 0] <- 0
  df$AlcoholBill[df$AlcoholBill < 0] <- 0
  return(df)
}

# method to insert
executeInsert <- function(conn, query, params) {
  dbExecute(conn, query, params = params)
}


#method to insert values into party members table
populatePartyMembers <- function(conn, visit_id, gender_string) {

  if (!is.na(gender_string) && nchar(gender_string) > 0) {
    # split the gender string to char[]
    gender_list <- unlist(strsplit(gender_string, ""))
    
    # here, j could be f,m,u,n
    for (j in seq_along(gender_list)) {
      query <- sprintf(
        "INSERT INTO PartyMembers (VisitID, MemberNumber, Gender) VALUES (%s, %s, '%s')",
        visit_id, j, gender_list[j]
      )
      # message(query)
      dbExecute(conn, query)
    }
  }
}

# method to insert into restaurants
insertIntoRestaurants <- function(conn, restaurantName) {
  query <- paste0("INSERT IGNORE INTO Restaurants (RestaurantName) VALUES ('", restaurantName, "')")
  # print(query)
  dbExecute(conn, query)
  
}

# method to insert into servers table
insertIntoServers <- function(conn, serverEmpID, serverName, startDateHired, endDateHired, hourlyRate, serverBirthDate, serverTIN) {
  
  # test insert
  # q1 = "INSERT IGNORE INTO Servers (ServerEmpID, ServerName, StartDateHired, EndDateHired, 
  # HourlyRate, ServerBirthDate, ServerTIN) VALUES 
  # ('1024', 'Hall, Noah', '2021-11-03', 'NA', 17.75, '1992-9-27', '189-47-6053')"
  # 
  # q = "INSERT INTO Servers (ServerEmpID, ServerName, StartDateHired, EndDateHired,
  # HourlyRate, ServerBirthDate, ServerTIN) VALUES 
  # ('2731', 'Brown, Olivia', '2019-10-21', '2023-07-07', 19, 'NA', 'NA')"
  # message(dbExecute(conn, q))
  # dbDisconnect()
  
  
  ymdStartDate= 'NULL'
  if (!is.na(startDateHired)) {
    parts <- strsplit(startDateHired, "-")[[1]]
    if (length(parts) == 3) {
      day <- parts[1]
      month <- parts[2]
      year <- parts[3]
      ymdStartDate <- (paste(year, month, day, sep = "-"))
    }
  }
  
  ymdEndDate= 'NULL'
  if (!is.na(endDateHired)) {
    parts <- strsplit(endDateHired, "-")[[1]]
    if (length(parts) == 3) {
      day <- parts[1]
      month <- parts[2]
      year <- parts[3]
      ymdEndDate <- (paste(year, month, day, sep = "-"))
    }
  }
  
  if (!is.na(serverEmpID)) {
    query <- sprintf("INSERT IGNORE INTO Servers (ServerEmpID, ServerName, StartDateHired, EndDateHired, HourlyRate, ServerBirthDate, ServerTIN) 
                     VALUES ('%s', '%s', %s, %s, %s, %s, %s)", 
                     serverEmpID, serverName, ifelse(is.na(startDateHired), 'NULL', sprintf("'%s'", ymdStartDate)), 
                     ifelse(is.na(endDateHired), 'NULL', sprintf("'%s'", ymdEndDate)), hourlyRate, 
                     ifelse(is.na(serverBirthDate), 'NULL', sprintf("'%s'", serverBirthDate)), 
                     ifelse(is.na(serverTIN), 'NULL', sprintf("'%s'", serverTIN)))
    # print(query)
    dbGetQuery(conn, query)
  }
  
}

# method to format dates from ddmmyyyy to yyyymmdd
convertDatesToYMD <- function(df) {
  convert_date <- function(date_str) {
    if (is.na(date_str) || date_str == 'NA' || date_str == '') {
      return(NA)
    }
    
    # Check if date contains a slash (MM/DD/YYYY format)
    if (grepl("/", date_str)) {
      parts <- strsplit(date_str, "/")[[1]]
      # If MM/DD/YYYY format (assumes first part is month)
      if (length(parts) == 3) {
        month <- parts[1]
        day <- parts[2]
        year <- parts[3]
        return(paste(year, month, day, sep = "-"))
      }
    } 
    # Check if it's DD-MM-YYYY format
    else if (grepl("-", date_str)) {
      parts <- strsplit(date_str, "-")[[1]]
      if (length(parts) == 3) {
        day <- parts[1]
        month <- parts[2]
        year <- parts[3]
        return(paste(year, month, day, sep = "-"))
      }
    }
    
    # If conversion failed
    warning(paste("Could not convert date:", date_str))
    return(NA)
  }
  
  # Apply to all date columns
  date_columns <- c("StartDateHired", "EndDateHired", "ServerBirthDate", "VisitDate")
  for (col in date_columns) {
    # if (col == "ServerBirthDate") {
    #   for (i in df[[col]]) {
    #     # message(i, " ", convert_date(i))
    #   }
    # }
    df[[col]] <- sapply(df[[col]], convert_date)
  }
  
  return(df)
}

# method to insert data into loyalty customers table
insertIntoLoyaltyCustomers <- function(conn, customerPhone, customerEmail, customerName) {
  if (!is.na(customerPhone)) {
    # print(grepl('^\\([0-9]{3}\\) [0-9]{3}-[0-9]{4}$', customerPhone))
    # print(grepl("^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$", customerEmail))
    query = sprintf("INSERT IGNORE INTO LoyaltyCustomers (CustomerPhone, CustomerName, CustomerEmail) VALUES ('%s', '%s', '%s')",
                    customerPhone, customerName, customerEmail)
    # message(query)
    dbExecute(conn, query)
  }
}

#method to insert data in meals table
insertIntoMeals <- function(conn) {
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Breakfast')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Lunch')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Dinner')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Take-out')");
}

#method to insert data in PAYMENTS table
insertIntoPayments <- function(conn) {
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Mobile Payment')");
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Cash')");
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Credit Card')");
}

# method to convert visit dates to ymd
convertVisitDatesToYMD <- function(df) {
  convert_date <- function(date_str) {
    
    if (grepl("-", date_str)) {
      parts <- strsplit(date_str, "-")[[1]]
      if (length(parts) == 3) {
        day <- parts[1]
        month <- parts[2]
        year <- parts[3]
        return(paste(year, month, day, sep = "-"))
      }
    }
    
    # If conversion failed
    warning(paste("Could not convert date:", date_str))
    return(NA)
  }
  
  # Apply to all date columns
  date_columns <- c("VisitDate")
  for (col in date_columns) {
    if (col == "ServerBirthDate") {
      for (i in df[[col]]) {
        # message(i, " ", convert_date(i))
      }
    }
    df[[col]] <- sapply(df[[col]], convert_date)
  }
  
  return(df)
}

# method to insert data in visits table
insertIntoVisits <- function(conn, visitID, restaurant, serverEmpID, visitDate, visitTime,
                             mealType, partySize, waitTime, customerPhone, loyaltyMember, foodBill, tipAmount,
                             discountApplied, paymentMethod, orderedAlcohol, alcoholBill) {
  
  
  # test input
  # query = "INSERT INTO Visits (RestaurantID, ServerEmpID, VisitDate, VisitTime, MealID, 
  #   PartySize, WaitTime, CustomerPhone, LoyaltyMember, FoodBill, TipAmount, DiscountApplied, 
  #   PaymentID, orderedAlcohol, AlcoholBill) 
  #      VALUES ('1', '1024', '2023-12-12', '12:12:12', 1, 1, 1, NULL, FALSE, 12.2, 0.1, 0, 1, FALSE, 0)"
  # dbExecute(conn, query)
  # dbDisconnect(conn)
  
  
  q_restaurantID = sprintf("(SELECT RestaurantID from Restaurants WHERE RestaurantName = '%s')", restaurant)
  # print(dbGetQuery(conn, q_restaurantID))
  restaurantID = dbGetQuery(conn, q_restaurantID)
  
  q_mealID = sprintf("(SELECT MealID from Meals WHERE Type = '%s')", mealType)
  mealID = dbGetQuery(conn, q_mealID)
  
  q_paymentID = sprintf("(SELECT PaymentID FROM Payments WHERE Type = '%s')", paymentMethod)
  paymentID = dbGetQuery(conn, q_paymentID)
  # message(restaurantID, mealID, paymentID)
  q = sprintf("INSERT INTO Visits ( RestaurantID, ServerEmpID, VisitDate, VisitTime, MealID, 
      PartySize, WaitTime, CustomerPhone, LoyaltyMember, FoodBill, TipAmount, DiscountApplied, 
      PaymentID, orderedAlcohol, AlcoholBill) 
         VALUES (%s,
           %s,'%s','%s',%s,%s,%s,%s,%s,%.4f,
           %.4f,%.4f,%s,%s,%.4f)",
              
              restaurantID,
              ifelse(is.na(serverEmpID), 'NULL', sprintf("'%s'", serverEmpID)),  # ServerEmpID
              visitDate,
              visitTime,
              mealID,
              partySize,
              waitTime,
              ifelse(is.na(customerPhone), 'NULL', sprintf("'%s'", customerPhone)),
              loyaltyMember,
              foodBill,
              tipAmount,
              discountApplied,
              paymentID,
              orderedAlcohol,
              alcoholBill
              )
  
  # print(q)
  # dbDisconnect(conn)
  
  # Execute the query
  dbExecute(conn, q)
  
}

# method to convert time to hms
converTimeToHMS <- function(df) {
  convert_time <- function(time) {
    return(paste0(time, ":00"))
  }
  date_columns <- c("VisitTime")
  for (col in date_columns) {
    df[[col]] <- sapply(df[[col]], convert_time)
  }
  
  return(df)
}

convertOrderedAlcoholToBool <- function(df) {
  convert_bool <- function(ans) {
    if (ans == "yes") {
      return(TRUE)
    } else {
      return(FALSE)
    }
  }
  date_columns <- c("orderedAlcohol")
  for (col in date_columns) {
    df[[col]] <- sapply(df[[col]], convert_bool)
  }
  
  return(df)
}

# method to insert data in junction table 
insertIntoServerRestaurantsTable <- function(conn, restaurant, serverEmpID) {
  q_restaurantID = sprintf("(SELECT RestaurantID from Restaurants WHERE RestaurantName = '%s')", restaurant)
  # print(dbGetQuery(conn, q_restaurantID))
  restaurantID = dbGetQuery(conn, q_restaurantID)
  query = sprintf("INSERT IGNORE INTO ServerRestaurants VALUES (%s, '%s')", serverEmpID, restaurantID)
  dbExecute(conn, query)
}

# method to traverse df row by row and insert records to relevant tables simultaneously
populateTablesRowWise <- function(conn, df) {
  # i try to insert in batches, following transactional properties
  # for every 1000 entries, i do a commit and begin a new batch
  # dbBegin(conn)
  
  for (i in 1:nrow(df)) {
    # recording all cols in variables
    visitID <- df$VisitID[i]
    restaurant <- df$Restaurant[i]
    serverEmpID	<- df$ServerEmpID[i]
    serverName	<- df$ServerName[i]
    startDateHired	<- df$StartDateHired[i]
    endDateHired	<- df$EndDateHired[i]
    hourlyRate	<- df$HourlyRate[i]
    serverBirthDate	<- df$ServerBirthDate[i]
    serverTIN	<- df$ServerTIN[i]
    visitDate	<- df$VisitDate[i]
    visitTime	<- df$VisitTime[i]
    mealType	<- df$MealType[i]
    partySize	<- df$PartySize[i]
    genders	<- df$Genders[i]
    waitTime	<- df$WaitTime[i]
    customerName	<- df$CustomerName[i]
    customerPhone	<- df$CustomerPhone[i]
    customerEmail	<- df$CustomerEmail[i]
    loyaltyMember	<- df$LoyaltyMember[i]
    foodBill	<- df$FoodBill[i]
    tipAmount	<- df$TipAmount[i]
    discountApplied	<- df$DiscountApplied[i]
    paymentMethod	<- df$PaymentMethod[i]
    orderedAlcohol	<- df$orderedAlcohol[i]
    alcoholBill<- df$AlcoholBill[i]
    
    # message(paste(visitID, restaurant, serverEmpID,	serverName, startDateHired,endDateHired,
    #               hourlyRate,	serverBirthDate,serverTIN, visitDate, visitTime,
    #               mealType,	partySize,genders,waitTime,customerName,customerPhone,
    #               customerEmail,loyaltyMember,foodBill, tipAmount, discountApplied,
    #               paymentMethod, orderedAlcohol, alcoholBill))

    # 1859 Stacked & Sizzled 2221 Wilson, James 17-02-2023 08-04-2023 10.25 1977-12-22 NA 2023-03-18 11:39:00 Lunch NA nf 5  NA NA FALSE 11.89 0.15 0 Cash FALSE 0
    #insert into restaurants - restaurant name
    insertIntoRestaurants(conn, restaurant)
    
    # insert into Servers - id, name, sdate, edate, rate, bd, tin
    insertIntoServers(conn, serverEmpID, serverName, startDateHired, endDateHired, hourlyRate, serverBirthDate, serverTIN)
    
    # insert into loyalty customers - customerphone, customer email, customer name
    insertIntoLoyaltyCustomers(conn, customerPhone, customerEmail, customerName)
    
    
    
    # insert into visits table - VisitID, RestaurantID, ServerEmpID, VisitDate, VisitTime, MealID, 
    # PartySize, WaitTime, CustomerPhone, LoyaltyMember, FoodBill, TipAmount, DiscountApplied, 
    # PaymentID, orderedAlcohol, AlcoholBill 
    insertIntoVisits(conn, visitID, restaurant, serverEmpID, visitDate, visitTime,
                     mealType, partySize, waitTime, customerPhone, loyaltyMember, foodBill, tipAmount,
                     discountApplied, paymentMethod, orderedAlcohol, alcoholBill)
    
    
    populatePartyMembers(conn, visitID, genders)
    
    if (!is.na(serverEmpID)) {
      insertIntoServerRestaurantsTable(conn, restaurant, serverEmpID)
    }
    
    # for short csv file, we commit every 10 records
    if (i %% 10 == 0){
      # dbCommit(conn)
      print(paste("commited", i, "records"))
    }
    
  }
}

# Bulk insert into Restaurants
bulkInsertRestaurants <- function(conn, df) {
  # Get unique restaurant names
  unique_restaurants <- unique(df$Restaurant)
  unique_restaurants <- unique_restaurants[!is.na(unique_restaurants)]
  
  if (length(unique_restaurants) > 0) {
    # Create value strings for bulk insert
    values_str <- paste0("('", unique_restaurants, "')", collapse = ", ")
    query <- paste0("INSERT IGNORE INTO Restaurants (RestaurantName) VALUES ", values_str)
    dbExecute(conn, query)
    print(paste("Inserted", length(unique_restaurants), "restaurants in bulk"))
  }
}

# Bulk insert into Meals
bulkInsertMeals <- function(conn) {
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Breakfast')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Lunch')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Dinner')");
  dbExecute(conn, "INSERT IGNORE INTO Meals (Type) VALUES ('Take-out')")
  
  print("Inserted meals in bulk")
}

# Bulk insert into Payments table
bulkInsertPayments <- function(conn) {
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Mobile Payment')");
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Cash')");
  dbExecute(conn, "INSERT IGNORE INTO Payments (Type) VALUES ('Credit Card')");
  print("Inserted payment types in bulk")
}

# Bulk insert into Servers table
bulkInsertServers <- function(conn, df) {
  # Get unique servers
  servers_df <- unique(df[, c("ServerEmpID", "ServerName", "StartDateHired", "EndDateHired", 
                              "HourlyRate", "ServerBirthDate", "ServerTIN")])
  
  # Remove rows with NA server IDs
  servers_df <- servers_df[!is.na(servers_df$ServerEmpID), ]
  
  if (nrow(servers_df) > 0) {
    # Process in batches to avoid extremely long queries
    batch_size <- 500
    total_batches <- ceiling(nrow(servers_df) / batch_size)
    
    for (batch in 1:total_batches) {
      start_idx <- (batch - 1) * batch_size + 1
      end_idx <- min(batch * batch_size, nrow(servers_df))
      batch_data <- servers_df[start_idx:end_idx, ]
      
      value_strings <- c()
      
      for (i in 1:nrow(batch_data)) {
        serverEmpID <- batch_data$ServerEmpID[i]
        serverName <- batch_data$ServerName[i]
        startDateHired <- batch_data$StartDateHired[i]
        endDateHired <- batch_data$EndDateHired[i]
        hourlyRate <- batch_data$HourlyRate[i]
        serverBirthDate <- batch_data$ServerBirthDate[i]
        serverTIN <- batch_data$ServerTIN[i]
        
        value_strings <- c(value_strings, sprintf("('%s', '%s', %s, %s, %s, %s, %s)",
                                                  serverEmpID,
                                                  serverName,
                                                  ifelse(is.na(startDateHired), 'NULL', sprintf("'%s'", startDateHired)),
                                                  ifelse(is.na(endDateHired), 'NULL', sprintf("'%s'", endDateHired)),
                                                  hourlyRate,
                                                  ifelse(is.na(serverBirthDate), 'NULL', sprintf("'%s'", serverBirthDate)),
                                                  ifelse(is.na(serverTIN), 'NULL', sprintf("'%s'", serverTIN))))
      }
      
      if (length(value_strings) > 0) {
        values_str <- paste(value_strings, collapse = ", ")
        query <- paste0("INSERT IGNORE INTO Servers (ServerEmpID, ServerName, StartDateHired, EndDateHired, HourlyRate, ServerBirthDate, ServerTIN) VALUES ", values_str)
        dbExecute(conn, query)
      }
    }
    
    print(paste("Inserted", nrow(servers_df), "servers in bulk"))
  }
}

# Bulk insert into LoyaltyCustomers table
bulkInsertLoyaltyCustomers <- function(conn, df) {
  # unique customers with valid phonenumbers
  customers_df <- unique(df[, c("CustomerPhone", "CustomerName", "CustomerEmail")])
  customers_df <- customers_df[!is.na(customers_df$CustomerPhone), ]
  
  if (nrow(customers_df) > 0) {
    # batches
    batch_size <- 300
    total_batches <- ceiling(nrow(customers_df) / batch_size)
    
    for (batch in 1:total_batches) {
      start_idx <- (batch - 1) * batch_size + 1
      end_idx <- min(batch * batch_size, nrow(customers_df))
      batch_data <- customers_df[start_idx:end_idx, ]
      
      value_strings <- c()
      
      for (i in 1:nrow(batch_data)) {
        customerPhone <- batch_data$CustomerPhone[i]
        customerName <- batch_data$CustomerName[i]
        customerEmail <- batch_data$CustomerEmail[i]
        
        value_strings <- c(value_strings, sprintf("('%s', '%s', %s)",
                                                  customerPhone,
                                                  customerName,
                                                  ifelse(is.na(customerEmail), 'NULL', sprintf("'%s'", customerEmail))))
      }
      
      if (length(value_strings) > 0) {
        values_str <- paste(value_strings, collapse = ", ")
        query <- paste0("INSERT IGNORE INTO LoyaltyCustomers (CustomerPhone, CustomerName, CustomerEmail) VALUES ", values_str)
        dbExecute(conn, query)
      }
    }
    
    print(paste("Inserted", nrow(customers_df), "loyalty customers in bulk"))
  }
}

# Bulk insert into PartyMembers
bulkInsertPartyMembers <- function(conn, df) {
  # Create a data frame to hold all party member records
  all_party_members <- data.frame(VisitID = integer(), MemberNumber = integer(), Gender = character(), stringsAsFactors = FALSE)
  
  for (i in 1:nrow(df)) {
    visitID <- df$VisitID[i]
    gender_string <- df$Genders[i]
    
    if (!is.na(gender_string) && nchar(gender_string) > 0) {
      # Split the gender string to char[]
      gender_list <- unlist(strsplit(gender_string, ""))
      
      # Create a data frame for this visit's party members
      visit_members <- data.frame(
        VisitID = rep(visitID, length(gender_list)),
        MemberNumber = 1:length(gender_list),
        Gender = gender_list,
        stringsAsFactors = FALSE
      )
      
      # Append to the all_party_members data frame
      all_party_members <- rbind(all_party_members, visit_members)
    }
  }
  message(paste("pm len ", nrow(all_party_members)))
  
  if (nrow(all_party_members) > 0) {
    # Process in batches
    batch_size <- 2000
    total_batches <- ceiling(nrow(all_party_members) / batch_size)
    
    for (batch in 1:total_batches) {
      start_idx <- (batch - 1) * batch_size + 1
      end_idx <- min(batch * batch_size, nrow(all_party_members))
      batch_data <- all_party_members[start_idx:end_idx, ]
      
      value_strings <- c()
      
      for (i in 1:nrow(batch_data)) {
        visitID <- batch_data$VisitID[i]
        memberNumber <- batch_data$MemberNumber[i]
        gender <- batch_data$Gender[i]
        
        value_strings <- c(value_strings, sprintf("(%s, %s, '%s')",
                                                  visitID,
                                                  memberNumber,
                                                  gender))
      }
      
      if (length(value_strings) > 0) {
        values_str <- paste(value_strings, collapse = ", ")
        query <- paste0("INSERT INTO PartyMembers (VisitID, MemberNumber, Gender) VALUES ", values_str)
        dbExecute(conn, query)
      }
    }
    
    print(paste("Inserted", nrow(all_party_members), "party members in bulk"))
  }
}

# bulk insert into ServerRestaurants table
bulkInsertServerRestaurants <- function(conn, df) {
  # unique server-restaurant
  server_restaurant_df <- unique(df[, c("ServerEmpID", "Restaurant")])
  server_restaurant_df <- server_restaurant_df[!is.na(server_restaurant_df$ServerEmpID), ]
  
  if (nrow(server_restaurant_df) > 0) {
    # batches
    # batch_size <- 300
    batch_size <- 500
    # n/size
    total_batches <- ceiling(nrow(server_restaurant_df) / batch_size)
    
    # restauts ids
    restaurant_ids_query <- "SELECT RestaurantID, RestaurantName FROM Restaurants"
    restaurant_ids <- dbGetQuery(conn, restaurant_ids_query)
    
    for (batch in 1:total_batches) {
      start_idx <- (batch - 1) * batch_size + 1
      end_idx <- min(batch * batch_size, nrow(server_restaurant_df))
      batch_data <- server_restaurant_df[start_idx:end_idx, ]
      
      value_strings <- c()
      
      for (i in 1:nrow(batch_data)) {
        serverEmpID <- batch_data$ServerEmpID[i]
        restaurant <- batch_data$Restaurant[i]
        
        # Get restaurant ID
        restaurant_id <- restaurant_ids$RestaurantID[restaurant_ids$RestaurantName == restaurant]
        
        if (length(restaurant_id) > 0) {
          value_strings <- c(value_strings, sprintf("('%s', %s)",
                                                    serverEmpID,
                                                    restaurant_id))
        }
      }
      
      if (length(value_strings) > 0) {
        values_str <- paste(value_strings, collapse = ", ")
        query <- paste0("INSERT IGNORE INTO ServerRestaurants VALUES ", values_str)
        dbExecute(conn, query)
      }
    }
    
    print(paste("Inserted", nrow(server_restaurant_df), "server-restaurant relationships in bulk"))
  }
}

# Bulk insert into Visits
bulkInsertVisits <- function(conn, df) {
  # Get restaurant, meal, and payment IDs
  restaurant_ids_query <- "SELECT RestaurantID, RestaurantName FROM Restaurants"
  restaurant_ids <- dbGetQuery(conn, restaurant_ids_query)
  
  meal_ids_query <- "SELECT MealID, Type FROM Meals"
  meal_ids <- dbGetQuery(conn, meal_ids_query)
  
  payment_ids_query <- "SELECT PaymentID, Type FROM Payments"
  payment_ids <- dbGetQuery(conn, payment_ids_query)
  count <- 0
  # batches
  # batch_size <- 150
  # batch_size <- 300
  batch_size <- 500
  total_batches <- ceiling(nrow(df) / batch_size)
  
  for (batch in 1:total_batches) {
    start_idx <- (batch - 1) * batch_size + 1
    end_idx <- min(batch * batch_size, nrow(df))
    batch_data <- df[start_idx:end_idx, ]
    
    value_strings <- c()
    
    for (i in 1:nrow(batch_data)) {
      restaurant <- batch_data$Restaurant[i]
      serverEmpID <- batch_data$ServerEmpID[i]
      visitDate <- batch_data$VisitDate[i]
      visitTime <- batch_data$VisitTime[i]
      mealType <- batch_data$MealType[i]
      partySize <- batch_data$PartySize[i]
      waitTime <- batch_data$WaitTime[i]
      customerPhone <- batch_data$CustomerPhone[i]
      loyaltyMember <- batch_data$LoyaltyMember[i]
      foodBill <- batch_data$FoodBill[i]
      tipAmount <- batch_data$TipAmount[i]
      discountApplied <- batch_data$DiscountApplied[i]
      paymentMethod <- batch_data$PaymentMethod[i]
      orderedAlcohol <- batch_data$orderedAlcohol[i]
      alcoholBill <- batch_data$AlcoholBill[i]
      
      # getting ids
      restaurantID <- restaurant_ids$RestaurantID[restaurant_ids$RestaurantName == restaurant]
      mealID <- meal_ids$MealID[meal_ids$Type == mealType]
      paymentID <- payment_ids$PaymentID[payment_ids$Type == paymentMethod]
      
      # missing IDs
      # if (length(restaurantID) == 0) restaurantID <- NA
      # if (length(mealID) == 0) mealID <- NA
      # if (length(paymentID) == 0) paymentID <- NA
      
      value_strings <- c(value_strings, sprintf("(%s, %s, '%s', '%s', %s, %s, %s, %s, %s, %.4f, %.4f, %.4f, %s, %s, %.4f)",
                                                restaurantID,
                                                ifelse(is.na(serverEmpID), 'NULL', sprintf("'%s'", serverEmpID)),
                                                visitDate,
                                                visitTime,
                                                mealID,
                                                partySize,
                                                waitTime,
                                                ifelse(is.na(customerPhone), 'NULL', sprintf("'%s'", customerPhone)),
                                                loyaltyMember,
                                                foodBill,
                                                tipAmount,
                                                discountApplied,
                                                ifelse(is.na(paymentID), 'NULL', paymentID),
                                                orderedAlcohol,
                                                alcoholBill))
    }
    
    if (length(value_strings) > 0) {
      values_str <- paste(value_strings, collapse = ", ")
      query <- paste0("INSERT IGNORE INTO Visits (RestaurantID, ServerEmpID, VisitDate, VisitTime, MealID, PartySize, WaitTime, CustomerPhone, LoyaltyMember, FoodBill, TipAmount, DiscountApplied, PaymentID, orderedAlcohol, AlcoholBill) VALUES ", values_str)
      dbExecute(conn, query)
      count <- count + 1
      # message(count)
    }
    recordslen <- end_idx-start_idx+1
    print(paste("Inserted batch", batch, "of visits (", recordslen, "records)"))
  }
}

# method to populate data from dataframe into many tables
populateTables <- function(conn, df) {
  # print(head(df))
  df <- handleMissingValues(df)
  df <- convertDatesToYMD(df)
  df <- convertVisitDatesToYMD(df)
  df <- converTimeToHMS(df)
  df <- convertOrderedAlcoholToBool(df)
  # print(head(df))
  
  # sequentially, we populate every table
  # function(df, i) list(df$RestaurantName[i]) will extract restaurant names for column i and return list.
  # this list will be used to insert values
  #populateTable(conn, df, "Restaurants", c("RestaurantName"), function(df, i) list(df$RestaurantName[i]))
  
  #dbExecute(conn, "INSERT IGNORE INTO Restaurants (RestaurantName) VALUES ('test restaurant')")
  
  ############################################################################################################
  # INITIAL APPROACH: i was traversing db for every table insertion but that sounds and is stupid lol
  ############################################################################################################
  
  #insert into restaurants
  # insertIntoRestaurants(conn, df)
  
  # insert into Servers
  # insertIntoServers(conn, df)

  # insert into loyalty customers
  # insertIntoLoyaltyCustomers(conn, df)
  
  # insert into meals table
  # insertIntoMeals(conn)
  
  # insert into Payments table
  # insertIntoPayments(conn)
  
  # insert into visits table
  # insertIntoVisits(conn, df)
  
  ############################################################################################################
  # SECOND APPROACH: Traverse df row by row, pick records, insert them to their respective tables
  ############################################################################################################
  # insert into meals table - mealtype
  # insertIntoMeals(conn)
  # 
  # # insert into Payments table - paymentmethod
  # insertIntoPayments(conn)
  # 
  # populateTablesRowWise(conn, df)
  # 
  ############################################################################################################
  # THIRD APPROACH: insert data IN BULK
  ############################################################################################################
  dbBegin(conn)
  
  # Bulk insert into Meals (static data)
  message("inserting in meals")
  bulkInsertMeals(conn)
  message("done inserting in meals")
  
  # bulk insert into Payments (static data)
  bulkInsertPayments(conn)
  message("done inserting in payments")
  # bulk insert into Restaurants
  bulkInsertRestaurants(conn, df)
  message("done insert in rest")
  # bulk insert into Servers
  bulkInsertServers(conn, df)
  message("done insert in servers")
  # bulk insert into LoyaltyCustomers
  bulkInsertLoyaltyCustomers(conn, df)
  message("done insert in lc")
  # bulk insert into ServerRestaurants
  bulkInsertServerRestaurants(conn, df)
  message("done insert in sr")
  # bulk insert into Visits
  bulkInsertVisits(conn, df)
  bulkInsertPartyMembers(conn, df)
  message("done insert in visits")
 
  dbCommit(conn)
}

main <- function() {
  # load data from csv to dataframe
  data_url = "https://s3.us-east-2.amazonaws.com/artificium.us/datasets/restaurant-visits-139874.csv"
  tmp_datafile = "restaurant-visits-139874.csv"
  df.orig = read.csv(
    data_url,
    header = T,
    stringsAsFactors = FALSE
  )
  
  host <- "mysql-cs5200-particum-1.d.aivencloud.com"
  username <- "avnadmin"
  password <- "REDACTED"
  db_name <- "defaultdb"
  port <- 12356
  conn <- connectToDatabase(host, username, password, db_name, port)
  
  
 
  
  # check if connection is established
  if (dbIsValid(conn)) {
    print("connection established...")
    populateTables(conn, df.orig)
  }

  dbDisconnect(conn)
  print("connection closed.")
}

main()

