# Restaurant Visit Data Warehouse — ETL Pipeline

A cloud-ready **ETL (Extract, Transform, Load)** pipeline built in R that ingests restaurant visit data from CSV (S3 or local), transforms it, and loads it into a MySQL data warehouse. The project includes schema design, stored procedures for business logic, automated tests, and analytical reports.

---

## Overview

This project implements an end-to-end data pipeline for restaurant visit analytics:

- **Extract** — Load CSV data from AWS S3 or a local file
- **Transform** — Clean, validate, and normalize data (dates, times, missing values, constraints)
- **Load** — Bulk load into MySQL with transactional integrity and batch inserts

The domain model covers **restaurant visits**, **servers**, **loyalty customers**, **meals**, **payments**, **party members**, and **server–restaurant assignments**.

---

## Project Structure

```
cloud-data-warehouse-etl/
├── createDB.PractI.ParekhM.R         # Schema creation (tables, triggers)
├── loadDB.PractI.ParekhM.R           # ETL pipeline — CSV → MySQL
├── deleteDB.PractI.ParekhM.R         # Teardown (drop tables in FK order)
├── configBusinessLogic.PractI.ParekhM.R  # MySQL stored procedures
├── testDBLoading.PractI.ParekhM.R    # Validation tests (testthat)
├── designDBSchema.PractI.ParekhM.Rmd # Schema design & ER diagram
├── RevenueReport.PractI.ParekhM.Rmd  # Revenue & visit analytics
├── restaurant-visits-short.csv       # Sample dataset
├── CS5200.Practicum-I.ParekhM.Rproj  # RStudio project
└── *.html                            # R Markdown outputs
```

---

## Database Schema

| Table             | Description                                    |
|-------------------|------------------------------------------------|
| **Restaurants**   | Restaurant ID, name                            |
| **Servers**       | Employee ID, name, hire dates, hourly rate, TIN |
| **LoyaltyCustomers** | Phone (PK), name, email                     |
| **Meals**         | Meal types (breakfast, lunch, dinner, take-out) |
| **Payments**      | Payment methods                                |
| **Visits**        | Core visit data — restaurant, server, date/time, meal, party size, bills, tips |
| **PartyMembers**  | Gender per party member per visit              |
| **ServerRestaurants** | Many-to-many: servers ↔ restaurants       |

The schema includes constraints, check constraints (phone format, email regex), and a trigger on `Visits` for phone validation.

---

## Features

- **ETL pipeline** — Robust handling of missing values (`N/A`, `0000-00-00`, placeholders)
- **Data cleaning** — Date/time normalization (DD-MM-YYYY, MM/DD/YYYY → YYYY-MM-DD; time → `HH:MM:00`)
- **Validation** — Negative amounts coerced to 0; `orderedAlcohol` normalized to boolean
- **Bulk loading** — Batch inserts (300–500 rows) with transactions for performance
- **Stored procedures** — `storeVisit` and `storeNewVisit` for inserting visits and resolving references
- **Automated tests** — testthat-based validation comparing CSV vs database aggregates

---

## Technologies

| Layer     | Technology |
|----------|------------|
| Language | R          |
| Database | MySQL (Aiven Cloud / local) |
| R Packages | `DBI`, `RMySQL`, `testthat`, `rmarkdown`, `tinytex`, `kableExtra` |
| IDE      | RStudio    |
| Reports  | R Markdown (PDF / HTML) |

---

## Setup

### Prerequisites

- **R** (4.x+ recommended)
- **MySQL** — Local instance or Aiven Cloud
- **TinyTeX** — For PDF generation from R Markdown (optional)

### Install R Packages

Required packages are auto-installed by the scripts when missing. For manual setup:

```r
install.packages(c("DBI", "RMySQL", "testthat", "rmarkdown", "tinytex", "kableExtra"))
```

### Database Configuration

Update connection parameters in each script to match your setup:

- **Host** — MySQL host (e.g. `127.0.0.1` or `mysql-xxx.d.aivencloud.com`)
- **Port** — Default 3306 (local) or 12356 (Aiven)
- **Username / Password** — Database credentials
- **Database name** — e.g. `defaultdb`

---

## Usage

Run scripts in this order:

1. **Create schema**
   ```r
   source("createDB.PractI.ParekhM.R")
   ```

2. **Load data**
   ```r
   source("loadDB.PractI.ParekhM.R")
   ```

3. **Configure stored procedures** (optional)
   ```r
   source("configBusinessLogic.PractI.ParekhM.R")
   ```

4. **Run tests** (optional)
   ```r
   source("testDBLoading.PractI.ParekhM.R")
   ```

5. **Generate reports** (optional)
   - Knit `designDBSchema.PractI.ParekhM.Rmd` — schema design and ER diagram
   - Knit `RevenueReport.PractI.ParekhM.Rmd` — revenue by restaurant, year, and trend charts

### Teardown

To drop all tables:

```r
source("deleteDB.PractI.ParekhM.R")
```

---

## Data Source

- **Primary**: `https://s3.us-east-2.amazonaws.com/artificium.us/datasets/restaurant-visits-139874.csv`
- **Local sample**: `restaurant-visits-short.csv` (same schema)

CSV columns include VisitID, Restaurant, ServerEmpID, ServerName, VisitDate, VisitTime, MealType, PartySize, Genders, WaitTime, FoodBill, TipAmount, AlcoholBill, PaymentMethod, and loyalty customer fields.

---

## Reports

- **designDBSchema** — ER diagram, functional dependencies, normalization rationale
- **RevenueReport** — Total visits per restaurant; unique customers; loyalty metrics; revenue by year; trend line chart

---

## Author

**Mahip Parekh**
