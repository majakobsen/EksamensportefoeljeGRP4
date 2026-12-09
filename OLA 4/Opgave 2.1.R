# Opgave 2 - SQL
# -------------------

library(RMariaDB)
library(DBI)
library(dplyr)

con <- dbConnect(
  RMariaDB::MariaDB(),
  host = "127.0.0.1",
  port = 3306,
  username = "root",
  password = "root123"
)

dbExecute(con, "USE bilbasen_ola")

# 2.1
# Opret tabellerne

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS Forhandler (
    forhandlerid VARCHAR(100) PRIMARY KEY
  )
")

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS Bil (
    carid VARCHAR(30) PRIMARY KEY,
    maerke VARCHAR(100),
    model VARCHAR(255),
    registrering VARCHAR(30),
    link TEXT,
    forhandlerid VARCHAR(100),
    FOREIGN KEY (forhandlerid)
      REFERENCES Forhandler(forhandlerid)
  )
")

dbExecute(con, "
  CREATE TABLE IF NOT EXISTS BilObservation (
    observationid INT AUTO_INCREMENT PRIMARY KEY,
    carid VARCHAR(30) NOT NULL,
    scrapedate DATETIME NOT NULL,
    pris DECIMAL(12,2),
    kilometer INT,
    sold BOOLEAN DEFAULT FALSE,
    forrige_observationid INT,
    FOREIGN KEY (carid)
      REFERENCES Bil(carid),
    FOREIGN KEY (forrige_observationid)
      REFERENCES BilObservation(observationid)
  )
")

dbListTables(con)

