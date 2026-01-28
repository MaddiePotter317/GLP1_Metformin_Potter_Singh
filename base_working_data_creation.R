
library(data.table)
library(stringi)
library(stringr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(readxl)
library(zoo)
library(DBI)
library(duckdb)


##########################################################################################
##########################################################################################
#ALL ACTIVE PRESCRIBERS 2017-2023
##########################################################################################

#creates "ALL_ACTIVE_PRSCRBR_20172023.csv"


#getting all prescribing infromation from 2017-2023
con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")


#2017
dbExecute(con, "CREATE TABLE prscrbr_2017 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2017.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2017
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2017
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2017
SET year = 2017;")



#2018
dbExecute(con, "CREATE TABLE prscrbr_2018 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2018.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2018
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2018
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2018
SET year = 2018;")


#2019
dbExecute(con, "CREATE TABLE prscrbr_2019 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2019.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2019
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2019
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2019
SET year = 2019;")



#2020
dbExecute(con, "CREATE TABLE prscrbr_2020 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2020.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2020
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2020
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2020
SET year = 2020;")


#2021
dbExecute(con, "CREATE TABLE prscrbr_2021 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2021.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2021
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2021
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2021
SET year = 2021;")


#2022
dbExecute(con, "CREATE TABLE prscrbr_2022 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2022.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2022
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2022
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2022
SET year = 2022;")


#2023
dbExecute(con, "CREATE TABLE prscrbr_2023 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2023.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2023
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2023
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2023
SET year = 2023;")


#merging all together
dbExecute(con, "create table prscrbr as
select * from prscrbr_2017 
union 
select * from prscrbr_2018
union 
select * from prscrbr_2019
union
select * from prscrbr_2020
union 
select * from prscrbr_2021
union
select * from prscrbr_2022
union
select * from prscrbr_2023;")


#filtering for any active prescribers from 2017-2023
prscrbr <- dbGetQuery(con, "SELECT * FROM prscrbr")

years <- unique(prscrbr$year)

prscrbr <- prscrbr %>%
  group_by(NPI) %>%
  filter(all(years %in% year)) %>%
  ungroup()

prscrbr_1 <- prscrbr %>%
  group_by(year)%>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

write.csv(prscrbr_1, "/N/slate/madkpott/GLP1_Metformin_Potter_Singh/working_data/ALL_ACTIVE_PRSCRBR_20172023.csv")

#don't forget to disconnect duckdb when you are done using duckdb for the session!

##########################################################################################
##########################################################################################
#ALL NPPES TAXONOMY CODES 2017-2024, one code per person per year
##########################################################################################

#creates tax_all.csv

#NPPES characteristics
dbExecute(con, "
CREATE TABLE tax AS
SELECT * FROM read_parquet('/N/project/postdobbs/data/NPPES_raw_with_tax/merged_2017_2024.parquet')
")


#tax_group
dbExecute(con, "
CREATE TABLE tax_group_all AS
SELECT DISTINCT ON (NPI, year) *
FROM tax
ORDER BY NPI, year, month DESC
")


df_1 <- dbGetQuery(con, "SELECT * FROM tax_group_all")

write.csv(df_1, "/N/slate/madkpott/GLP1_Metformin_Potter_Singh/working_data/tax_all.csv")

##########################################################################################
##########################################################################################
#GLP1 prescribers 2017-2023
##########################################################################################

#duckdb

#getting all prescribing infromation from 2017-2023

con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")


#2017
dbExecute(con, "CREATE TABLE prscrbr_2017 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2017.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2017
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2017
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2017
SET year = 2017;")



#2018
dbExecute(con, "CREATE TABLE prscrbr_2018 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2018.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2018
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2018
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2018
SET year = 2018;")


#2019
dbExecute(con, "CREATE TABLE prscrbr_2019 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2019.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2019
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2019
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2019
SET year = 2019;")



#2020
dbExecute(con, "CREATE TABLE prscrbr_2020 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2020.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2020
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2020
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2020
SET year = 2020;")


#2021
dbExecute(con, "CREATE TABLE prscrbr_2021 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2021.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2021
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2021
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2021
SET year = 2021;")


#2022
dbExecute(con, "CREATE TABLE prscrbr_2022 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2022.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2022
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2022
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2022
SET year = 2022;")


#2023
dbExecute(con, "CREATE TABLE prscrbr_2023 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2023.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")



dbExecute(con, "ALTER TABLE prscrbr_2023
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2023
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2023
SET year = 2023;")


#merging all together
dbExecute(con, "create table prscrbr as
select * from prscrbr_2017 
union 
select * from prscrbr_2018
union 
select * from prscrbr_2019
union
select * from prscrbr_2020
union 
select * from prscrbr_2021
union
select * from prscrbr_2022
union
select * from prscrbr_2023;")


dbExecute(con, "UPDATE prscrbr
          SET Gnrc_Name = UPPER(Gnrc_Name);")


#getting prscrbrs that prescribed GLP1
prscrbr_GLP1 <- dbGetQuery(con, "SELECT * FROM prscrbr 
                      WHERE Gnrc_Name LIKE '%LIXISENATIDE%'
                                OR Gnrc_Name LIKE '%DULAGLUTIDE%'
                                OR Gnrc_Name LIKE '%SEMAGLUTIDE%'
                                OR Gnrc_Name LIKE '%LIRAGLUTIDE%'
                                OR Gnrc_Name LIKE '%EXENATIDE%'
                                OR Gnrc_Name LIKE '%TIRZEPATIDE%'")

#GLP1 prescribers from above stored here 2017-2023
prscrbr_GLP1 <- read.csv("/N/slate/madkpott/prscrbr_GLP1_ALL_20172023.csv")

dbDisconnect(con, shutdown = TRUE)

##########################################################################################
##########################################################################################
#NPPES TAXONOMY CODES 2017-2023 for only GLP1 prescribers
##########################################################################################

#this is GLP1 prescribers 2017-2023
prscrbr_GLP1 <- read.csv("/N/slate/madkpott/prscrbr_GLP1.csv")


duckdb_register(con, "prscrbr_GLP1", prscrbr_GLP1)


dbExecute(con, "CREATE TABLE tax_all_1 AS
SELECT NPI, year, taxonomy_code, 
pgender, ploczip, pcredential, enumeration_date, 
Grouping, Classification, Specialization
FROM tax_group_all")


tax_all <- dbGetQuery(con, "
  SELECT *
  FROM prscrbr_GLP1
  LEFT JOIN tax_all_1
  USING (NPI, year)
")

write.csv(tax_all, "/N/slate/madkpott/tax_all_20172023_GLP1.csv")


##########################################################################################
##########################################################################################
#2015-2016 METFORMIN PRESCRIBERS and filtering them to only be NPIs also active
#from 2017-2023
##########################################################################################

#creates prscrbr_met_20152016_ACTIVE_20172023.csv

#2015
dbExecute(con, "CREATE TABLE prscrbr_2015 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2015.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2015
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2015
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2015
SET year = 2015;")



#2016
dbExecute(con, "CREATE TABLE prscrbr_2016 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2016.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2016
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2016
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2016
SET year = 2016;")


#merging all together
dbExecute(con, "create table prscrbr_met as
select * from prscrbr_2015 
union 
select * from prscrbr_2016;")


dbExecute(con, "UPDATE prscrbr_met
          SET Gnrc_Name = UPPER(Gnrc_Name);")


#getting prscrbrs that prescribed GLP1
prscrbr_metformin <- dbGetQuery(con, "SELECT * FROM prscrbr_met 
                      WHERE Gnrc_Name LIKE '%METFORMIN%'")


prscrbr_active <- read.csv("/N/slate/madkpott/ALL_ACTIVE_PRSCRBR_20172023.csv")

#out of the metformin prescribing cohort, filtering down to prescribers who are 
#active (at least 1 prescription of any drug) from 2017-2023
prscrbr_metformin <- prscrbr_metformin %>% filter(NPI %in% prscrbr_active$NPI)

write.csv(prscrbr_metformin, "/N/slate/madkpott/GLP1_Metformin_Potter_Singh/working_data/prscrbr_met_20152016_ACTIVE_20172023.csv")


##########################################################################################
##########################################################################################
#previous metformin prescribers who prescribed GLP1 2017-2023 who are active for all 
#years 2017-2023. Data with taxonomy codes
##########################################################################################

tax_all <- read.csv("/N/slate/madkpott/tax_all_20172023_GLP1.csv")

tax_all <- tax_all %>% filter(NPI %in% prscrbr_metformin$NPI)

#The below dataset contains NPIs that previously prescribed metformin
#and are active from the years 2017-2023 and prescribed a GLP1
write.csv(tax_all, "/N/slate/madkpott/tax_ACTIVE_20172023_prev_METFORMIN.csv")











