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
library(scales)
library(DescTools)


##########################################################################################
#DATA SET UP
##########################################################################################
##########################################################################################
#PRSCRBR DATA SET UP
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


#filtering for any active prescribers 
prscrbr <- dbGetQuery(con, "SELECT * FROM prscrbr")

years <- unique(prscrbr$year)

prscrbr <- prscrbr %>%
  group_by(NPI) %>%
  filter(all(years %in% year)) %>%
  ungroup()

prscrbr_1 <- prscrbr %>%
  group_by(year)%>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

write.csv(prscrbr_1, "/N/slate/madkpott/ALL_ACTIVE_PRSCRBR_20172023.csv")

#####################################################################################################
#getting metformin cohort, prescribed metfromin 2015 or 2016


#2015
dbExecute(con, "CREATE TABLE prscrbr_2015_2 AS
                             SELECT * FROM read_csv_auto('/N/slate/madkpott/PartD/prescriber/rawdata/prscrbr_2015.csv',
                             all_varchar=true, store_rejects = true, strict_mode=false, null_padding= true);")


dbExecute(con, "ALTER TABLE prscrbr_2015_2
RENAME COLUMN Prscrbr_NPI TO NPI;")

dbExecute(con, "ALTER TABLE prscrbr_2015_2
ADD COLUMN year INT;")

dbExecute(con, "UPDATE prscrbr_2015_2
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
select * from prscrbr_2015_2 
union 
select * from prscrbr_2016;")


dbExecute(con, "UPDATE prscrbr_met
          SET Gnrc_Name = UPPER(Gnrc_Name);")


#getting prscrbrs that prescribed GLP1
prscrbr_metformin <- dbGetQuery(con, "SELECT * FROM prscrbr_met 
                      WHERE Gnrc_Name LIKE '%METFORMIN%'")


prscrbr_active <- read.csv("/N/slate/madkpott/ALL_ACTIVE_PRSCRBR_20172023.csv")

prscrbr_metformin <- prscrbr_metformin %>% filter(NPI %in% prscrbr_active$NPI)

write.csv(prscrbr_metformin, "/N/slate/madkpott/prscrbr_met_20152016_ACTIVE_20172023.csv")

prscrb_met <- read.csv("/N/slate/madkpott/prscrbr_met_20152016_ACTIVE_20172023.csv")

######################################################################################################
#only keeping ACTIVE NPIs from 2017-2023 that prescribed metfromin in 2015 and 2016 and prescribed a GLP1

tax_met <- read.csv("/N/slate/madkpott/tax_ACTIVE_20172023_prev_METFORMIN.csv")

tax_met$X.2 <- NULL
tax_met$X.1 <- NULL
tax_met$X <- NULL

##################################################################################################
#now we have prscrbr_met = which is the set of NPIs that prescried metformin 2015 or 2016 and are active 2017-2023
#and we have tax_met, which is the active NPIs that prescribed metformin 2015-2016 and DID prescribe a GLP1

#Now we want to get prev_metformin prescribers who DID NOT prescribe a GLP1 2017-2023 and were active in 
#all of those years

#taking the NPIs from prscrbr_met that ARE NOT in tax_met
noGLP1_prevmet <- prscrb_met[!prscrb_met$NPI %in% tax_met$NPI, ]

#keeping only one row of each NPI
base <- noGLP1_prevmet %>% distinct(NPI)#55286

#giving each NPI a year row 2017-2023
years_range <- 2017:2023

base <- base %>%
  expand(NPI, year = years_range)

#now giving them their taxonomy code by year
tax_allyrs <- read.csv("/N/slate/madkpott/tax_all.csv")
tax_allyrs$NPI <- toupper(tax_allyrs$npi)
tax_allyrs$NPI <- as.integer(tax_allyrs$NPI)

noGLP1_prevmet <- left_join(base, tax_allyrs, by = c("NPI", "year"))

write.csv(noGLP1_prevmet, "/N/slate/madkpott/tax_noGLP1rx_prevmet_ACTIVE_20172023.csv")

#################################################################################################
#Specialty for early adopters

#getting the groups together
df <- noGLP1_prevmet %>%
  mutate(
    Classification = case_when(
      str_detect(Classification, regex("surgery", ignore_case = TRUE)) ~ "Surgery",
      
      str_detect(Classification, regex("Family Practice|General Practice|General Medicine|Pediatrics|Family Medicine", ignore_case = TRUE)) ~ "Primary Care Physicians",
      
      str_detect(Classification, regex("dietary", ignore_case = TRUE)) ~ "Dietitian & Nutritionist",
      
      TRUE ~ Classification
    )
  )


df$Grouping <- str_replace(df$Grouping, 
                           "Allopathic & Osteopathic Physicians", "AOP")
df$Grouping <- str_replace(df$Grouping, 
                           "Physician Assistants & Advanced Practice Nursing Providers", "PA & NP")
df$Grouping <- str_replace(df$Grouping, 
                           "Student in an Organized Health Care Education/Training Program", "Student")


#editing the new group
df$Classification <- str_replace(df$Classification, 
                                 "Dietitian & Nutritionist", "Nutritionist")

df$Classification <- str_replace(df$Classification, 
                                 "Dietitian, Registered", "Nutritionist")

#pasting just group_class
df$group_class <- paste(df$Grouping, df$Classification, sep=": ")


#editing
df$group_class[grepl("Technician", df$group_class)] <- "Technical Service Provider"

df$group_class[grepl("Other Service Provider", df$group_class)] <- "Other Service Provider"

df$group_class[grepl("AOP:Hospitalist", df$group_class)] <- "Hospitalist"

df$group_class[grepl("Hospitalist", df$group_class)] <- "Hospitalist"

df$group_class[grepl("Hospitals", df$group_class)] <- "Hospitalist"

df$group_class[grepl("Nursing & Custodial Care Facilities", df$group_class)] <- "Nursing & Custodial Care Facilities"

df$group_class[grepl("Agencies", df$group_class)] <- "Agency"

df$group_class[grepl("Managed Care Organization", df$group_class)] <- "Managed Care Organization"

df$group_class[grepl("Hospital Units", df$group_class)] <- "Hospitalist"

df$group_class[grepl("Dental Providers", df$group_class)] <- "Dental Providers"

df$group_class[grepl("Behavioral Health & Social Service Providers", df$group_class)] <- "Behavioral Health & Social Service Providers"

df$group_class[grepl("Nursing Service Providers", df$group_class)] <- "Nursing Service Providers"

df$group_class[grepl("Nursing Service Related Providers", df$group_class)] <- "Nursing Service Providers"

df$group_class[grepl("Nursing Home Administrator", df$group_class)] <- "Nursing Service Providers"

df$group_class[grepl("Respiratory, Developmental, Rehabilitative and Restorative Service Providers", df$group_class)] <- "Respiratory, Developmental, Rehabilitative and Restorative Service Providers"

df$group_class[grepl("Suppliers", df$group_class)] <- "Suppliers"

df$group_class[grepl("Speech, Language, and Hearing", df$group_class)] <- "Speech, Language, and Hearing"

df$group_class[grepl("Residential Treatment Facilities", df$group_class)] <- "Residential Treatment Facilities"

df$group_class[grepl("Managed Care Organization", df$group_class)] <- "MCO/Group Facility/Agency"

df$group_class[grepl("Nursing & Custodial Care Facilities", df$group_class)] <- "MCO/Group Facility/Agency"

df$group_class[grepl("Group: Multi-Specialty", df$group_class)] <- "MCO/Group Facility/Agency"

df$group_class[grepl("Agency", df$group_class)] <- "MCO/Group Facility/Agency"

df$group_class[grepl("Group: Single Specialty", df$group_class)] <- "MCO/Group Facility/Agency"

df$group_class[grepl("PA & NP", df$group_class)] <- "PA/NP/Other Nursing Specialties"

df$group_class[grepl("Nursing Service Providers", df$group_class)] <- "PA/NP/Other Nursing Specialties"

df$group_class[grepl("Student, Health Care", df$group_class)] <- "Student"

df$group_class[grepl("Speech, Language", df$group_class)] <- "Speech, Language, and Hearing"

df$group_class[grepl("Podiatric Medicine & Surgery Service Providers", df$group_class)] <- "Podiatric Medicine & Surgery Service Providers"


#now getting specialization
df$group_class_spec <- paste(df$group_class, df$Specialization, sep=": ")

df$group_class_spec <- ifelse(endsWith(df$group_class_spec, ": "), paste0(df$group_class_spec, "NA"), df$group_class_spec)


#limiting to one NPI per group_class_spec
df <- df %>%
  distinct(NPI, group_class_spec, .keep_all = TRUE) %>% ungroup()


#grouping
group <- df %>% 
  group_by(group_class)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(group, aes(x = reorder(group_class, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 classifications for diabetes care non-GLP1 prescribers by percent", 
       y = "Percent", 
       x = NULL) +
  coord_flip()+
  theme_minimal()


#INTERNAL MEDICINE
group_spec_int <- df %>% 
  filter(Classification == "Internal Medicine") %>%
  group_by(group_class_spec)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(group_spec_int, aes(x = reorder(group_class_spec, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 specializations for IM diabetes care non-GLP1 prescribers", 
       y = "Percent of prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()



#PRIMARY CARE MEDICINE
group_spec_pcp <- df %>% 
  filter(Classification == "Primary Care Physicians") %>%
  group_by(group_class_spec)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(group_spec_pcp, aes(x = reorder(group_class_spec, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 specializations for PC diabetes care non-GLP1 prescribers", 
       y = "Percent of Prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()



#NP MEDICINE
group_spec_NP <- df %>% 
  filter(group_class == "PA/NP/Other Nursing Specialties") %>%
  group_by(group_class_spec)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(group_spec_NP, aes(x = reorder(group_class_spec, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 specializations for nursing diabetes care for non-GLP1 prescribers", 
       y = "Percent of prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()

#######################################################################################

#gender
gen <- noGLP1_prevmet %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  mutate(gender =  ifelse(pgender == "F", 1, 0))

gen <- noGLP1_prevmet %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  group_by(pgender)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total *100)

gen <- gen %>% drop_na()

gen <- gen %>%
  mutate(percent = round(percent, 2))

ggplot(gen, aes(x = "", y = percent, fill = pgender)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  theme_void() +
  labs(title = "Percent of early GLP1 prescribers by gender", fill = "Gender")+
  geom_text(aes(label = percent), position = position_stack(vjust = 0.5))

########################################################################
#years of practice
noGLP1_prevmet  <- noGLP1_prevmet %>%
  separate(col=enumeration_date, into=c('enu_day', 'enu_month', "enu_year"), sep='/', remove = FALSE)

yop <- noGLP1_prevmet %>%
  group_by(NPI)%>%
  arrange(desc(year)) %>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

yop$enu_year <- as.numeric(yop$enu_year)

yop$yrs_of_practice <- (yop$year - yop$enu_year)

mean <- mean(yop$yrs_of_practice, na.rm = TRUE) #15

med <- median(yop$yrs_of_practice, na.rm = TRUE) #17

quartiles <- quantile(yop$yrs_of_practice, probs = c(0.25, 0.5, 0.75), na.rm = TRUE) #14 17 17


############################################################################################
#COUNTY LEVEL CHARACTERISTICS
years <- 2017:2023

CHR <- NULL

for (year in years) {
  
  file <- read_excel(paste0("/N/slate/madkpott/countyhealthrankings/CHR/",year, "_CHR.xlsx"))
  
  file$year <- year
  
  assign(paste0("CHR_", year), file)
  
  rm(file)
}


#making the zip just the first 5 digits
noGLP1_prevmet$ploczip <- substr(noGLP1_prevmet$ploczip, 1, 5)

noGLP1_prevmet$ZIP <- noGLP1_prevmet$ploczip

noGLP1_prevmet$ZIP <- stri_pad_left(str=noGLP1_prevmet$ZIP,5, pad = "0")


#converting zip codes to fip codes to merge with CHR
ZC_2017 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122017.xlsx")
ZC_2017 <- ZC_2017 %>% mutate(year = 2017)
colnames(ZC_2017)[2] <- "FIPS"


ZC_2018 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122018.xlsx")
ZC_2018 <- ZC_2018 %>% mutate(year = 2018)
colnames(ZC_2018)[2] <- "FIPS"

ZC_2019 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122019.xlsx")
ZC_2019 <- ZC_2019 %>% mutate(year = 2019)
colnames(ZC_2019)[2] <- "FIPS"

ZC_2020 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122020.xlsx")
ZC_2020 <- ZC_2020 %>% mutate(year = 2020)
colnames(ZC_2020)[2] <- "FIPS"

ZC_2021 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122021.xlsx")
ZC_2021 <- ZC_2021 %>% mutate(year = 2021)
colnames(ZC_2021)[2] <- "FIPS"

ZC_2022 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122022.xlsx")
ZC_2022 <- ZC_2022 %>% mutate(year = 2022)
colnames(ZC_2022)[2] <- "FIPS"

ZC_2023 <- read_excel("/N/slate/madkpott/county_area/ZIP_COUNTY_122023.xlsx")
ZC_2023 <- ZC_2023 %>% mutate(year = 2023)
colnames(ZC_2023)[2] <- "FIPS"


#merging ZC and CHR
CHR_2017 <- merge(CHR_2017, ZC_2017, by=c("FIPS", "year"))
CHR_2018 <- merge(CHR_2018, ZC_2018, by=c("FIPS", "year"))
CHR_2019 <- merge(CHR_2019, ZC_2019, by=c("FIPS", "year"))
CHR_2020 <- merge(CHR_2020, ZC_2020, by=c("FIPS", "year"))
CHR_2021 <- merge(CHR_2021, ZC_2021, by=c("FIPS", "year"))
CHR_2022 <- merge(CHR_2022, ZC_2022, by=c("FIPS", "year"))
CHR_2023 <- merge(CHR_2023, ZC_2023, by=c("FIPS", "year"))

CHR_2017 <- CHR_2017[, -c(20:23)]
CHR_2018 <- CHR_2018[, -c(20:23)]
CHR_2019 <- CHR_2019[, -c(20:23)]
CHR_2020 <- CHR_2020[, -c(20:23)]
CHR_2021 <- CHR_2021[, -c(20:25)]
CHR_2022 <- CHR_2022[, -c(20:25)]
CHR_2023 <- CHR_2023[, -c(20:25)]


col_names <- colnames(CHR_2019)
colnames(CHR_2017) <- col_names
colnames(CHR_2018) <- col_names
colnames(CHR_2019) <- col_names
colnames(CHR_2021) <- col_names
colnames(CHR_2022) <- col_names
colnames(CHR_2023) <- col_names


#merging with area to get population density 
area_2017 <- counties(year = 2017, cb = TRUE)
area_2017$FIPS <- paste(area_2017$STATEFP, area_2017$COUNTYFP, sep = "")
area_2017$area_sqmi <- (area_2017$ALAND)* 0.000000386102
area_2017 <- area_2017 %>% select(FIPS, area_sqmi, NAME)
CHR_2017 <- merge(CHR_2017, area_2017, by = c("FIPS"), all.x = TRUE)


area_2018 <- counties(year = 2018, cb = TRUE)
area_2018$FIPS <- paste(area_2018$STATEFP, area_2018$COUNTYFP, sep = "")
area_2018$area_sqmi <- (area_2018$ALAND)* 0.000000386102
area_2018 <- area_2018 %>% select(FIPS, area_sqmi, NAME)
CHR_2018 <- merge(CHR_2018, area_2018, by = c("FIPS"), all.x = TRUE)


area_2019 <- counties(year = 2019, cb = TRUE)
area_2019$FIPS <- paste(area_2019$STATEFP, area_2019$COUNTYFP, sep = "")
area_2019$area_sqmi <- (area_2019$ALAND)* 0.000000386102
area_2019 <- area_2019 %>% select(FIPS, area_sqmi, NAME)
CHR_2019 <- merge(CHR_2019, area_2019, by = c("FIPS"), all.x = TRUE)


area_2020 <- counties(year = 2020, cb = TRUE)
area_2020$FIPS <- paste(area_2020$STATEFP, area_2020$COUNTYFP, sep = "")
area_2020$area_sqmi <- (area_2020$ALAND)* 0.000000386102
area_2020 <- area_2020 %>% select(FIPS, area_sqmi, NAME)
CHR_2020 <- merge(CHR_2020, area_2020, by = c("FIPS"), all.x = TRUE)


area_2021 <- counties(year = 2021, cb = TRUE)
area_2021$FIPS <- paste(area_2021$STATEFP, area_2021$COUNTYFP, sep = "")
area_2021$area_sqmi <- (area_2021$ALAND)* 0.000000386102
area_2021 <- area_2021 %>% select(FIPS, area_sqmi, NAME)
CHR_2021 <- merge(CHR_2021, area_2021, by = c("FIPS"), all.x = TRUE)


area_2022 <- counties(year = 2022, cb = TRUE)
area_2022$FIPS <- paste(area_2022$STATEFP, area_2022$COUNTYFP, sep = "")
area_2022$area_sqmi <- (area_2022$ALAND)* 0.000000386102
area_2022 <- area_2022 %>% select(FIPS, area_sqmi, NAME)
CHR_2022 <- merge(CHR_2022, area_2022, by = c("FIPS"), all.x = TRUE)


area_2023 <- counties(year = 2023, cb = TRUE)
area_2023$FIPS <- paste(area_2023$STATEFP, area_2023$COUNTYFP, sep = "")
area_2023$area_sqmi <- (area_2023$ALAND)* 0.000000386102
area_2023 <- area_2023 %>% select(FIPS, area_sqmi, NAME)
CHR_2023 <- merge(CHR_2023, area_2023, by = c("FIPS"), all.x = TRUE)


col_names <- colnames(CHR_2020)
colnames(CHR_2017) <- col_names
colnames(CHR_2018) <- col_names
colnames(CHR_2019) <- col_names
colnames(CHR_2021) <- col_names
colnames(CHR_2022) <- col_names
colnames(CHR_2023) <- col_names


#bind
CHR <- rbind(CHR_2017, CHR_2018, CHR_2019, CHR_2020, CHR_2021, CHR_2022, CHR_2023)

#distincting by zip code so only one zip code per year goes to one county
CHR <- CHR %>% distinct (ZIP, year, .keep_all = TRUE)

#merge met_early by ZIP code
noGLP1 <- merge(noGLP1_prevmet, CHR, by = c("year", "ZIP"))
no_GLP1_anti <- anti_join(noGLP1_prevmet, CHR, by = c("year", "ZIP"))
#237905 -> 222050 15855 lost in merging

noGLP1 <- noGLP1%>% distinct(NPI, FIPS, .keep_all = TRUE)
df1 <- noGLP1_prevmet %>% distinct(NPI, ZIP, .keep_all = TRUE)
#66058 unique NPI and ZIP combo

###################################################################################
#analysis on county level stats

#RESIDENTS PER SQUARE MILE
noGLP1$res_per_sqmi <- noGLP1$Population /noGLP1$area_sqmi

late_sqmi_mean <- mean(noGLP1$res_per_sqmi, na.rm = TRUE) # sqmi

late_sqmi_median <- median(noGLP1$res_per_sqmi, na.rm = TRUE) #788.2956 sqmi

late_sqmi_wemd <- Median(noGLP1$res_per_sqmi, weights = noGLP1$Population, na.rm = TRUE) #2420.924


#AVERAGE PERCENT ADULT OBESE
late_obs_mean <- mean(noGLP1$`% Obesity`, na.rm = TRUE) # percent

late_obs_med <- median(noGLP1$`% Obesity`, na.rm = TRUE) #27 percent

late_obs_wemd <- Median(noGLP1$`% Obesity`, weights = noGLP1$Population, na.rm = TRUE) #22


#AVERAGE PERCENT PHYSICALLY INACTIVE
late_pi_mean <- mean(noGLP1$`% Physically Inactive`, na.rm = TRUE) # percent

late_pi_med <- median(noGLP1$`% Physically Inactive`, na.rm = TRUE) #22

late_pi_wemd <- Median(noGLP1$`% Physically Inactive`, weights = noGLP1$Population, na.rm = TRUE) #18


#AVERAGE PERCENT DIABETIC
late_diab_mean <- mean(noGLP1$`% Adults with Diabetes`, na.rm = TRUE) # percent

late_diab_med <- median(noGLP1$`% Adults with Diabetes`, na.rm = TRUE) #9 percent

late_diab_wemd <- Median(noGLP1$`% Adults with Diabetes`, weights = noGLP1$Population, na.rm = TRUE) #9


#AVERAGE PERCENT UNINSURED
late_uni_mean <- mean(noGLP1$`% Uninsured`, na.rm = TRUE) # percent

late_uni_med <- median(noGLP1$`% Uninsured`, na.rm = TRUE) #14 percent

late_uni_wemd <- Median(noGLP1$`% Uninsured`, weights = noGLP1$Population, na.rm = TRUE) #15


#AVERAGE MEDIAN INCOME
noGLP1$`Median Household Income` <- as.numeric(noGLP1$`Median Household Income`)

late_inc_med <- median(noGLP1$`Median Household Income`, na.rm = TRUE) #57312

late_inc_wemd <- Median(noGLP1$`Median Household Income`, weights = noGLP1$Population, na.rm = TRUE) #61308


#AVERAGE RACE PERCENTAGE
late_black_med <- median(noGLP1$`% Black`, na.rm = TRUE) #8.2%
late_native_med <- median(noGLP1$`% American Indian & Alaska Native`, na.rm = TRUE) #0.7
late_asian_med <- median(noGLP1$`% Asian`, na.rm = TRUE) #4.2
late_HPI_med <- median(noGLP1$`% Native Hawaiian/Other Pacific Islander`, na.rm = TRUE) #0.1
late_white_med <- median(noGLP1$`% Non-Hispanic White`, na.rm = TRUE) #61.96716


late_black_wemd <- Median(noGLP1$`% Black`, weights = noGLP1$Population, na.rm = TRUE) #8.1
late_native_wemd <- Median(noGLP1$`% American Indian & Alaska Native`, weights = noGLP1$Population, na.rm = TRUE) #1.2
late_asian_wemd <- Median(noGLP1$`% Asian`, weights = noGLP1$Population, na.rm = TRUE) #12.2
late_HPI_wemd <- Median(noGLP1$`% Native Hawaiian/Other Pacific Islander`, weights = noGLP1$Population, na.rm = TRUE) #0.3
late_white_wemd <- Median(noGLP1$`% Non-Hispanic White`, weights = noGLP1$Population, na.rm = TRUE) #36.15974


#AVERAGE HISPANIC PERCENTAGE
late_hisp_mean <- mean(noGLP1$`% Hispanic`, na.rm = TRUE) #%

late_hisp_med <- median(noGLP1$`% Hispanic`, na.rm = TRUE) #12.3%

late_hisp_wemd <- Median(noGLP1$`% Hispanic`, weights = noGLP1$Population, na.rm = TRUE) #33.5265%


#AVERAGE FEMALE PERCENTAGE
late_fem_mean <- mean(noGLP1$`% Female`, na.rm = TRUE) #%

late_fem_med <- median(noGLP1$`% Female`, na.rm = TRUE) #50.9%

late_fem_wemd <- Median(noGLP1$`% Female`, weights = noGLP1$Population, na.rm = TRUE) #50.70238%


#AVERAGE RURAL PERCENTAGE
late_rural_mean <- mean(noGLP1$`% Rural`, na.rm = TRUE) #%

late_rural_med <- median(noGLP1$`% Rural`, na.rm = TRUE) #5.1%

late_rural_wemd <- Median(noGLP1$`% Rural`, weights = noGLP1$Population, na.rm = TRUE) #0.6052184%









