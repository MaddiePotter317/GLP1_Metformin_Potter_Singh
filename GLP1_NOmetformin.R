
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
library(tigris)

##############################################################################
#setting up the data

#loading in ALL NPIs that prescribed a GLP1 at least once from 2017-2023
#this includes with taxonomy code
GLP1 <- read.csv("/N/slate/madkpott/tax_all_20172023_GLP1.csv")

#now loading in all active prescribers in all years 2017-2023
active <- read.csv("/N/slate/madkpott/ALL_ACTIVE_PRSCRBR_20172023.csv")

#getting GLP1 prescribers who were active from all years in 2017-2023
GLP1_active <- GLP1 %>% filter(NPI %in% active$NPI)

#now filtering out prescribers from GLP1_active who prescribed metformin from 2015-2016
#this will leave us with only NPIs who prescribed GLP1 but did not previously
#prescribe metformin
met <- read.csv("/N/slate/madkpott/prscrbr_met_20152016_ACTIVE_20172023.csv")

#taking the NPIs from prscrbr_met that ARE NOT in tax_met
GLP1_nomet <- GLP1_active[!GLP1_active$NPI %in% met$NPI, ]

write.csv(GLP1_nomet, "/N/slate/madkpott/GLP1nomet_ACTIVE_20172023.csv")

GLP1_nomet <- read.csv("/N/slate/madkpott/GLP1nomet_ACTIVE_20172023.csv")

##############################################################################
#NOW we have GLP1_nomet which is GLP1 prescribers who prescribed GLP1 2017-2023
#who did not prescribe metformin 2015-2016 and were active 2017-2023. 
#but we need GLP1 prescribers who were active ALSO 2015-2016 

#to do that load duckdb
con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")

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

df_1516 <-dbGetQuery(con, "SELECT DISTINCT NPI 
          FROM prscrbr_met")

dbDisconnect(con, shutdown = TRUE)

#now filter GLP1_nomet for NPIs that are also in df_1516
GLP1_nomet <- GLP1_nomet %>% filter(NPI %in% df_1516$NPI)

write.csv(GLP1_nomet, "/N/slate/madkpott/GLP1nomet_ACTIVE_20152023.csv")

GLP1_nomet <- read.csv("/N/slate/madkpott/GLP1nomet_ACTIVE_20152023.csv")

#################################################################################################
#Specialty for early adopters

#getting the groups together
df <- GLP1_nomet %>%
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
  labs(title = "Top 5 classifications for non-diabetes care GLP1 prescribers by percent", 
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
  labs(title = "Top 5 specializations for IM non-diabetes care GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for PC non-diabetes care GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for nursing non-diabetes care for GLP1 prescribers", 
       y = "Percent of prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()

#######################################################################################

#gender
gen <- GLP1_nomet %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  mutate(gender =  ifelse(pgender == "F", 1, 0))

gen <- GLP1_nomet %>%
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
GLP1_nomet  <- GLP1_nomet %>%
  separate(col=enumeration_date, into=c('enu_day', 'enu_month', "enu_year"), sep='/', remove = FALSE)

yop <- GLP1_nomet %>%
  group_by(NPI)%>%
  arrange(desc(year)) %>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

yop$enu_year <- as.numeric(yop$enu_year)

yop$yrs_of_practice <- (yop$year - yop$enu_year)

mean <- mean(yop$yrs_of_practice, na.rm = TRUE) 

med <- median(yop$yrs_of_practice, na.rm = TRUE) #12

quartiles <- quantile(yop$yrs_of_practice, probs = c(0.25, 0.5, 0.75), na.rm = TRUE) #8 12 16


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
GLP1_nomet$ploczip <- substr(GLP1_nomet$ploczip, 1, 5)

GLP1_nomet$ZIP <- GLP1_nomet$ploczip

GLP1_nomet$ZIP <- stri_pad_left(str=GLP1_nomet$ZIP,5, pad = "0")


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
nomet <- merge(GLP1_nomet, CHR, by = c("year", "ZIP"))
no_met_anti <- anti_join(GLP1_nomet, CHR, by = c("year", "ZIP"))
#3549 lost in merging

nomet <- nomet%>% distinct(NPI, FIPS, .keep_all = TRUE)
df1 <- noGLP1_prevmet %>% distinct(NPI, ZIP, .keep_all = TRUE)
#25841 unique NPI and FIP

###################################################################################
#analysis on county level stats

#RESIDENTS PER SQUARE MILE
nomet$res_per_sqmi <- nomet$Population /nomet$area_sqmi

late_sqmi_mean <- mean(nomet$res_per_sqmi, na.rm = TRUE) # sqmi

late_sqmi_median <- median(nomet$res_per_sqmi, na.rm = TRUE) #488.6527 sqmi

late_sqmi_wemd <- Median(nomet$res_per_sqmi, weights = nomet$Population, na.rm = TRUE) #2420.924


#AVERAGE PERCENT ADULT OBESE
late_obs_mean <- mean(nomet$`% Obesity`, na.rm = TRUE) # percent

late_obs_med <- median(nomet$`% Obesity`, na.rm = TRUE) #31 percent

late_obs_wemd <- Median(nomet$`% Obesity`, weights = nomet$Population, na.rm = TRUE) #29


#AVERAGE PERCENT PHYSICALLY INACTIVE
late_pi_mean <- mean(nomet$`% Physically Inactive`, na.rm = TRUE) # percent

late_pi_med <- median(nomet$`% Physically Inactive`, na.rm = TRUE) #24

late_pi_wemd <- Median(nomet$`% Physically Inactive`, weights = nomet$Population, na.rm = TRUE) #22


#AVERAGE PERCENT DIABETIC
late_diab_mean <- mean(nomet$`% Adults with Diabetes`, na.rm = TRUE) # percent

late_diab_med <- median(nomet$`% Adults with Diabetes`, na.rm = TRUE) #10 percent

late_diab_wemd <- Median(nomet$`% Adults with Diabetes`, weights = nomet$Population, na.rm = TRUE) #10


#AVERAGE PERCENT UNINSURED
late_uni_mean <- mean(nomet$`% Uninsured`, na.rm = TRUE) # percent

late_uni_med <- median(nomet$`% Uninsured`, na.rm = TRUE) #12 percent

late_uni_wemd <- Median(nomet$`% Uninsured`, weights = nomet$Population, na.rm = TRUE) #12


#AVERAGE MEDIAN INCOME
nomet$`Median Household Income` <- as.numeric(nomet$`Median Household Income`)

late_inc_med <- median(nomet$`Median Household Income`, na.rm = TRUE) #61906

late_inc_wemd <- Median(nomet$`Median Household Income`, weights = nomet$Population, na.rm = TRUE) #70390


#AVERAGE RACE PERCENTAGE
late_black_med <- median(nomet$`% Black`, na.rm = TRUE) #8.2%
late_native_med <- median(nomet$`% American Indian & Alaska Native`, na.rm = TRUE) #0.7
late_asian_med <- median(nomet$`% Asian`, na.rm = TRUE) #4.2
late_HPI_med <- median(nomet$`% Native Hawaiian/Other Pacific Islander`, na.rm = TRUE) #0.1
late_white_med <- median(nomet$`% Non-Hispanic White`, na.rm = TRUE) #61.96716


late_black_wemd <- Median(nomet$`% Black`, weights = nomet$Population, na.rm = TRUE) #9.6
late_native_wemd <- Median(nomet$`% American Indian & Alaska Native`, weights = nomet$Population, na.rm = TRUE) #1.1
late_asian_wemd <- Median(nomet$`% Asian`, weights = nomet$Population, na.rm = TRUE) #7.7
late_HPI_wemd <- Median(nomet$`% Native Hawaiian/Other Pacific Islander`, weights = nomet$Population, na.rm = TRUE) #0.2
late_white_wemd <- Median(nomet$`% Non-Hispanic White`, weights = nomet$Population, na.rm = TRUE) #41.47122


#AVERAGE HISPANIC PERCENTAGE
late_hisp_mean <- mean(nomet$`% Hispanic`, na.rm = TRUE) #%

late_hisp_med <- median(nomet$`% Hispanic`, na.rm = TRUE) #9.11

late_hisp_wemd <- Median(nomet$`% Hispanic`, weights = nomet$Population, na.rm = TRUE) #30.69573%


#AVERAGE FEMALE PERCENTAGE
late_fem_mean <- mean(nomet$`% Female`, na.rm = TRUE) #%

late_fem_med <- median(nomet$`% Female`, na.rm = TRUE) #50.76424%

late_fem_wemd <- Median(nomet$`% Female`, weights = nomet$Population, na.rm = TRUE) #50.70511%


#AVERAGE RURAL PERCENTAGE
late_rural_mean <- mean(nomet$`% Rural`, na.rm = TRUE) #%

late_rural_med <- median(nomet$`% Rural`, na.rm = TRUE) #10.9%

late_rural_wemd <- Median(nomet$`% Rural`, weights = nomet$Population, na.rm = TRUE) 



#########################################################################################
#########################################################################################
#Graph
#########################################################################################

prscrbr_met <- read.csv("/N/slate/madkpott/prscrbr_metformin.csv")

GLP1_nomet <- read.csv("/N/slate/madkpott/GLP1nomet_ACTIVE_20152023.csv")

####################################################################################
##Interlude Doubling checking the numbers
check <- read.csv("/N/slate/madkpott/prscrbr_met_20152016_ACTIVE_20172023.csv")

G1 <- GLP1_nomet_1 %>% distinct(NPI)

C1 <- check %>% distinct(NPI)

m1 <- G1 %>% filter(NPI %in% C1$NPI)


####################################################################################

#adding a column to prscrbr_met that indicates prescribed metformin 
prscrbr_met <- prscrbr_met %>% mutate(metformin_prescriber = 1)
prscrbr_met <- prscrbr_met %>% select(NPI, year, metformin_prescriber)

#distincting on NPI and year
prscrbr_met <- prscrbr_met %>% distinct(NPI, year, .keep_all = TRUE)
GLP1_nomet_1 <- GLP1_nomet %>% distinct(NPI, year, .keep_all = TRUE)

#merging on to GLP1_nomet by year and NPI
df <- left_join(GLP1_nomet, prscrbr_met, by = c("NPI", "year"))

df$metformin_prescriber[is.na(df$metformin_prescriber)] <- 0


#graphing
df_1 <- df %>%
  group_by(year, metformin_prescriber) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(
    metformin_label = ifelse(metformin_prescriber == 1, "Metformin rx", "No Metformin rx")
  )

df_1 <- df_1%>%
  group_by(year) %>%
  mutate(
    total_year = sum(n),
    pct = n / total_year
  ) %>%
  ungroup()


df_1$metformin_label <- factor(
  df_1$metformin_label,
  levels = c("Metformin rx", "No Metformin rx") 
)


ggplot(df_1, aes(x = factor(year), y = n, fill = metformin_label)) +
  geom_col(position = "fill") +
  labs(y = "Proportion", title = "100% Stacked Bar Chart") +
  scale_y_continuous(labels = scales::percent)










