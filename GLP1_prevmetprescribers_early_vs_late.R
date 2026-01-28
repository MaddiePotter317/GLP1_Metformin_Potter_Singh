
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
library(tigris)


##########################################################################################
#DATA LOADING
##########################################################################################
##########################################################################################


##################################################################################################
#graph for metformin 
  #Out of previously prescribing Metforming NPIs who are active 2017-2023, how many of them prescribed
  #metformin each year

#Getting the NPIs that prev rx met and are active 2017-2023, creating a matrix for merging
prevmet_uniq <- prscrbr_metformin %>% distinct(NPI) #175639

years_range <- 2017:2023

dt <- prevmet_uniq %>%
  crossing(year = years_range)


#taking all the GLP1 prescribers from tax_all, adding a column to indicate a merge, and mergeing by year and NPI
GLP1 <- tax_all %>% mutate(GLP1_prescriber = 1)

GLP1 <- GLP1 %>% group_by(year)%>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

GLP1$NPI <- as.character(GLP1$NPI)

prevmet_GLP1 <- left_join(dt, GLP1, by = c("NPI", "year"))

prevmet_GLP1$GLP1_prescriber[is.na(prevmet_GLP1$GLP1_prescriber)] <- 0


#graphing
df_1 <- prevmet_GLP1 %>%
  group_by(year, GLP1_prescriber) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(
    GLP1_label = ifelse(GLP1_prescriber == 1, "GLP1 rx", "No GLP1 rx")
  )

df_1 <- df_1%>%
  group_by(year) %>%
  mutate(
    total_year = sum(n),
    pct = n / total_year
  ) %>%
  ungroup()


df_1$GLP1_label <- factor(
  df_1$GLP1_label,
  levels = c("GLP1 rx", "No GLP1 rx") 
)


ggplot(df_1, aes(x = factor(year), y = n, fill = GLP1_label)) +
  geom_bar(stat = "identity") +
  geom_text(
    aes(
      label = scales::percent(pct, accuracy = 1)
    ),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3
  ) + scale_fill_manual(values = c("No GLP1 rx" = "#1f77b4",
                                   "GLP1 rx" = "#ff7f0e")) +
  labs(
    x = "Year",
    y = "Number of New GLP1 Prescribers",
    fill = "GLP1 Prescription",
    title = "Percent of previously Metformin prescribing NPIs that prescribe GLP1s"
  )+
  theme_minimal()+
  theme(axis.title.y = element_blank(), axis.title.x = element_blank(),
        axis.text.y = element_blank())


##################################################################################################
##################################################################################################
#EARLY VS LATE PRESCRIBERS
##################################################################################################
##################################################################################################
#EARLY

met_early <- tax_met %>%
  filter(year == 2017 | year == 2018 | year == 2019) #237905


#################################################################################################
#Specialty for early adopters

#getting the groups together
df <- met_early %>%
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
early_group <- df %>% 
  group_by(group_class)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(early_group, aes(x = reorder(group_class, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 classifications for diabetes care early GLP1 prescribers by percent", 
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
  labs(title = "Top 5 specializations for IM diabetes care early GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for PC diabetes care early GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for nursing diabetes care for early GLP1 prescribers", 
       y = "Percent of prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()



#gender
early_gen_1 <- met_early %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  mutate(gender =  ifelse(pgender == "F", 1, 0))

early_gen <- met_early %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  group_by(pgender)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total *100)

early_gen <- early_gen %>% drop_na()

early_gen <- early_gen %>%
  mutate(percent = round(percent, 2))

ggplot(early_gen, aes(x = "", y = percent, fill = pgender)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  theme_void() +
  labs(title = "Percent of early GLP1 prescribers by gender", fill = "Gender")+
  geom_text(aes(label = percent), position = position_stack(vjust = 0.5))


#years of practice
met_early  <- met_early %>%
  separate(col=enumeration_date, into=c('enu_day', 'enu_month', "enu_year"), sep='/', remove = FALSE)

early_yop <- met_early %>%
  group_by(NPI)%>%
  arrange(desc(year)) %>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

early_yop$enu_year <- as.numeric(early_yop$enu_year)

early_yop$yrs_of_practice <- (early_yop$year - early_yop$enu_year)

mean <- mean(early_yop$yrs_of_practice, na.rm = TRUE) #11.5

med <- median(early_yop$yrs_of_practice, na.rm = TRUE) #13

quartiles <- quantile(early_yop$yrs_of_practice, probs = c(0.25, 0.5, 0.75), na.rm = TRUE) #11 13 13

############################################################################################
#COUNTY LEVEL CHARACTERISTICS
years <- 2017:2019

CHR <- NULL

for (year in years) {
  
  file <- read_excel(paste0("/N/slate/madkpott/countyhealthrankings/CHR/",year, "_CHR.xlsx"))
  
  file$year <- year
  
  assign(paste0("CHR_", year), file)
  
  rm(file)
}


#making the zip just the first 5 digits
met_early$ploczip <- substr(met_early$ploczip, 1, 5)

met_early$ZIP <- met_early$ploczip

met_early$ZIP <- stri_pad_left(str=met_early$ZIP,5, pad = "0")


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



#merging ZC and CHR
CHR_2017 <- merge(CHR_2017, ZC_2017, by=c("FIPS", "year"))
CHR_2018 <- merge(CHR_2018, ZC_2018, by=c("FIPS", "year"))
CHR_2019 <- merge(CHR_2019, ZC_2019, by=c("FIPS", "year"))

CHR_2017 <- CHR_2017[, -c(20:23)]
CHR_2018 <- CHR_2018[, -c(20:23)]
CHR_2019 <- CHR_2019[, -c(20:23)]

col_names <- colnames(CHR_2019)
colnames(CHR_2017) <- col_names
colnames(CHR_2018) <- col_names
colnames(CHR_2019) <- col_names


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


#bind
CHR_early <- rbind(CHR_2017, CHR_2018, CHR_2019)

#distincting by zip code so only one zip code per year goes to one county
CHR_early <- CHR_early %>% distinct (ZIP, year, .keep_all = TRUE)

#merge met_early by ZIP code
met_early_join <- merge(met_early, CHR_early, by = c("year", "ZIP"))
met_early_antijoin <- anti_join(met_early, CHR_early, by = c("year", "ZIP"))
#237905 -> 222050 15855 lost in merging

met_early_join <- met_early_join%>% distinct(NPI, FIPS, .keep_all = TRUE)
#66058 unique NPI and FIP combo

###################################################################################
#analysis on county level stats

#RESIDENTS PER SQUARE MILE
met_early_join$res_per_sqmi <- met_early_join$Population /met_early_join$area_sqmi

early_sqmi_mean <- mean(met_early_join$res_per_sqmi, na.rm = TRUE) # sqmi

early_sqmi_median <- median(met_early_join$res_per_sqmi, na.rm = TRUE) #381.5473 sqmi

early_sqmi_wemd <- Median(met_early_join$res_per_sqmi, weights = met_early_join$Population, na.rm = TRUE) #2498.136



#AVERAGE PERCENT ADULT OBESE
early_obs_mean <- mean(met_early_join$`% Obese`, na.rm = TRUE) # percent

early_obs_med <- median(met_early_join$`% Obese`, na.rm = TRUE) #30 percent

early_obs_wemd <- Median(met_early_join$`% Obese`, weights = met_early_join$Population, na.rm = TRUE) #25


#AVERAGE PERCENT PHYSICALLY INACTIVE
early_pi_mean <- mean(met_early_join$`% Physically Inactive`, na.rm = TRUE) # percent

early_pi_med <- median(met_early_join$`% Physically Inactive`, na.rm = TRUE) #23 percent

early_pi_wemd <- Median(met_early_join$`% Physically Inactive`, weights = met_early_join$Population, na.rm = TRUE) #20


#AVERAGE PERCENT DIABETIC
early_diab_mean <- mean(met_early_join$`% Diabetic`, na.rm = TRUE) # percent

early_diab_med <- median(met_early_join$`% Diabetic`, na.rm = TRUE) #10 percent

early_diab_wemd <- Median(met_early_join$`% Diabetic`, weights = met_early_join$Population, na.rm = TRUE) #9


#AVERAGE PERCENT UNINSURED
early_uni_mean <- mean(met_early_join$`% Uninsured`, na.rm = TRUE) # percent

early_uni_med <- median(met_early_join$`% Uninsured`, na.rm = TRUE) #14 percent

early_uni_wemd <- Median(met_early_join$`% Uninsured`, weights = met_early_join$Population, na.rm = TRUE) #15


#AVERAGE MEDIAN INCOME
met_early_join$`Median household income` <- as.numeric(met_early_join$`Median household income`)

early_inc_med <- median(met_early_join$`Median household income`, na.rm = TRUE) #53088.5

early_inc_wemd <- Median(met_early_join$`Median household income`, weights = met_early_join$Population, na.rm = TRUE) #60270


#AVERAGE RACE PERCENTAGE
early_AA_med <- median(met_early_join$`% African American`, na.rm = TRUE) #8.1%
early_native_med <- median(met_early_join$`% American Indian/Alaskan Native`, na.rm = TRUE) #0.6
early_asian_med <- median(met_early_join$`% Asian`, na.rm = TRUE) #2.5
early_HPI_med <- median(met_early_join$`% Native Hawaiian/Other Pacific Islander`, na.rm = TRUE) #0.1
early_white_med <- median(met_early_join$`% Non-Hispanic White`, na.rm = TRUE) #69.59114%

early_black_wemd <- Median(met_early_join$`% African American`, weights = met_early_join$Population, na.rm = TRUE) #9.7
early_native_wemd <- Median(met_early_join$`% American Indian/Alaskan Native`, weights = met_early_join$Population, na.rm = TRUE) #1.1
early_asian_wemd <- Median(met_early_join$`% Asian`, weights = met_early_join$Population, na.rm = TRUE) #7.4
early_HPI_wemd <- Median(met_early_join$`% Native Hawaiian/Other Pacific Islander`, weights = met_early_join$Population, na.rm = TRUE) #0.2
early_white_wemd <- Median(met_early_join$`% Non-Hispanic White`, weights = met_early_join$Population, na.rm = TRUE) #42.27714


#AVERAGE HISPANIC PERCENTAGE
early_hisp_mean <- mean(met_early_join$`% Hispanic`, na.rm = TRUE) #%

early_hisp_med <- median(met_early_join$`% Hispanic`, na.rm = TRUE) #7.6%

early_hisp_wemd <- Median(met_early_join$`% Hispanic`, weights = met_early_join$Population, na.rm = TRUE) #30.53546


#AVERAGE FEMALE PERCENTAGE
early_fem_mean <- mean(met_early_join$`% Female`, na.rm = TRUE) #%

early_fem_med <- median(met_early_join$`% Female`, na.rm = TRUE) #50.84332%

early_fem_wemd <- Median(met_early_join$`% Female`, weights = met_early_join$Population, na.rm = TRUE) #50.73968


#AVERAGE RURAL PERCENTAGE
early_rural_mean <- mean(met_early_join$`% Rural`, na.rm = TRUE) #%

early_rural_med <- median(met_early_join$`% Rural`, na.rm = TRUE) #13.67172%

early_rural_wemd <- Median(met_early_join$`% Rural`, weights = met_early_join$Population, na.rm = TRUE) #0.8628766


##################################################################################################
##################################################################################################
#LATE 
##################################################################################################
#reading in late (2020, 2021, 2022, 2023) GLP1 adopters that were active all years 

met_late <- tax_met %>%
  filter(year == 2020 | year == 2021 | year == 2022 | year == 2023)

#removing the IDs present in the Early prescriber dataset
met_late <- met_late[!(met_late$NPI %in% met_early$NPI), ] #651939 -> 166358


#################################################################################################
#Specialty for early adopters

#getting the groups together
df <- met_late %>%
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
late_group <- df %>% 
  group_by(group_class)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total * 100)%>%
  arrange(desc(count)) %>%
  slice(1:5)%>% ungroup()


#graphing
ggplot(late_group, aes(x = reorder(group_class, percent), y = percent)) +
  geom_bar(stat = "identity", fill = "steelblue") + 
  labs(title = "Top 5 classifications for diabetes care late GLP1 prescribers by percent", 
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
  labs(title = "Top 5 specializations for diabetes care late GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for PC diabetes care late GLP1 prescribers", 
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
  labs(title = "Top 5 specializations for nursing for diabetes care late GLP1 prescribers", 
       y = "Percent of prescribers", 
       x = NULL) +
  coord_flip()+
  theme_minimal()



#gender
late_gen_1 <- met_late %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  mutate(gender =  ifelse(pgender == "F", 1, 0))


late_gen <- met_late %>%
  distinct(NPI, pgender, .keep_all = TRUE)%>%
  group_by(pgender)%>%
  summarise(count = n())%>%
  mutate(total = sum(count))%>%
  mutate(percent = count / total *100)

late_gen <- late_gen %>% drop_na()

late_gen <- late_gen %>%
  mutate(percent = round(percent, 2))

ggplot(late_gen, aes(x = "", y = percent, fill = pgender)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  theme_void() +
  labs(title = "Percent of late met prescribers by gender", fill = "Gender")+
  geom_text(aes(label = percent), position = position_stack(vjust = 0.5))



#years of practice
met_late  <- met_late %>%
  separate(col=enumeration_date, into=c('enu_day', 'enu_month', "enu_year"), sep='/', remove = FALSE)

late_yop <- met_late %>%
  group_by(NPI)%>%
  arrange(desc(year)) %>%
  distinct(NPI, .keep_all = TRUE)%>% ungroup()

late_yop$enu_year <- as.numeric(late_yop$enu_year)

late_yop$yrs_of_practice <- (late_yop$year - late_yop$enu_year)

mean <- mean(late_yop$yrs_of_practice, na.rm = TRUE) #15.07662

med <- median(late_yop$yrs_of_practice, na.rm = TRUE) #17

quartiles <- quantile(late_yop$yrs_of_practice, probs = c(0.25, 0.5, 0.75), na.rm = TRUE) #14 17 17

############################################################################################
#COUNTY LEVEL CHARACTERISTICS
years <- 2020:2023

CHR <- NULL

for (year in years) {
  
  file <- read_excel(paste0("/N/slate/madkpott/countyhealthrankings/CHR/",year, "_CHR.xlsx"))
  
  file$year <- year
  
  assign(paste0("CHR_", year), file)
  
  rm(file)
}


#making the zip just the first 5 digits
met_late$ploczip <- substr(met_late$ploczip, 1, 5)

met_late$ZIP <- met_late$ploczip

met_late$ZIP <- stri_pad_left(str=met_late$ZIP,5, pad = "0")


#converting zip codes to fip codes to merge with CHR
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
CHR_2020 <- merge(CHR_2020, ZC_2020, by=c("FIPS", "year"))
CHR_2021 <- merge(CHR_2021, ZC_2021, by=c("FIPS", "year"))
CHR_2022 <- merge(CHR_2022, ZC_2022, by=c("FIPS", "year"))
CHR_2023 <- merge(CHR_2023, ZC_2023, by=c("FIPS", "year"))


CHR_2020 <- CHR_2020[, -c(20:23)]
CHR_2021 <- CHR_2021[, -c(20:25)]
CHR_2022 <- CHR_2022[, -c(20:25)]
CHR_2023 <- CHR_2023[, -c(20:25)]

col_names <- colnames(CHR_2020)
colnames(CHR_2021) <- col_names
colnames(CHR_2022) <- col_names
colnames(CHR_2023) <- col_names


#merging with area to get population density 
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


#bind
CHR_late <- rbind(CHR_2020, CHR_2021, CHR_2022, CHR_2023)

#distincting by zip code so only one zip code per year goes to one county
CHR_late <- CHR_late %>% distinct (ZIP, year, .keep_all = TRUE)

#merge met_late by ZIP code
met_late_join <- merge(met_late, CHR_late, by = c("year", "ZIP"))
met_late_antijoin <- anti_join(met_late, CHR_late, by = c("year", "ZIP"))
#166358 -> 159015 7343 lost in merging

met_late_join <- met_late_join%>% distinct(NPI, FIPS, .keep_all = TRUE)
#52119 unique NPI and FIPs combo

###################################################################################
#analysis on county level stats

#RESIDENTS PER SQUARE MILE
met_late_join$res_per_sqmi <- met_late_join$Population /met_late_join$area_sqmi

late_sqmi_mean <- mean(met_late_join$res_per_sqmi, na.rm = TRUE) # sqmi

late_sqmi_median <- median(met_late_join$res_per_sqmi, na.rm = TRUE) #558.0777 sqmi

late_sqmi_wemd <- Median(met_late_join$res_per_sqmi, weights = met_late_join$Population, na.rm = TRUE) #2420.924


#AVERAGE PERCENT ADULT OBESE
late_obs_mean <- mean(met_late_join$`% Obesity`, na.rm = TRUE) # percent

late_obs_med <- median(met_late_join$`% Obesity`, na.rm = TRUE) #31 percent

late_obs_wemd <- Median(met_late_join$`% Obesity`, weights = met_late_join$Population, na.rm = TRUE) #28


#AVERAGE PERCENT PHYSICALLY INACTIVE
late_pi_mean <- mean(met_late_join$`% Physically Inactive`, na.rm = TRUE) # percent

late_pi_med <- median(met_late_join$`% Physically Inactive`, na.rm = TRUE) #24

late_pi_wemd <- Median(met_late_join$`% Physically Inactive`, weights = met_late_join$Population, na.rm = TRUE) #22


#AVERAGE PERCENT DIABETIC
late_diab_mean <- mean(met_late_join$`% Adults with Diabetes`, na.rm = TRUE) # percent

late_diab_med <- median(met_late_join$`% Adults with Diabetes`, na.rm = TRUE) #10 percent

late_diab_wemd <- Median(met_late_join$`% Adults with Diabetes`, weights = met_late_join$Population, na.rm = TRUE) #10


#AVERAGE PERCENT UNINSURED
late_uni_mean <- mean(met_late_join$`% Uninsured`, na.rm = TRUE) # percent

late_uni_med <- median(met_late_join$`% Uninsured`, na.rm = TRUE) #11 percent

late_uni_wemd <- Median(met_late_join$`% Uninsured`, weights = met_late_join$Population, na.rm = TRUE) #12


#AVERAGE MEDIAN INCOME
met_late_join$`Median Household Income` <- as.numeric(met_late_join$`Median Household Income`)

late_inc_med <- median(met_late_join$`Median Household Income`, na.rm = TRUE) #65008

late_inc_wemd <- Median(met_late_join$`Median Household Income`, weights = met_late_join$Population, na.rm = TRUE) #72721


#AVERAGE RACE PERCENTAGE
late_black_med <- median(met_late_join$`% Black`, na.rm = TRUE) #8%
late_native_med <- median(met_late_join$`% American Indian & Alaska Native`, na.rm = TRUE) #0.7
late_asian_med <- median(met_late_join$`% Asian`, na.rm = TRUE) #3.7
late_HPI_med <- median(met_late_join$`% Native Hawaiian/Other Pacific Islander`, na.rm = TRUE) #0.1
late_white_med <- median(met_late_join$`% Non-Hispanic White`, na.rm = TRUE) #63.3805%


late_black_wemd <- Median(met_late_join$`% Black`, weights = met_late_join$Population, na.rm = TRUE) #8
late_native_wemd <- Median(met_late_join$`% American Indian & Alaska Native`, weights = met_late_join$Population, na.rm = TRUE) #1.1
late_asian_wemd <- Median(met_late_join$`% Asian`, weights = met_late_join$Population, na.rm = TRUE) #8.1
late_HPI_wemd <- Median(met_late_join$`% Native Hawaiian/Other Pacific Islander`, weights = met_late_join$Population, na.rm = TRUE) #0.3
late_white_wemd <- Median(met_late_join$`% Non-Hispanic White`, weights = met_late_join$Population, na.rm = TRUE) #38.51646


#AVERAGE HISPANIC PERCENTAGE
late_hisp_mean <- mean(met_late_join$`% Hispanic`, na.rm = TRUE) #%

late_hisp_med <- median(met_late_join$`% Hispanic`, na.rm = TRUE) #10.86506%

late_hisp_wemd <- Median(met_late_join$`% Hispanic`, weights = met_late_join$Population, na.rm = TRUE) #31.95091%


#AVERAGE FEMALE PERCENTAGE
late_fem_mean <- mean(met_late_join$`% Female`, na.rm = TRUE) #%

late_fem_med <- median(met_late_join$`% Female`, na.rm = TRUE) #50.70238%

late_fem_wemd <- Median(met_late_join$`% Female`, weights = met_late_join$Population, na.rm = TRUE) #50.70238%


#AVERAGE RURAL PERCENTAGE
late_rural_mean <- mean(met_late_join$`% Rural`, na.rm = TRUE) #%

late_rural_med <- median(met_late_join$`% Rural`, na.rm = TRUE) #7.91422%

late_rural_wemd <- Median(met_late_join$`% Rural`, weights = met_late_join$Population, na.rm = TRUE) #0.6052184%


#####################################################################################
#####################################################################################
#p-values
#####################################################################################

#residents per square mile
t.test(met_early_join$res_per_sqmi, met_late_join$res_per_sqmi)
wilcox.test(met_early_join$res_per_sqmi, met_late_join$res_per_sqmi)
#2184.298  2503.117 #pvalue = <0.001


#% rural
t.test(met_early_join$`% Rural`, met_late_join$`% Rural`)
wilcox.test(met_early_join$`% Rural`, met_late_join$`% Rural`)
#25.43567  20.25063 #pvalue = <0.001


#% obese
t.test(met_early_join$`% Obese`, met_late_join$`% Obesity`)
wilcox.test(met_early_join$`% Obese`, met_late_join$`% Obesity`)
#29.28493  31.00334 #pvalue = <0.001


#% physically inactive
t.test(met_early_join$`% Physically Inactive`, met_late_join$`% Physically Inactive`)
wilcox.test(met_early_join$`% Physically Inactive`, met_late_join$`% Physically Inactive`)
#23.71141  24.06217 #pvalue = <0.001


#% Diabetes
wilcox.test(met_early_join$`% Diabetic`, met_late_join$`% Adults with Diabetes`)
#pvalue = <0.001


#% Uninsured
wilcox.test(met_early_join$`% Uninsured`, met_late_join$`% Uninsured`)
#pvalue = <0.001


#Median Household Income
wilcox.test(met_early_join$`Median household income`, met_late_join$`Median household income`)
#pvalue = <0.001


#Median % Black
wilcox.test(met_early_join$`% African American`, met_late_join$`% Black`)
#pvalue = <0.001


#Median % Native
wilcox.test(met_early_join$`% American Indian/Alaskan Native`, met_late_join$`% American Indian & Alaska Native`)
t.test(met_early_join$`% American Indian/Alaskan Native`, met_late_join$`% American Indian & Alaska Native`)
#pvalue = <0.001


#Median % Asian
wilcox.test(met_early_join$`% Asian`, met_late_join$`% Asian`)
#pvalue = <0.001


#Median % HPI
wilcox.test(met_early_join$`% Native Hawaiian/Other Pacific Islander`, met_late_join$`% Native Hawaiian/Other Pacific Islander`)
#pvalue = <0.001


#Median % White
wilcox.test(met_early_join$`% Non-Hispanic White`, met_late_join$`% Non-Hispanic White`)
#pvalue = <0.001


#Median % Hispanic
wilcox.test(met_early_join$`% Hispanic`, met_late_join$`% Hispanic`)
#pvalue = <0.001


#Median % female
wilcox.test(met_early_join$`% Female`, met_late_join$`% Female`)
t.test(met_early_join$`% Female`, met_late_join$`% Female`)
#pvalue = <0.001


#Median yop
wilcox.test(early_yop$yrs_of_practice, late_yop$yrs_of_practice)
#pvalue = <0.001


#Median yop
wilcox.test(early_gen_1$gender, late_gen_1$gender)
#pvalue = <0.001



