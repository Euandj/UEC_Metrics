
## [] Priority 2 []   Reducing ambulance handovers  over 30 minutes and over 45 minutes

# Arrivals-times

library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)
library(ESAAvoidableAtt)
library(janitor)
library(tidyr)
library(forcats)
library(stringr)
library(readr)

# rm(list=ls())
# source("C:/Users/euan.ives/Desktop/R Stuff/scripts/load_libraries.R", local = TRUE)

# Set PC Directory 
my_dir <- "C:/Users/euan.ives/Desktop/R Stuff/"

# Check if log file up to date
if(1==1) {
  run_read_rds <- TRUE
} else {
  run_read_rds <- FALSE
  source("C:/Users/euan.ives/Desktop/R Stuff/scripts/personal_credentials.R", local = TRUE)
}

# Week ending function (Sunday) Weekly Reporting
closest_future_sunday <- function(date) {
  my_date <- ymd(date)
  my_day <- wday(my_date)
  shift <- ifelse(my_day <= 1, 0, 7)
  return(my_date + days(1 - my_day + shift))
}

# Last Sunday - Full Week Check
last_sunday <- function(date) {
  my_date <- ymd(date)
  my_day <- wday(my_date)
  shift <- ifelse(my_day > 1, 0, -7)
  return(my_date + days(1 - my_day + shift))
}

# Full week
lkp_max_week <- last_sunday(Sys.Date())

# -------------------------------------------------------------------------------------------------------
# Log Checker - Run SQL || RDS
if(run_read_rds){
  cat(crayon::green("✔ RDS File Used !"))
  
# Data Sets
  p2_spot <- readRDS(paste0(my_dir,"data/rds/p2_arrivals_times_spot.rds"))
  df_ambulance_clean <- readRDS(paste0(my_dir,"data/rds/p2_ambulance_clean.rds"))
  # p2_all <- readRDS(paste0(my_dir,"data/rds/p2_arrivals_times.rds"))
  df_ambulance_final <- readRDS(paste0(my_dir,"data/rds/p2_ambulance_spot.rds"))
  p2_metrics_data <- readRDS(paste0(my_dir,"data/rds/p2_summary_boxes.rds"))
  df_triage_handover_clean <- readRDS(paste0(my_dir,"data/rds/p2_triage_handover.rds"))
  df_ads_email <- read_csv("C:/Users/euan.ives/OneDrive - NHS/Desktop/Udal Sync/D040_Full.csv")
  summary_df_avoidable_amb <- readRDS(paste0(my_dir,"data/rds/Avoidable_ambulance_summary.rds"))
  df_avoidable_event_amb <- readRDS(paste0(my_dir,"data/rds/Avoidable_ambulance_event.rds"))
  df_spot_amb <- readRDS(paste0(my_dir,"data/rds/Spot_Week_Ambulance.rds"))
  df_spot_amb_low <- readRDS(paste0(my_dir,"data/rds/Spot_Week_Ambulance_low.rds"))

} else {
  cat(crayon::green("✔ SQL Running !"))

# Full week
# lkp_max_week <- last_sunday(Sys.Date())

# # # TEST
# df_e <- DBI::dbGetQuery(conn = con_udal, statement = "
#   SELECT TOP 100 * FROM [Reporting].[DCF_EmergencyCare_NHSI_Ambulance_Dashboard_Metrics]
#  ")
# head(df_e)

p2_arrivals_times_all <- DBI::dbGetQuery(conn = con_udal, statement = "
select  acuteorgcode, SiteName, acuteorganisationname, cast(dateadd(day, ((15-@@datefirst) - datepart(dw, [PeriodDateTimeStart])) % 7, [PeriodDateTimeStart]) as date) [Week_End_Date],

sum(case when metricname in ('HHO -Total hospital arrivals','Total hospital arrivals - Conveying Destination- ED','Total hospital arrivals - Conveying Destination - Non-ED') then round([MetricValue],0) else 0 end) 'Ambulance Arrivals',
sum(case when MetricName in ('Handovers delays between 15 and 30 minutes','Handover delays between 15 and 30 minutes - Conveying Destination - Non-ED','Handover delays between 15 and 30 minutes - Conveying Destination- ED') then round([MetricValue],0) else 0 end) 'Handoversover15minutes',
sum(case when MetricName in ('Total Number of Handover Delays (Site level) over the 30 minutes','Total Number of Handover Delays between 30 and 60 minutes - Conveying Destination - Non-ED','Total Number of Handover Delays between 30 and 60 minutes - Conveying Destination- ED') then round([MetricValue],0) else 0 end) 'Handoverover30minutes',
sum(case when MetricName in ('Total Number of Handover Delays (Site level) over the 60 minutes','Total Number of Handover Delays over the 60 minutes - Conveying Destination - Non-ED','Total Number of Handover Delays over the 60 minutes - Conveying Destination- ED') then round([MetricValue],0) else 0 end) 'Handoverover60minutes',
sum(case when MetricName in ('Total handover time (seconds) - Conveying Destination- ED', 'Total handover time (seconds) - Conveying Destination- Non ED') then round([MetricValue],0) else 0 end) 'Total time lost due to handover delays',

cast(sum(case when Metricid in ('149','141','150','140') 
then metricvalue else 0 end) as decimal(10)) as 'Handovers over 30 mins',
cast(sum(case when Metricid in ('165','164') 
then metricvalue else 0 end) as decimal(10)) as 'Handovers over 45 mins',
cast(sum(case when Metricid in ('145','154') 
then metricvalue else 0 end) as decimal(10)) as 'Hospital arrivals',
cast(sum(case when Metricid in ('158','159') 
then metricvalue else 0 end) as decimal(10)) as 'Total Handover time (secs)'

 FROM [Reporting].[DCF_EmergencyCare_NHSI_Ambulance_Dashboard_Metrics]
 where MetricID IN ('140','141','145','146','149','150','154','155','158','159','164','165')
 and [AcuteRegionName] = 'South West'
 and perioddatetimestart >'2025-04-01'

 group by 
 cast(dateadd(day, ((15-@@datefirst) - datepart(dw, [PeriodDateTimeStart])) % 7, [PeriodDateTimeStart]) as date), acuteorgcode, SiteName, acuteorganisationname

") |>
  clean_names("upper_camel")

# --------------------------------------------------------------------------------------------------

# Clean 
p2_arrivals_times_clean <- p2_arrivals_times_all |> 
  mutate(Trust = Acuteorganisationname |> 
         str_remove_all(" NHS FOUNDATION TRUST") |> 
         str_remove_all(" NHS TRUST") |> 
         str_to_title() |> 
         str_replace("^Nhs\\b", "NHS") |> 
         str_squish() |> 
         str_c(" NHS FT")) |> 
  rename(Week = WeekEndDate) |> 
  rename(OrgCode = Acuteorgcode)


# Save 
if(nrow(p2_arrivals_times_clean) >100){
  saveRDS(p2_arrivals_times_clean, paste0(my_dir,"data/rds/p2_arrivals_times.rds"))
  # Message
  cat(crayon::green("✔ p2_arrivals_times-  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_arrivals_times -  Failed."), "\n")
}

# Create Spot Week Resullts || Weekly 
cb1 <- p2_arrivals_times_clean |> 
  filter(Week <= lkp_max_week) |> 
  group_by(Week) |> 
  summarise(
    Arrivals = sum(HospitalArrivals, na.rm = TRUE),
    Over30Mins = sum(HandoversOver30Mins, na.rm = TRUE),
    Over45Mins = sum(HandoversOver45Mins, na.rm = TRUE),
    AverageHandoverDelay = round(sum(TotalTimeLostDueToHandoverDelays, na.rm = TRUE) / sum(HospitalArrivals, na.rm = TRUE) / 60, 2),
    TotalTimeSecs = sum(TotalHandoverTimeSecs, na.rm = TRUE), .groups = "drop_last"
  ) |> 
  mutate(
    PctOver30Mins = (Over30Mins / Arrivals) * 100,
    PctOver45Mins = (Over45Mins / Arrivals) * 100,
    TotalTimeMins = TotalTimeSecs / 60
  ) |> 
  arrange(desc(Week)) |> 
  mutate(Grp = "SouthWest", OrgCode = "Y58", Level = "SW") |> 
  select(Week, Level, Grp, OrgCode, everything())


cb2 <- p2_arrivals_times_clean |> 
  filter(Week <= lkp_max_week) |> 
  group_by(Week, OrgCode, Grp = Trust) |> 
  summarise(
    Arrivals = sum(HospitalArrivals, na.rm = TRUE),
    Over30Mins = sum(HandoversOver30Mins, na.rm = TRUE),
    Over45Mins = sum(HandoversOver45Mins, na.rm = TRUE),
    AverageHandoverDelay = round(sum(TotalTimeLostDueToHandoverDelays, na.rm = TRUE) / sum(HospitalArrivals, na.rm = TRUE) / 60, 2),
    TotalTimeSecs = sum(TotalHandoverTimeSecs, na.rm = TRUE), .groups = "drop_last"
  ) |> 
  mutate(
    PctOver30Mins = (Over30Mins / Arrivals) * 100,
    PctOver45Mins = (Over45Mins / Arrivals) * 100,
    TotalTimeMins = round(TotalTimeSecs / 60,0)
  ) |> 
  mutate(Level = "Trust") |> 
  arrange(desc(Week)) |> 
  select(Week, Level, Grp, OrgCode, everything())

cb3 <- p2_arrivals_times_clean |> 
  filter(Week <= lkp_max_week) |> 
  group_by(Week, OrgCode, Grp = SiteName) |> 
  summarise(
    Arrivals = sum(HospitalArrivals, na.rm = TRUE),
    Over30Mins = sum(HandoversOver30Mins, na.rm = TRUE),
    Over45Mins = sum(HandoversOver45Mins, na.rm = TRUE),
    AverageHandoverDelay = round(sum(TotalTimeLostDueToHandoverDelays, na.rm = TRUE) / sum(HospitalArrivals, na.rm = TRUE) / 60, 2),
    TotalTimeSecs = sum(TotalHandoverTimeSecs, na.rm = TRUE), .groups = "drop_last"
  ) |> 
  mutate(
    PctOver30Mins = (Over30Mins / Arrivals) * 100,
    PctOver45Mins = (Over45Mins / Arrivals) * 100,
    TotalTimeMins = round(TotalTimeSecs / 60,0)
  ) |> 
  mutate(Level = "Site") |> 
  arrange(desc(Week)) |> 
  select(Week, Level, Grp, OrgCode, everything())

# Merge 
p2_spot <- rbind(cb1,cb2,cb3) |> arrange(desc(Week))

# Save 
if(nrow(p2_spot) >100){
  saveRDS(p2_spot, paste0(my_dir,"data/rds/p2_arrivals_times_spot.rds"))
  # Message
  cat(crayon::green("✔ p2_arrivals_times_spot-  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_arrivals_times_spot -  Failed."), "\n")
}

# --------------------------------------------------------------------------------------------------

# Spot Boxes 

current_row <- p2_spot |> filter(Level == "SW") |> arrange(desc(Week)) %>% slice(1)
prev_row    <- p2_spot |> filter(Level == "SW") |> arrange(desc(Week)) %>% slice(2)

# Map Structure
metric_name <- c("Ambulance Arrivals", "Over 45 Minutes (%)", "Over 45 Minutes (#)",  "Over 30 Minutes (%)", "Over 30 Minutes (#)")
current_val <- c(round(current_row$Arrivals, 0), round(current_row$PctOver45Mins, 1), round(current_row$Over45Mins, 0), round(current_row$PctOver30Mins, 1), round(current_row$Over30Mins, 0))
target_val <- c(round(current_row$Arrivals, 0), round(current_row$PctOver45Mins, 1), round(current_row$Over45Mins, 0), round(current_row$PctOver30Mins, 1), round(current_row$Over30Mins, 0))
prev_val <- c(round(prev_row$Arrivals, 0), round(prev_row$PctOver45Mins, 1), round(prev_row$Over45Mins, 0), round(prev_row$PctOver30Mins, 1), round(prev_row$Over30Mins, 0))
lower_is_better <- c(TRUE, TRUE, TRUE, TRUE, TRUE)
format_type <- c("number", "percent", "number", "percent", "number")

# Output 
p2_metrics_data <- data.frame(metric_name, current_val, target_val, prev_val, lower_is_better, format_type)

# Save 
if(nrow(p2_metrics_data) >3){
  saveRDS(p2_metrics_data, paste0(my_dir,"data/rds/p2_summary_boxes.rds"))
  # Message
  cat(crayon::green("✔ p2_summary_boxes -  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_summary_boxes -  Failed."), "\n")
}

# --------------------------------------------------------------------------------------------------

# Percentage of Ambulance Arrivals Discharged Home"

df_ambulance <- DBI::dbGetQuery(conn = con_udal, statement = "

SELECT
    EC.Arrival_Date,
    MONTH(EC.Arrival_Date) AS [Month],
    YEAR(EC.Arrival_Date) AS [Year],
    EC.Der_Activity_Month,
    CASE 
        WHEN EC.Provider_Code = 'RA7' THEN 'RVJ'
        ELSE EC.Provider_Code
    END AS Provider_Code,
    CASE 
        WHEN P.Site_Name = 'BFT SOUTHMEAD SOUTHMEAD HOSPITAL' THEN 'SOUTHMEAD HOSPITAL'
        ELSE P.Site_Name
    END AS [Organisation_Name],
    LKP1.STP_Code,
    LKP1.STP_Name AS STP,
    LKP1.Organisation_Name AS Trust,
    CASE EC.Discharge_Destination_SNOMED_CT 
                WHEN '306689006' THEN 'Discharged'
                WHEN '306691003' THEN 'Discharged'
                WHEN '306694006' THEN 'Discharged'
                WHEN '306705005' THEN 'Discharged'
                WHEN '50861005'  THEN 'Discharged'
                WHEN '1066331000000109' THEN 'Ambulatory / short stay'
                WHEN '1066341000000100' THEN 'Ambulatory / short stay'
                WHEN '1066351000000102' THEN 'Ambulatory / short stay'
                WHEN '306706006'       THEN 'Admitted'
                WHEN '1874161000000104' THEN 'Admitted'
                WHEN '1066361000000104' THEN 'Admitted'
                WHEN '1066371000000106' THEN 'Admitted'
                WHEN '1066381000000108' THEN 'Admitted'
                WHEN '1066391000000105' THEN 'Admitted'
                WHEN '1066401000000108' THEN 'Admitted'
                WHEN '19712007'  THEN 'Transfer'
                WHEN '183919006' THEN 'Transfer'
                WHEN '305398007' THEN 'Died'
        ELSE 'Other / Unknown'
    END AS ECDS_Group1,
        CASE 
        WHEN EC.Age_At_Arrival BETWEEN 0 AND 18 THEN '0-18'
        WHEN EC.Age_At_Arrival BETWEEN 19 AND 64 THEN '19-64'
        WHEN EC.Age_At_Arrival BETWEEN 65 AND 74 THEN '65-74'
        WHEN EC.Age_At_Arrival >= 75 THEN '75+'
        ELSE 'Unknown'
    END AS Age_Band,
    EC.EC_Department_Type,
    EC.EC_Attendance_Source_SNOMED_CT,
    EC.EC_Discharge_Status_SNOMED_CT,
    EC.EC_AttendanceCategory,
    EC.EC_Arrival_Mode_SNOMED_CT,
    EC.Der_EC_Investigation_All,
    EC.Der_EC_Treatment_All,
    CASE WHEN EC.Discharge_Destination_SNOMED_CT IN ('306689006','306691003','306694006','306705005','50861005') THEN 1 
    ELSE 0 
    END AS DISCHARGED,
    EC.Der_EC_Duration,
    EC.EC_Chief_Complaint_SNOMED_CT,
    TOS.ECDS_Group1 AS ChiefCompHigh,
    TOS.SNOMED_UK_Preferred_Term AS ChiefCompLow
     
FROM MESH_ECDS.EC_Core AS EC

LEFT JOIN Reporting_UKHD_ODS.Provider_Site AS P 
          ON EC.Site_Code_Of_Treatment = P.Site_Code
          
LEFT JOIN (SELECT DISTINCT Region_Name, Organisation_Code, STP_Code, Organisation_Name, STP_Name
             FROM Reporting_UKHD_ODS.Provider_Hierarchies
             WHERE Region_Name = 'South West'
             AND ODS_Organisation_Type LIKE '%NHS%') AS LKP1
        ON (CASE WHEN EC.Provider_Code = 'RA7' THEN 'RVJ' ELSE EC.Provider_Code END) = LKP1.Organisation_Code

LEFT JOIN (SELECT DISTINCT Snomed_Code, ECDS_Group1, SNOMED_UK_Preferred_Term
                  FROM UKHD_ECDS_TOS.Code_Sets 
                  WHERE Sheet_Name = '13.4 CHIEF COMPLAINT' 
                  AND ECDS_Group1 <> 'Code deprecated') AS TOS
    ON EC.EC_Chief_Complaint_SNOMED_CT = TOS.Snomed_Code

WHERE EC.Arrival_Date >= DATEADD(MONTH, -12, GETDATE())
AND EC.EC_Arrival_Mode_SNOMED_CT IN ('1048031000000100', '1048041000000109', '1048021000000102', '1048051000000107') -- ambulance
AND EC.EC_Department_Type = '01'
AND LKP1.Region_Name = 'South West'
AND (EC.EC_Discharge_Status_SNOMED_CT NOT IN ('1077031000000103', '1077781000000101', '63238001')
        OR EC.EC_Discharge_Status_SNOMED_CT IS NULL)
AND (EC.EC_AttendanceCategory IN ('1', '2', '3') OR EC.EC_AttendanceCategory IS NULL)
AND EC.Der_EC_Duration < 86400
AND EC.Der_Dupe_Flag = 0
") |>
  clean_names("upper_camel")

# Clean
df_ambulance_clean <- df_ambulance |> 
  filter(ArrivalDate >= min(ArrivalDate[wday(ArrivalDate, week_start = 1) == 1])) |> # From First Monday
  mutate(Week = closest_future_sunday(ArrivalDate)) |> 
  filter(Week <= lkp_max_week) |> # Full Weeks only 
  mutate(Stp = Stp |> 
           str_remove_all(" INTEGRATED CARE BOARD") |> 
           str_to_title() |> 
           str_replace("^Nhs\\b", "NHS") |> 
           str_squish(),
         OrganisationName = str_to_title(OrganisationName)) |> 
  mutate(Trust = Trust |> 
           str_remove_all(" NHS FOUNDATION TRUST") |> 
           str_remove_all(" NHS TRUST") |> 
           str_to_title() |> 
           str_replace("^Nhs\\b", "NHS") |> 
           str_squish() |> 
           str_c(" NHS FT")) |> 
  mutate(ICB = if_else(nchar(Stp) > 32, stringr::str_trunc(Stp, width = 32, side = "right", ellipsis = "..."), Stp)) |> 
  rename(
    Department_Type = EcDepartmentType,
    Discharge_Status = EcDischargeStatusSnomedCt,
    AttendanceCategory = EcAttendanceCategory,
    Arrival_Mode = EcArrivalModeSnomedCt,
    Investigation = DerEcInvestigationAll,
    Treatment = DerEcTreatmentAll)

# Save 
if(nrow(df_ambulance_clean) >100){
  saveRDS(df_ambulance_clean, paste0(my_dir,"data/rds/p2_ambulance_clean.rds"))
  # Message
  cat(crayon::green("✔ p2_ambulance_clean-  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_ambulance_clean -  Failed."), "\n")
}

# Merge 
df_ambulance_final <- bind_rows(
  df_ambulance_clean |> mutate(Grp = "SouthWest", Tree = "All"),
  df_ambulance_clean |> mutate(Grp = as.character(AgeBand), Tree = "Ageband"),
  df_ambulance_clean |> mutate(Grp = as.character(ICB), Tree = "ICB"),
  df_ambulance_clean |> mutate(Grp = as.character(Trust), Tree = "Trust"),
  df_ambulance_clean |> mutate(Grp = as.character(OrganisationName), Tree = "Site")
) |> 
  group_by(Week, Grp, Tree) |> 
  summarise(
    Type1_ambulance = n(),
    Type1_Discharge = sum(EcdsGroup1 == "Discharged", na.rm = TRUE),
    Conversion_Rate_Pct = round(100 * Type1_Discharge / Type1_ambulance, 2),
    .groups = "drop"
  ) |> 
  arrange(desc(Week)) |> 
  select(Week, Tree, Grp, everything())


# Save 
if(nrow(df_ambulance_final) >100){
  saveRDS(df_ambulance_final, paste0(my_dir,"data/rds/p2_ambulance_spot.rds"))
  # Message
  cat(crayon::green("✔ p2_ambulance_spot-  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_ambulance_spot -  Failed."), "\n")
}

# --------------------------------------------------------------------------------------------------

# Avoidable 

# lkp_ambulance_code <- c('1048031000000100', '1048041000000109', '1048021000000102', '1048051000000107')

# ECDS_ETOS_v4.0.8
snomed_lkp <- tibble(
  EcAttendanceSourceSnomedCt = c("1991000124105","1065391000000104","315261000000101","276491000","1082331000000106",
                                 "879591000000102","1066431000000102","1066441000000106","835091000000109","835101000000101",
                                 "1465211000000108","1079521000000104","1077191000000103","1052681000000105","185363009",
                                 "1065401000000101","1077201000000101","1065991000000100","877171000000103","1077761000000105",
                                 "1077211000000104","1066011000000104","1066001000000101","185369008","185366001","185368000",
                                 "1066021000000105","198261000000104","889801000000100","1066031000000107","1066061000000102",
                                 "1066041000000103","1066051000000100"),
  snomed_att_def = c("Referred by self","Referred by carer","Advised to attend accident and emergency department",
                     "Referred by member of Primary Health Care Team","Referred by out of hours service",
                     "Referred by NHS 111 service","Referred by hospital emergency department",
                     "Referred by urgent treatment centre","Referred by hospital outpatient department",
                     "Referred by hospital ward","Referral by UEC ECE (urgent and emergency care extended care episode)",
                     "Referred by private sector physician","Referred by community nurse","Referred by health visitor",
                     "Referred by midwife","Referred by school nurse","Referred by community mental health nurse",
                     "Referred by mental health assessment team","Referred by Social Services","Referred by adult day care centre",
                     "Referred by homeless drop-in centre","Referred by HM Prison Service","Referred by detention centre",
                     "Referred by pharmacist","Referred by dentist","Referred by optician","Referred by advanced care practitioner",
                     "Referred by ambulance service","Referred by police","Referred by Fire and Rescue Service",
                     "Referred by search and rescue service","Referred by Coastguard Rescue Service","Referred by mountain rescue service"))

### Investigations
cols <- seq(0:24)

df_inv <- df_ambulance_clean |>
  filter(Discharged == 1) |>
  mutate(Arrival_Mode = "1048071000000103") |> # Ovrride to show in data (1048071000000103 Arrival by own transport)
  separate_wider_delim(Investigation,  
                       delim = ",", 
                       names = c(paste0('Investigation_',cols)),
                       too_few = 'align_start', 
                       too_many = "drop")


### Treatment
cols2 <- seq(0:24)

df_treat_amb <- df_inv |>
  separate_wider_delim(Treatment,  
                       delim = ",", 
                       names = c(paste0('Treatment_',cols2)),
                       too_few = 'align_start',
                       too_many = "drop")


## all columns for the look up need to be strings. which they appear to be.
isAvoidable_amb <- calculateAvoidableEDAtt(df_treat_amb, 
                                           "Department_Type", 
                                           "Discharge_Status", 
                                           "AttendanceCategory", 
                                           "Arrival_Mode", 
                                           paste0("Investigation_", 1:24),
                                           paste0("Treatment_", 1:24),
                                           "snomed")
# Merge
df_avoid_ambu <- cbind(df_treat_amb,isAvoidable_amb)

# Add Snomed Code reasons
df_avoidable_event_amb <- df_avoid_ambu |> 
  left_join(snomed_lkp, by = join_by(EcAttendanceSourceSnomedCt))

# Save 
if(nrow(df_avoidable_event_amb) >1000){
  saveRDS(df_avoidable_event_amb, paste0(my_dir,"data/rds/Avoidable_ambulance_event.rds"))
  # Message
  cat(crayon::green("✔ Avoidable_ambulance_event -  Success!"))
} else {
  # Message
  cat(crayon::red("Error: Avoidable_ambulance_event -  Failed."), "\n")
}

# Summary Values Avoidable
summary_df_avoidable_amb <- df_avoidable_event_amb %>%
  filter(isAvoidable_amb == TRUE) |> 
  mutate(Week = closest_future_sunday(ArrivalDate)) |> 
  mutate(STP = if_else(nchar(Stp) > 32, str_trunc(Stp, width = 32, side = "right", ellipsis = "..."), Stp)) |> 
  group_by(Week, Month, Year, DerActivityMonth, ProviderCode, Trust, Stp, Site = OrganisationName, Department_Type, AgeBand, isAvoidable_amb) %>%
  summarise(
    `4Hours`     = sum(DerEcDuration >= 0 & DerEcDuration <= 239, na.rm = TRUE),
    `4-12Hours`  = sum(DerEcDuration >= 240 & DerEcDuration <= 719, na.rm = TRUE),
    `12Hours`    = sum(DerEcDuration >= 720, na.rm = TRUE),
    Attendances  = n(),
    .groups = "drop"
  )

# Save 
if(nrow(summary_df_avoidable_amb) >1000){
  saveRDS(summary_df_avoidable_amb, paste0(my_dir,"data/rds/Avoidable_ambulance_summary.rds"))
  # Message
  cat(crayon::green("✔ Avoidable_ambulance_summary -  Success!"))
} else {
  # Message
  cat(crayon::red("Error: Avoidable_ambulance_summary -  Failed."), "\n")
}


# -------------------------------------------------------------------------------------------------------

# 6 Week :: Attendance, AgeBand and Chief Complaint 

max_week_clean <- max(df_ambulance_clean$Week, na.rm = TRUE)

df_spot_amb_1 <- df_ambulance_clean |> 
  filter(Week >= (max_week_clean - weeks(5)), !is.na(ChiefCompHigh),  !is.na(AgeBand)) |> 
  group_by(AgeBand) |> 
  mutate(Grp = fct_lump_n(ChiefCompHigh, n = 5, w = NULL, other_level = "Other")) |> 
  group_by(AgeBand, Grp) |> 
  summarise(Total_Attendances = round(n() / 6, 0), .groups = "drop_last") |>
  mutate(Percentage = Total_Attendances / sum(Total_Attendances),
         Rank = min_rank(desc(Total_Attendances))) |> 
  ungroup() |> 
  mutate(DataType = "Attendances_Avg")

df_spot_amb_2 <- df_avoidable_event_amb |> 
  filter(isAvoidable_amb == TRUE) |> 
  mutate(Week = closest_future_sunday(ArrivalDate)) |> 
  filter(Week >= (max_week_clean - weeks(5)), !is.na(ChiefCompHigh),  !is.na(AgeBand)) |> 
  group_by(AgeBand) |> 
  mutate(Grp = fct_lump_n(ChiefCompHigh, n = 5, w = NULL, other_level = "Other")) |> 
  group_by(AgeBand, Grp) |> 
  summarise(Total_Attendances = round(n() / 6, 0), .groups = "drop_last") |>
  mutate(Percentage = Total_Attendances / sum(Total_Attendances),
         Rank = min_rank(desc(Total_Attendances))) |> 
  ungroup() |> 
  mutate(DataType = "Avoid_Attendances_Avg")

df_spot_amb <- rbind(df_spot_amb_1, df_spot_amb_2) |> 
  mutate(Week = max_week_clean)

# Save 
if(nrow(df_spot_amb) >10){
  saveRDS(df_spot_amb, paste0(my_dir,"data/rds/Spot_Week_Ambulance.rds"))
  # Message
  cat(crayon::green("✔ Spot_Week_UEC -  Success!"))
} else {
  # Message
  cat(crayon::red("Error: Spot_Week_UEC -  Failed."), "\n")
}

# Lower Level View 
df_spot_amb_lower_1 <- df_ambulance_clean |> 
  filter(Week >= (max_week_clean - weeks(5)), !is.na(ChiefCompHigh),  !is.na(AgeBand)) |> 
  group_by(AgeBand) |> 
  mutate(Grp = fct_lump_n(ChiefCompHigh, n = 5, w = NULL, other_level = "Other")) |> 
  group_by(AgeBand, Grp, ChiefCompLow) |> 
  summarise(Total_Attendances = round(n() / 6, 0), .groups = "drop") |> 
  group_by(AgeBand) |> 
  mutate(Total_AgeBand = sum(Total_Attendances)) |> 
  group_by(AgeBand, Grp) |> 
  mutate(Total_Grp = sum(Total_Attendances), Pct_Top_Level = Total_Grp / Total_AgeBand, Pct_Within_Grp = Total_Attendances / Total_Grp) |> 
  ungroup() |> 
  mutate(DataType = "Attendances_Avg_lwo")

df_spot_amb_lower_2 <- df_avoidable_event_amb |> 
  filter(isAvoidable_amb == TRUE) |> 
  mutate(Week = closest_future_sunday(ArrivalDate)) |> 
  filter(Week >= (max_week_clean - weeks(5)), !is.na(ChiefCompHigh), !is.na(ChiefCompLow), !is.na(AgeBand)) |> 
  group_by(AgeBand) |> 
  mutate(Grp = fct_lump_n(ChiefCompHigh, n = 5, w = NULL, other_level = "Other")) |> 
  filter(Grp != "Other") |> 
  group_by(AgeBand, Grp, ChiefCompLow) |> 
  summarise(Total_Attendances = round(n() / 6, 0), .groups = "drop") |> 
  group_by(AgeBand) |> 
  mutate(Total_AgeBand = sum(Total_Attendances)) |> 
  group_by(AgeBand, Grp) |> 
  mutate(Total_Grp = sum(Total_Attendances), Pct_Top_Level = Total_Grp / Total_AgeBand, Pct_Within_Grp = Total_Attendances / Total_Grp) |> 
  ungroup() |> 
  mutate(DataType = "Avoid_Attendances_Avg_low")

df_spot_amb_low <- rbind(df_spot_amb_lower_1, df_spot_amb_lower_2) |> 
  mutate(Week = max_week_clean)

# Save 
if(nrow(df_spot_amb_low) >10){
  saveRDS(df_spot_amb_low, paste0(my_dir,"data/rds/Spot_Week_Ambulance_low.rds"))
  # Message
  cat(crayon::green("✔ Spot_Week_UEC_low -  Success!"))
} else {
  # Message
  cat(crayon::red("Error: Spot_Week_UEC_low -  Failed."), "\n")
}

# --------------------------------------------------------------------------------------------------

# Triage-handover

df_triage_handover_raw <- DBI::dbGetQuery(conn = con_udal, statement = "
 SELECT 
 cast(dateadd(day, ((15-@@datefirst) - datepart(dw, [arrival_date])) % 7, [arrival_date]) as date) AS Week,
  CASE 
    WHEN P.Site_Name = 'BFT SOUTHMEAD SOUTHMEAD HOSPITAL' THEN 'SOUTHMEAD HOSPITAL'
      ELSE P.Site_Name
    END AS [Organisation_Name],
    LKP1.STP_Code,
    LKP1.STP_Name AS STP,
    LKP1.Organisation_Name AS Trust,
    EC.Provider_Code,
    
    SUM(CASE WHEN EC.EC_Initial_Assessment_Time_Since_Arrival BETWEEN 0 AND 14 THEN 1 ELSE 0 END) AS '< 15 mins',
    SUM(CASE WHEN EC.EC_Initial_Assessment_Time_Since_Arrival >= 15 THEN 1 ELSE 0 END) AS '>= 15 mins',
    COUNT(*) AS Handovers
    
FROM MESH_ECDS.EC_Core AS EC  

LEFT JOIN Reporting_UKHD_ODS.Provider_Site AS P ON EC.site_code_of_treatment = P.Site_Code  

LEFT JOIN (SELECT DISTINCT Region_Name, Organisation_Code, STP_Code, Organisation_Name, STP_Name
             FROM Reporting_UKHD_ODS.Provider_Hierarchies
             WHERE Region_Name = 'South West'
             AND ODS_Organisation_Type LIKE '%NHS%') AS LKP1
        ON (CASE WHEN EC.Provider_Code = 'RA7' THEN 'RVJ' ELSE EC.Provider_Code END) = LKP1.Organisation_Code

WHERE EC.Arrival_Date >= DATEADD(MONTH, -12, GETDATE())
AND EC.EC_Department_Type = '01'
AND LKP1.Region_Name = 'South West'
AND (EC.EC_Discharge_Status_SNOMED_CT NOT IN ('1077031000000103', '1077781000000101', '63238001')
        OR EC.EC_Discharge_Status_SNOMED_CT IS NULL)
AND (EC.EC_AttendanceCategory IN ('1', '2', '3') OR EC.EC_AttendanceCategory IS NULL)
AND EC.Der_EC_Duration < 86400
AND EC.Der_Dupe_Flag = 0
AND EC_Arrival_mode_Snomed_CT in ('1048031000000100','1048041000000109','1048021000000102','1048051000000107','1048081000000101') -- filter to ambulance arrivals

GROUP BY 
   cast(dateadd(day, ((15-@@datefirst) - datepart(dw, [arrival_date])) % 7, [arrival_date]) as date),
  CASE 
    WHEN P.Site_Name = 'BFT SOUTHMEAD SOUTHMEAD HOSPITAL' THEN 'SOUTHMEAD HOSPITAL'
      ELSE P.Site_Name
    END,
    LKP1.STP_Code,
    LKP1.STP_Name,
    LKP1.Organisation_Name,
    EC.Provider_Code
") 

# Clean 
df_triage_handover_clean <- df_triage_handover_raw |> 
  rename(OrgCode = Provider_Code) |> 
  rename(Under15Mins = `< 15 mins`, Over15Mins = `>= 15 mins`)
  
# Save 
if(nrow(df_triage_handover_clean) >100){
  saveRDS(df_triage_handover_clean, paste0(my_dir,"data/rds/p2_triage_handover.rds"))
  # Message
  cat(crayon::green("✔ p2_triage_handover-  Success!"))
} else {
  # Message
  cat(crayon::red("Error: p2_triage_handover -  Failed."), "\n")
}

} # END

# --------------------------------------------------------------------------------------------------


# dfh1 <- 
df_ads_email |>
  filter(AreaOrHospital == "All SWASFT Areas") |>
  mutate(Week = closest_future_sunday(DateOfCall)) |>
  filter(Week >= min(df_triage_handover_clean$Week)) |> 
  group_by(Week) |>
  summarise(AvgResponseDurationMins = mean(PerformanceCategory2MeanResponseDurationMins, na.rm = TRUE), .groups = "drop") |> 
  
  left_join(p2_spot |> filter(Level == "SW") |> select(Week, Arrivals)) |> # HERE !!  ???
  
  plot_ly(x = ~Week, y = ~Arrivals, type = "scatter", mode = "lines+markers", name = "Avg Handovers") |>
  add_trace(x = ~Week, y = ~AvgResponseDurationMins,  type = "scatter", mode = "lines+markers", name = "Cat 2 Response Duration") |>
  layout(
    title = "Average Category 2 Mean Response Duration by Week",
    xaxis = list(title = "Week"),
    yaxis = list(title = "Average")
  )

