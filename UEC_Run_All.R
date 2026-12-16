library(quarto)
library(dplyr)
library(lubridate)

# Data Collection
source("C:/Users/euan.ives/Desktop/R Stuff/scripts/UEC_Event.R")

# Check Report Status
report_date <- format(max(readRDS("C:/Users/euan.ives/Desktop/R Stuff/data/rds/Spot_Week_UEC.rds")$Week), "%d %b %Y") # Match this in the QMD File
report_date
new_filename <- paste0("SW Winter Recovery UEC Type 1 - ", report_date, ".html")
new_filename

# Run Quarto 
quarto_render("C:/Users/euan.ives/Desktop/R Stuff/quarto/UEC_Metrics.qmd")

# Move a copy to the final location - For Futures
file.copy(
  from = "C:/Users/euan.ives/Desktop/R Stuff/quarto/UEC_Metrics.html",
  to = paste0("C:/Users/euan.ives/OneDrive - NHS/Desktop/Udal Sync/", new_filename),
  overwrite = TRUE
)

# Futures Page : Upload
browseURL("https://future.nhs.uk/SouthWestAnalytics/adddocument?parentFID=78094608&listACL=4&listTeamSetID=49393&modifyTeamSetID=49394")


