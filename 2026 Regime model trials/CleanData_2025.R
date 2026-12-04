### Copper River Forecast 2026
### Data from 1980 - 2025
### modified by Adam Reimer 12/23/2024
### updated by Allison Matter 1/8/2026


# Required packages
library(readxl)
library(tidyverse)
# Import and clean data ----
# using the model names right away to reduce confusing w multiple variables 
# which mostly mean the same thing.
rawdat <- 
  read_xlsx("CopperChinookDataInput1980-2025_for model.xlsx", 
            sheet = "Sheet1", 
            range = "A2:R47",
            col_names = c("cyear", "Hhat.below.all", "prop.copper", "miles.lake", "Hhat.above", 
                          "MR_text", "gka.tower_text", 
                          "prop_PUchin", "prop_SUBchin", 
                          "gka.air_text", 
                          NA, NA, 
                          "q3", "q4", "q5", "q6", "q7", "n.age"),
            col_types = c(rep("numeric", 5), 
                          rep("text", 2), 
                          rep("numeric", 2), 
                          "text", 
                          rep("skip", 2), 
                          rep("numeric", 6)))


# Inspect data ----
lapply(rawdat[, sapply(rawdat, class) == "character"], table)
# Function to create histograms for numeric columns
create_histograms <- function(data) {
  numeric_cols <- sapply(data, is.numeric)
  numeric_data <- data[, numeric_cols]
  
  par(mfrow = c(ceiling(sqrt(sum(numeric_cols))), ceiling(sqrt(sum(numeric_cols)))))
  
  lapply(names(numeric_data), function(col) {
    hist(numeric_data[[col]], main = paste("Histogram of", col), xlab = col)
  })
  par(mfrow = c(1,1))
}
create_histograms(rawdat)

# Clean dataset ----
# convert to tidyverse
# separate estimate from cv for MR and gulkana tower/aerial. It would be much cleaner to reformat 
#   the input data to have separate columns and be cleaner (same data type in each column).
# combine single observation for age 3 with age 4s for the same year.
# create age composition sample sizes. Would be cleaner to input those directly.
# Directly input proportion.copper sample sizes... need to fix this. 
# Move assumed values for N.copper, cv.Ha, cv.Hb, and n.age to forecast code.
# move the addition of a 2025 row to the actual forecast code.
cleandat25 <-
  rawdat %>%
  mutate(MR = as.numeric(gsub(",", "", gsub("(.*) \\((.*)\\)", "\\1", MR_text))),
         cv.mr0 = as.numeric(gsub("se ", "", gsub("(.*) \\((.*)\\)", "\\2", MR_text))),
         cv.mr = ifelse(cv.mr0 < 1, cv.mr0, cv.mr0 / MR),
         gka.tower = as.numeric(gsub(",", "", gsub("(.*) \\((.*)\\)", "\\1", gka.tower_text))),
         cv.gka.tower0 = as.numeric(gsub("se ", "", gsub("(.*) \\((.*)\\)", "\\2", gka.tower_text))),
         cv.gka.tower = ifelse(cv.gka.tower0 < 1, cv.gka.tower0, cv.gka.tower0 / gka.tower),
         gka.air = as.numeric(gsub(",", "", gsub("(.*) \\((.*)\\)", "\\1", gka.air_text))),
         quality.gka.air = as.numeric(gsub("(.*) \\((.*)\\)", "\\2", gka.air_text)),
         q4 = ifelse(!is.na(q3), q3 + q4, q4),
         n.age = ifelse(is.na(n.age), 1, n.age)) %>%
  select(-q3) %>%
  mutate(count.copper = c(rep(NA, 25), 1122, 1091, 976, 1010, rep(NA, 4), 
                          446, 610, 662, 677, 856, rep(NA, 8)),  
         N.copper = c(rep(NA, 25), 1155, 1274, 1033, 1094, rep(NA, 4), 
                      556, 870, 1039, 784, 925, rep(NA, 8))) %>%
  select(cyear,
         q4, q5, q6, q7,
         n.age,
         Hhat.below.all, 
         Hhat.above, 
         miles.lake,
         prop_PUchin,
         prop_SUBchin,
         MR, 
         cv.mr,
         count.copper, 
         N.copper, 
         prop.copper,
         gka.air, 
         gka.tower)

### ** save RDS object ----
# Switch to saving and RDS file type
# RData is a collection of objects. In my mind that is sloppy. 
# RDS is a single object. We are only saving one thing.
saveRDS(cleandat25, file = "cleandat80-25.rds")

