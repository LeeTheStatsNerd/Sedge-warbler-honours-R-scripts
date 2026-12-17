#Lee MacPherson
#4/8/26
#Transformation of Leys data to binomial

# Packages ----------------------------------------------------------------

library(tidyverse) #datahandling & ggplot2
library(ggplot2) #plotting graphs
library(reshape) #reshaping data
library(datawizard) #merging data
library(RMark) #POPAN
library(patchwork) #graph splicing
library(stringr) #counting captures

# Load Data ---------------------------------------------------------------

setwd("C:/Users/Neons/Desktop/Uni/HONS/Data")
getwd()
Sedgies <- read.csv("leys 2022-25.csv", header = TRUE)
Sedge2026 <- read.csv("Leys 2026 - edited.csv", header = TRUE)
Weather2022 <- read.csv("banchory 2022.csv", header = TRUE)
Weather2023 <- read.csv("banchory 2023.csv", header = TRUE)
Weather2024 <- read.csv("banchory 2024.csv", header = TRUE)
Weather2025 <- read.csv("banchory 2025.csv", header = TRUE)
Weather2026 <- read.csv("banchory 2026.csv", header = TRUE)


# EDA ---------------------------------------------------------------------

summary(Sedgies)

#null irrelevant
Sedgies$entered_by <-NULL
Sedgies$record_type <- NULL
Sedgies$scheme <- NULL

unique(Sedgies$age)
unique(Sedgies$visit_date)
unique(Sedgies$year)
unique(Sedgies$month) #7, 8, 9. (July, August, September)
#good

unique(Sedgies$start) 
unique(Sedgies$finish) 
unique(Sedgies$duration)
summary(Sedgies$net.length..m.)
unique(Sedgies$capture_time) 
#good

unique(Sedgies$loc_id)
unique(Sedgies$gridref)
#Leys and Raemoir, will be just Leys when species separated

summary(Sedgies$wing_length) #good, NAs present
summary(Sedgies$weight) #good, NAs present

unique(Sedgies$time_w) #good
unique(Sedgies$breeding_condition) #some empty
unique(Sedgies$sex) #good


#2026
summary(Sedge2026)
unique(Sedge2026$age) #4, 3, not numeric (when only sedges)
Sedge2026$age <- as.numeric(Sedge2026$age)
unique(Sedge2026$sex) # looks good

#Weather
summary(Weather2022)
unique(Weather2022$datetime)
unique(Weather2022$preciprate) # NA
Weather2022$preciprate <- NULL

summary(Weather2023)
unique(Weather2023$datetime)
unique(Weather2023$preciprate) # NA
Weather2023$preciprate <- NULL

summary(Weather2024)
unique(Weather2024$datetime)
unique(Weather2024$preciprate) # NA
Weather2024$preciprate <- NULL

summary(Weather2025)
unique(Weather2025$datetime)
unique(Weather2025$preciprate) # NA
Weather2025$preciprate <- NULL

summary(Weather2026)
unique(Weather2026$datetime)
unique(Weather2026$preciprate) # NA
Weather2026$preciprate <- NULL


# making workable dates & adding detections --------------------------------

#2022-2025
Sedgies$visit_date <- as.Date(Sedgies$visit_date, "%d/%m/%Y")
head(Sedgies$visit_date)

#2026
Sedge2026$visit_date <- as.Date(Sedge2026$visit_date, "%d/%m/%Y")

#weather
summary(Weather2023)
Weather2022$datetime <- as.Date(Weather2022$datetime, "%d/%m/%Y")
Weather2023$datetime <- as.Date(Weather2023$datetime, "%d/%m/%Y")
Weather2024$datetime <- as.Date(Weather2024$datetime, "%d/%m/%Y")
Weather2025$datetime <- as.Date(Weather2025$datetime, "%d/%m/%Y")
Weather2026$datetime <- as.Date(Weather2026$datetime, "%d/%m/%Y")

#captures ("detections")
Sedgies$detect <- 1
Sedge2026$detect <- 1

# section out years -------------------------------------------------------

#convert age to continuous
Sedgies$age[Sedgies$age == "3J"] <- 2.5
Sedgies$age <- type.convert(Sedgies$age, as.is = F)

Sedge2022 <- Sedgies[Sedgies$year == 2022, ]
Sedge2023 <- Sedgies[Sedgies$year == 2023, ]
Sedge2024 <- Sedgies[Sedgies$year == 2024, ]
Sedge2025 <- Sedgies[Sedgies$year == 2025, ]

rm('Sedgies')


# merging weather ---------------------------------------------------------
summary(Sedge2022)
summary(Weather2022)
Sedge2022 <- merge(Sedge2022, Weather2022, by.x = "visit_date", by.y = "datetime")
Sedge2023 <- merge(Sedge2023, Weather2023, by.x = "visit_date", by.y = "datetime")
Sedge2024 <- merge(Sedge2024, Weather2024, by.x = "visit_date", by.y = "datetime")
Sedge2025 <- merge(Sedge2025, Weather2025, by.x = "visit_date", by.y = "datetime")
Sedge2026 <- merge(Sedge2026, Weather2026, by.x = "visit_date", by.y = "datetime")

# Capture Histories --------------------------------------------------------

#2022
#removing birds on either side of sedge arrival/departure
min(Sedge2022$visit_date[Sedge2022$species_name == "Sedge Warbler"])
max(Sedge2022$visit_date[Sedge2022$species_name == "Sedge Warbler"])
Sedge2022 <- Sedge2022[Sedge2022$visit_date >= "2022-07-16",]
Sedge2022 <- Sedge2022[Sedge2022$visit_date <= "2022-09-12",]

#formatting
matrix2022 <- melt(Sedge2022, id.var=c("ring_no", "visit_date"), measure.var = "detect")
matrix2022 = cast(matrix2022, ring_no ~ visit_date)
matrix2022[is.na(matrix2022)] <- 0

matrixringless2022 <- matrix2022
matrixringless2022$ring_no <- NULL

Formatted2022 <- data_unite(matrixringless2022, new_column = "ch", sep = "", )

Formatted2022$ringno <- matrix2022$ring_no
length(unique(Formatted2022$ringno)) # ring_nos = obs, good


#2023
#removing birds on either side of sedge arrival/departure
min(Sedge2023$visit_date[Sedge2023$species_name == "Sedge Warbler"])
max(Sedge2023$visit_date[Sedge2023$species_name == "Sedge Warbler"])
Sedge2023 <- Sedge2023[Sedge2023$visit_date >= "2023-07-07",]
Sedge2023 <- Sedge2023[Sedge2023$visit_date <= "2023-09-18",]

#formatting
#appears to be duplicate ring_nos present due to wind
#nulling for duplicate detection
nondupe2023 <- Sedge2023[c("ring_no", "visit_date", "detect")]
#Check for duplicates
nondupe2023[duplicated(nondupe2023), ]
nondupe2023 <- nondupe2023[!duplicated(nondupe2023), ] #remove
#Check for duplicates
nondupe2023[duplicated(nondupe2023), ]

matrix2023 <- melt(nondupe2023, id.var=c("ring_no", "visit_date"),
                   measure.var = "detect")
matrix2023 = cast(matrix2023, ring_no ~ visit_date)
matrix2023[is.na(matrix2023)] <- 0

matrixringless2023 <- matrix2023
matrixringless2023$ring_no <- NULL

Formatted2023 <- data_unite(matrixringless2023, new_column = "ch", sep = "", )

Formatted2023$ringno <- matrix2023$ring_no
length(unique(Formatted2023$ringno)) # ring_nos = obs, good


#2024
#removing birds on either side of sedge arrival/departure
min(Sedge2024$visit_date[Sedge2024$species_name == "Sedge Warbler"])
max(Sedge2024$visit_date[Sedge2024$species_name == "Sedge Warbler"])
Sedge2024 <- Sedge2024[Sedge2024$visit_date >= "2024-07-15",]
Sedge2024 <- Sedge2024[Sedge2024$visit_date <= "2024-09-15",]

#formatting
#appears to be duplicate ring_nos present due to wind
#nulling for duplicate detection
nondupe2024 <- Sedge2024[c("ring_no", "visit_date", "detect")]
#Check for duplicates
nondupe2024[duplicated(nondupe2024), ]
nondupe2024 <- nondupe2024[!duplicated(nondupe2024), ]
#Check for duplicates
nondupe2024[duplicated(nondupe2024), ]

matrix2024 <- melt(nondupe2024, id.var=c("ring_no", "visit_date"),
                   measure.var = "detect")
matrix2024 = cast(matrix2024, ring_no ~ visit_date)
matrix2024[is.na(matrix2024)] <- 0

matrixringless2024 <- matrix2024
matrixringless2024$ring_no <- NULL

Formatted2024 <- data_unite(matrixringless2024, new_column = "ch", sep = "", )

Formatted2024$ringno <- matrix2024$ring_no
length(unique(Formatted2024$ringno)) # ring_nos = obs, good


#2025
#removing birds on either side of sedge arrival/departure
min(Sedge2025$visit_date[Sedge2025$species_name == "Sedge Warbler"])
max(Sedge2025$visit_date[Sedge2025$species_name == "Sedge Warbler"])
Sedge2025 <- Sedge2025[Sedge2025$visit_date >= "2025-07-09",]
Sedge2025 <- Sedge2025[Sedge2025$visit_date <= "2025-09-09",]

#formatting
matrix2025 <- melt(Sedge2025, id.var=c("ring_no", "visit_date"), measure.var = "detect")
matrix2025 = cast(matrix2025, ring_no ~ visit_date)
matrix2025[is.na(matrix2025)] <- 0

matrixringless2025 <- matrix2025
matrixringless2025$ring_no <- NULL

Formatted2025 <- data_unite(matrixringless2025, new_column = "ch", sep = "", )

Formatted2025$ringno <- matrix2025$ring_no
length(unique(Formatted2025$ringno)) # ring_nos = obs, good


#2026
#removing birds on either side of sedge arrival/departure
min(Sedge2026$visit_date[Sedge2026$species_name == "Sedge Warbler"])
max(Sedge2026$visit_date[Sedge2026$species_name == "Sedge Warbler"])
Sedge2026 <- Sedge2026[Sedge2026$visit_date >= "2026-07-05",]
Sedge2026 <- Sedge2026[Sedge2026$visit_date <= "2026-09-11",]

#formatting
#appears to be duplicate ring_nos present due to wind
#nulling for duplicate detection
nondupe2026 <- Sedge2026[c("ring_no", "visit_date", "detect")]
#Check for duplicates
nondupe2026[duplicated(nondupe2026), ]
nondupe2026 <- nondupe2026[!duplicated(nondupe2026), ] #remove
#Check for duplicates
nondupe2026[duplicated(nondupe2026), ]

matrix2026 <- melt(nondupe2026, id.var=c("ring_no", "visit_date"),
                   measure.var = "detect")
matrix2026 = cast(matrix2026, ring_no ~ visit_date)
matrix2026[is.na(matrix2026)] <- 0

matrixringless2026 <- matrix2026
matrixringless2026$ring_no <- NULL

Formatted2026 <- data_unite(matrixringless2026, new_column = "ch", sep = "", )

Formatted2026$ringno <- matrix2026$ring_no
length(unique(Formatted2026$ringno)) #225 ring_nos = 225 obs, good

#clean up
rm("matrix2022", "matrixringless2022", "matrix2023", "matrixringless2023", "matrix2024",
   "matrixringless2024", "matrix2025", "matrixringless2025", "matrix2026",
   "matrixringless2026")


# adding phi variables -----------------------------------------------------

#2022
WithAge2022 <- merge(Formatted2022, Sedge2022, by.x = "ringno", by.y = "ring_no")
WithAge2022 <- WithAge2022[c('ringno', 'ch', 'age', 'sex', 'weight', 'wing_length', 
                             'temp', 'precip', 'windspeedmean', 'cloudcover',
                             'species_name')]
#separate sedgies
unique(WithAge2022$species_name)
WithAge2022 <- WithAge2022[WithAge2022$species_name == "Sedge Warbler", ]
unique(WithAge2022$species_name)
WithAge2022$species_name <- NULL
unique(WithAge2022$species_name)
Unique2022 <- unique(WithAge2022$ringno)

#for loop for means of everything varying ("thisone" is temp variable to avoid clogging)
for(x in Unique2022) {
  thisone <- WithAge2022$wing_length[WithAge2022$ringno == x]
  WithAge2022$wing_length[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2022$weight[WithAge2022$ringno == x]
  WithAge2022$weight[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2022$temp[WithAge2022$ringno == x]
  WithAge2022$temp[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2022$precip[WithAge2022$ringno == x]
  WithAge2022$precip[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2022$windspeedmean[WithAge2022$ringno == x]
  WithAge2022$windspeedmean[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2022$cloudcover[WithAge2022$ringno == x]
  WithAge2022$cloudcover[WithAge2022$ringno == x] <- mean(thisone, na.rm = T)
}

WithAge2022 <- WithAge2022 %>% filter(!is.na(wing_length))
WithAge2022 <- WithAge2022 %>% filter(!is.na(weight))

#nulling for removing duplicates
nonduplicated2022 <- WithAge2022[!duplicated(WithAge2022), ]
#Check for duplicates
nonduplicated2022[duplicated(nonduplicated2022$ringno), ]
nonduplicated2022 <- nonduplicated2022 %>% filter(!duplicated(nonduplicated2022$ringno))
#Check for duplicates
nonduplicated2022[duplicated(nonduplicated2022$ringno), ]



#2023

WithAge2023 <- merge(Formatted2023, Sedge2023, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2023 <- WithAge2023[c('ringno', 'ch', 'age', 'sex', 'weight', 'wing_length', 
                             'temp', 'precip', 'windspeedmean', 'cloudcover',
                             'species_name')]

#separate sedgies
unique(WithAge2023$species_name)
WithAge2023 <- WithAge2023[WithAge2023$species_name == "Sedge Warbler", ]
unique(WithAge2023$species_name)
WithAge2023$species_name <- NULL
unique(WithAge2023$species_name)

Unique2023 <- unique(WithAge2023$ringno)

#for loop for means of everything varying ("thisone" is temp variable to avoid clogging)
for(x in Unique2023) {
  thisone <- WithAge2023$wing_length[WithAge2023$ringno == x]
  WithAge2023$wing_length[WithAge2023$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2023$weight[WithAge2023$ringno == x]
  WithAge2023$weight[WithAge2023$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2023$temp[WithAge2023$ringno == x]
  WithAge2023$temp[WithAge2023$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2023$precip[WithAge2023$ringno == x]
  WithAge2023$precip[WithAge2023$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2023$windspeedmean[WithAge2023$ringno == x]
  WithAge2023$windspeedmean[WithAge2023$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2023$cloudcover[WithAge2023$ringno == x]
  WithAge2023$cloudcover[WithAge2023$ringno == x] <- mean(thisone)
}

WithAge2023 <- WithAge2023 %>% filter(!is.na(wing_length))
WithAge2023 <- WithAge2023 %>% filter(!is.na(weight))
nonduplicated2023 <- WithAge2023[!duplicated(WithAge2023), ]
#Check for duplicates
nonduplicated2023[duplicated(nonduplicated2023$ringno), ]


#2024
WithAge2024 <- merge(Formatted2024, Sedge2024, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2024 <- WithAge2024[c('ringno', 'ch', 'age', 'sex', 'weight', 'wing_length', 
                             'temp', 'precip', 'windspeedmean', 'cloudcover',
                             'species_name')]

#separate sedgies
unique(WithAge2024$species_name)
WithAge2024 <- WithAge2024[WithAge2024$species_name == "Sedge Warbler", ]
unique(WithAge2024$species_name)
WithAge2024$species_name <- NULL
unique(WithAge2024$species_name)

Unique2024 <- unique(WithAge2024$ringno)

#for loop for means of everything varying ("thisone" is temp variable to avoid clogging)
for(x in Unique2024) {
  thisone <- WithAge2024$wing_length[WithAge2024$ringno == x]
  WithAge2024$wing_length[WithAge2024$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2024$weight[WithAge2024$ringno == x]
  WithAge2024$weight[WithAge2024$ringno == x] <- mean(thisone, na.rm = T)
  
  thisone <- WithAge2024$temp[WithAge2024$ringno == x]
  WithAge2024$temp[WithAge2024$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2024$precip[WithAge2024$ringno == x]
  WithAge2024$precip[WithAge2024$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2024$windspeedmean[WithAge2024$ringno == x]
  WithAge2024$windspeedmean[WithAge2024$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2024$cloudcover[WithAge2024$ringno == x]
  WithAge2024$cloudcover[WithAge2024$ringno == x] <- mean(thisone)
}

WithAge2024 <- WithAge2024 %>% filter(!is.na(wing_length))
WithAge2024 <- WithAge2024 %>% filter(!is.na(weight))
nonduplicated2024 <- WithAge2024[!duplicated(WithAge2024), ]
#Check for duplicates
nonduplicated2024[duplicated(nonduplicated2024$ringno), ]
nonduplicated2024 <- nonduplicated2024 %>% filter(!duplicated(nonduplicated2024$ringno))
#Check for duplicates
nonduplicated2024[duplicated(nonduplicated2024$ringno), ]


#2025
WithAge2025 <- merge(Formatted2025, Sedge2025, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2025 <- WithAge2025[c('ringno', 'ch', 'age', 'sex', 'weight', 'wing_length', 
                             'temp', 'precip', 'windspeedmean', 'cloudcover',
                             'species_name')]

#separate sedgies
unique(WithAge2025$species_name)
WithAge2025 <- WithAge2025[WithAge2025$species_name == "Sedge Warbler", ]
unique(WithAge2025$species_name)
WithAge2025$species_name <- NULL
unique(WithAge2025$species_name)

Unique2025 <- unique(WithAge2025$ringno)

#for loop for means of everything varying ("thisone" is temp variable to avoid clogging)
for(x in Unique2025) {
  thisone <- WithAge2025$temp[WithAge2025$ringno == x]
  WithAge2025$temp[WithAge2025$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2025$precip[WithAge2025$ringno == x]
  WithAge2025$precip[WithAge2025$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2025$windspeedmean[WithAge2025$ringno == x]
  WithAge2025$windspeedmean[WithAge2025$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2025$cloudcover[WithAge2025$ringno == x]
  WithAge2025$cloudcover[WithAge2025$ringno == x] <- mean(thisone)
}

WithAge2025 <- WithAge2025 %>% filter(!is.na(wing_length))
WithAge2025 <- WithAge2025 %>% filter(!is.na(weight))
nonduplicated2025 <- WithAge2025[!duplicated(WithAge2025), ]
#Check for duplicates
nonduplicated2025[duplicated(nonduplicated2025$ringno), ]
nonduplicated2025 <- nonduplicated2025 %>% filter(!duplicated(nonduplicated2025$ringno))
#Check for duplicates
nonduplicated2025[duplicated(nonduplicated2025$ringno), ]


#2026
WithAge2026 <- merge(Formatted2026, Sedge2026, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2026 <- WithAge2026[c('ringno', 'ch', 'age', 'sex', 'weight', 'wing_length', 
                             'temp', 'precip', 'windspeedmean', 'cloudcover', 
                             'species_name')]

#separate sedgies
unique(WithAge2026$species_name)
WithAge2026 <- WithAge2026[WithAge2026$species_name == "Sedge Warbler", ]
unique(WithAge2026$species_name)
WithAge2026$species_name <- NULL
unique(WithAge2026$species_name)

Unique2026 <- unique(WithAge2026$ringno)

#for loop for means of everything varying ("thisone" is temp variable to avoid clogging)
for(x in Unique2026) {
  thisone <- WithAge2026$temp[WithAge2026$ringno == x]
  WithAge2026$temp[WithAge2026$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2026$precip[WithAge2026$ringno == x]
  WithAge2026$precip[WithAge2026$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2026$windspeedmean[WithAge2026$ringno == x]
  WithAge2026$windspeedmean[WithAge2026$ringno == x] <- mean(thisone)
  
  thisone <- WithAge2026$cloudcover[WithAge2026$ringno == x]
  WithAge2026$cloudcover[WithAge2026$ringno == x] <- mean(thisone)
}

WithAge2026 <- WithAge2026 %>% filter(!is.na(wing_length))
WithAge2026 <- WithAge2026 %>% filter(!is.na(weight))
nonduplicated2026 <- WithAge2026[!duplicated(WithAge2026), ]
#Check for duplicates
nonduplicated2026[duplicated(nonduplicated2026$ringno), ]


# counting sex and age and observed pop ------------------------------------

#2022
F2022 <- count(nonduplicated2022[nonduplicated2022$sex == "F",])
M2022 <- count(nonduplicated2022[nonduplicated2022$sex == "M",])
U2022 <- count(nonduplicated2022[nonduplicated2022$sex == "U",])

A2022 <- count(nonduplicated2022[nonduplicated2022$age == 1,])
B2022 <- count(nonduplicated2022[nonduplicated2022$age == 2,])
C2022 <- count(nonduplicated2022[nonduplicated2022$age == 2.5,])
D2022 <- count(nonduplicated2022[nonduplicated2022$age == 3,])
E2022 <- count(nonduplicated2022[nonduplicated2022$age == 4,])

observed2022 <- count(nonduplicated2022)

#2023
F2023 <- count(nonduplicated2023[nonduplicated2023$sex == "F",])
M2023 <- count(nonduplicated2023[nonduplicated2023$sex == "M",])
U2023 <- count(nonduplicated2023[nonduplicated2023$sex == "U",])

A2023 <- count(nonduplicated2023[nonduplicated2023$age == 1,])
B2023 <- count(nonduplicated2023[nonduplicated2023$age == 2,])
C2023 <- count(nonduplicated2023[nonduplicated2023$age == 2.5,])
D2023 <- count(nonduplicated2023[nonduplicated2023$age == 3,])
E2023 <- count(nonduplicated2023[nonduplicated2023$age == 4,])

observed2023 <- count(nonduplicated2023)

#2024
F2024 <- count(nonduplicated2024[nonduplicated2024$sex == "F",])
M2024 <- count(nonduplicated2024[nonduplicated2024$sex == "M",])
U2024 <- count(nonduplicated2024[nonduplicated2024$sex == "U",])

A2024 <- count(nonduplicated2024[nonduplicated2024$age == 1,])
B2024 <- count(nonduplicated2024[nonduplicated2024$age == 2,])
C2024 <- count(nonduplicated2024[nonduplicated2024$age == 2.5,])
D2024 <- count(nonduplicated2024[nonduplicated2024$age == 3,])
E2024 <- count(nonduplicated2024[nonduplicated2024$age == 4,])

observed2024 <- count(nonduplicated2024)

#2025
F2025 <- count(nonduplicated2025[nonduplicated2025$sex == "F",])
M2025 <- count(nonduplicated2025[nonduplicated2025$sex == "M",])
U2025 <- count(nonduplicated2025[nonduplicated2025$sex == "U",])

A2025 <- count(nonduplicated2025[nonduplicated2025$age == 1,])
B2025 <- count(nonduplicated2025[nonduplicated2025$age == 2,])
C2025 <- count(nonduplicated2025[nonduplicated2025$age == 2.5,])
D2025 <- count(nonduplicated2025[nonduplicated2025$age == 3,])
E2025 <- count(nonduplicated2025[nonduplicated2025$age == 4,])

observed2025 <- count(nonduplicated2025)

#2026
F2026 <- count(nonduplicated2026[nonduplicated2026$sex == "F",])
M2026 <- count(nonduplicated2026[nonduplicated2026$sex == "M",])
U2026 <- count(nonduplicated2026[nonduplicated2026$sex == "U",])

A2026 <- count(nonduplicated2026[nonduplicated2026$age == 1,])
B2026 <- count(nonduplicated2026[nonduplicated2026$age == 2,])
C2026 <- count(nonduplicated2026[nonduplicated2026$age == 2.5,])
D2026 <- count(nonduplicated2026[nonduplicated2026$age == 3,])
E2026 <- count(nonduplicated2026[nonduplicated2026$age == 4,])

observed2026 <- count(nonduplicated2026)

#demographic counts 
Females <- F2022 + F2023 + F2024 + F2025 + F2026
Males <- M2022 + M2023 + M2024 + M2025 + M2026
Unknown <- U2022 + U2023 + U2024 + U2025 + U2026
Sexes <- data.frame(Groups = c("Females", "Males", "Unknown"), Pop = 1)
Sexes$Pop[Sexes$Groups == "Females"] <- Females
Sexes$Pop[Sexes$Groups == "Males"] <- Males
Sexes$Pop[Sexes$Groups == "Unknown"] <- Unknown
Sexes$Pop <- as.numeric(Sexes$Pop)

As <- A2022 + A2023 + A2024 + A2025 + A2026
Bs <- B2022 + B2023 + B2024 + B2025 + B2026
Cs <- C2022 + C2023 + C2024 + C2025 + C2026
Ds <- D2022 + D2023 + D2024 + D2025 + D2026
Es <- E2022 + E2023 + E2024 + E2025 + E2026
Ages <- data.frame(Groups = c("Chicks", "Fledgelings", "Juveniles", "Young Adults",
                              "Adults"), Pop = 1)
Ages$Pop[Ages$Groups == "Chicks"] <- As
Ages$Pop[Ages$Groups == "Fledgelings"] <- Bs
Ages$Pop[Ages$Groups == "Juveniles"] <- Cs
Ages$Pop[Ages$Groups == "Young Adults"] <- Ds
Ages$Pop[Ages$Groups == "Adults"] <- Es
Ages$Pop <- as.numeric(Ages$Pop)

barplot(Sexes$Pop, names = Sexes$Groups, main = "Sex distribution", xlab = "sex",
        ylab = "number of individuals", col = c("pink", "lightblue", "grey"))

barplot(Ages$Pop, names = Ages$Groups, main = "Age distribution", xlab = "age",
        ylab = "number of individuals", col = c("lightyellow", "yellow", "orange", "coral",
                                                "red"))

#observed population
ObsNDF <- data.frame(pop = 141, year = 2022)
ObsNDF[2,] <- NA
ObsNDF[3,] <- NA
ObsNDF[4,] <- NA
ObsNDF[5,] <- NA
ObsNDF$pop[2] <- 166
ObsNDF$pop[3] <- 184
ObsNDF$pop[4] <- 217
ObsNDF$pop[5] <- 201
ObsNDF$year[2] <- 2023
ObsNDF$year[3] <- 2024
ObsNDF$year[4] <- 2025
ObsNDF$year[5] <- 2026

# model -------------------------------------------------------------------

#2022
nonduplicated2022$old <- nonduplicated2022$age
nonduplicated2022$age <- NULL

# Process data
sedge.processed2022=process.data(nonduplicated2022,model="POPAN")
  
# Create default design data
sedge2022.ddl=make.design.data(sedge.processed2022)

#model
Sedge2022_fit <- mark(
  sedge.processed2022, sedge2022.ddl,
  model.parameters = list(
    p = list(formula = ~ old + temp + precip + windspeedmean + cloudcover),
    Phi = list(formula = ~ weight + wing_length),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2022_fit$results$beta

#pulling phi coeffs
Phiint.2022 <- Sedge2022_fit$results$beta[1, ]
Phiweight.2022 <- Sedge2022_fit$results$beta[2, ]
Phiwing.2022 <- Sedge2022_fit$results$beta[3, ]

#pulling p coeffs
pint2022 <- Sedge2022_fit$results$beta[4, ]
page2022 <- Sedge2022_fit$results$beta[5, ]
ptemp2022 <- Sedge2022_fit$results$beta[6, ]
pprecip2022 <- Sedge2022_fit$results$beta[7, ]
pwind2022 <- Sedge2022_fit$results$beta[8, ]
pcloud2022 <- Sedge2022_fit$results$beta[9, ]

#pulling pent coeff
pentint2022 <- Sedge2022_fit$results$beta[10, ]

#pulling N coeff
Nint2022 <- Sedge2022_fit$results$beta[11, ]


#2023
nonduplicated2023$old <- nonduplicated2023$age
nonduplicated2023$age <- NULL

# Process data
sedge.processed2023=process.data(nonduplicated2023,model="POPAN")

# Create default design data
sedge2023.ddl=make.design.data(sedge.processed2023)

#model
Sedge2023_fit <- mark(
  sedge.processed2023, sedge2023.ddl,
  model.parameters = list(
    p = list(formula = ~ old + temp + precip + windspeedmean + cloudcover),
    Phi = list(formula = ~ weight + wing_length),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2023_fit$results$beta

#pulling phi coeffs
Phiint.2023 <- Sedge2023_fit$results$beta[1, ]
Phiweight.2023 <- Sedge2023_fit$results$beta[2, ]
Phiwing.2023 <- Sedge2023_fit$results$beta[3, ]

#pulling p coeffs
pint2023 <- Sedge2023_fit$results$beta[4, ]
page2023 <- Sedge2023_fit$results$beta[5, ]
ptemp2023 <- Sedge2023_fit$results$beta[6, ]
pprecip2023 <- Sedge2023_fit$results$beta[7, ]
pwind2023 <- Sedge2023_fit$results$beta[8, ]
pcloud2023 <- Sedge2023_fit$results$beta[9, ]

#pulling pent coeff
pentint2023 <- Sedge2023_fit$results$beta[10, ]

#pulling N coeff
Nint2023 <- Sedge2023_fit$results$beta[11, ]


#2024
nonduplicated2024$old <- nonduplicated2024$age
nonduplicated2024$age <- NULL

# Process data
sedge.processed2024=process.data(nonduplicated2024,model="POPAN")

# Create default design data
sedge2024.ddl=make.design.data(sedge.processed2024)

#model
Sedge2024_fit <- mark(
  sedge.processed2024, sedge2024.ddl,
  model.parameters = list(
    p = list(formula = ~ old + temp + precip + windspeedmean + cloudcover),
    Phi = list(formula = ~ weight + wing_length),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2024_fit$results$beta

#pulling phi coeffs
Phiint.2024 <- Sedge2024_fit$results$beta[1, ]
Phiweight.2024 <- Sedge2024_fit$results$beta[2, ]
Phiwing.2024 <- Sedge2024_fit$results$beta[3, ]

#pulling p coeffs
pint2024 <- Sedge2024_fit$results$beta[4, ]
page2024 <- Sedge2024_fit$results$beta[5, ]
ptemp2024 <- Sedge2024_fit$results$beta[6, ]
pprecip2024 <- Sedge2024_fit$results$beta[7, ]
pwind2024 <- Sedge2024_fit$results$beta[8, ]
pcloud2024 <- Sedge2024_fit$results$beta[9, ]

#pulling pent coeff
pentint2024 <- Sedge2024_fit$results$beta[10, ]

#pulling N coeff
Nint2024 <- Sedge2024_fit$results$beta[11, ]


#2025
nonduplicated2025$old <- nonduplicated2025$age
nonduplicated2025$age <- NULL

# Process data
sedge.processed2025=process.data(nonduplicated2025,model="POPAN")

# Create default design data
sedge2025.ddl=make.design.data(sedge.processed2025)

#model
Sedge2025_fit <- mark(
  sedge.processed2025, sedge2025.ddl,
  model.parameters = list(
    p = list(formula = ~ old  + temp + precip + windspeedmean + cloudcover),
    Phi = list(formula = ~ weight + wing_length),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2025_fit$results$beta

#pulling phi coeffs
Phiint.2025 <- Sedge2025_fit$results$beta[1, ]
Phiweight.2025 <- Sedge2025_fit$results$beta[2, ]
Phiwing.2025 <- Sedge2025_fit$results$beta[3, ]

#pulling p coeffs
pint2025 <- Sedge2025_fit$results$beta[4, ]
page2025 <- Sedge2025_fit$results$beta[5, ]
ptemp2025 <- Sedge2025_fit$results$beta[6, ]
pprecip2025 <- Sedge2025_fit$results$beta[7, ]
pwind2025 <- Sedge2025_fit$results$beta[8, ]
pcloud2025 <- Sedge2025_fit$results$beta[9, ]

#pulling pent coeff
pentint2025 <- Sedge2025_fit$results$beta[10, ]

#pulling N coeff
Nint2025 <- Sedge2025_fit$results$beta[11, ]


#2026
nonduplicated2026$old <- nonduplicated2026$age
nonduplicated2026$age <- NULL

# Process data
sedge.processed2026=process.data(nonduplicated2026,model="POPAN")

# Create default design data
sedge2026.ddl=make.design.data(sedge.processed2026)

#model
Sedge2026_fit <- mark(
  sedge.processed2026, sedge2026.ddl,
  model.parameters = list(
    p = list(formula = ~ old  + temp + precip + windspeedmean + cloudcover),
    Phi = list(formula = ~ weight + wing_length),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2026_fit$results$beta

#pulling phi coeffs
Phiint.2026 <- Sedge2026_fit$results$beta[1, ]
Phiweight.2026 <- Sedge2026_fit$results$beta[2, ]
Phiwing.2026 <- Sedge2026_fit$results$beta[3, ]

#pulling p coeffs
pint2026 <- Sedge2026_fit$results$beta[4, ]
page2026 <- Sedge2026_fit$results$beta[5, ]
ptemp2026 <- Sedge2026_fit$results$beta[6, ]
pprecip2026 <- Sedge2026_fit$results$beta[7, ]
pwind2026 <- Sedge2026_fit$results$beta[8, ]
pcloud2026 <- Sedge2026_fit$results$beta[9, ]

#pulling pent coeff
pentint2026 <- Sedge2026_fit$results$beta[10, ]

#pulling N coeff
Nint2026 <- Sedge2026_fit$results$beta[11, ]


# covariate ranges & preds ------------------------------------------------

#surv
weightrange2022 <- seq(from = min(nonduplicated2022$weight, na.rm = T),
                       to = max(nonduplicated2022$weight, na.rm = T),
                       length.out = 500)
weightrange2023 <- seq(from = min(nonduplicated2023$weight, na.rm = T),
                       to = max(nonduplicated2023$weight, na.rm = T),
                       length.out = 500)
weightrange2024 <- seq(from = min(nonduplicated2024$weight, na.rm = T),
                       to = max(nonduplicated2024$weight, na.rm = T),
                       length.out = 500)
weightrange2025 <- seq(from = min(nonduplicated2025$weight, na.rm = T),
                       to = max(nonduplicated2025$weight, na.rm = T),
                       length.out = 500)
weightrange2026 <- seq(from = min(nonduplicated2026$weight, na.rm = T),
                       to = max(nonduplicated2026$weight, na.rm = T),
                       length.out = 500)
wingrange2022 <- seq(from = min(nonduplicated2022$wing_length, na.rm = T),
                     to = max(nonduplicated2022$wing_length, na.rm = T),
                     length.out = 500)
wingrange2023 <- seq(from = min(nonduplicated2023$wing_length, na.rm = T),
                     to = max(nonduplicated2023$wing_length, na.rm = T),
                     length.out = 500)
wingrange2024 <- seq(from = min(nonduplicated2024$wing_length, na.rm = T),
                     to = max(nonduplicated2024$wing_length, na.rm = T),
                     length.out = 500)
wingrange2025 <- seq(from = min(nonduplicated2025$wing_length, na.rm = T),
                     to = max(nonduplicated2025$wing_length, na.rm = T),
                     length.out = 500)
wingrange2026 <- seq(from = min(nonduplicated2026$wing_length, na.rm = T),
                     to = max(nonduplicated2026$wing_length, na.rm = T),
                     length.out = 500)


#detect
agerange2022 <- seq(from = min(nonduplicated2022$old),
                    to = max(nonduplicated2022$old),
                    length.out = 500)
agerange2023 <- seq(from = min(nonduplicated2023$old),
                    to = max(nonduplicated2023$old),
                    length.out = 500)
agerange2024 <- seq(from = min(nonduplicated2024$old),
                    to = max(nonduplicated2024$old),
                    length.out = 500)
agerange2025 <- seq(from = min(nonduplicated2025$old),
                    to = max(nonduplicated2025$old),
                    length.out = 500)
agerange2026 <- seq(from = min(nonduplicated2026$old),
                    to = max(nonduplicated2026$old),
                    length.out = 500)
temprange2022 <- seq(from = min(nonduplicated2022$temp),
                     to = max(nonduplicated2022$temp),
                     length.out = 500)
temprange2023 <- seq(from = min(nonduplicated2023$temp),
                     to = max(nonduplicated2023$temp),
                     length.out = 500)
temprange2024 <- seq(from = min(nonduplicated2024$temp),
                     to = max(nonduplicated2024$temp),
                     length.out = 500)
temprange2025 <- seq(from = min(nonduplicated2025$temp),
                     to = max(nonduplicated2025$temp),
                     length.out = 500)
temprange2026 <- seq(from = min(nonduplicated2026$temp),
                     to = max(nonduplicated2026$temp),
                     length.out = 500)
preciprange2022 <- seq(from = min(nonduplicated2022$precip),
                       to = max(nonduplicated2022$precip),
                       length.out = 500)
preciprange2023 <- seq(from = min(nonduplicated2023$precip),
                       to = max(nonduplicated2023$precip),
                       length.out = 500)
preciprange2024 <- seq(from = min(nonduplicated2024$precip),
                       to = max(nonduplicated2024$precip),
                       length.out = 500)
preciprange2025 <- seq(from = min(nonduplicated2025$precip),
                       to = max(nonduplicated2025$precip),
                       length.out = 500)
preciprange2026 <- seq(from = min(nonduplicated2026$precip),
                       to = max(nonduplicated2026$precip),
                       length.out = 500)
windrange2022 <- seq(from = min(nonduplicated2022$windspeedmean),
                     to = max(nonduplicated2022$windspeedmean),
                     length.out = 500)
windrange2023 <- seq(from = min(nonduplicated2023$windspeedmean),
                     to = max(nonduplicated2023$windspeedmean),
                     length.out = 500)
windrange2024 <- seq(from = min(nonduplicated2024$windspeedmean),
                     to = max(nonduplicated2024$windspeedmean),
                     length.out = 500)
windrange2025 <- seq(from = min(nonduplicated2025$windspeedmean),
                     to = max(nonduplicated2025$windspeedmean),
                     length.out = 500)
windrange2026 <- seq(from = min(nonduplicated2026$windspeedmean),
                     to = max(nonduplicated2026$windspeedmean),
                     length.out = 500)
cloudrange2022 <- seq(from = min(nonduplicated2022$cloudcover),
                      to = max(nonduplicated2022$cloudcover),
                      length.out = 500)
cloudrange2023 <- seq(from = min(nonduplicated2023$cloudcover),
                      to = max(nonduplicated2023$cloudcover),
                      length.out = 500)
cloudrange2024 <- seq(from = min(nonduplicated2024$cloudcover),
                      to = max(nonduplicated2024$cloudcover),
                      length.out = 500)
cloudrange2025 <- seq(from = min(nonduplicated2025$cloudcover),
                      to = max(nonduplicated2025$cloudcover),
                      length.out = 500)
cloudrange2026 <- seq(from = min(nonduplicated2026$cloudcover),
                      to = max(nonduplicated2026$cloudcover),
                      length.out = 500)


#2022

#survival preds
#weight
survpredweight <- plogis(Phiint.2022$estimate + Phiweight.2022$estimate *
                           weightrange2022)
phiweight_upp <- plogis(Phiint.2022$ucl + Phiweight.2022$ucl * weightrange2022)
phiweight_low <- plogis(Phiint.2022$lcl + Phiweight.2022$lcl * weightrange2022)
#wing length
survpredwing <- plogis(Phiint.2022$estimate + Phiwing.2022$estimate * wingrange2022)
phiwing_upp <- plogis(Phiint.2022$ucl + Phiwing.2022$ucl * wingrange2022)
phiwing_low <- plogis(Phiint.2022$lcl + Phiwing.2022$lcl * wingrange2022)

#detection preds
#age
detpredage <- plogis(pint2022$estimate + page2022$estimate * agerange2022)
page_upp <- plogis(pint2022$ucl + page2022$ucl * agerange2022)
page_low <- plogis(pint2022$lcl + page2022$lcl * agerange2022)
#temp
detpredtemp <- plogis(pint2022$estimate + ptemp2022$estimate * temprange2022)
ptemp_upp <- plogis(pint2022$ucl + ptemp2022$ucl * temprange2022)
ptemp_low <- plogis(pint2022$lcl + ptemp2022$lcl * temprange2022)
#precip
detpredprecip <- plogis(pint2022$estimate + pprecip2022$estimate * preciprange2022)
pprecip_upp <- plogis(pint2022$ucl + pprecip2022$ucl * preciprange2022)
pprecip_low <- plogis(pint2022$lcl + pprecip2022$lcl * preciprange2022)
#wind
detpredwind <- plogis(pint2022$estimate + pwind2022$estimate * windrange2022)
pwind_upp <- plogis(pint2022$ucl + pwind2022$ucl * windrange2022)
pwind_low <- plogis(pint2022$lcl + pwind2022$lcl * windrange2022)
#cloud
detpredcloud <- plogis(pint2022$estimate + pcloud2022$estimate * cloudrange2022)
pcloud_upp <- plogis(pint2022$ucl + pcloud2022$ucl * cloudrange2022)
pcloud_low <- plogis(pint2022$lcl + pcloud2022$lcl * cloudrange2022)


#N estimate differences
#22-23
log_ratio2223 <- Nint2023$estimate - Nint2022$estimate
se_log2223 <- sqrt((Nint2023$se / Nint2023$estimate)^2 + (Nint2022$se / Nint2022$estimate)^2)
CI2223 <- exp(log_ratio2223 + c(-1.96, 0, 1.96) * se_log2223)
#23-24
log_ratio2324 <- Nint2024$estimate - Nint2023$estimate
se_log2324 <- sqrt((Nint2024$se / Nint2024$estimate)^2 + (Nint2023$se / Nint2023$estimate)^2)
CI2324 <- exp(log_ratio2324 + c(-1.96, 0, 1.96) * se_log2324)
#24-25
log_ratio2425 <- Nint2025$estimate - Nint2024$estimate
se_log2425 <- sqrt((Nint2025$se / Nint2025$estimate)^2 + (Nint2024$se / Nint2024$estimate)^2)
CI2425 <- exp(log_ratio2425 + c(-1.96, 0, 1.96) * se_log2425)
#25-26
log_ratio2526 <- Nint2026$estimate - Nint2025$estimate
se_log2526 <- sqrt((Nint2026$se / Nint2026$estimate)^2 + (Nint2025$se / Nint2025$estimate)^2)
CI2526 <- exp(log_ratio2526 + c(-1.96, 0, 1.96) * se_log2526)

#Nint
Nint2022 <- exp(Nint2022)

#into dfs
weightpreddf2022 <- data.frame(weight = weightrange2022, phi = survpredweight,
                               lwr = phiweight_low, upp = phiweight_upp)
wingpreddf2022 <- data.frame(wing_length = wingrange2022, phi = survpredwing,
                             lwr = phiwing_low, upp = phiwing_upp)
agepreddf2022 <- data.frame(age = agerange2022, p = detpredage, lwr = page_low,
                            upp = page_upp)
temppreddf2022 <- data.frame(temp = temprange2022, p = detpredtemp, lwr = ptemp_low,
                             upp = ptemp_upp)
precippreddf2022 <- data.frame(precip = preciprange2022, p = detpredprecip,
                               lwr = pprecip_low, upp = pprecip_upp)
windpreddf2022 <- data.frame(wind = windrange2022, p = detpredwind, lwr = pwind_low,
                            upp = pwind_upp)
cloudpreddf2022 <- data.frame(cloud = cloudrange2022, p = detpredcloud, lwr = pcloud_low,
                            upp = pcloud_upp)


#2023

#survival preds
#weight
survpredweight <- plogis(Phiint.2023$estimate + Phiweight.2023$estimate * 
                           weightrange2023)
phiweight_upp <- plogis(Phiint.2023$ucl + Phiweight.2023$ucl * weightrange2023)
phiweight_low <- plogis(Phiint.2023$lcl + Phiweight.2023$lcl * weightrange2023)
#wing length
survpredwing <- plogis(Phiint.2023$estimate + Phiwing.2023$estimate * wingrange2023)
phiwing_upp <- plogis(Phiint.2023$ucl + Phiwing.2023$ucl * wingrange2023)
phiwing_low <- plogis(Phiint.2023$lcl + Phiwing.2023$lcl * wingrange2023)

#detection preds
#age
detpredage <- plogis(pint2023$estimate + page2023$estimate * agerange2023)
page_upp <- plogis(pint2023$ucl + page2023$ucl * agerange2023)
page_low <- plogis(pint2023$lcl + page2023$lcl * agerange2023)
#temp
detpredtemp <- plogis(pint2023$estimate + ptemp2023$estimate * temprange2023)
ptemp_upp <- plogis(pint2023$ucl + ptemp2023$ucl * temprange2023)
ptemp_low <- plogis(pint2023$lcl + ptemp2023$lcl * temprange2023)
#precip
detpredprecip <- plogis(pint2023$estimate + pprecip2023$estimate * preciprange2023)
pprecip_upp <- plogis(pint2023$ucl + pprecip2023$ucl * preciprange2023)
pprecip_low <- plogis(pint2023$lcl + pprecip2023$lcl * preciprange2023)
#wind
detpredwind <- plogis(pint2023$estimate + pwind2023$estimate * windrange2023)
pwind_upp <- plogis(pint2023$ucl + pwind2023$ucl * windrange2023)
pwind_low <- plogis(pint2023$lcl + pwind2023$lcl * windrange2023)
#cloud
detpredcloud <- plogis(pint2023$estimate + pcloud2023$estimate * cloudrange2023)
pcloud_upp <- plogis(pint2023$ucl + pcloud2023$ucl * cloudrange2023)
pcloud_low <- plogis(pint2023$lcl + pcloud2023$lcl * cloudrange2023)

#Nint
Nint2023 <- exp(Nint2023)

#into dfs
weightpreddf2023 <- data.frame(weight = weightrange2023, phi = survpredweight,
                               lwr = phiweight_low, upp = phiweight_upp)
wingpreddf2023 <- data.frame(wing_length = wingrange2023, phi = survpredwing,
                             lwr = phiwing_low, upp = phiwing_upp)
agepreddf2023 <- data.frame(age = agerange2023, p = detpredage, lwr = page_low,
                            upp = page_upp)
temppreddf2023 <- data.frame(temp = temprange2023, p = detpredtemp, lwr = ptemp_low,
                             upp = ptemp_upp)
precippreddf2023 <- data.frame(precip = preciprange2023, p = detpredprecip,
                               lwr = pprecip_low, upp = pprecip_upp)
windpreddf2023 <- data.frame(wind = windrange2023, p = detpredwind, lwr = pwind_low,
                             upp = pwind_upp)
cloudpreddf2023 <- data.frame(cloud = cloudrange2023, p = detpredcloud, lwr = pcloud_low,
                              upp = pcloud_upp)


#2024

#survival preds
#weight
survpredweight <- plogis(Phiint.2024$estimate + Phiweight.2024$estimate *
                           weightrange2024)
phiweight_upp <- plogis(Phiint.2024$ucl + Phiweight.2024$ucl * weightrange2024)
phiweight_low <- plogis(Phiint.2024$lcl + Phiweight.2024$lcl * weightrange2024)
#wing length
survpredwing <- plogis(Phiint.2024$estimate + Phiwing.2024$estimate * wingrange2024)
phiwing_upp <- plogis(Phiint.2024$ucl + Phiwing.2024$ucl * wingrange2024)
phiwing_low <- plogis(Phiint.2024$lcl + Phiwing.2024$lcl * wingrange2024)

#detection preds
#age
detpredage <- plogis(pint2024$estimate + page2024$estimate * agerange2024)
page_upp <- plogis(pint2024$ucl + page2024$ucl * agerange2024)
page_low <- plogis(pint2024$lcl + page2024$lcl * agerange2024)
#temp
detpredtemp <- plogis(pint2024$estimate + ptemp2024$estimate * temprange2024)
ptemp_upp <- plogis(pint2024$ucl + ptemp2024$ucl * temprange2024)
ptemp_low <- plogis(pint2024$lcl + ptemp2024$lcl * temprange2024)
#precip
detpredprecip <- plogis(pint2024$estimate + pprecip2024$estimate * preciprange2024)
pprecip_upp <- plogis(pint2024$ucl + pprecip2024$ucl * preciprange2024)
pprecip_low <- plogis(pint2024$lcl + pprecip2024$lcl * preciprange2024)
#wind
detpredwind <- plogis(pint2024$estimate + pwind2024$estimate * windrange2024)
pwind_upp <- plogis(pint2024$ucl + pwind2024$ucl * windrange2024)
pwind_low <- plogis(pint2024$lcl + pwind2024$lcl * windrange2024)
#cloud
detpredcloud <- plogis(pint2024$estimate + pcloud2024$estimate * cloudrange2024)
pcloud_upp <- plogis(pint2024$ucl + pcloud2024$ucl * cloudrange2024)
pcloud_low <- plogis(pint2024$lcl + pcloud2024$lcl * cloudrange2024)

#Nint
Nint2024 <- exp(Nint2024)

#into dfs
weightpreddf2024 <- data.frame(weight = weightrange2024, phi = survpredweight,
                               lwr = phiweight_low, upp = phiweight_upp)
wingpreddf2024 <- data.frame(wing_length = wingrange2024, phi = survpredwing,
                             lwr = phiwing_low, upp = phiwing_upp)
agepreddf2024 <- data.frame(age = agerange2024, p = detpredage, lwr = page_low,
                            upp = page_upp)
temppreddf2024 <- data.frame(temp = temprange2024, p = detpredtemp, lwr = ptemp_low,
                             upp = ptemp_upp)
precippreddf2024 <- data.frame(precip = preciprange2024, p = detpredprecip,
                               lwr = pprecip_low, upp = pprecip_upp)
windpreddf2024 <- data.frame(wind = windrange2024, p = detpredwind, lwr = pwind_low,
                             upp = pwind_upp)
cloudpreddf2024 <- data.frame(cloud = cloudrange2024, p = detpredcloud, lwr = pcloud_low,
                              upp = pcloud_upp)


#2025

#survival preds
#weight
survpredweight <- plogis(Phiint.2025$estimate + Phiweight.2025$estimate
                         * weightrange2025)
phiweight_upp <- plogis(Phiint.2025$ucl + Phiweight.2025$ucl * weightrange2025)
phiweight_low <- plogis(Phiint.2025$lcl + Phiweight.2025$lcl * weightrange2025)
#wing length
survpredwing <- plogis(Phiint.2025$estimate + Phiwing.2025$estimate * wingrange2025)
phiwing_upp <- plogis(Phiint.2025$ucl + Phiwing.2025$ucl * wingrange2025)
phiwing_low <- plogis(Phiint.2025$lcl + Phiwing.2025$lcl * wingrange2025)

#detection preds
#age
detpredage <- plogis(pint2025$estimate + page2025$estimate * agerange2025)
page_upp <- plogis(pint2025$ucl + page2025$ucl * agerange2025)
page_low <- plogis(pint2025$lcl + page2025$lcl * agerange2025)
#temp
detpredtemp <- plogis(pint2025$estimate + ptemp2025$estimate * temprange2025)
ptemp_upp <- plogis(pint2025$ucl + ptemp2025$ucl * temprange2025)
ptemp_low <- plogis(pint2025$lcl + ptemp2025$lcl * temprange2025)
#precip
detpredprecip <- plogis(pint2025$estimate + pprecip2025$estimate * preciprange2025)
pprecip_upp <- plogis(pint2025$ucl + pprecip2025$ucl * preciprange2025)
pprecip_low <- plogis(pint2025$lcl + pprecip2025$lcl * preciprange2025)
#wind
detpredwind <- plogis(pint2025$estimate + pwind2025$estimate * windrange2025)
pwind_upp <- plogis(pint2025$ucl + pwind2025$ucl * windrange2025)
pwind_low <- plogis(pint2025$lcl + pwind2025$lcl * windrange2025)
#cloud
detpredcloud <- plogis(pint2025$estimate + pcloud2025$estimate * cloudrange2025)
pcloud_upp <- plogis(pint2025$ucl + pcloud2025$ucl * cloudrange2025)
pcloud_low <- plogis(pint2025$lcl + pcloud2025$lcl * cloudrange2025)

#Nint
Nint2025 <- exp(Nint2025)

#into dfs
weightpreddf2025 <- data.frame(weight = weightrange2025, phi = survpredweight,
                               lwr = phiweight_low, upp = phiweight_upp)
wingpreddf2025 <- data.frame(wing_length = wingrange2025, phi = survpredwing,
                             lwr = phiwing_low, upp = phiwing_upp)
agepreddf2025 <- data.frame(age = agerange2025, p = detpredage, lwr = page_low,
                            upp = page_upp)
temppreddf2025 <- data.frame(temp = temprange2025, p = detpredtemp, lwr = ptemp_low,
                             upp = ptemp_upp)
precippreddf2025 <- data.frame(precip = preciprange2025, p = detpredprecip,
                               lwr = pprecip_low, upp = pprecip_upp)
windpreddf2025 <- data.frame(wind = windrange2025, p = detpredwind, lwr = pwind_low,
                             upp = pwind_upp)
cloudpreddf2025 <- data.frame(cloud = cloudrange2025, p = detpredcloud, lwr = pcloud_low,
                              upp = pcloud_upp)


#2026

#survival preds
#weight
survpredweight <- plogis(Phiint.2026$estimate + Phiweight.2026$estimate
                         * weightrange2026)
phiweight_upp <- plogis(Phiint.2026$ucl + Phiweight.2026$ucl * weightrange2026)
phiweight_low <- plogis(Phiint.2026$lcl + Phiweight.2026$lcl * weightrange2026)
#wing length
survpredwing <- plogis(Phiint.2026$estimate + Phiwing.2026$estimate * wingrange2026)
phiwing_upp <- plogis(Phiint.2026$ucl + Phiwing.2026$ucl * wingrange2026)
phiwing_low <- plogis(Phiint.2026$lcl + Phiwing.2026$lcl * wingrange2026)

#detection preds
#age
detpredage <- plogis(pint2026$estimate + page2026$estimate * agerange2026)
page_upp <- plogis(pint2026$ucl + page2026$ucl * agerange2026)
page_low <- plogis(pint2026$lcl + page2026$lcl * agerange2026)
#temp
detpredtemp <- plogis(pint2026$estimate + ptemp2026$estimate * temprange2026)
ptemp_upp <- plogis(pint2026$ucl + ptemp2026$ucl * temprange2026)
ptemp_low <- plogis(pint2026$lcl + ptemp2026$lcl * temprange2026)
#precip
detpredprecip <- plogis(pint2026$estimate + pprecip2026$estimate * preciprange2026)
pprecip_upp <- plogis(pint2026$ucl + pprecip2026$ucl * preciprange2026)
pprecip_low <- plogis(pint2026$lcl + pprecip2026$lcl * preciprange2026)
#wind
detpredwind <- plogis(pint2026$estimate + pwind2026$estimate * windrange2026)
pwind_upp <- plogis(pint2026$ucl + pwind2026$ucl * windrange2026)
pwind_low <- plogis(pint2026$lcl + pwind2026$lcl * windrange2026)
#cloud
detpredcloud <- plogis(pint2026$estimate + pcloud2026$estimate * cloudrange2026)
pcloud_upp <- plogis(pint2026$ucl + pcloud2026$ucl * cloudrange2026)
pcloud_low <- plogis(pint2026$lcl + pcloud2026$lcl * cloudrange2026)

#Nint
Nint2026 <- exp(Nint2026)

#into dfs
weightpreddf2026 <- data.frame(weight = weightrange2026, phi = survpredweight,
                               lwr = phiweight_low, upp = phiweight_upp)
wingpreddf2026 <- data.frame(wing_length = wingrange2026, phi = survpredwing,
                             lwr = phiwing_low, upp = phiwing_upp)
agepreddf2026 <- data.frame(age = agerange2026, p = detpredage, lwr = page_low,
                            upp = page_upp)
temppreddf2026 <- data.frame(temp = temprange2026, p = detpredtemp, lwr = ptemp_low,
                             upp = ptemp_upp)
precippreddf2026 <- data.frame(precip = preciprange2026, p = detpredprecip,
                               lwr = pprecip_low, upp = pprecip_upp)
windpreddf2026 <- data.frame(wind = windrange2026, p = detpredwind, lwr = pwind_low,
                             upp = pwind_upp)
cloudpreddf2026 <- data.frame(cloud = cloudrange2026, p = detpredcloud, lwr = pcloud_low,
                              upp = pcloud_upp)

#Ns
NintAll <- data.frame(estimate = Nint2022$estimate, ucl = Nint2022$ucl,
                      lcl = Nint2022$lcl, year = 2022)
NintAll[2,] <- NA
NintAll[3,] <- NA
NintAll[4,] <- NA
NintAll[5,] <- NA
NintAll$estimate[2] <- Nint2023$estimate
NintAll$estimate[3] <- Nint2024$estimate
NintAll$estimate[4] <- Nint2025$estimate
NintAll$estimate[5] <- Nint2026$estimate
NintAll$ucl[2] <- Nint2023$ucl
NintAll$ucl[3] <- Nint2024$ucl
NintAll$ucl[4] <- Nint2025$ucl
NintAll$ucl[5] <- Nint2026$ucl
NintAll$lcl[2] <- Nint2023$lcl
NintAll$lcl[3] <- Nint2024$lcl
NintAll$lcl[4] <- Nint2025$lcl
NintAll$lcl[5] <- Nint2026$lcl
NintAll$year[2] <- 2023
NintAll$year[3] <- 2024
NintAll$year[4] <- 2025
NintAll$year[5] <- 2026
NintAll

#cleanup
rm("agerange2022", "agerange2023", "agerange2024", "agerange2025", "page.2022",
   "page.2023", "page.2024", "page.2025", "page_upp", "page_low", "detpredage",
   "Phiint.2022", "Phiint.2023", "Phiint.2024", "Phiint.2025","phiweight_upp",
   "phiweight_low", "survpredweight", "weightrange2022", "weightrange2023",
   "weightrange2024", "weightrange2025", "Phiweight.2022", "Phiweight.2023",
   "Phiweight.2024", "Phiweight.2025", "phiwing_upp", "phiwing_low", "survpredwing",
   "wingrange2022", "wingrange2023", "wingrange2024", "wingrange2025", "Phiwing.2022",
   "Phiwing.2023", "Phiwing.2024", "Phiwing.2025", "pwind_upp", "pwind_low",
   "detpredwind", "windrange2022", "windrange2023", "windrange2024", "windrange2025",
   "pvitr2022", "pvitr2023", "pvitr2024", "pvitr2025", "pint2022", "pint2023",
   "pint2024", "pint2025", "maxrange2022", "maxrange2023", "maxrange2024",
   "maxrange2025", "minrange2022", "minrange2023", "minrange2024", "minrange2025")


# plotting ----------------------------------------------------------------

#2022

weightplot2022 <- ggplot(weightpreddf2022) +
  geom_ribbon(aes(x = weight, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = weight, y = phi)) +
  ggtitle("A) 2022") +
  ylab("survival (%)") +
  xlab("weight") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(8.5,15)) +
  theme_bw()

wingplot2022 <- ggplot(wingpreddf2022) +
  geom_ribbon(aes(x = wing_length, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = wing_length, y = phi)) +
  ggtitle("A) 2022") +
  ylab("survival (%)") +
  xlab("wing length") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(58,69)) +
  theme_bw()

ageplot2022 <- ggplot(agepreddf2022) +
  geom_ribbon(aes(x = age, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = age, y = p)) +
  ggtitle("A) 2022") +
  ylab("detection (%)") +
  xlab("age") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(1,4)) +
  theme_bw()

tempplot2022 <- ggplot(temppreddf2022) +
  geom_ribbon(aes(x = temp, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = temp, y = p)) +
  ggtitle("A) 2022") +
  ylab("detection (%)") +
  xlab("temperature (degrees Farenheit)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(50, 75)) +
  theme_bw()

precipplot2022 <- ggplot(precippreddf2022) +
  geom_ribbon(aes(x = precip, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = precip, y = p)) +
  ggtitle("A) 2022") +
  ylab("detection (%)") +
  xlab("precipitation") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_bw()

windplot2022 <- ggplot(windpreddf2022) +
  geom_ribbon(aes(x = wind, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = wind, y = p)) +
  ggtitle("A) 2022") +
  ylab("detection (%)") +
  xlab("windspeed (mph)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(4, 14)) +
  theme_bw()

cloudplot2022 <- ggplot(cloudpreddf2022) +
  geom_ribbon(aes(x = cloud, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = cloud, y = p)) +
  ggtitle("A) 2022") +
  ylab("detection (%)") +
  xlab("cloud cover (%)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw()


#2023

weightplot2023 <- ggplot(weightpreddf2023) +
  geom_ribbon(aes(x = weight, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = weight, y = phi)) +
  ggtitle("B) 2023") +
  ylab("survival (%)") +
  xlab("weight") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(8.5,15)) +
  theme_bw()

wingplot2023 <- ggplot(wingpreddf2023) +
  geom_ribbon(aes(x = wing_length, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = wing_length, y = phi)) +
  ggtitle("B) 2023") +
  ylab("survival (%)") +
  xlab("wing length") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(58,69)) +
  theme_bw()

ageplot2023 <- ggplot(agepreddf2023) +
  geom_ribbon(aes(x = age, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = age, y = p)) +
  ggtitle("B) 2023") +
  ylab("detection (%)") +
  xlab("age") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(1,4)) +
  theme_bw()

tempplot2023 <- ggplot(temppreddf2023) +
  geom_ribbon(aes(x = temp, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = temp, y = p)) +
  ggtitle("B) 2023") +
  ylab("detection (%)") +
  xlab("temperature (degrees Farenheit)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(50, 75)) +
  theme_bw()

precipplot2023 <- ggplot(precippreddf2023) +
  geom_ribbon(aes(x = precip, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = precip, y = p)) +
  ggtitle("B) 2023") +
  ylab("detection (%)") +
  xlab("precipitation") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_bw()

windplot2023 <- ggplot(windpreddf2023) +
  geom_ribbon(aes(x = wind, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = wind, y = p)) +
  ggtitle("B) 2023") +
  ylab("detection (%)") +
  xlab("windspeed (mph)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(4, 14)) +
  theme_bw()

cloudplot2023 <- ggplot(cloudpreddf2023) +
  geom_ribbon(aes(x = cloud, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = cloud, y = p)) +
  ggtitle("B) 2023") +
  ylab("detection (%)") +
  xlab("cloud cover (%)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw()


#2024

weightplot2024 <- ggplot(weightpreddf2024) +
  geom_ribbon(aes(x = weight, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = weight, y = phi)) +
  ggtitle("C) 2024") +
  ylab("survival (%)") +
  xlab("weight") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(8.5,15)) +
  theme_bw()

wingplot2024 <- ggplot(wingpreddf2024) +
  geom_ribbon(aes(x = wing_length, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = wing_length, y = phi)) +
  ggtitle("C) 2024") +
  ylab("survival (%)") +
  xlab("wing length") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(58,69)) +
  theme_bw()

ageplot2024 <- ggplot(agepreddf2024) +
  geom_ribbon(aes(x = age, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = age, y = p)) +
  ggtitle("C) 2024") +
  ylab("detection (%)") +
  xlab("age") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(1,4)) +
  theme_bw()

tempplot2024 <- ggplot(temppreddf2024) +
  geom_ribbon(aes(x = temp, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = temp, y = p)) +
  ggtitle("C) 2024") +
  ylab("detection (%)") +
  xlab("temperature (degrees Farenheit)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(50, 75)) +
  theme_bw()

precipplot2024 <- ggplot(precippreddf2024) +
  geom_ribbon(aes(x = precip, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = precip, y = p)) +
  ggtitle("C) 2024") +
  ylab("detection (%)") +
  xlab("precipitation") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_bw()

windplot2024 <- ggplot(windpreddf2024) +
  geom_ribbon(aes(x = wind, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = wind, y = p)) +
  ggtitle("C) 2024") +
  ylab("detection (%)") +
  xlab("windspeed (mph)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(4, 14)) +
  theme_bw()

cloudplot2024 <- ggplot(cloudpreddf2024) +
  geom_ribbon(aes(x = cloud, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = cloud, y = p)) +
  ggtitle("C) 2024") +
  ylab("detection (%)") +
  xlab("cloud cover (%)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw()


#2025

weightplot2025 <- ggplot(weightpreddf2025) +
  geom_ribbon(aes(x = weight, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = weight, y = phi)) +
  ggtitle("D) 2025") +
  ylab("survival (%)") +
  xlab("weight") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(8.5,15)) +
  theme_bw()

wingplot2025 <- ggplot(wingpreddf2025) +
  geom_ribbon(aes(x = wing_length, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = wing_length, y = phi)) +
  ggtitle("D) 2025") +
  ylab("survival (%)") +
  xlab("wing length") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(58,69)) +
  theme_bw()

ageplot2025 <- ggplot(agepreddf2025) +
  geom_ribbon(aes(x = age, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = age, y = p)) +
  ggtitle("D) 2025") +
  ylab("detection (%)") +
  xlab("age") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(1,4)) +
  theme_bw()

tempplot2025 <- ggplot(temppreddf2025) +
  geom_ribbon(aes(x = temp, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = temp, y = p)) +
  ggtitle("D) 2025") +
  ylab("detection (%)") +
  xlab("temperature (degrees Farenheit)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(50, 75)) +
  theme_bw()

precipplot2025 <- ggplot(precippreddf2025) +
  geom_ribbon(aes(x = precip, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = precip, y = p)) +
  ggtitle("D) 2025") +
  ylab("detection (%)") +
  xlab("precipitation") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_bw()

windplot2025 <- ggplot(windpreddf2025) +
  geom_ribbon(aes(x = wind, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "blue") +
  geom_line(aes(x = wind, y = p)) +
  ggtitle("D) 2025") +
  ylab("detection (%)") +
  xlab("windspeed (mph)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(4, 14)) +
  theme_bw()

cloudplot2025 <- ggplot(cloudpreddf2025) +
  geom_ribbon(aes(x = cloud, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = cloud, y = p)) +
  ggtitle("D) 2025") +
  ylab("detection (%)") +
  xlab("cloud cover (%)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw()


#2026

weightplot2026 <- ggplot(weightpreddf2026) +
  geom_ribbon(aes(x = weight, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = weight, y = phi)) +
  ggtitle("E) 2026") +
  ylab("survival (%)") +
  xlab("weight") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(8.5,15)) +
  theme_bw()

wingplot2026 <- ggplot(wingpreddf2026) +
  geom_ribbon(aes(x = wing_length, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = wing_length, y = phi)) +
  ggtitle("E) 2026") +
  ylab("survival (%)") +
  xlab("wing length") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(58,69)) +
  theme_bw()

ageplot2026 <- ggplot(agepreddf2026) +
  geom_ribbon(aes(x = age, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = age, y = p)) +
  ggtitle("E) 2026") +
  ylab("detection (%)") +
  xlab("age") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(1,4)) +
  theme_bw()

tempplot2026 <- ggplot(temppreddf2026) +
  geom_ribbon(aes(x = temp, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = temp, y = p)) +
  ggtitle("E) 2026") +
  ylab("detection (%)") +
  xlab("temperature (degrees Farenheit)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(50, 75)) +
  theme_bw()

precipplot2026 <- ggplot(precippreddf2026) +
  geom_ribbon(aes(x = precip, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = precip, y = p)) +
  ggtitle("E) 2026") +
  ylab("detection (%)") +
  xlab("precipitation") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 0.8)) +
  theme_bw()

windplot2026 <- ggplot(windpreddf2026) +
  geom_ribbon(aes(x = wind, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "purple") +
  geom_line(aes(x = wind, y = p)) +
  ggtitle("E) 2026") +
  ylab("detection (%)") +
  xlab("windspeed (mph)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(4, 14)) +
  theme_bw()

cloudplot2026 <- ggplot(cloudpreddf2026) +
  geom_ribbon(aes(x = cloud, ymin = lwr, ymax = upp),
              alpha = 0.3, fill = "red") +
  geom_line(aes(x = cloud, y = p)) +
  ggtitle("E) 2026") +
  ylab("detection (%)") +
  xlab("cloud cover (%)") +
  scale_y_continuous(limits = c(0,1)) +
  scale_x_continuous(limits = c(0, 100)) +
  theme_bw()

#N
Nplot <- ggplot(NintAll) +
  geom_ribbon(aes(x = year, ymin = lcl, ymax = ucl),
              alpha = 0.3, fill = "darkgreen") +
  geom_line(aes(y = estimate, x = year)) +
  ggtitle("modelled superpopulation") +
  ylab("estimated superpopulation") + 
  xlab("year") +
  theme_bw()

ObsNplot <- ggplot(ObsNDF) +
  geom_line(aes(x = year, y = pop), linewidth = 1) +
  ggtitle("observed population") +
  ylab("number of birds caught") +
  xlab("year") +
  theme_bw()

Nzoomedplot <- ggplot(NintAll) +
  geom_ribbon(aes(x = year, ymin = lcl, ymax = ucl),
              alpha = 0.3, fill = "darkgreen") +
  geom_line(aes(y = estimate, x = year)) +
  ggtitle("zoomed") +
  ylab("estimated superpopulation") + 
  xlab("year") +
  coord_cartesian(ylim = c(0, 1000))+
  theme_bw()


#patchworks

weightplots <- weightplot2022 + weightplot2023 + weightplot2024 + weightplot2025 + 
  weightplot2026 + plot_layout(axis_titles = "collect", ncol = 2)
wingplots <- wingplot2022 + wingplot2023 + wingplot2024 + wingplot2025 + 
  wingplot2026 + plot_layout(axis_titles = "collect", ncol = 2)
ageplots <- ageplot2022 + ageplot2023 + ageplot2024 + ageplot2025 + 
  ageplot2026 + plot_layout(axes = "collect", ncol = 2)
tempplots <- tempplot2022 + tempplot2023 + tempplot2024 + tempplot2025 + 
  tempplot2026 + plot_layout(axes = "collect", ncol = 2)
precipplots <- precipplot2022 + precipplot2023 + precipplot2024 + precipplot2025 + 
  precipplot2026 + plot_layout(axes = "collect", ncol = 2)
windplots <- windplot2022 + windplot2023 + windplot2024 + windplot2025 + 
  windplot2026 + plot_layout(axes = "collect", ncol = 2)
cloudplots <- cloudplot2022 + cloudplot2023 + cloudplot2024 + cloudplot2025 + 
  cloudplot2026 + plot_layout(axes = "collect", ncol = 2)

Nplot / Nzoomedplot + plot_layout(axes = "collect")

#why 2023 and 2024 so uncertain?
summary(nonduplicated2022$ch) #26 trapping occasions
summary(nonduplicated2023$ch) #40 trapping occasions
summary(nonduplicated2024$ch) #27 trapping occasions
summary(nonduplicated2025$ch) #33 trapping occasions
summary(nonduplicated2026$ch) #34 trapping occasions

nonduplicated2022$det_count <- str_count(nonduplicated2022$ch, '1')
length(nonduplicated2022$det_count[nonduplicated2022$det_count > 1]) # 39 retraps
length(nonduplicated2022$det_count[nonduplicated2022$det_count > 2]) # 4 retrapped twice
length(nonduplicated2022$det_count[nonduplicated2022$det_count > 3]) # 1 retrapped thrice

nonduplicated2023$det_count <- str_count(nonduplicated2023$ch, '1')
length(nonduplicated2023$det_count[nonduplicated2023$det_count > 1]) # 34 retraps
length(nonduplicated2023$det_count[nonduplicated2023$det_count > 2]) # 2 retrapped twice

nonduplicated2024$det_count <- str_count(nonduplicated2024$ch, '1')
length(nonduplicated2024$det_count[nonduplicated2024$det_count > 1]) # 28 retraps
length(nonduplicated2024$det_count[nonduplicated2024$det_count > 2]) # 1 retrapped twice

nonduplicated2025$det_count <- str_count(nonduplicated2025$ch, '1')
length(nonduplicated2025$det_count[nonduplicated2025$det_count > 1]) # 63 retraps
length(nonduplicated2025$det_count[nonduplicated2025$det_count > 2]) # 6 retrapped twice

nonduplicated2026$det_count <- str_count(nonduplicated2026$ch, '1')
length(nonduplicated2026$det_count[nonduplicated2026$det_count > 1]) # 46 retraps
length(nonduplicated2026$det_count[nonduplicated2026$det_count > 2]) # 7 retrapped twice
length(nonduplicated2026$det_count[nonduplicated2026$det_count > 3]) # 3 retrapped thrice
length(nonduplicated2026$det_count[nonduplicated2026$det_count > 4]) # 2 retrapped quarce


#out of curiosity
Ncurious <- NintAll
Ncurious$estimate[2] <- 566.24673
Ncurious$ucl[2] <- 566.24673
Ncurious$estimate[3] <- 727.92542
Ncurious$ucl[3] <- 727.92542

Ncurious2 <- NintAll
Ncurious2$ucl[2] <- 2911.9892
Ncurious2$ucl[3] <- 3319.1699


Ncuriousplot <- ggplot(Ncurious) +
  geom_ribbon(aes(x = year, ymin = lcl, ymax = ucl),
              alpha = 0.3) +
  geom_line(aes(y = estimate, x = year)) +
  ggtitle("modelled superpopulation assuming lowest limits") +
  ylab("estimated superpopulation") + 
  xlab("year")

Ncuriousplot2 <- ggplot(Ncurious2) +
  geom_ribbon(aes(x = year, ymin = lcl, ymax = ucl),
              alpha = 0.3) +
  geom_line(aes(y = estimate, x = year)) +
  scale_y_continuous(transform = "log") +
  ggtitle("modelled superpopulation assuming lowest limits") +
  ylab("estimated superpopulation") + 
  xlab("year")

ObsNplot / Ncuriousplot / Ncuriousplot2


SedgeHists <- rbind(nonduplicated2022, nonduplicated2023, nonduplicated2024,
                    nonduplicated2025, nonduplicated2026)
hist(SedgeHists$weight, xlab = "weight (grams)", ylab = "number of individuals")
hist(SedgeHists$wing_length, xlab = "wing length (mm)", ylab = "number of individuals")
hist(SedgeHists$old, xlab = "age", ylab = "number of individuals")
hist(SedgeHists$temp, xlab = "temperature (F)", ylab = "number of individuals")
hist(SedgeHists$precip, xlab = "precipitation (proportion)", ylab = "number of individuals")
hist(SedgeHists$windspeedmean, xlab = "wind speed (mph)", ylab = "number of individuals")
hist(SedgeHists$cloudcover, xlab = "cloud cover (%)", ylab = "number of individuals")
