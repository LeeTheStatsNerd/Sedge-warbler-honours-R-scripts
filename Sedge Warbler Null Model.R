#Lee MacPherson
#17/12/26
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
Sedgies <- read.csv("leys 2022-25.csv", header = TRUE) #2022-2025 data, inc. other species
Sedge2026 <- read.csv("Leys 2026 - edited.csv", header = TRUE) #2026 data, inc. other species

# EDA ---------------------------------------------------------------------

#LEYS
summary(Sedgies)
#null irrelevant
Sedgies$entered_by <-NULL
Sedgies$record_type <- NULL
Sedgies$scheme <- NULL

unique(Sedgies$age) 
unique(Sedgies$visit_date) 
unique(Sedgies$year) 
unique(Sedgies$month) #7, 8, 9. (July, August, September)
#good, will change when species separated

unique(Sedgies$start)
unique(Sedgies$finish)
unique(Sedgies$duration)
summary(Sedgies$net.length..m.)
unique(Sedgies$capture_time)
Good

unique(Sedgies$loc_id)
unique(Sedgies$gridref)
#Leys and Raemoir, Raemoir will be removed when species split

summary(Sedgies$wing_length) #good, NAs present
summary(Sedgies$weight) #good, NAs present
unique(Sedgies$time_w) #good
unique(Sedgies$breeding_condition) #some empty
unique(Sedgies$pulli_alive)
unique(Sedgies$pulli_ringed)
unique(Sedgies$sex) #good


#2026

summary(Sedge2026)

unique(Sedge2026$age) #4, 3, not numeric (when only sedges)
Sedge2026$age <- as.numeric(Sedge2026$age)
unique(Sedge2026$sex) # looks good

# making workable dates & adding detections --------------------------------

#2022-2025
Sedgies$visit_date <- as.Date(Sedgies$visit_date, "%d/%m/%Y")
head(Sedgies$visit_date)

#2026
Sedge2026$visit_date <- as.Date(Sedge2026$visit_date, "%d/%m/%Y")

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


# Capture Histories --------------------------------------------------------

#2022

#removing birds on either side of sedgie arrival/departure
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

#removing birds on either side of sedgie arrival/departure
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

#removing birds on either side of sedgie arrival/departure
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

#removing birds on either side of sedgie arrival/departure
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

#removing birds on either side of sedgie arrival/departure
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


# separate sedge + null dupes ----------------------------------------------

#2022

WithAge2022 <- merge(Formatted2022, Sedge2022, by.x = "ringno", by.y = "ring_no")
WithAge2022 <- WithAge2022[c('ringno', 'ch', 'species_name', 'age', 'sex')]

#separate sedgies
unique(WithAge2022$species_name)
WithAge2022 <- WithAge2022[WithAge2022$species_name == "Sedge Warbler", ]
unique(WithAge2022$species_name)
WithAge2022$species_name <- NULL
unique(WithAge2022$species_name)

Unique2022 <- unique(WithAge2022$ringno)

#removing duplicates
nonduplicated2022 <- WithAge2022[!duplicated(WithAge2022), ]
#Check for duplicates
nonduplicated2022[duplicated(nonduplicated2022$ringno), ]



#2023

WithAge2023 <- merge(Formatted2023, Sedge2023, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2023 <- WithAge2023[c('ringno', 'ch', 'species_name', 'age', 'sex')]

#separate sedgies
unique(WithAge2023$species_name)
WithAge2023 <- WithAge2023[WithAge2023$species_name == "Sedge Warbler", ]
unique(WithAge2023$species_name)
WithAge2023$species_name <- NULL
unique(WithAge2023$species_name)

Unique2023 <- unique(WithAge2023$ringno)

#removing duplicates
nonduplicated2023 <- WithAge2023[!duplicated(WithAge2023), ]
#Check for duplicates
nonduplicated2023[duplicated(nonduplicated2023$ringno), ]


#2024

WithAge2024 <- merge(Formatted2024, Sedge2024, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2024 <- WithAge2024[c('ringno', 'ch', 'species_name', 'age', 'sex')]

#separate sedgies
unique(WithAge2024$species_name)
WithAge2024 <- WithAge2024[WithAge2024$species_name == "Sedge Warbler", ]
unique(WithAge2024$species_name)
WithAge2024$species_name <- NULL
unique(WithAge2024$species_name)

Unique2024 <- unique(WithAge2024$ringno)

#removing duplicates
nonduplicated2024 <- WithAge2024[!duplicated(WithAge2024), ]
#Check for duplicates
nonduplicated2024[duplicated(nonduplicated2024$ringno), ]


#2025

WithAge2025 <- merge(Formatted2025, Sedge2025, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2025 <- WithAge2025[c('ringno', 'ch', 'species_name', 'age', 'sex')]

#separate sedgies
unique(WithAge2025$species_name)
WithAge2025 <- WithAge2025[WithAge2025$species_name == "Sedge Warbler", ]
unique(WithAge2025$species_name)
WithAge2025$species_name <- NULL
unique(WithAge2025$species_name)

Unique2025 <- unique(WithAge2025$ringno)

#removing duplicates
nonduplicated2025 <- WithAge2025[!duplicated(WithAge2025), ]
#Check for duplicates
nonduplicated2025[duplicated(nonduplicated2025$ringno), ]


#2026

WithAge2026 <- merge(Formatted2026, Sedge2026, by.x = "ringno", by.y = "ring_no")
#nulling for removing duplicates
WithAge2026 <- WithAge2026[c('ringno', 'ch', 'species_name', 'age', 'sex')]

#separate sedgies
unique(WithAge2026$species_name)
WithAge2026 <- WithAge2026[WithAge2026$species_name == "Sedge Warbler", ]
unique(WithAge2026$species_name)
WithAge2026$species_name <- NULL
unique(WithAge2026$species_name)

Unique2026 <- unique(WithAge2026$ringno)

#removing duplicates
nonduplicated2026 <- WithAge2026[!duplicated(WithAge2026), ]
#Check for duplicates
nonduplicated2026[duplicated(nonduplicated2026$ringno), ]


# counting sex and age and observed pop ------------------------------------

#2022
F2022 <- count(nonduplicated2022[nonduplicated2022$sex == "F",])
M2022 <- count(nonduplicated2022[nonduplicated2022$sex == "M",])
U2022 <- count(nonduplicated2022[nonduplicated2022$sex == "U",])

A2022 <- count(nonduplicated2022[nonduplicated2022$old == 1,])
B2022 <- count(nonduplicated2022[nonduplicated2022$old == 2,])
C2022 <- count(nonduplicated2022[nonduplicated2022$old == 2.5,])
D2022 <- count(nonduplicated2022[nonduplicated2022$old == 3,])
E2022 <- count(nonduplicated2022[nonduplicated2022$old == 4,])

observed2022 <- count(nonduplicated2022)

#2023
F2023 <- count(nonduplicated2023[nonduplicated2023$sex == "F",])
M2023 <- count(nonduplicated2023[nonduplicated2023$sex == "M",])
U2023 <- count(nonduplicated2023[nonduplicated2023$sex == "U",])

A2023 <- count(nonduplicated2023[nonduplicated2023$old == 1,])
B2023 <- count(nonduplicated2023[nonduplicated2023$old == 2,])
C2023 <- count(nonduplicated2023[nonduplicated2023$old == 2.5,])
D2023 <- count(nonduplicated2023[nonduplicated2023$old == 3,])
E2023 <- count(nonduplicated2023[nonduplicated2023$old == 4,])

observed2023 <- count(nonduplicated2023)

#2024
F2024 <- count(nonduplicated2024[nonduplicated2024$sex == "F",])
M2024 <- count(nonduplicated2024[nonduplicated2024$sex == "M",])
U2024 <- count(nonduplicated2024[nonduplicated2024$sex == "U",])

A2024 <- count(nonduplicated2024[nonduplicated2024$old == 1,])
B2024 <- count(nonduplicated2024[nonduplicated2024$old == 2,])
C2024 <- count(nonduplicated2024[nonduplicated2024$old == 2.5,])
D2024 <- count(nonduplicated2024[nonduplicated2024$old == 3,])
E2024 <- count(nonduplicated2024[nonduplicated2024$old == 4,])

observed2024 <- count(nonduplicated2024)

#2025
F2025 <- count(nonduplicated2025[nonduplicated2025$sex == "F",])
M2025 <- count(nonduplicated2025[nonduplicated2025$sex == "M",])
U2025 <- count(nonduplicated2025[nonduplicated2025$sex == "U",])

A2025 <- count(nonduplicated2025[nonduplicated2025$old == 1,])
B2025 <- count(nonduplicated2025[nonduplicated2025$old == 2,])
C2025 <- count(nonduplicated2025[nonduplicated2025$old == 2.5,])
D2025 <- count(nonduplicated2025[nonduplicated2025$old == 3,])
E2025 <- count(nonduplicated2025[nonduplicated2025$old == 4,])

observed2025 <- count(nonduplicated2025)

#2026
F2026 <- count(nonduplicated2026[nonduplicated2026$sex == "F",])
M2026 <- count(nonduplicated2026[nonduplicated2026$sex == "M",])
U2026 <- count(nonduplicated2026[nonduplicated2026$sex == "U",])

A2026 <- count(nonduplicated2026[nonduplicated2026$old == 1,])
B2026 <- count(nonduplicated2026[nonduplicated2026$old == 2,])
C2026 <- count(nonduplicated2026[nonduplicated2026$old == 2.5,])
D2026 <- count(nonduplicated2026[nonduplicated2026$old == 3,])
E2026 <- count(nonduplicated2026[nonduplicated2026$old == 4,])

observed2026 <- count(nonduplicated2026)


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

#demographic timelines

sextimeline <- data.frame(Years = c(2022, 2022, 2022, 2023, 2023, 2023, 2024, 2024, 2024,
                                    2025, 2025, 2025, 2026, 2026, 2026),
                          Sex = c("M", "F", "U", "M", "F", "U", "M", "F", "U", "M", "F", "U",
                                  "M", "F", "U"),
                          Population = 1)
sextimeline$Population[sextimeline$Years == 2022 & sextimeline$Sex == "M"] <- M2022
sextimeline$Population[sextimeline$Years == 2023 & sextimeline$Sex == "M"] <- M2023
sextimeline$Population[sextimeline$Years == 2024 & sextimeline$Sex == "M"] <- M2024
sextimeline$Population[sextimeline$Years == 2025 & sextimeline$Sex == "M"] <- M2025
sextimeline$Population[sextimeline$Years == 2026 & sextimeline$Sex == "M"] <- M2026
sextimeline$Population[sextimeline$Years == 2022 & sextimeline$Sex == "F"] <- F2022
sextimeline$Population[sextimeline$Years == 2023 & sextimeline$Sex == "F"] <- F2023
sextimeline$Population[sextimeline$Years == 2024 & sextimeline$Sex == "F"] <- F2024
sextimeline$Population[sextimeline$Years == 2025 & sextimeline$Sex == "F"] <- F2025
sextimeline$Population[sextimeline$Years == 2026 & sextimeline$Sex == "F"] <- F2026
sextimeline$Population[sextimeline$Years == 2022 & sextimeline$Sex == "U"] <- U2022
sextimeline$Population[sextimeline$Years == 2023 & sextimeline$Sex == "U"] <- U2023
sextimeline$Population[sextimeline$Years == 2024 & sextimeline$Sex == "U"] <- U2024
sextimeline$Population[sextimeline$Years == 2025 & sextimeline$Sex == "U"] <- U2025
sextimeline$Population[sextimeline$Years == 2026 & sextimeline$Sex == "U"] <- U2026
sextimeline$Population <- as.numeric(sextimeline$Population)

sextimelineplot <- ggplot(sextimeline) +
  geom_point(aes(x = Years, y = Population, col = Sex)) +
  geom_line(aes(x = Years, y = Population, group = Sex, col = Sex)) +
  scale_colour_manual(values = c("plum1", "deepskyblue", "grey")) +
  ylab("number of birds caught")+
  theme_bw()


agetimeline <- data.frame(Years = c(2022, 2022, 2022, 2022, 2022, 2023, 2023, 2023, 2023,
                                    2023, 2024, 2024, 2024, 2024, 2024, 2025, 2025, 2025,
                                    2025, 2025, 2026, 2026, 2026, 2026, 2026),
                          Age = c("A", "B", "c", "D", "E", "A", "B", "c", "D", "E", "A", "B",
                                  "c", "D", "E", "A", "B", "c", "D", "E", "A", "B", "c", "D",
                                  "E"),
                          Population = 1)
agetimeline$Population[agetimeline$Years == 2022 & agetimeline$Age == "A"] <- A2022
agetimeline$Population[agetimeline$Years == 2023 & agetimeline$Age == "A"] <- A2023
agetimeline$Population[agetimeline$Years == 2024 & agetimeline$Age == "A"] <- A2024
agetimeline$Population[agetimeline$Years == 2025 & agetimeline$Age == "A"] <- A2025
agetimeline$Population[agetimeline$Years == 2026 & agetimeline$Age == "A"] <- A2026
agetimeline$Population[agetimeline$Years == 2022 & agetimeline$Age == "B"] <- B2022
agetimeline$Population[agetimeline$Years == 2023 & agetimeline$Age == "B"] <- B2023
agetimeline$Population[agetimeline$Years == 2024 & agetimeline$Age == "B"] <- B2024
agetimeline$Population[agetimeline$Years == 2025 & agetimeline$Age == "B"] <- B2025
agetimeline$Population[agetimeline$Years == 2026 & agetimeline$Age == "B"] <- B2026
agetimeline$Population[agetimeline$Years == 2022 & agetimeline$Age == "C"] <- C2022
agetimeline$Population[agetimeline$Years == 2023 & agetimeline$Age == "C"] <- C2023
agetimeline$Population[agetimeline$Years == 2024 & agetimeline$Age == "C"] <- C2024
agetimeline$Population[agetimeline$Years == 2025 & agetimeline$Age == "C"] <- C2025
agetimeline$Population[agetimeline$Years == 2026 & agetimeline$Age == "C"] <- C2026
agetimeline$Population[agetimeline$Years == 2022 & agetimeline$Age == "D"] <- D2022
agetimeline$Population[agetimeline$Years == 2023 & agetimeline$Age == "D"] <- D2023
agetimeline$Population[agetimeline$Years == 2024 & agetimeline$Age == "D"] <- D2024
agetimeline$Population[agetimeline$Years == 2025 & agetimeline$Age == "D"] <- D2025
agetimeline$Population[agetimeline$Years == 2026 & agetimeline$Age == "D"] <- D2026
agetimeline$Population[agetimeline$Years == 2022 & agetimeline$Age == "E"] <- E2022
agetimeline$Population[agetimeline$Years == 2023 & agetimeline$Age == "E"] <- E2023
agetimeline$Population[agetimeline$Years == 2024 & agetimeline$Age == "E"] <- E2024
agetimeline$Population[agetimeline$Years == 2025 & agetimeline$Age == "E"] <- E2025
agetimeline$Population[agetimeline$Years == 2026 & agetimeline$Age == "E"] <- E2026
agetimeline$Population <- as.numeric(agetimeline$Population)

agetimelineplot <- ggplot(agetimeline) +
  geom_point(aes(x = Years, y = Population, col = Age)) +
  geom_line(aes(x = Years, y = Population, group = Age, col = Age)) +
  scale_colour_manual(values = c("darkorange", "orange", "yellow", "seagreen", "skyblue")) +
  ylab("number of birds caught")+
  theme_bw()

sextimelineplot + agetimelineplot + plot_layout(axes = "collect")

#number of captures per year
Captures2022 <- length(WithAge2022$ringno)
Captures2023 <- length(WithAge2023$ringno)
Captures2024 <- length(WithAge2024$ringno)
Captures2025 <- length(WithAge2025$ringno)
Captures2026 <- length(WithAge2026$ringno)

capturestimeline <- data.frame(Years = c(2022, 2023, 2024, 2025, 2026),
                               Captures = 1)
capturestimeline$Captures[capturestimeline$Years==2022] <- Captures2022
capturestimeline$Captures[capturestimeline$Years==2023] <- Captures2023
capturestimeline$Captures[capturestimeline$Years==2024] <- Captures2024
capturestimeline$Captures[capturestimeline$Years==2025] <- Captures2025
capturestimeline$Captures[capturestimeline$Years==2026] <- Captures2026

capturestimelineplot <- ggplot(capturestimeline) +
  geom_line(aes(x = Years, y = Captures)) +
  ylab("Total Captures")+
  xlab("Years")+
  theme_bw()

#observed number of birds per year
ObsNDF <- data.frame(pop = 201, year = 2022)
ObsNDF[2,] <- NA
ObsNDF[3,] <- NA
ObsNDF[4,] <- NA
ObsNDF[5,] <- NA
ObsNDF$pop[2] <- 202
ObsNDF$pop[3] <- 235
ObsNDF$pop[4] <- 224
ObsNDF$pop[5] <- 227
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
    p = list(formula = ~ 1),
    Phi = list(formula = ~ 1),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2022_fit$results$beta

#pulling phi coeffs
Phiint.2022 <- Sedge2022_fit$results$beta[1, ]

#pulling p coeffs
pint2022 <- Sedge2022_fit$results$beta[2, ]

#pulling pent coeff
pentint2022 <- Sedge2022_fit$results$beta[3, ]

#pulling N coeff
Nint2022 <- Sedge2022_fit$results$beta[4, ]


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
    p = list(formula = ~ 1),
    Phi = list(formula = ~ 1),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2023_fit$results$beta

#pulling phi coeffs
Phiint.2023 <- Sedge2023_fit$results$beta[1, ]

#pulling p coeffs
pint2023 <- Sedge2023_fit$results$beta[2, ]

#pulling pent coeff
pentint2023 <- Sedge2023_fit$results$beta[3, ]

#pulling N coeff
Nint2023 <- Sedge2023_fit$results$beta[4, ]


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
    p = list(formula = ~ 1),
    Phi = list(formula = ~ 1),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2024_fit$results$beta

#pulling phi coeffs
Phiint.2024 <- Sedge2024_fit$results$beta[1, ]

#pulling p coeffs
pint2024 <- Sedge2024_fit$results$beta[2, ]

#pulling pent coeff
pentint2024 <- Sedge2024_fit$results$beta[3, ]

#pulling N coeff
Nint2024 <- Sedge2024_fit$results$beta[4, ]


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
    p = list(formula = ~ 1),
    Phi = list(formula = ~ 1),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2025_fit$results$beta

#pulling phi coeffs
Phiint.2025 <- Sedge2025_fit$results$beta[1, ]

#pulling p coeffs
pint2025 <- Sedge2025_fit$results$beta[2, ]

#pulling pent coeff
pentint2025 <- Sedge2025_fit$results$beta[3, ]

#pulling N coeff
Nint2025 <- Sedge2025_fit$results$beta[4, ]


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
    p = list(formula = ~ 1),
    Phi = list(formula = ~ 1),
    pent = list(formula = ~ 1),
    N = list(formula = ~ 1)
  ), 
  output = F,
  silent = T
)
Sedge2026_fit$results$beta

#pulling phi coeffs
Phiint.2026 <- Sedge2026_fit$results$beta[1, ]

#pulling p coeffs
pint2026 <- Sedge2026_fit$results$beta[2, ]

#pulling pent coeff
pentint2026 <- Sedge2026_fit$results$beta[3, ]

#pulling N coeff
Nint2026 <- Sedge2026_fit$results$beta[4, ]


# covariate ranges & preds ------------------------------------------------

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

#22-26
log_ratio2226 <- Nint2026$estimate - Nint2022$estimate
se_log2226 <- sqrt((Nint2026$se / Nint2026$estimate)^2 + (Nint2022$se / Nint2022$estimate)^2)
CI2226 <- exp(log_ratio2226 + c(-1.96, 0, 1.96) * se_log2226)

#Nints
Nint2022 <- exp(Nint2022)
Nint2023 <- exp(Nint2023)
Nint2024 <- exp(Nint2024)
Nint2025 <- exp(Nint2025)
Nint2026 <- exp(Nint2026)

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

ObsNDF$pop[ObsNDF$year == 2022] / Nint2022$estimate
ObsNDF$pop[ObsNDF$year == 2023] / Nint2023$estimate
ObsNDF$pop[ObsNDF$year == 2024] / Nint2024$estimate
ObsNDF$pop[ObsNDF$year == 2025] / Nint2025$estimate
ObsNDF$pop[ObsNDF$year == 2026] / Nint2026$estimate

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
  geom_line(aes(x = year, y = pop)) +
  ylab("Individuals Caught") +
  xlab("Years") +
  theme_bw()

capturestimelineplot / ObsNplot + plot_layout(axes = "collect")

