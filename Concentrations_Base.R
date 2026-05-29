library(dplyr)
library(stringr)
library(tidyr)
library(lubridate)
library(ggplot2)

# WD for work PC
setwd("C:/Users/SelfaSteen/Desktop/Dispersion Project/PostProcessing")


#-------------------------------------------------------------------------------
#######  Data Setup/Cleaning ---------------------------------------------------
#-------------------------------------------------------------------------------

# AERMOD output file
# Data is formatted as a .txt file, as there is no easy output (ie: .csv format)
# File was generated 20260417 and averages PM2.5 concentrations on an hourly basis for each day in 2024
# Cleaning the data is essentially subsetting strings by character location and then converting all to numeric
data <-  read.delim("Data/ScenariosV2/PostFile_Base_20260521.txt") %>%
  rename("OrigColumn" = "X..AERMOD..24142....95th.Station.............................................................05.20.26") %>%
  mutate(XY = str_sub(OrigColumn, 2, 28)) %>%
  mutate(Concentration = as.numeric(str_sub(OrigColumn, 33, 42))) %>%
  mutate(Date = ymd(str_sub(OrigColumn, 89, 95))) %>%
  mutate(Year = as.numeric(str_sub(OrigColumn, 89, 91))) %>%
  mutate(Month = as.numeric(str_sub(OrigColumn, 92, 93))) %>%
  mutate(Day = as.numeric(str_sub(OrigColumn, 94, 95))) %>%
  mutate(Hour = as.numeric(str_sub(OrigColumn, 96, 97))) %>%
  select(-"OrigColumn")


# Add seasons column & remove unstructured rows
   # Vectors to define seasons
winter <- c(1, 2, 3)
spring <- c(4, 5, 6)
summer <- c(7, 8, 9)
fall <- c(10, 11, 12)
dayofweek <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday")

aermod <- data[-c(1, 2, 3, 4, 5, 6, 7), ] %>%
  mutate(Season = ifelse(Month %in% winter, "Winter",
                         ifelse(Month %in% spring, "Spring",
                                ifelse(Month %in% summer, "Summer",
                                      ifelse(Month %in% fall, "Fall",
                                             "Blank"))))) %>%
  mutate(Weekday = weekdays(Date)) %>%
  filter(Weekday %in% dayofweek)

rm(data)

#-------------------------------------------------------------------------------
#######  Analysis --------------------------------------------------------------
#-------------------------------------------------------------------------------
# NOTE: All concentration values are in ug/m^3

# Individual predictions for the AM peak period (7 to 9AM)
AM_Obs <- aermod %>%
  filter(Hour %in% c(7, 8, 9))

# Average PM2.5 concentration at each receptor, by month and hour, from 7AM to 9AM
am_hrly_avg <- aermod %>%
  group_by(XY, Month, Hour) %>%
  summarise(MeanConc = mean(Concentration, na.rm = TRUE)) %>%
  filter(Hour %in% c(7, 8, 9)) %>%
  mutate(Season = ifelse(Month %in% winter, "Winter",
                         ifelse(Month %in% spring, "Spring",
                                ifelse(Month %in% summer, "Summer",
                                       ifelse(Month %in% fall, "Fall",
                                              "Blank")))))

# Average PM2.5 concentration at each receptor, by month, for the AM period
am_avg <- am_hrly_avg %>%
  group_by(XY, Month) %>%
  summarise(MeanConc = mean(MeanConc, na.rm = TRUE)) %>%
  mutate(Season = ifelse(Month %in% winter, "Winter",
                         ifelse(Month %in% spring, "Spring",
                                ifelse(Month %in% summer, "Summer",
                                       ifelse(Month %in% fall, "Fall",
                                              "Blank")))))


# Average annual PM2.5 concentration across receptors for each hour of the day
gen_hrly_avg <- aermod %>%
  group_by(Hour) %>%
  summarise(MeanConc = mean(Concentration, na.rm = TRUE))

# Average annual PM2.5 concentration across receptors for each hour of the day, AM only
gen_hrly_avg_AM <- gen_hrly_avg %>%
  filter(Hour %in% c(7, 8, 9))

# Average seasonal PM2.5 concentration, by receptor, for the AM period
szn_am_avg <- AM_Obs %>%
  filter(Concentration > 0) %>%
  group_by(XY, Season) %>%
  summarise(Average = mean(Concentration, na.rm = TRUE))

# Average seasonal PM2.5 concentration across receptors for the AM period
gen_szn_am_avg <- am_avg %>%
  group_by(Season) %>%
  summarise(Average = mean(MeanConc))

# Pivot of "szn_am_avg" for presentation & input into GIS
szn_am_avg_piv <- szn_am_avg %>%
  select(XY, Season, Average) %>%
  pivot_wider(values_from = Average,
              names_from = Season) %>%
  rename(FallAvgConc = "Fall",
         SpringAvgConc = "Spring",
         SummerAvgConc = "Summer",
         WinterAvgConc = "Winter") %>%
  mutate(XJoin = as.numeric(str_sub(XY, 2, 10)))

# Standard deviation of predicted values, by season, for the AM period
GenStDev <- aermod %>%
  group_by(Season) %>%
  summarise(StDev = sd(Concentration, na.rm = TRUE))

 
# df list
View(aermod)
View(AM_Obs)
View(am_hrly_avg)
View(am_avg)
View(gen_hrly_avg)
View(gen_hrly_avg_AM)
View(szn_am_avg)
View(gen_szn_am_avg)
View(szn_am_avg_piv)
View(szn_am_avg)


# Standard Descriptive Stats of individual predictions, by season

   # Winter
summary(AM_Obs$Concentration[AM_Obs$Season %in% "Winter" & AM_Obs$Concentration >0], na.rm = TRUE)
sd(AM_Obs$Concentration[AM_Obs$Season %in% "Winter" & AM_Obs$Concentration >0], na.rm = TRUE)
IQR(AM_Obs$Concentration[AM_Obs$Season %in% "Winter" & AM_Obs$Concentration >0], na.rm = TRUE)
nrow(AM_Obs[AM_Obs$Season %in% "Winter" & AM_Obs$Concentration >0, ])

   # Spring
summary(AM_Obs$Concentration[AM_Obs$Season %in% "Spring" & AM_Obs$Concentration >0], na.rm = TRUE)
sd(AM_Obs$Concentration[AM_Obs$Season %in% "Spring" & AM_Obs$Concentration >0], na.rm = TRUE)
IQR(AM_Obs$Concentration[AM_Obs$Season %in% "Spring" & AM_Obs$Concentration >0], na.rm = TRUE)
nrow(AM_Obs[AM_Obs$Season %in% "Spring", ])

   # Summer
summary(AM_Obs$Concentration[AM_Obs$Season %in% "Summer" & AM_Obs$Concentration >0], na.rm = TRUE)
sd(AM_Obs$Concentration[AM_Obs$Season %in% "Summer" & AM_Obs$Concentration >0], na.rm = TRUE)
IQR(AM_Obs$Concentration[AM_Obs$Season %in% "Summer" & AM_Obs$Concentration >0], na.rm = TRUE)
nrow(AM_Obs[AM_Obs$Season %in% "Summer", ])

   # Fall
summary(AM_Obs$Concentration[AM_Obs$Season %in% "Fall" & AM_Obs$Concentration >0], na.rm = TRUE)
sd(AM_Obs$Concentration[AM_Obs$Season %in% "Fall" & AM_Obs$Concentration >0], na.rm = TRUE)
IQR(AM_Obs$Concentration[AM_Obs$Season %in% "Fall" & AM_Obs$Concentration >0], na.rm = TRUE)
nrow(AM_Obs[AM_Obs$Season %in% "Fall", ])





# Standard Descriptive Stats of hourly averages, by season
summary(szn_am_avg$Average[szn_am_avg$Season %in% "Winter"], na.rm = TRUE)
nrow(szn_am_avg[szn_am_avg$Season %in% "Winter", ])
IQR(szn_am_avg$Average[szn_am_avg$Season %in% "Winter"], na.rm = TRUE)
sd(szn_am_avg$Average[szn_am_avg$Season %in% "Winter"], na.rm = TRUE)

summary(szn_am_avg$Average[szn_am_avg$Season %in% "Spring"], na.rm = TRUE)
nrow(szn_am_avg[szn_am_avg$Season %in% "Spring", ])
IQR(szn_am_avg$Average[szn_am_avg$Season %in% "Spring"], na.rm = TRUE)
sd(szn_am_avg$Average[szn_am_avg$Season %in% "Spring"], na.rm = TRUE)

summary(szn_am_avg$Average[szn_am_avg$Season %in% "Summer"], na.rm = TRUE)
nrow(szn_am_avg[szn_am_avg$Season %in% "Summer", ])
IQR(szn_am_avg$Average[szn_am_avg$Season %in% "Summer"], na.rm = TRUE)
sd(szn_am_avg$Average[szn_am_avg$Season %in% "Summer"], na.rm = TRUE)

summary(szn_am_avg$Average[szn_am_avg$Season %in% "Fall"], na.rm = TRUE)
nrow(szn_am_avg[szn_am_avg$Season %in% "Fall", ])
IQR(szn_am_avg$Average[szn_am_avg$Season %in% "Fall"], na.rm = TRUE)
sd(szn_am_avg$Average[szn_am_avg$Season %in% "Fall"], na.rm = TRUE)

# Plotting observations by season
ggplot(AM_Obs) +
  aes(x = Season, y = Concentration, color = Season) +
  geom_jitter() +
  theme(legend.position = "none") +
  theme(text = element_text(size = 20)) +
  labs(y = expression(paste("Concentration ", "(", mu, "g", m^3, ")")))

# Outputs
write.csv(gen_hrly_avg_AM, "Outputs/CSVs/AnnualAMAverages_Base.csv")
write.csv(szn_am_avg_piv,"Outputs/CSVs/ReceptorSznlConc_Base.csv")


