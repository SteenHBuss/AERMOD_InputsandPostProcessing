setwd("C:/Users/SelfaSteen/Desktop/Dispersion Project/PostProcessing")


library(rlang)
library(dplyr)
library(stringr)
library(lubridate)
library(data.table)
library(tidyr)
library(openair)

# Vectors for seasons
winter <- c("01", "02", "03")
spring <- c("04", "05", "06")
summer <- c("07", "08", "09")
fall <- c("10", "11", "12")

data <- list.files(path="Data/2024_1Min", full.names = TRUE) %>% 
  lapply(function(x) {read.delim(x, header = FALSE) %>%
      mutate(Direction = str_sub(V1, 72, 75)) %>%
      mutate(Speed = str_sub(V1, 78, 80)) %>%
      mutate(Month = str_sub(V1, 18, 19)) %>%
      select(-"V1")}) %>% #All original names are listed at bottom of script
  bind_rows() %>%
  mutate(Direction = as.numeric(Direction)) %>%
  mutate(Speed = as.numeric(Speed)) %>%
  mutate(Season = ifelse(Month %in% winter, "Winter",
                         ifelse(Month %in% spring, "Spring",
                                       ifelse(Month %in% summer, "Summer",
                                              ifelse(Month %in% fall, "Fall",
                                                     "Error")))))



# By count of observations
windRose(data,
         ws = "Speed",
         wd = "Direction",
         paddle = FALSE,
         angle = 5,
         ws.int = 6,
         breaks = 4,
         cols = "Blues",
         auto.text = TRUE,
         offset = 3,
         key.position = "right",
         statistic = "abs.count",
         angle.scale = 135)

# By relative proportion to the mean
windRose(data,
         ws = "Speed",
         wd = "Direction",
         paddle = FALSE,
         angle = 5,
         ws.int = 6,
         breaks = 4,
         cols = "Blues",
         auto.text = TRUE,
         offset = 3,
         key.position = "right",
         statistic = "prop.mean",
         angle.scale = 135)

# By proportion of the frequency of measurements
windRose(data,
         ws = "Speed",
         wd = "Direction",
         paddle = FALSE,
         angle = 5,
         ws.int = 6,
         breaks = 4,
         cols = "Blues",
         auto.text = TRUE,
         offset = 3,
         key.position = "right",
         statistic = "prop.count", 
         angle.scale = 135)



summary(data$Speed[data$Season %in% "Winter"], na.rm = TRUE)
summary(data$Speed[data$Season %in% "Spring"], na.rm = TRUE)
summary(data$Speed[data$Season %in% "Summer"], na.rm = TRUE)
summary(data$Speed[data$Season %in% "Fall"], na.rm = TRUE)



nrow(data[data$Speed < 1, ])
View(data)
