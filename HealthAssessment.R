setwd("C:/Users/SelfaSteen/Desktop/Dispersion Project/PostProcessing")
library(dplyr)

data_base <- read.csv("Outputs/CSVs/AnnualAMAverages_Base.csv")
data_2040 <- read.csv("Outputs/CSVs/AnnualAMAverages_2040.csv")
data_MS <- read.csv("Outputs/CSVs/AnnualAMAverages_MS.csv")
SouthBranch <- read.csv("Data/SouthBranchRidership.csv") %>%
  mutate(rides = trimws(gsub(',','',rides,fixed=T))) %>%
  mutate(rides = as.numeric(rides)) %>%
  group_by(stationname) %>%
  summarise(AverageRidership = round(mean(rides)))



# Base scenario ----------------------------------------------------------------
   # COPD
Base_RR_COPD <- exp(0.012 * mean(data_base$MeanConc)) # Relative risk
Base_AF_COPD <- (Base_RR_COPD - 1) / Base_RR_COPD # Attributable fraction
Base_HI_COPD <- Base_AF_COPD * 0.052 * 5537 # 0.052 represents 5.2% COPD rate in Cook County; 5537 = 2025 avg weekday ridership at 95th/Dan Ryan

   # Lung Cancer
#Base_RR_LC <- exp(0.013 * mean(data_base$MeanConc)) # Relative risk
#Base_AF_LC <- (Base_RR_LC - 1) / Base_RR_LC # Attributable fraction
#Base_HI_LC <- Base_AF_LC * 0.000612 * 5537 # 0.000612 represents Illinois lung cancer rate of 61.2 per 100,000

  # Ischemic Heart Disease
#Base_RR_IHD <- exp(0.022 * mean(data_base$MeanConc)) # Calculate relative risk for 
#Base_AF_IHD <- (Base_RR_IHD - 1) / Base_RR_IHD # Attributable fraction for Ischemic Heart Disease
# Note: I do not have data on a baseline rate for Ischemic Heart Disease


# CMAP 2040 Projection scenario ------------------------------------------------
   # COPD
CMAP_RR_COPD <- exp(0.012 * mean(data_2040$MeanConc)) # Relative risk
CMAP_AF_COPD <- (CMAP_RR_COPD - 1) / CMAP_RR_COPD # Attributable fraction
CMAP_HI_COPD <- CMAP_AF_COPD * 0.052 * 5537 # 0.052 represents 5.2% COPD rate in Cook County; 5537 = 2025 avg weekday ridership at 95th/Dan Ryan

   # Lung Cancer
#Base_RR_LC <- exp(0.013 * mean(data_base$MeanConc)) # Relative risk
#Base_AF_LC <- (Base_RR_LC - 1) / Base_RR_LC # Attributable fraction
#Base_HI_LC <- Base_AF_LC * 0.000612 * 5537 # 0.000612 represents Illinois lung cancer rate of 61.2 per 100,000

   # Ischemic Heart Disease
#Base_RR_IHD <- exp(0.022 * mean(data_base$MeanConc)) # Calculate relative risk for 
#Base_AF_IHD <- (Base_RR_IHD - 1) / Base_RR_IHD # Attributable fraction for Ischemic Heart Disease
# Note: I do not have data on a baseline rate for Ischemic Heart Disease


# 15% Reduced Traffic Volume (Mode Shift) scenario -----------------------------
   # COPD
MS_RR_COPD <- exp(0.012 * mean(data_MS$MeanConc)) # Relative risk
MS_AF_COPD <- (MS_RR_COPD - 1) / MS_RR_COPD # Attributable fraction
MS_HI_COPD <- MS_AF_COPD * 0.052 * 5537 # 0.052 represents 5.2% COPD rate in Cook County; 5537 = 2025 avg weekday ridership at 95th/Dan Ryan

   # Lung Cancer
#Base_RR_LC <- exp(0.013 * mean(data_base$MeanConc)) # Relative risk
#Base_AF_LC <- (Base_RR_LC - 1) / Base_RR_LC # Attributable fraction
#Base_HI_LC <- Base_AF_LC * 0.000612 * 5537 # 0.000612 represents Illinois lung cancer rate of 61.2 per 100,000

   # Ischemic Heart Disease
#Base_RR_IHD <- exp(0.022 * mean(data_base$MeanConc)) # Calculate relative risk for 
#Base_AF_IHD <- (Base_RR_IHD - 1) / Base_RR_IHD # Attributable fraction for Ischemic Heart Disease
# Note: I do not have data on a baseline rate for Ischemic Heart Disease


# 15% Reduced Traffic Volume (Mode Shift) scenario -----------------------------
   # COPD
MS_RR_COPD <- exp(0.012 * mean(data_MS$MeanConc)) # Relative risk
MS_AF_COPD <- (MS_RR_COPD - 1) / MS_RR_COPD # Attributable fraction
MS_HI_COPD <- MS_AF_COPD * 0.052 * 5537 # 0.052 represents 5.2% COPD rate in Cook County; 5537 = 2025 avg weekday ridership at 95th/Dan Ryan

   # Lung Cancer
#Base_RR_LC <- exp(0.013 * mean(data_base$MeanConc)) # Relative risk
#Base_AF_LC <- (Base_RR_LC - 1) / Base_RR_LC # Attributable fraction
#Base_HI_LC <- Base_AF_LC * 0.000612 * 5537 # 0.000612 represents Illinois lung cancer rate of 61.2 per 100,000

   # Ischemic Heart Disease
#Base_RR_IHD <- exp(0.022 * mean(data_base$MeanConc)) # Calculate relative risk for 
#Base_AF_IHD <- (Base_RR_IHD - 1) / Base_RR_IHD # Attributable fraction for Ischemic Heart Disease
# Note: I do not have data on a baseline rate for Ischemic Heart Disease


# Final Values------------------------------------------------------------------
   # COPD
cat("Base Scenario Number of COPD cases among 95th/Dan Ryan Riders:", round(Base_HI_COPD, digits = 1))
cat("CMAP 2040 Scenario Number of COPD cases among 95th/Dan Ryan Riders:", round(CMAP_HI_COPD , digits = 1))
cat("Mode Shift Scenario Number of COPD cases among 95th/Dan Ryan Riders:", round(MS_HI_COPD, digits = 1))
