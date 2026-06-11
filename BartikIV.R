
#  BARTIK IV — RUSSIA UKRAINE WAR & INDIA EMPLOYMENT

library(readxl)
library(AER)
library(lmtest)
library(sandwich)
library(dplyr)

# Set your file path here
path <- "C:/Users/shash/Downloads/PLFS_All_Years.xlsx"

# Load the two years we need
base  <- read_excel(path, sheet = "2019-20")   # pre-war baseline
post  <- read_excel(path, sheet = "2022-23")   # post-war outcomes
post2 <- read_excel(path, sheet = "2021-22")   # for automotive only

# Check what it looks like
head(base)
nrow(base)   # should be 35 states

# MERGE BASE AND POST DATA
df <- merge(base, post, by = "state_code", suffixes = c("_pre", "_post"))

# 2021-22 for the automotive outcome
df <- merge(df,
            post2[, c("state_code", "share_auto")],
            by = "state_code")

# Rename the 2021-22 auto column clearly
names(df)[names(df) == "share_auto"] <- "share_auto_2122"


#CREATE OUTCOME VARIABLES (Δ = post minus pre)
# Change in employment share per sector
df$delta_energy <- df$share_energy_post - df$share_energy_pre
df$delta_auto   <- df$share_auto_2122   - df$share_auto_pre   # using 2021-22
df$delta_agri   <- df$share_agri_post   - df$share_agri_pre

# % change in total employment
df$pct_emp_change <- (df$total_emp_post - df$total_emp_pre) / df$total_emp_pre * 100

# Check
summary(df$delta_energy)
summary(df$delta_auto)
summary(df$delta_agri)


# BARTIK INSTRUMENTS 
# Formula: Bartik_rk = share_rk (pre-war) × shock_k (national)
# SHOCKS (Δg_k):
#   Energy    = +0.5236 
#   Automotive= -0.1301 
#   Agri/Oil  = +0.3787  

# Sector-specific Bartik instruments
df$bartik_energy <- df$share_energy_pre * 0.5236
df$bartik_auto   <- df$share_auto_pre   * (-0.1301)
df$bartik_agri   <- df$share_agri_pre   * 0.3787

# Combined Bartik instrument (all three sectors together)
df$bartik_combined <- df$bartik_energy + df$bartik_auto + df$bartik_agri

# Check the instruments
summary(df$bartik_energy)
summary(df$bartik_auto)
summary(df$bartik_agri)
summary(df$bartik_combined)


# Log of pre-war total employment (controls for state size)
df$log_emp <- log(df$total_emp_pre)


#  FIRST STAGE CHECK
# checking if instruments are strong
# Rule: F-statistic must be > 10


# Energy first stage
fs1 <- lm(delta_energy ~ bartik_energy + log_emp, data = df)
cat("Energy F-stat:", summary(fs1)$fstatistic[1], "\n")

# Automotive first stage
fs2 <- lm(delta_auto ~ bartik_auto + log_emp, data = df)
cat("Auto   F-stat:", summary(fs2)$fstatistic[1], "\n")

# Agri first stage
fs3 <- lm(delta_agri ~ bartik_agri + log_emp, data = df)
cat("Agri   F-stat:", summary(fs3)$fstatistic[1], "\n")

# Combined first stage
fs4 <- lm(pct_emp_change ~ bartik_combined + log_emp, data = df)
cat("Combined F-stat:", summary(fs4)$fstatistic[1], "\n")


# OLS 


ols1 <- lm(delta_energy ~ bartik_energy + log_emp, data = df)
ols2 <- lm(delta_auto   ~ bartik_auto   + log_emp, data = df)
ols3 <- lm(delta_agri   ~ bartik_agri   + log_emp, data = df)
ols4 <- lm(pct_emp_change ~ bartik_combined + log_emp, data = df)

   print(summary(ols1))
   print(summary(ols2))
   print(summary(ols3))
 print(summary(ols4))


# 2SLS IV REGRESSIONS 
iv_energy <- ivreg(
   pct_emp_change ~ delta_energy + log_emp |
     bartik_energy + log_emp,
   data = df
 )
 
 summary(iv_energy, diagnostics = TRUE)
 
 iv_auto <- ivreg(
   pct_emp_change ~ delta_auto + log_emp |
     bartik_auto + log_emp,
   data = df
 )
 
 summary(iv_auto, diagnostics = TRUE)
 
 iv_combined <- ivreg(
   pct_emp_change ~ delta_energy + delta_auto + delta_agri + log_emp |
     bartik_energy + bartik_auto + bartik_agri + log_emp,
   data = df
 )
 
 summary(iv_combined, diagnostics = TRUE)
 
 #____________________________________________________________________________________