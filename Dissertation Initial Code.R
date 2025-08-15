library(dplyr)
library(tidyr)
library(ggplot2)
library(fixest)
library(plm)
library(haven)
library(foreign)
library(stringr)
library(lmtest)
library(sandwich)
library(plm)

load("/Users/apple/Desktop/LSE - MPA '24-25/MPA_LSE_Semester 1/Winter Term/Dissertation PP4B4/Data/In R/ICPSR_37382-3_LongIN/DS0005/37382-0005-Data.rda")
load("/Users/apple/Desktop/LSE - MPA '24-25/MPA_LSE_Semester 1/Winter Term/Dissertation PP4B4/Data/In R/ICPSR_37382-2_LongHH/DS0011/37382-0011-Data.rda")



################################################################################
######################### Merging Household and Individual Data ################
################################################################################


ind_data <- da37382.0005
hh_data <- da37382.0011

hh_data$IDHHstr <- hh_data$IDHH
hh_data$IDHH <- as.numeric(hh_data$IDHH)

hh_data <- hh_data[!duplicated(hh_data$IDHH), ]

table(ind_data$IDHH)
table(hh_data$IDPSU)

merged_data <- merge(hh_data, ind_data, by = "IDHH")

IHDS_merged <- read_dta("/Users/apple/Downloads/OneDrive_1_15-8-2025/Clean/IHDS_merged.dta")


IHDS_merged <- IHDS_merged %>%
  dplyr::select(SURVEY, HHBASE, PBASE, HHFAM2, HHFAM2012,
         STATEID, DISTID, PSUID, HHID, IDHH, HHSPLITID,
         PERSONID, IDPERSON, PID2005, PID2012, HHPBASE, IDHHstr,
         HHID2005, HHID2012, HHSPLITID2005, HHSPLITID2012,
         HHWAVES, PWAVES, STDIST01, PSUWAVES,
         URBAN,  # IDs
         WKANY, WKFARM, WKAGLAB, WKNONAG, WKSALARY, WKBUSINESS, INCOME, INCAG, # Employment & Income
         RO5,        # Age
         ID11,       # Religion
         GROUPS6,    # Caste
         RO3,        # Sex
         RO6,        # Marital status
         ED12, ED2, SPED2, HHEDUCM,  # Education: self and spouse
         ASSETS5,
         # Household demographics
         NPERSONS, NCHILDM, NCHILDF,
         
         # Group Memberships
         ME1, ME2, ME3, ME4, ME5, ME6_7, ME8, ME9, ME10,
         ME13, ME14, ME14A,
         
         # Social Networks
         SN2A3, SN2C3, SN2E3, SN2E4, SNETWORKS)



# Codes for creating pdata frame
panel_data <- pdata.frame(balanced_data, index = c("HHPBASE", "SURVEY"))

# checing panel dimensions
pdim(panel_data)

panel_data <- panel_data %>% arrange(HHPBASE, SURVEY)


panel_data <- panel_data %>%
  filter(RO6 == 1,  # adjust based on actual value in your RO6 column
         RO5 >= 25, RO5 <= 59,
         RO3 == 2)

panel_data <- panel_data %>%
  mutate(
    FEM_EMP = case_when(
      WKANY %in% 1:4       ~ 1,
      WKFARM %in% 1:4      ~ 1,
      WKAGLAB %in% 1:4     ~ 1,
      WKNONAG %in% 1:4     ~ 1,
      WKSALARY %in% 1:4    ~ 1,
      WKBUSINESS %in% 1:4  ~ 1,
      TRUE                 ~ 0
    )
  )



panel_data <- panel_data %>%
  mutate(
    ME_TOTAL = rowSums(across(ME1:ME10, ~ . == 1)),
    ME_ANY = if_else(ME_TOTAL > 0, 1, 0))

panel_data <- panel_data %>%
  mutate(ME_BOND = case_when(
    if_all(c(ME6_7, ME8), is.na) ~ NA_real_,
    if_any(c(ME6_7, ME8), ~ . == 1) ~ 1,
    TRUE ~ 0),
    ME_BRIDGE = case_when(
      if_all(c(ME4, ME5, ME9), is.na) ~ NA_real_,
      if_any(c(ME4, ME5, ME9), ~ . == 1) ~ 1,
      TRUE ~ 0))

# Create lagged employment variable for each woman
panel_data <- panel_data %>%
  group_by(HHPBASE) %>%
  mutate(FEM_EMP_LAG = lag(FEM_EMP)) %>%
  ungroup()

# ENTRY: 0 in 2005 → 1 in 2012
# EXIT: 1 in 2005 → 0 in 2012
panel_data <- panel_data %>%
  mutate(
    ENTRY = if_else(SURVEY == 2 & FEM_EMP_LAG == 0 & FEM_EMP == 1, 1,
                    if_else(SURVEY == 2, 0, NA_real_)),
    EXIT = if_else(SURVEY == 2 & FEM_EMP_LAG == 1 & FEM_EMP == 0, 1,
                   if_else(SURVEY == 2, 0, NA_real_))
  )


panel_data <- panel_data %>%
  group_by(HHPBASE) %>%
  arrange(SURVEY) %>%
  mutate(
    ENTRY = ifelse(lag(FEM_EMP) == 0 & FEM_EMP == 1 & SURVEY == 2, 1,
                   ifelse(SURVEY == 2, 0, NA))
  )


table(panel_data$SURVEY)           # Should be 29766 and 30141
table(panel_data$ENTRY, useNA = "always")  # Should show 0, 1, and NAs


# Create new data frame with cleaned ENTRY and EXIT columns
panel_entry <- panel_data %>%
  filter(!is.na(ENTRY))

panel_exit <- panel_data %>%
  filter(!is.na(EXIT))




# ENTRY model: Only for 2012 survey observations
entry_model <- glm(ENTRY ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + 
                       NPERSONS + factor(STATEID),
                     data = panel_entry,
                     family = binomial("logit"))

summary(entry_model)

# EXIT model: Only for 2012 survey observations
exit_model <- feglm(EXIT ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + 
                      NPERSONS + factor(STATEID),
                    data = panel_exit,
                    family = binomial("logit"))

summary(exit_model)


fe_logit <- feglm(FEM_EMP ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + NPERSONS + factor(STATEID),
                  data = panel_data,
                  family = binomial("logit"),
                  fixef = "SURVEY")  # Use character, not formula


summary(fe_logit)

fe_lpm <- feols(FEM_EMP ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + NPERSONS + factor(STATEID) | HHPBASE,
                data = panel_data)
summary(fe_lpm)

panel_data %>%
  group_by(HHPBASE) %>%
  filter(!is.na(FEM_EMP)) %>%
  summarise(var_outcome = var(FEM_EMP), n = n()) %>%
  filter(var_outcome > 0) %>%
  tally()




fe_lpm <- feols(FEM_EMP ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + NPERSONS + factor(STATEID) | HHPBASE, 
                data = panel_data)

summary(fe_lpm)


# Fixed effects regression controlling for individual and time effects
fe_model <- feols(FEM_EMP ~ ME_BRIDGE + ME_BOND + SPED2 + ED2 + GROUPS6 + NPERSONS + ASSETS5 + factor(SURVEY) | HHPBASE, 
                  data = panel_data)

# View the summary of the results
summary(fe_model)



fe_model2 <- feols(FEM_EMP ~ SN2A3 + SN2C3 + SN2E3 + SN2E4 + SPED2 + ED2 + GROUPS6 + NPERSONS + ASSETS5 + factor(SURVEY) | HHPBASE, 
                  data = panel_data)

# View the summary of the results
summary(fe_model2)



fe_model3 <- feols(FEM_EMP ~ ME_TOTAL + SPED2 + ED2 + GROUPS6 + NPERSONS + ASSETS5 + factor(SURVEY) | HHPBASE, 
                   data = panel_data)

# View the summary of the results
summary(fe_model3)



