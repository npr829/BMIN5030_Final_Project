### TITLE: Cleaning UDS (NACC) dataset with exposures and outcomes

########################### cleaning prep ######################################
# calling libs:
library(tidyverse)
library(lubridate)
library(data.table)
library(gtsummary)
library(writexl)

# pulling in UDS (main dataset) df:
uds_df <- fread('/Users/natrojas/Library/CloudStorage/Box-Box/BMIN 5030 Final Project Data/investigator_nacc75.csv')

###################### modifiable risk factors of interest (exposures)##########

# HIGHEST EDUCATION LEVEL:
uds_df <- uds_df |> 
  mutate(NACCEDULVL_CAT = case_when(
    NACCEDULVL == 1 ~ "Less than high school",
    NACCEDULVL == 2 ~ "High school or GED",
    NACCEDULVL == 3 ~ "Some college",
    NACCEDULVL == 4 ~ "Bachelor's degree",
    NACCEDULVL == 5 ~ "Master's degree",
    NACCEDULVL == 6 ~ "Doctorate",
    .default = NA))

# releveling (in order);
uds_df$NACCEDULVL_CAT <- factor(uds_df$NACCEDULVL_CAT, levels = 
                                  c("Less than high school",
                                    "High school or GED",
                                    "Some college",
                                    "Bachelor's degree",
                                    "Master's degree",
                                    "Doctorate"))
# reviewing logic above:
# uds_df |> 
#   tbl_cross(NACCEDULVL, NACCEDULVL_CAT) #NPR reviewed

# HEARING LOSS FUNCTIONALITY:
uds_df <- uds_df |> 
  mutate(HEARING_CAT = case_when(
    HEARING == 0 ~ "No",
    HEARING == 1 ~ "Yes",
    HEARING == 9 | HEARING < 0 ~ "Unknown/Not Available"))

# reviewing logic:
# uds_df |> 
#   tbl_cross(HEARING, HEARING_CAT) # NPR reviewed

# HIGH CHOL:
uds_df <- uds_df |> 
  mutate(HYPERCHO_CAT = case_when(
    HYPERCHO == 0 ~ "Absent",
    HYPERCHO == 1 ~ "Recent/Absent",
    HYPERCHO == 2 ~ "Remote/Inactive",
    HYPERCHO == 9 | HYPERCHO < 0 ~ "Unknown/Not Available"))

# reviewing logic:
# uds_df |> 
#   tbl_cross(HYPERCHO, HYPERCHO_CAT) # NPR reviewed

# DEPRESSION:
uds_df <- uds_df |> 
  mutate(NACCDEP_CAT = case_when(
    NACCDEP == 0 ~ "No",
    NACCDEP == 1 ~ "Yes",
    NACCDEP == 9 | NACCDEP < 0 ~ "Unknown/Not Available"))

# reviewing my logic:
# uds_df |> 
#   tbl_cross(NACCDEP, NACCDEP_CAT) # NPR reviewed

# TRAUMATIC BRAIN INJURY:
uds_df <- uds_df |> 
  mutate(TBI_CAT = case_when(
    TBI == 0 ~ "Absent",
    TBI == 1 ~ "Recent/Active",
    TBI == 2 ~ "Remote/Inactive",
    TBI == 9 | TBI < 0 ~ "Unknown/Not Available"))
# reviewing logic:
# uds_df |> 
#   tbl_cross(TBI, TBI_CAT) # NPR reviewed

# PHYSICAL INACTIVITY (exercise):
uds_df <- uds_df |> 
  mutate(EXRTIME_CAT = case_when(
    EXRTIME == 1 ~ "None",
    EXRTIME == 2 ~ "1 hour or less",
    EXRTIME == 3 ~ "2.5 hours or less",
    EXRTIME == 4 ~ "More than 2.5 hours",
    EXRTIME == 8 ~ "Prefer not to answer",
    EXRTIME == 9 | EXRTIME < 0 ~ "Unknown/Not Available"))
# reviewing logic:
# uds_df |> 
#   tbl_cross(EXRTIME, EXRTIME_CAT) # NPR reviewed

# reordering:
uds_df$EXRTIME_CAT <- factor(uds_df$EXRTIME_CAT,
                             levels = c("1 hour or less",
                                        "2.5 hours or less",
                                        "More than 2.5 hours",
                                        "None",
                                        "Prefer not to answer",
                                        "Unknown/Not Available"))

# DIABETES STATUS:
uds_df <- uds_df |> 
  mutate(DIABETES_CAT = case_when(
    DIABETES == 0 ~ "Absent",
    DIABETES == 1 ~ "Recent/Active",
    DIABETES == 2 ~ "Remote/Inactive",
    DIABETES == 9 | DIABETES < 0 ~ "Unknown/Not Available"))
# reviewing logic:
# uds_df |> 
#   tbl_cross(DIABETES, DIABETES_CAT) # NPR reviewed

# SMOKING STATUS (using smoke years for categorizing):
uds_df <- uds_df |> 
  mutate(SMOKYRS_CAT = case_when(
    SMOKYRS == 0 ~ "Non-smoker",
    SMOKYRS > 0 & SMOKYRS <= 87 ~ "Smoker",
    SMOKYRS == 99 | SMOKYRS < 0 ~ "Unknown/Not Available"))

# HYPERTENSION status:
uds_df <- uds_df |> 
  mutate(HYPERTEN_CAT = case_when(
    HYPERTEN == 0 ~ "Absent",
    HYPERTEN == 1 ~ "Recent/Active",
    HYPERTEN == 2 ~ "Remote/Inactive",
    HYPERTEN == 9 | HYPERTEN < 0 ~ "Unknown/Not Available"))
# reviewing logic:
# uds_df |> 
#   tbl_cross(HYPERTEN, HYPERTEN_CAT) # NPR reviewed

# OBESITY (using BMI):
uds_df <- uds_df |> 
  mutate(OBESITY_CAT = case_when(
    NACCBMI >= 30 & NACCBMI < 35 ~ "Class 1 Obesity",
    NACCBMI >= 35 & NACCBMI < 40 ~ "Class 2 Obesity",
    NACCBMI >= 40 ~ "Class 3 Obesity (severe)",
    NACCBMI < 18.5 & NACCBMI < 30 ~ "Not obese",
    .default = NA)) # NA = missing

# ALCOHOL EXCESSIVE USE:
uds_df <- uds_df |> 
  mutate(ALCOHOL_CAT = case_when(
    ALCOHOL == 0 ~ "Absent",
    ALCOHOL == 1 ~ "Recent/Active",
    ALCOHOL == 2 ~ "Remote/Inactive",
    ALCOHOL == 9 | ALCOHOL < 0 ~ "Unknown/Not Available"))
# logic review:
# uds_df |> 
#   tbl_cross(ALCOHOL, ALCOHOL_CAT) # NPR reviewed

# SOCIAL ISOLATION (derived from Steptoe Social Isolation Index):
## parents, children, close friends:
### if they have != not applicable and 1s for all three: Socially isolated:
uds_df <- uds_df |> 
  mutate(RELATION_CAT = case_when(
    (PARENTCOMM == 0 & CHILDCOMM == 0 & FRIENDCOMM == 0) ~ "No family/friends, socially isolated",
    (PARENTCOMM == 0 & CHILDCOMM == 0 & FRIENDCOMM == 1) ~ "No family, socially isolated from friends",
    (PARENTCOMM == 0 & FRIENDCOMM == 0 & CHILDCOMM == 1) ~ "No parents or friends, socially isolated from children",
    (FRIENDCOMM == 0 & CHILDCOMM == 0 & PARENTCOMM == 1) ~ "No children or friends, socially isolated from parents",
    (PARENTCOMM > 1 & PARENTCOMM != 8) | (CHILDCOMM > 1 & CHILDCOMM != 8)| 
    (FRIENDCOMM > 1 & FRIENDCOMM != 8) ~ "Socializes regularly",
    PARENTCOMM > 1 ~ "Socializes regularly",
    FRIENDCOMM > 1 ~ "Socializes regularly",
    CHILDCOMM > 1 ~ "Socializes regularly",
    PARENTCOMM < 0 | FRIENDCOMM < 0 | CHILDCOMM < 0 ~ "Not assessed",
    .default = "Unknown")) # NPR reviewed

# creating binary socially isolated var (based on RELATION_CAT):
uds_df <- uds_df |> 
  mutate(SOCISO_CAT = case_when(
    RELATION_CAT == "No family/friends, socially isolated" |
    RELATION_CAT == "No family, socially isolated from friends" |
    RELATION_CAT == "No parents or friends, socially isolated from children" |
    RELATION_CAT == "No children or friends, socially isolated from parents" ~ "Socially isolated",
    RELATION_CAT == "Socializes regularly" ~ "Socializes regulary",
    .default = "Unknown/Not asssessed"))
# reviewing logic above:
# uds_df |> 
#   tbl_cross(RELATION_CAT, SOCISO_CAT) # NPR reviewed

# would need more time to overlay EPA data for air pollution, skipping for now

# VISUAL LOSS:
uds_df <- uds_df |> 
  mutate(VISION_CAT = case_when(
    VISION == 0 ~ "No vision loss",
    VISION == 1 ~ "Vision loss",
    VISION == 9 | VISION < 0 ~ "Unknown/Not Assessed"))
# reviewing logic above:
# uds_df |> 
#   tbl_cross(VISION, VISION_CAT) # NPR reviewed

# IMMEDIATE FAMILY HISTORY (for exclusions):
uds_df <- uds_df |> 
  mutate(NACCFAM_CAT = case_when(
    NACCFAM == 0 ~ "No report of first-degree family history of CI",
    NACCFAM == 1 ~ "Report of >= 1 first-degree family history of CI",
    NACCFAM == 9 | NACCFAM < 0 ~ "Unknown/Not Assessed"))

# APOE gene (for exclusions):
uds_df <- uds_df |> 
  mutate(NACCAPOE_CAT = case_when(
    NACCAPOE == 1 ~ "Baseline/neutral reference genotype", #e3,e3
    NACCAPOE == 2 ~ "Elevated risk of Alzheimer's disease", #e3,e4
    NACCAPOE == 3 ~ "Lower risk of Alzheimer's disease", #e3, e2
    NACCAPOE == 4 ~ "Highest genetic risk of Alzheimer's disease",
    NACCAPOE == 5 ~ "Elevated risk of Alzheimer's disease",
    NACCAPOE == 6 ~ "Lowest genetic risk of Alzheimer's disease",
    .default = NA)) 

# APOE gene binary:
uds_df <- uds_df |> 
  mutate(NACCAPOE_BIN = case_when(
    NACCAPOE == 1 | NACCAPOE == 3 | NACCAPOE == 6 | NACCAPOE == 9 ~ "Negative",
    NACCAPOE == 2 | NACCAPOE == 4 | NACCAPOE == 5 ~ "Positive",
    .default = NA)) # exclude Positives

############################# DEMOGRAPHICS #####################################
# AGE:
## first, checking distribution:
# hist(uds_df$NACCAGEB) # a little left skewed, going to make categories
uds_df <- uds_df |> 
  mutate(AGE_CAT = case_when(
    NACCAGEB < 65 ~ "<65",
    NACCAGEB >= 65 & NACCAGEB <= 74 ~ "65-74",
    NACCAGEB >= 75 & NACCAGEB <= 84 ~ "75-84",
    NACCAGEB >= 85 ~ "85+",
    .default = NA)) # NPR reviewed

# RACE:
uds_df <- uds_df |> 
  mutate(RACE_CAT = case_when(
    RACE == 1 ~ "White",
    RACE == 2 ~ "Black or African American",
    RACE == 3 ~ "American Indian or Alaska Native",
    RACE == 4 ~ "Native Hawaiian or Other Pacific Islander",
    RACE == 5 ~ "Asian",
    RACE == 50 ~ "Other",
    .default = NA))

# HISPANIC:
uds_df <- uds_df |> 
  mutate(NACCHISP_CAT = case_when(
    NACCHISP == 0 ~ "Not Hispanic",
    NACCHISP == 1 ~ "Hispanic",
    .default = NA))

# SEX:
uds_df <- uds_df |> 
  mutate(NACCSEX_CAT = case_when(
    NACCSEX == 1 ~ "Male",
    NACCSEX == 2 ~ "Female",
    NACCSEX == 8 ~ "Prefer not to answer",
    .default = NA))


############################ OUTCOMES ##########################################
# Alzheimer's diagnosis (outcome):
uds_df <- uds_df |> 
  mutate(AD_CAT = case_when(
    NACCALZD == 0 ~ "No Alzheimer's Disease", # assessed & not etiologically diagnosed
    NACCALZD == 1 ~ "Alzheimer's Disease", # etiological assessment
    NACCALZD == 8 ~ "No signs of cognitive impairment",
    .default = NA))
# reviewing logic above:
# uds_df |> 
#   tbl_cross(NACCALZD, AD_CAT) # NPR reviewed

# secondary outcomes:
## MCI (there are diff types, but just going to lump together for binary):
uds_df <- uds_df |> 
  mutate(MCI_CAT = case_when(
    MCI == 1 ~ "Mild cognitive impairment", # clinician diagnosis
    NACCTMCI == 8 | MCI == 0 ~ "No diagnosis of mild cognitive impairment"))

### AD dementia:
uds_df <- uds_df |> 
  mutate(DEM_CAT = case_when(
    NACCIDEM == 0 ~ "No dementia",
    NACCIDEM == 1 ~ "Dementia",
    NACCIDEM == 8 ~ "Dementia at initial diagnosis",
    .default = NA))

# exporting analytic df:
write.csv(uds_df, "/Users/natrojas/Library/CloudStorage/Box-Box/BMIN 5030 Final Project Data/analytic_df_20261206.csv")