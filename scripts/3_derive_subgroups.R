#############################
## 2. Derive subgroups 
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

### Load libraries -------------------------------------------------------------
library(data.table)
library(tidyverse)
library(dplyr)
library(flextable)
library(officer)



### Prepare data ---------------------------------------------------------------


# Read in data
variables_all <- fread("analyses/raw_data/variables_all_dep_het.txt") %>% # Need to load in the original data, because of some overwritten variables
  mutate(FID = eid, IID = eid) 

# Read in relative data
unrels <- fread("analyses/helper_files/UKB.unrels.IDs") %>%
  rename(FID = V1, IID = V2) %>%
  mutate(unrels = 1)

# Merge datasets with relative data 
variables_all <- left_join(variables_all,unrels, by = c("FID", "IID"))

# Unrels are 1 and relatives are 0
variables_all <- variables_all %>%
  mutate(unrels = ifelse(is.na(unrels), 0, 1))

# Read in covariate file
covars <- fread("analyses/helper_files/sex_array_10PCs_age.v2.cov") %>%
  rename(FID = V1,
         IID = V2,
         sex = V3,
         array = V4,
         PC1 = V5,
         PC2 = V6,
         PC3 = V7,
         PC4 = V8,
         PC5 = V9,
         PC6 = V10,
         PC7 = V11,
         PC8 = V12,
         PC9 = V13,
         PC10 = V14,
         age = V15)

# Remove individuals without covariates and thus of other ancestries than EUR
variables_all <- semi_join(variables_all,covars,by = "IID")

# Read in MHQ case_control data
MHQ <- fread("analyses/cases/MHQ_Lifetime_MD.txt") %>%
  filter(Depressed.Ever == 1 | Depressed.Ever == 0) %>%
  mutate(IID = f.eid, FID = f.eid) %>%
  select(-c(f.eid))

# Remove individuals without covariates and thus of other ancestries
MHQ <- semi_join(MHQ,covars,by = "IID")

# Merge MHQ with the other data
MHQ <- MHQ %>% merge(., variables_all,by = c("FID","IID"))
MHQ %>% count(Depressed.Ever)
# 1:              0 83202
# 2:              1 35242
MHQ %>% filter(unrels == 1) %>% count(Depressed.Ever)
# 1:              0 58815
# 2:              1 24867

# Read in broad MD from Nguyen (note that these are only the EUR cases)
Nguyen <- fread("analyses/cases/broad_md_Nguyen.txt") %>% # Here only need the people that have depression, but also need the extra cidi variables for later use
  #select(FID,IID,cidi_lifetime,cidi_mdd) 
  select(FID,IID) 
Nguyen <- Nguyen %>%
  merge(.,variables_all, by = c("FID","IID"))
Nguyen %>% count()
# 131663



### Make subgroups -------------------------------------------------------------

datasets <- list(MHQ = MHQ, Nguyen = Nguyen)

for (dataset_name in names(datasets)) {
  
  
#### 1. Vegetative symptoms ####
  
datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate_at(c("20536-0.0"),list(~replace(.,. == -818 | . == -121, NA))) %>%
  mutate(
    # veg = case_when(
    #   `20536-0.0` == 1 & `20534-0.0` == 1 ~ 1,
    #   is.na(`20536-0.0`)  ~ NA,
    #   .default = 0),
    # veg_confirmed = case_when(
    #   `20536-0.0` == 1 & `20534-0.0` == 1 ~ 1,
    #   .default = 0),
    S_W_increase = case_when(
      `20536-0.0` == 1 | `20534-0.0` == 1 ~ 1,
      .default = 0))


#### 2. Severity ####

# severity_CIDI_with_NA is the count when NAs are removed (so 1, NA, NA, 0 = 1), severity_CIDI is the count when having one NA removes you from the count (so 1, NA, NA, 0 = NA)

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate_at(c("20446-0.0","20441-0.0","20536-0.0","20532-0.0","20449-0.0","20450-0.0","20435-0.0","20437-0.0"),list(~replace(.,. == -818 | . == -121, NA))) %>%
  mutate(`20536-0.0_changed` = case_when(`20536-0.0` == 1 | `20536-0.0` == 2 | `20536-0.0` == 3 ~ 1,
                                 `20536-0.0` == 0 ~ 0,
                                 .default = NA  )) %>%
  unite('ICD_merged', `41202-0.0`:`41204-0.209`, remove = FALSE) %>%
  mutate(ICD_sev = as.integer(str_detect(ICD_merged,'F322|F323|F332|F333')),
         severity_Nguyen = case_when(
             `20126-0.0` == 4 & ICD_sev == 0 ~ 0,     # Mild/Moderate
             `20126-0.0` == 3 | ICD_sev == 1 ~ 1,     # Severe
             .default = NA),
         severity_CIDI_count_with_NA = rowSums(across(c("20446-0.0","20441-0.0","20536-0.0_changed","20532-0.0","20449-0.0","20450-0.0","20435-0.0","20437-0.0")),na.rm=T),
         severity_CIDI_count = rowSums(across(c("20446-0.0","20441-0.0","20536-0.0_changed","20532-0.0","20449-0.0","20450-0.0","20435-0.0","20437-0.0")))) %>%
  mutate(severity_CIDI = case_when(
         severity_CIDI_count_with_NA == 5 | severity_CIDI_count_with_NA == 6 ~ 0,      # Mild/moderate
         severity_CIDI_count_with_NA == 7 | severity_CIDI_count_with_NA == 8 ~ 1,      # Severe
        .default = NA)) 



#### 3. Comorbid anxiety ####

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  unite('anx_codes_merged', `20544-0.1`:`20544-0.16`, remove = FALSE) %>%
  mutate(anx_codes_merged = paste0("_",anx_codes_merged, "_")) %>%
  mutate(anx_code = as.integer(str_detect(anx_codes_merged, '_1_|_6_|_15_'))) %>% 
  mutate(anx_ICD = as.integer(str_detect(ICD_merged, 'F40|F41'))) %>% 
  unite('illnesscode', `20002-0.0`:`20002-3.33`, remove = FALSE) %>%
  mutate(illnesscode = paste0("_",illnesscode, "_")) %>%
  mutate(anx_code_20002 = as.integer(str_detect(illnesscode, '_1287_'))) %>%
  mutate(com_anx = case_when(
    anx_code == 1 | anx_ICD == 1 | anx_code_20002 == 1 ~ 1,
    anx_code == 0 & anx_ICD == 0 & anx_code_20002 == 0 ~ 0))



#### 4. Age at onset ####

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate_at(c("20433-0.0"),list(~replace(.,. == -818 | . == -121, NA))) %>%
  mutate(onset = case_when(
    `20433-0.0` <= 30 ~ 1, # Early
    `20433-0.0` > 30 ~ 0, # Late
    .default = NA  ))



#### 5. Recurrence ####

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate(`20442-0.0` = ifelse(`20442-0.0` == -999, 1000, `20442-0.0`)) %>%
  mutate(recurrenceICD = case_when(
    str_detect(ICD_merged, 'F32') == T & str_detect(ICD_merged, 'F33') == F ~ 0,  # single
    str_detect(ICD_merged, 'F33') == T ~ 1, # recurrent
    .default = NA),
    recurrence20126 = case_when(
      `20126-0.0` == 5 ~ 0,  # single
      `20126-0.0` == 3 | `20126-0.0` == 4 ~ 1), # recurrent
    recurrenceCIDI = case_when(
      `20442-0.0` >= 2  ~ 1, # recurrent
      `20442-0.0` == 1  ~ 0)) %>%  # single
  mutate(recurrence = ifelse(recurrenceICD == 1 | recurrence20126 == 1 | recurrenceCIDI == 1, 1, NA)) %>%
  mutate(recurrence = ifelse(is.na(recurrence) & (recurrenceICD == 0 | recurrence20126 == 0 | recurrenceCIDI == 0), 0, recurrence))



#### 6. Suicidality ####

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate_at(c("20513-0.0","20437-0.0"),list(~replace(.,. == -121 | . == -818, NA))) %>%
  mutate(suicidality = ifelse(`20513-0.0` == 2 |`20513-0.0` == 3 | `20513-0.0` == 4 | `20437-0.0` == 1, 1, NA)) %>%
  mutate(suicidality = ifelse(is.na(suicidality) & `20437-0.0` == 0 & `20513-0.0` == 1, 0, suicidality )) 


#### 7. Childhood trauma ####

datasets[[dataset_name]] <- datasets[[dataset_name]] %>%
  mutate_at(c("20488-0.0","20487-0.0","20490-0.0","20491-0.0","20489-0.0"),list(~replace(.,. == -818, NA)))  %>%
  mutate(physical_abuse = case_when(
    `20488-0.0` >= 2 ~ 1,
    `20488-0.0` <= 1 ~ 0,
    .default = NA),
    emotional_abuse = case_when(
      `20487-0.0` >= 2 ~ 1,
      `20487-0.0` <= 1 ~ 0,
      .default = NA),
    sexual_abuse = case_when(
      `20490-0.0` >= 1 ~ 1,
      `20490-0.0` == 0 ~ 0,
      .default = NA),
    emotional_neglect = case_when(
      `20489-0.0` <= 2 ~ 1,
      `20489-0.0` >= 3 ~ 0,
      .default = NA),
    physical_neglect = case_when(
      `20491-0.0` <= 2 ~ 1,
      `20491-0.0` >= 3 ~ 0,
      .default = NA)) %>%
  mutate(CT_continuous = rowSums(across(c(physical_abuse,emotional_abuse,sexual_abuse,emotional_neglect,physical_neglect)),na.rm=T)) %>%
  mutate(CT_continuous_real_zero = rowSums(across(c(physical_abuse,emotional_abuse,sexual_abuse,emotional_neglect,physical_neglect)))) %>% # coded like this it will be an NA if one of the questions is an NA
  mutate(CT = case_when(
    CT_continuous_real_zero == 0 ~ 0,
    CT_continuous == 1 | CT_continuous == 2 | CT_continuous == 3 | CT_continuous == 4 | CT_continuous == 5 ~ 1,
    .default = NA  ))

}


# Assign the updated datasets back to individual variables
MHQ <- datasets$MHQ
Nguyen <- datasets$Nguyen


### Select variables -----------------------------------------------------------

MHQ %>% count(Depressed.Ever)
# 1              0 83202
# 2              1 35242

# Get only the cases with complete data for all subtype variables
MHQ_cases_complete <- MHQ %>%
  filter(Depressed.Ever == 1) %>%
  select(FID,IID,Depressed.Ever, unrels, S_W_increase,severity_CIDI,com_anx,onset,recurrence,suicidality,CT) %>%
  drop_na()

# Get the controls (don't need complete subtypes for controls)
MHQ_controls <- MHQ %>%
  filter(Depressed.Ever == 0)

# Merge back together
MHQ_subgroups <- bind_rows(MHQ_controls, MHQ_cases_complete)
MHQ_subgroups %>% count(Depressed.Ever)
# 1              0 83202
# 2              1 30431



### Save dataset ---------------------------------------------------------------

write.table(MHQ_subgroups, "analyses/subgroups/subgroups_MHQ.txt",quote = FALSE, row.names = FALSE, sep = "\t") 

#write.table(MHQ_subgroupsSW, "complete/data/UKB/subgroups_MHQ_SW.txt",quote = FALSE, row.names = FALSE, sep = "\t") 

subgroups_Nguyen <- Nguyen %>%
  select(FID, IID, unrels, S_W_increase,severity_CIDI,com_anx,onset,recurrence,suicidality,CT) 
write.table(subgroups_Nguyen, "analyses/subgroups/subgroups_Nguyen.txt", quote = F, row.names = F)



