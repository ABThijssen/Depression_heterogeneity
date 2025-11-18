#############################
## 2. Derive MD cases 
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

### Load libraries -------------------------------------------------------------
library(data.table)
library(tidyverse)
library(dplyr)



#### Prepare data --------------------------------------------------------------


variables_all <- fread("analyses/raw_data/variables_all_dep_het.txt")

# Make list of variables were values need to change to NA
NA_list1 <- c("2090-0.0","2100-0.0","20126-0.0","20002-0.0","2090-0.0","2090-1.0","2090-2.0","2090-3.0","2100-0.0","2100-1.0","2100-2.0","2100-3.0") 
NA_list2 <- c("20445-0.0","20544-0.1","20544-0.2","20544-0.3","20544-0.4","20544-0.5","20544-0.6","20544-0.7","20544-0.8","20544-0.9","20544-0.10","20544-0.11","20544-0.12","20544-0.13","20544-0.14","20544-0.15","20544-0.16")
NA_list3 <- c("20441-0.0","20446-0.0","20433-0.0","20536-0.0","20532-0.0","20449-0.0","20450-0.0","20435-0.0","20437-0.0","20440-0.0","20510-0.0","20514-0.0","20511-0.0","20517-0.0","20518-0.0","20519-0.0","20507-0.0","20508-0.0","20513-0.0","20442-0.0")
NA_list4 <- c("2734-0.0")

variables_all <- variables_all %>%
  mutate_at(NA_list1,list(~replace(.,. == -3 | . == -1, NA))) %>%
  mutate_at(NA_list2,list(~replace(.,. == -818 | . == -313 | . == -121 | . == -819, NA))) %>%
  mutate_at(NA_list3,list(~replace(.,. == -121 | . == -818, NA))) %>%
  mutate_at(NA_list4,list(~replace(.,. == -3, NA))) %>%
  rename(sex = "31-0.0")


#### 0. General exclusions -----------------------------------------------------


# No cases or controls can have a diagnosis of SCZ(F20-F29), BIP (F31) or mania (F30) or use antipsychotics/lithium
variables_all <- variables_all %>% 
  unite('ICD_merged', `41202-0.0`:`41204-0.209`, remove = FALSE) %>%
  mutate(exclude_ICD = as.integer(str_detect(ICD_merged,'F20|F21|F22|F23|F24|F25|F26|F27|F28|F29|F31|F30'))) 
meds_excl <- fread("analyses/helper_files/medication_list.txt") %>%
  filter(class == 2 | class == 3)
variables_all <- variables_all %>%
  unite('meds_merged',`20003-0.0`:`20003-3.47`, remove = FALSE) %>%
  mutate(meds_merged = paste0("_",meds_merged,"_")) 
variables_all <- variables_all %>%
  mutate(exclude_meds = as.integer(str_detect(meds_merged,paste(meds_excl$ID,collapse="|")))) 
variables_all <- variables_all %>%
  filter(exclude_ICD == 0 & exclude_meds == 0)

# Only individuals that are of european descent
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

# Remove individuals without covariates
variables_all <- variables_all %>%
  mutate(IID = eid,
         FID = eid) %>%
  select(-c("eid"))
variables_all <- semi_join(variables_all,covars,by = "IID")

# Read in relative data
unrels <- fread("analyses/helper_files/UKB.unrels.IDs") %>%
  rename(FID = V1,
         IID = V2) %>%
  mutate(unrels = 1)

# Merge datasets with relative data 
variables_all <- left_join(variables_all,unrels, by = c("FID", "IID"))

# Unrels are 1 and relatives are 0
variables_all <- variables_all %>%
  mutate(unrels = ifelse(is.na(unrels), 0, 1))



#### 1. Create CIDI-based MDD --------------------------------------------------


# Check if A life criteria are met
variables_all <- variables_all %>% 
  mutate(meet_a_core_life = ifelse(`20446-0.0` == 1 | `20441-0.0` == 1, 1, 0), # Need at least one of A1 / A2
         `20536-0.0` = ifelse(`20536-0.0` == 1 | `20536-0.0` == 2 | `20536-0.0` == 3, 1, 0),  # Recode criteria A3
         NA_count_a_life = rowSums(is.na(select(.,c(`20446-0.0`,`20441-0.0`,`20536-0.0`,`20532-0.0`,`20449-0.0`,`20450-0.0`,`20435-0.0`,`20437-0.0`)))),
         meet_a_sum_life = ifelse(rowSums(across(c(`20446-0.0`,`20441-0.0`,`20536-0.0`,`20532-0.0`,`20449-0.0`,`20450-0.0`,`20435-0.0`,`20437-0.0`)),na.rm=T) >=5,1,0), # Need at least 5 criteria
         meet_a_life = ifelse(meet_a_core_life == 1 & meet_a_sum_life == 1, 1, 0))
         
# Check if A current criteria are met
variables_all <- variables_all %>%
  mutate_at(c("20510-0.0","20514-0.0","20511-0.0","20517-0.0","20518-0.0","20519-0.0","20507-0.0","20508-0.0","20513-0.0"),~ifelse(. == 4, 1, 0)) %>%
  mutate(meet_a_core_cur = ifelse(`20510-0.0` == 1 | `20514-0.0` == 1, 1, 0),
         meet_a_sum_cur = ifelse(rowSums(across(c("20510-0.0","20514-0.0","20511-0.0","20517-0.0","20518-0.0","20519-0.0","20507-0.0","20508-0.0","20513-0.0")),na.rm=T) >=5,1,0), # Need at least 5 criteria
         meet_a_cur = ifelse(meet_a_core_cur == 1 & meet_a_sum_cur == 1, 1, 0))

# Check if B criteria are met
variables_all <- variables_all %>%
  mutate(meet_b = ifelse(`20440-0.0` == 3, 1, 0))

# Check if CDE criteria are met, negate so that it is true (met) when no disorder is found
variables_all <- variables_all %>%
  unite('CDE_merged', `41202-0.0`:`41204-0.209`, remove = FALSE) %>%
  mutate(meet_cde = as.integer(str_detect(CDE_merged,'F10|F11|F12|F13|F14|F15|F16|F17|F18|F19|F20|F21|F22|F23|F24|F25|F26|F27|F28|F29|F30', negate = TRUE)))

# Check if CIDI lifetime and current criteria are met 
variables_all <- variables_all %>%
  mutate(cidi_lifetime = ifelse(meet_a_life == 1 & meet_b == 1 & meet_cde == 1, 1, 0),
         cidi_current = ifelse(meet_a_cur == 1 & meet_b == 1 & meet_cde == 1, 1, 0),
         cidi_mdd = ifelse(cidi_lifetime == 1 | cidi_current == 1, 1, 0))



#### 2. Create ICD-based MDD ---------------------------------------------------


## Criteria: ICD code F32, F33, F34, F38, F39 for field 41202 (primary diagnosis) or 41204 (secondary diagnosis)

variables_all <- variables_all %>%
  unite('ICD_merged', `41202-0.0`:`41204-0.209`, remove = FALSE) %>%
  mutate(icd_mdd = as.integer(str_detect(ICD_merged,'F32|F33|F34|F38|F39')))



#### 3. Create probable MDD ----------------------------------------------------


## Criteria: depressive episode (20126) is probable severe depression (3), probable moderate depression (4) or probable single episode (5)

variables_all <- variables_all %>%
  mutate(probable_md = ifelse(`20126-0.0` == 3 | `20126-0.0` == 4 | `20126-0.0` == 5, 1, 0))


#### 4. Self-reported MDD ------------------------------------------------------

## Criteria: non-cancer illness code is depression (1286) or depression is diagnosed by a professional (20544 = 11)
# Note: Nguyen say that if you did not report any illness (illness is NA) you cannot be a non-depressed person. So in effect you can only be a non-depressed person if you indicated any other disease. I didn't do that

variables_all <- variables_all %>%
  unite('illnesscodes',`20002-0.0`:`20002-3.33`, remove = FALSE) %>%
  mutate(code1286 = as.integer(str_detect(illnesscodes,'1286'))) %>%
  unite('doctor', `20544-0.1`:`20544-0.16`, remove = FALSE) %>%
  mutate(code11 = as.integer(str_detect(doctor,'11'))) %>%
  mutate(self_rep_md = ifelse(code1286 == 1 | code11 == 1, 1, 0))


#### 5. Cardinal MDD symptoms --------------------------------------------------

## Criteria: Ever had prolonged loss of interest in normal activities (UKB 20441 = 1); or prolonged feelings of sadness or depression (UKB 20446 = 1)
# Note: I am pretty sure Nguyen et al made a mistake here, as they select 20433 instead of 20446

variables_all <- variables_all %>%
  mutate(cardinal_md = ifelse(`20441-0.0` == 1 | `20446-0.0` == 1, 1, 0)) %>%
  mutate(cardinal_wrong = ifelse(`20433-0.0` == 1 | `20446-0.0` == 1, 1, 0))
variables_all <- variables_all %>%
  mutate(non_miss = ifelse(!is.na(`20441-0.0`) | !is.na(`20446-0.0`), 1, 0)) %>%
  mutate(cardinal_md = ifelse(is.na(cardinal_md) & non_miss == 1, 0, cardinal_md))
variables_all %>% count(cardinal_md)
variables_all %>% count(cardinal_wrong)


#### 6. Help-seeking MD --------------------------------------------------------


## Criteria: Controls are not allowed to have sought help for anxiety, nerved or tension or depression (2090, 2100)

variables_all <- variables_all %>%
  mutate(help_seek = ifelse(`2090-0.0` == 1 | `2090-1.0` == 1 | `2090-2.0` == 1 | `2090-3.0` == 1 | `2100-0.0` == 1 | `2100-1.0` == 1 | `2100-2.0` == 1 | `2100-3.0` == 1, 1, 0)) %>%
  mutate(non_miss_hs = ifelse(!is.na(`2090-0.0`) | !is.na(`2090-1.0`) | !is.na(`2090-2.0`) | !is.na(`2090-3.0`) | !is.na(`2100-0.0`) | !is.na(`2100-1.0`) | !is.na(`2100-2.0`) | !is.na(`2100-3.0`), 1, 0)) %>%
  mutate(help_seek = ifelse(is.na(help_seek) & non_miss_hs == 1, 0, help_seek))
variables_all %>% count(help_seek)


#### 7. Medication used --------------------------------------------------------

## Criteria: Controls are not allowed to have used antidepressants (class 1), antipsychotics (class 2) or lithium (class 3)
# Note: they say that if all the variables are NA, you are an NA, if at least one variable is another medication, you can be control --> again don't agree


meds <- fread("analyses/helper_files/medication_list.txt") %>%
  mutate(ID = paste0("_",ID,"_"))
variables_all <- variables_all %>%
  unite('meds_merged',`20003-0.0`:`20003-3.47`, remove = FALSE) %>%
  mutate(meds_merged = paste0("_",meds_merged, "_")) 
variables_all <- variables_all %>%
  mutate(on_meds = as.integer(str_detect(meds_merged,paste(meds$ID,collapse="|")))) 
variables_all %>% count(on_meds)


#### Create files --------------------------------------------------------------

# Broad md
broad_md <- variables_all %>%
  filter(cidi_mdd == 1 | icd_mdd == 1 | probable_md == 1 | self_rep_md == 1 | cardinal_md == 1) 
write.table(broad_md, "analyses/cases/broad_md_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")
broad_md %>% count()
# 131663

# Broad controls
not_controls <- variables_all %>%
  filter(cidi_mdd == 1 | icd_mdd == 1 | probable_md == 1 | self_rep_md == 1 | cardinal_md == 1 | help_seek == 1 | on_meds == 1 ) 
broad_controls <- variables_all %>%
  filter(!IID %in% not_controls$IID)
write.table(broad_controls, "analyses/cases/broad_controls_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")
broad_controls %>% count()
# 242873



