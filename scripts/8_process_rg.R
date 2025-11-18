#############################
## 8. Process rg
## Script for GDVIS paper
## Created by: AB Thijssen
#############################


# Libraries -----------------------------------------------
library(dplyr)
library(tidyr)
library(purrr)
library(data.table)
library(stringr)
library(gridExtra)
library(ggplot2)
library(corrplot)
library(flextable)
library(officer)

# Load function
source("scripts/extract_rg_function.R")


# List all the logfiles
log_files <- list.files(path ="analyses/rg", full.names = T) 

# Use function to extract all rg values into a df
rg_data_extensive <- extract_rg_function(log_files)

# Make lists of external traits (need to be cleaned differently)
ext <- c("COMP_factor", "INT_factor","NEURO_factor","SUD_factor","TD_factor", "HIER_factor",
         "SCZ","BIP","MDD", "ANX", "Neuroticism", "BMI", "EA", "CT", "WB")
 
# Clean up df
rg_data <- rg_data_extensive %>%
  mutate(MHQ_p1 = case_when(
    str_detect(p1, "MHQ") == TRUE ~ 1,
    .default = 0),
    MHQ_p2 = case_when(
      str_detect(p2, "MHQ") == TRUE ~ 1,
      .default = 0),
    p1 = sub("MHQ.","",p1),
    p2 = sub("MHQ.","",p2)) %>% # Save MHQ data in separate column, so that everything below can be done at once whether it was an MHQ row or not
  mutate(p1 = sub(".sumstats", "", p1)) %>%
  mutate(p1 = sub("_Neff", "", p1)) %>%
  mutate(p2 = sub(".sumstats", "", p2)) %>%
  mutate(p2 = sub("_Neff", "", p2)) %>%
  filter(!p1 %in% ext) %>%
  separate(p1, into =c("col1", "col2", "col3"),sep = "\\.") %>%
  rename(subgroup_p1 = col3) %>%
  rename(analysis_p1 = col1) %>%
  rename(rels_p1 = col2)  # Separate the original name into the subgroup, analysis and relatives part. Mutations will only be done on the subgroups part

# Rename subgroup 1  
rg_data <- rg_data %>%  
  mutate(subgroup_p1 = case_when(
    subgroup_p1 == "com_anx" & analysis_p1 == "allcases" ~ "anx.yes.no_controls",
    subgroup_p1 == "com_anx" & analysis_p1 == "subsub" ~ "anx.yes_anx.no",
    subgroup_p1 == "com_anx_yes" & analysis_p1 == "wcontrols" ~ "anx.yes_controls",
    subgroup_p1 == "com_anx_no" & analysis_p1 == "wcontrols" ~ "anx.no_controls",
    subgroup_p1 == "CT" & analysis_p1 == "subsub" ~ "CT.yes_CT.no",
    subgroup_p1 == "CT" & analysis_p1 == "allcases" ~ "CT.yes.no_controls",
    subgroup_p1 == "CT_yes" & analysis_p1 == "wcontrols" ~ "CT.yes_controls",
    subgroup_p1 == "CT_no" & analysis_p1 == "wcontrols" ~ "CT.no_controls",
    subgroup_p1 == "severity" & analysis_p1 == "subsub" ~ "severity.yes_severity.no",
    subgroup_p1 == "severity" & analysis_p1 == "allcases" ~ "severity.yes.no_controls",
    subgroup_p1 == "severity_yes" & analysis_p1 == "wcontrols" ~ "severity.yes_controls",
    subgroup_p1 == "severity_no" & analysis_p1 == "wcontrols" ~ "severity.no_controls", 
    subgroup_p1 == "onset_early" & analysis_p1 == "subsub" ~ "onset.early.yes_onset.early.no",
    subgroup_p1 == "onset_early" & analysis_p1 == "allcases" ~ "onset.early.yes.no_controls",
    subgroup_p1 == "onset_early_yes" & analysis_p1 == "wcontrols" ~ "onset.early.yes_controls",
    subgroup_p1 == "onset_early_no" & analysis_p1 == "wcontrols" ~ "onset.early.no_controls",
    subgroup_p1 == "recurrent" & analysis_p1 == "subsub" ~ "recurrence.yes_recurrence.no",
    subgroup_p1 == "recurrent" & analysis_p1 == "allcases" ~ "recurrence.yes.no_controls",
    subgroup_p1 == "recurrent_yes" & analysis_p1 == "wcontrols" ~ "recurrence.yes_controls",
    subgroup_p1 == "recurrent_no" & analysis_p1 == "wcontrols" ~ "recurrence.no_controls",
    subgroup_p1 == "suicidality" & analysis_p1 == "subsub" ~"suicidality.yes_suicidality.no",
    subgroup_p1 == "suicidality" & analysis_p1 == "allcases" ~"suicidality.yes.no_controls",
    subgroup_p1 == "suicidality_yes" & analysis_p1 == "wcontrols" ~ "suicidality.yes_controls",
    subgroup_p1 == "suicidality_no" & analysis_p1 == "wcontrols" ~ "suicidality.no_controls",
    subgroup_p1 == "SW" & analysis_p1 == "subsub" ~ "SW.yes_SW.no",
    subgroup_p1 == "SW" & analysis_p1 == "allcases" ~ "SW.yes.no_controls",
    subgroup_p1 == "SW_yes" & analysis_p1 == "wcontrols" ~ "SW.yes_controls",
    subgroup_p1 == "SW_no" & analysis_p1 == "wcontrols" ~ "SW.no_controls"    )) 

# Rename subgroup 2
rg_data <- rg_data %>%
  mutate(
    col1 = ifelse(!(p2 %in% ext), p2, NA)) %>% # p2 can also contain the external traits, don't want to do the mutations on those
  separate(col1, into = c("col1", "col2", "col3"), sep = "\\.") %>%
  rename(subgroup_p2 = col3) %>%
  rename(analysis_p2 = col1) %>%
  rename(rels_p2 = col2) %>% # Again separate the original names into subgroup, analysis and relatives info
  mutate(subgroup_p2 = case_when(
    subgroup_p2 == "com_anx" & analysis_p2 == "allcases" ~ "anx.yes.no_controls",
    subgroup_p2 == "com_anx" & analysis_p2 == "subsub" ~ "anx.yes_anx.no",
    subgroup_p2 == "com_anx_yes" & analysis_p2 == "wcontrols" ~ "anx.yes_controls",
    subgroup_p2 == "com_anx_no" & analysis_p2 == "wcontrols" ~ "anx.no_controls",
    subgroup_p2 == "CT" & analysis_p2 == "subsub" ~ "CT.yes_CT.no",
    subgroup_p2 == "CT" & analysis_p2 == "allcases" ~ "CT.yes.no_controls",
    subgroup_p2 == "CT_yes" & analysis_p2 == "wcontrols" ~ "CT.yes_controls",
    subgroup_p2 == "CT_no" & analysis_p2 == "wcontrols" ~ "CT.no_controls",
    subgroup_p2 == "severity" & analysis_p2 == "subsub" ~ "severity.yes_severity.no",
    subgroup_p2 == "severity" & analysis_p2 == "allcases" ~ "severity.yes.no_controls",
    subgroup_p2 == "severity_yes" & analysis_p2 == "wcontrols" ~ "severity.yes_controls",
    subgroup_p2 == "severity_no" & analysis_p2 == "wcontrols" ~ "severity.no_controls", 
    subgroup_p2 == "onset_early" & analysis_p2 == "subsub" ~ "onset.early.yes_onset.early.no",
    subgroup_p2 == "onset_early" & analysis_p2 == "allcases" ~ "onset.early.yes.no_controls",
    subgroup_p2 == "onset_early_yes" & analysis_p2 == "wcontrols" ~ "onset.early.yes_controls",
    subgroup_p2 == "onset_early_no" & analysis_p2 == "wcontrols" ~ "onset.early.no_controls",
    subgroup_p2 == "recurrent" & analysis_p2 == "subsub" ~ "recurrence.yes_recurrence.no",
    subgroup_p2 == "recurrent" & analysis_p2 == "allcases" ~ "recurrence.yes.no_controls",
    subgroup_p2 == "recurrent_yes" & analysis_p2 == "wcontrols" ~ "recurrence.yes_controls",
    subgroup_p2 == "recurrent_no" & analysis_p2 == "wcontrols" ~ "recurrence.no_controls",
    subgroup_p2 == "suicidality" & analysis_p2 == "subsub" ~"suicidality.yes_suicidality.no",
    subgroup_p2 == "suicidality" & analysis_p2 == "allcases" ~"suicidality.yes.no_controls",
    subgroup_p2 == "suicidality_yes" & analysis_p2 == "wcontrols" ~ "suicidality.yes_controls",
    subgroup_p2 == "suicidality_no" & analysis_p2 == "wcontrols" ~ "suicidality.no_controls",
    subgroup_p2 == "SW" & analysis_p2 == "subsub" ~ "SW.yes_SW.no",
    subgroup_p2 == "SW" & analysis_p2 == "allcases" ~ "SW.yes.no_controls",
    subgroup_p2 == "SW_yes" & analysis_p2 == "wcontrols" ~ "SW.yes_controls",
    subgroup_p2 == "SW_no" & analysis_p2 == "wcontrols" ~ "SW.no_controls",
      .default = NA)) %>%
  mutate(analysis_p2 = ifelse(is.na(subgroup_p2) == TRUE & p2 %in% ext, "ext", analysis_p2)) %>%
  mutate(subgroup_p2 = ifelse(is.na(subgroup_p2) == TRUE & p2 %in% ext, p2, subgroup_p2)) # Add ext (not technically a subgroup, but oh well)

# Get better order of variables
rg_data <- rg_data %>%
  select(subgroup_p1, subgroup_p2, rg, rg_se, p, h2_p1, h2_p1_se, h2_p2, h2_p2_se, analysis_p1, rels_p1, MHQ_p1, analysis_p2, rels_p2, MHQ_p2)

# Get h2 for ext
ext_h2_data <- rg_data_extensive %>%
  mutate(p1 = sub(".sumstats", "", p1)) %>%
  mutate(p1 = sub("_Neff", "", p1)) %>%
  mutate(p2 = sub(".sumstats", "", p2)) %>%
  mutate(p2 = sub("_Neff", "", p2)) %>%
  filter(p1 %in% ext) %>%
  rename(subgroup_p1 = p1) %>%
  mutate(analysis_p1 = "ext",
         rels_p1 = "rels",
         MHQ_p1 = 0,
         analysis_p2 = "ext",
         rels_p2 = "rels",
         MHQ_p2 = 0,
         subgroup_p2 = p2) %>%
  select(subgroup_p1, subgroup_p2, rg, rg_se, p, h2_p1, h2_p1_se, h2_p2, h2_p2_se, analysis_p1, rels_p1, MHQ_p1, analysis_p2, rels_p2, MHQ_p2)

# Combine with rg_data
rg_data <- rbind(rg_data, ext_h2_data)

# Save df
write.table(rg_data, "analyses/rg_data.txt",quote = FALSE, row.names = FALSE, sep = "\t") 




