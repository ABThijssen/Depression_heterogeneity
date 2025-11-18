#############################
## 4. Prepare GWAS 
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

### Libraries ------------------------------------------------------------------
library(data.table)
library(tidyverse)



### Read in subgroup data ------------------------------------------------------
subgroups <- fread("analyses/subgroups/subgroups_MHQ.txt") 

 
### Make subgroup_control variables --------------------------------------------
subgroups_GWAS <- subgroups %>%
  mutate(
    ssMHQ_SW = case_when(
      S_W_increase == 1 & Depressed.Ever == 1 ~ 1,
      S_W_increase == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_SW_yes = case_when(
      S_W_increase == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_SW_no = case_when(
      S_W_increase == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_SW = case_when(
      (S_W_increase == 1 | S_W_increase == 0) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_severity = case_when(
      severity_CIDI == 1 & Depressed.Ever == 1 ~ 1,
      severity_CIDI == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_severity_yes = case_when(
      severity_CIDI == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_severity_no = case_when(
      severity_CIDI == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_severity = case_when(
      (severity_CIDI == 1 | severity_CIDI == 0) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_com_anx = case_when(
      com_anx == 1 & Depressed.Ever == 1 ~ 1,
      com_anx == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_com_anx_yes = case_when(
      com_anx == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_com_anx_no = case_when(
      com_anx == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_com_anx = case_when(
      (com_anx == 0 | com_anx == 1) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_suicidality = case_when(
      suicidality == 1 & Depressed.Ever == 1 ~ 1,
      suicidality == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_suicidality_yes = case_when(
      suicidality == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_suicidality_no = case_when(
      suicidality == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_suicidality = case_when(
      (suicidality == 0 | suicidality == 1) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_onset_early = case_when(
      onset == 1 & Depressed.Ever == 1 ~ 1,
      onset == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_onset_early_yes = case_when(
      onset == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_onset_early_no = case_when(
      onset == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_onset_early = case_when(
      (onset == 0 | onset == 1) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_recurrent = case_when(
      recurrence == 1 & Depressed.Ever == 1 ~ 1,
      recurrence == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_recurrent_yes = case_when(
      recurrence == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_recurrent_no = case_when(
      recurrence == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_recurrent = case_when(
      (recurrence == 0 | recurrence == 1) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ssMHQ_CT = case_when(
      CT == 1 & Depressed.Ever == 1 ~ 1,
      CT == 0 & Depressed.Ever == 1 ~ 0),
    ccMHQ_CT_yes = case_when(
      CT == 1 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    ccMHQ_CT_no = case_when(
      CT == 0 & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0),
    allcasesMHQ_CT = case_when(
      (CT == 0 | CT == 1) & Depressed.Ever == 1 ~ 1,
      Depressed.Ever == 0 ~ 0))

# Save data
write.table(subgroups_GWAS, "analyses/subgroups/subgroups_GWAS_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")



## Make different datasets for the GWAS ----------------------------------------

# MHQ_MD
subgroups_MHQ_rels <- subgroups_GWAS %>%
  select(FID, IID, Depressed.Ever)
write.table(subgroups_MHQ_rels, "analyses/subgroups/subgroups_MHQ_rels.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Subsub_rels_MHQ
subgroups_subsub_rels_MHQ <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("ss")) 
write.table(subgroups_subsub_rels_MHQ, "analyses/subgroups/subgroups_subsub_rels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Subsub_unrels_MHQ
subgroups_subsub_unrels_MHQ <- subgroups_GWAS %>%
  filter(unrels == 1) %>%
  select(c("FID", "IID"),starts_with("ss")) 
write.table(subgroups_subsub_unrels_MHQ, "analyses/subgroups/subgroups_subsub_unrels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# allcases_rels_MHQ
subgroups_allcases_rels_MHQ <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("allcases")) 
write.table(subgroups_allcases_rels_MHQ, "analyses/subgroups/subgroups_allcases_rels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# allcases_unrels_MHQ
subgroups_allcases_unrels_MHQ <- subgroups_GWAS %>%
  filter(unrels == 1) %>%
  select(c("FID", "IID"),starts_with("allcases")) 
write.table(subgroups_allcases_unrels_MHQ, "analyses/subgroups/subgroups_allcases_unrels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Wcontrols_rels_MHQ
subgroups_wcontrols_rels_MHQ <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("cc")) 
write.table(subgroups_wcontrols_rels_MHQ, "analyses/subgroups/subgroups_wcontrols_rels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Wcontrols_unrels_MHQ
subgroups_wcontrols_unrels_MHQ <- subgroups_GWAS %>%
  filter(unrels == 1) %>%
  select(c("FID", "IID"),starts_with("cc")) 
write.table(subgroups_wcontrols_unrels_MHQ, "analyses/subgroups/subgroups_wcontrols_unrels_MHQ.txt", quote = FALSE, row.names = FALSE, sep = "\t")



## Make different datasets for the GWAS for Nguyen subgroups -------------------

# Read in subgroup and case_control data
subgroups <- fread("analyses/subgroups/subgroups_Nguyen.txt") %>%
  mutate(case_control = 1)
controls <- fread("analyses/cases/broad_controls_Nguyen.txt") %>%
   mutate(case_control = 0) %>%
   select(IID,FID,case_control,unrels)

# Merge subgroups with case_control and PPD control data
subgroups_GWAS <- rbind(subgroups,controls, fill=T)

# Make subgroup_control variables
subgroups_GWAS <- subgroups_GWAS %>%
  mutate(
    ss_SW = case_when(
      S_W_increase == 1 & case_control == 1 ~ 1,
      S_W_increase == 0 & case_control == 1 ~ 0),
    cc_SW_yes = case_when(
      S_W_increase == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_SW_no = case_when(
      S_W_increase == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_SW = case_when(
      (S_W_increase == 1 | S_W_increase == 0) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_severity = case_when(
      severity_CIDI == 1 & case_control == 1 ~ 1,
      severity_CIDI == 0 & case_control == 1 ~ 0),
    cc_severity_yes = case_when(
      severity_CIDI == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_severity_no = case_when(
      severity_CIDI == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_severity = case_when(
      (severity_CIDI == 1 | severity_CIDI == 0) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_com_anx = case_when(
      com_anx == 1 & case_control == 1 ~ 1,
      com_anx == 0 & case_control == 1 ~ 0),
    cc_com_anx_yes = case_when(
      com_anx == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_com_anx_no = case_when(
      com_anx == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_com_anx = case_when(
      (com_anx == 0 | com_anx == 1) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_suicidality = case_when(
      suicidality == 1 & case_control == 1 ~ 1,
      suicidality == 0 & case_control == 1 ~ 0),
    cc_suicidality_yes = case_when(
      suicidality == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_suicidality_no = case_when(
      suicidality == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_suicidality = case_when(
      (suicidality == 0 | suicidality == 1) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_onset_early = case_when(
      onset == 1 & case_control == 1 ~ 1,
      onset == 0 & case_control == 1 ~ 0),
    cc_onset_early_yes = case_when(
      onset == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_onset_early_no = case_when(
      onset == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_onset_early = case_when(
      (onset == 0 | onset == 1) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_recurrent = case_when(
      recurrence == 1 & case_control == 1 ~ 1,
      recurrence == 0 & case_control == 1 ~ 0),
    cc_recurrent_yes = case_when(
      recurrence == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_recurrent_no = case_when(
      recurrence == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_recurrent = case_when(
      (recurrence == 0 | recurrence == 1) & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    ss_CT = case_when(
      CT == 1 & case_control == 1 ~ 1,
      CT == 0 & case_control == 1 ~ 0),
    cc_CT_yes = case_when(
      CT == 1 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    cc_CT_no = case_when(
      CT == 0 & case_control == 1 ~ 1,
      case_control == 0 ~ 0),
    allcases_CT = case_when(
      (CT == 0 | CT == 1) & case_control == 1 ~ 1,
      case_control == 0 ~ 0))


# Save data
write.table(subgroups_GWAS, "analyses/subgroups/subgroups_GWAS_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")

## Make different datasets for the GWAS ----------------------------------------

# Nguyen_MD
subgroups_Nguyen_rels <- subgroups_GWAS %>%
  select(FID, IID, case_control)
write.table(subgroups_Nguyen_rels, "analyses/subgroups/subgroups_Nguyen_rels.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Subsub_rels_Nguyen
subgroups_subsub_rels_Nguyen <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("ss")) 
write.table(subgroups_subsub_rels_Nguyen, "analyses/subgroups/subgroups_subsub_rels_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# allcases_rels_Nguyen
subgroups_allcases_rels_Nguyen <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("allcases")) 
write.table(subgroups_allcases_rels_Nguyen, "analyses/subgroups/subgroups_allcases_rels_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")

# Wcontrols_rels_Nguyen
subgroups_wcontrols_rels_Nguyen <- subgroups_GWAS %>%
  select(c("FID", "IID"),starts_with("cc")) 
write.table(subgroups_wcontrols_rels_Nguyen, "analyses/subgroups/subgroups_wcontrols_rels_Nguyen.txt", quote = FALSE, row.names = FALSE, sep = "\t")



