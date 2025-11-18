#############################
## 10. Prepare for GDVIS
## Script for GDVIS paper
## Created by: AB Thijssen
#############################


# Load packages
library(plotly)
library(dplyr)
library(tidyr)
library(data.table)
library(stringr)
library(purrr)
library(ggplot2)
library(gridExtra)
library(grid)
library(purrr)
library(htmltools)
library(flextable)
library(officer)
library(scales)



# 1. Get all necessary triangle data ---------------------------------------------------------------



# Specify type of data to plot
rels <- "rels"   # rels or unrels
MHQ <- 1           # 0 or 1
Type <- "MHQ"      # MHQ of Nguyen



## 1.1 Read in and clean rg data -------------------------------------------------------------------



rg_data <- fread("analyses/rg_data.txt") %>%
  filter(rels_p1 == rels & rels_p2 == rels) %>%
  filter(MHQ_p1 == MHQ & MHQ_p2 == MHQ) %>%
  select(subgroup_p1,subgroup_p2,h2_p1, h2_p1_se, rg, rg_se, analysis_p1, analysis_p2) %>%
  mutate(heritability = case_when(
    subgroup_p1 == subgroup_p2 ~ 1,
    .default = 0)) %>%
  rename(GWAS1 = subgroup_p1,
         GWAS2 = subgroup_p2) %>%
  mutate(subgroup1 = case_when(
    str_detect(GWAS1, "anx") == T ~ "Comorbid anxiety",
    str_detect(GWAS1, "onset") == T ~ "Onset",
    str_detect(GWAS1, "rec") == T ~ "Recurrence",
    str_detect(GWAS1, "suicidality") == T ~ "Suicidality",
    str_detect(GWAS1, "severity") == T ~ "Severity",
    str_detect(GWAS1, "SW") == T ~ "Sleep or weight increase",
    str_detect(GWAS1, "CT") & analysis_p1 != "CD" ~ "Childhood Trauma",
    .default = NA)) %>%
  mutate(subgroup2 = case_when(
    str_detect(GWAS2, "anx") == T ~ "Comorbid anxiety",
    str_detect(GWAS2, "onset") == T ~ "Onset",
    str_detect(GWAS2, "rec") == T ~ "Recurrence",
    str_detect(GWAS2, "suicidality") == T ~ "Suicidality",
    str_detect(GWAS2, "severity") == T ~ "Severity",
    str_detect(GWAS2, "SW") == T ~ "Sleep or weight increase",
    str_detect(GWAS1, "CT") & analysis_p1 != "CD" ~ "Childhood Trauma",
    .default = NA)) %>%
  mutate(split_result = str_split(GWAS1, "_"), # Only need the one (for h2 name plotting)
         GWAS_label1 = map_chr(split_result, ~ .[1]),
         GWAS_label2 = map_chr(split_result, ~ .[2])) %>%
  select(-c(split_result)) %>%
  filter(!is.na(subgroup1)) %>%
  filter(!is.na(subgroup2)) %>%
  filter(subgroup1 == subgroup2) %>%
  mutate(filename = paste0("analyses/GDVIS/2D/", Type, "/triangle_plot.",rels,".",subgroup1),
         pop.prev_case = 0.16) %>%
  distinct()



## 1.2 Add N data --------------------------------------------------------------------------------


# Read in the N
N_files <- list.files(path = "analyses/subgroups/N", full.names = T)

# Create an empty dataframe to save N in
N_data <- tibble()

# Read all N files and extract needed info
for (i in N_files) {
  N_file <- fread(i)
  split_N <- i %>% strsplit("\\.") %>% unlist()
  analysis <- split_N[2]
  rels_temp <- split_N[3]
  subgroup <- split_N[4]
  MHQ_temp <- 0
  full_name <- sub("^.*/", "", i)
  if (split_N[4] == "MHQ") {
    subgroup <- split_N[5]
    MHQ_temp <- 1
  }
  
  # Make df with current subgroup info
  df <- tibble(
    subgroup = subgroup,
    N = N_file$N_case,
    rels = rels_temp,
    analysis = analysis,
    MHQ = MHQ_temp,
    full_name = full_name)
  
  # Combine current dataframe with the rest
  N_data <- bind_rows(N_data,df)
}

# Filter MHQ
if(MHQ == 0) {
  N_data <- N_data %>%
    filter(!grepl("MHQ", full_name))
} else {
  N_data <- N_data %>%
    filter(grepl("MHQ", full_name))
}

# Filter rels
if (rels == "rels") {N_data <- N_data %>% filter(rels == "rels")}
if (rels == "unrels") {N_data <- N_data %>% filter(rels == "unrels")}

# Clean N df like subgroup df
N_data <- N_data %>%
  mutate(subgroup = case_when(
    str_detect(subgroup, "anx") == T ~ "Comorbid anxiety",
    str_detect(subgroup, "onset") == T ~ "Onset",
    str_detect(subgroup, "rec") == T ~ "Recurrence",
    str_detect(subgroup, "suicidality") == T ~ "Suicidality",
    str_detect(subgroup, "severity") == T ~ "Severity",
    str_detect(subgroup, "CT") == T ~ "Childhood Trauma",
    str_detect(subgroup, "SW") == T ~ "Sleep or weight increase",
    .default = NA)) %>%
  filter(!(is.na(N))) %>%
  filter(analysis == "allcases" | analysis == "wcontrols") %>%
  group_by(subgroup)

# Put each subgroup in a different list
group_list_N <- group_split(N_data)

#  Make df
N_data_cleaned <- tibble()

# Loop over the subtypes and fill out N 
for (i in 1:length(group_list_N)) {
  
  data2 <- group_list_N[[i]]
  df <- tibble(
    subgroup1=data2 %>% select(subgroup) %>% filter(row_number() ==1) %>% pull(),
    N_sub1=data2 %>% filter(analysis == "wcontrols") %>% filter(grepl("yes", full_name)) %>% select(N) %>% pull(),
    N_sub2=data2 %>% filter(analysis == "wcontrols") %>% filter(grepl("no", full_name)) %>% select(N) %>% pull(),
    N_allcases=data2 %>% filter(analysis == "allcases") %>% select(N) %>% pull())
  N_data_cleaned <- bind_rows(N_data_cleaned,df)
}

# Merge data with N information
triangle_data_rg_N <- merge(rg_data, N_data_cleaned, by = "subgroup1") 


## 1.3 Add ext data --------------------------------------------------------------------------

# Set ext traits
ext_traits <- c("COMP_factor", "INT_factor","NEURO_factor","SUD_factor","TD_factor", "HIER_factor",
         "SCZ","BIP","MDD", "ANX", "Neuroticism", "BMI", "EA", "CT", "WB")

triangle_data_ext <- fread("analyses/rg_data.txt") %>%
  filter(analysis_p1 == "ext" | analysis_p2 == "ext") %>%
  select(subgroup_p1,subgroup_p2,h2_p1, h2_p1_se, rg, rg_se, analysis_p1, analysis_p2, rels_p1, MHQ_p1) %>%
  mutate(heritability = case_when(
    subgroup_p1 == subgroup_p2 ~ 1,
    .default = 0)) %>%
  rename(GWAS1 = subgroup_p1,
         GWAS2 = subgroup_p2) %>%
  mutate(subgroup1 = case_when(
    str_detect(GWAS1, "anx") == T ~ "Comorbid anxiety",
    str_detect(GWAS1, "onset") == T ~ "Onset",
    str_detect(GWAS1, "rec") == T ~ "Recurrence",
    str_detect(GWAS1, "suicidality") == T ~ "Suicidality",
    str_detect(GWAS1, "severity") == T ~ "Severity",
    str_detect(GWAS1, "SW") == T ~ "Sleep or weight increase",
    str_detect(GWAS1, "CT") & analysis_p1 != "ext" ~ "Childhood Trauma")) %>%
  mutate(subgroup2 = case_when(
    str_detect(GWAS2, "HIER_factor") == T ~ "Hierarchical_Factor",
    str_detect(GWAS2, "MDD") == T ~ "MDD",
    str_detect(GWAS2, "NEURO_factor") == T ~ "Neurodevelopmental_Factor",
    str_detect(GWAS2, "ANX") == T ~ "ANX",
    str_detect(GWAS2, "BIP") == T ~ "BIP",
    str_detect(GWAS2, "BMI") == T ~ "BMI",
    str_detect(GWAS2, "WB") == T ~ "WB",
    str_detect(GWAS2, "Neuroticism") == T ~ "Neuroticism",
    str_detect(GWAS2, "CT") == T ~ "CT",
    str_detect(GWAS2, "EA") == T ~ "EA",
    str_detect(GWAS2, "COMP_factor") == T ~ "Compulsive_Factor",
    str_detect(GWAS2, "INT_factor") == T ~ "Internalizing_Factor",
    str_detect(GWAS2, "SCZ") == T ~ "SCZ",
    str_detect(GWAS2, "SUD_factor") == T ~ "SUD_Factor",
    str_detect(GWAS2, "TD_factor") == T ~ "ThoughtDisorders_Factor",
    str_detect(GWAS1, "Neuroticism") == T ~ "Neuroticism")) %>%
  mutate(split_result = str_split(GWAS1, "_"), # Only need the one (for h2 name plotting)
         GWAS_label1 = map_chr(split_result, ~ .[1]),
         GWAS_label2 = map_chr(split_result, ~ .[2])) %>%
  select(-c(split_result)) %>%
  mutate(GWAS_label2 = NA,
         filename = NA,
         pop.prev_case = NA,
         N_sub1 = NA,
         N_sub2 = NA,
         N_allcases = NA) %>%
  mutate(pop.prev_ext = case_when(
    subgroup2 == "Hierarchical_Factor" ~ 0.5,
    subgroup2 == "Internalizing_Factor" ~ 0.5,
    subgroup2 == "Compulsive_Factor" ~ 0.5,
    subgroup2 == "Neurodevelopmental_Factor" ~ 0.5,
    subgroup2 == "SUD_Factor" ~ 0.5,
    subgroup2 == "ThoughtDisorders_Factor" ~ 0.5,
    subgroup2 == "Neuroticism" ~ 0.5,
    subgroup2 == "BMI" ~ 0.5,
    subgroup2 == "EA" ~ 0.5,
    subgroup2 == "WB" ~ 0.5,
    subgroup2 == "CT" ~ 0.3,
    subgroup2 == "ANX" ~ 0.2,
    subgroup2 == "SCZ" ~ 0.01,
    subgroup2 == "BIP" ~ 0.02,
    subgroup2 == "MDD" ~ 0.15  ))

# Get the h2 rows
h2_rows <- triangle_data_ext %>%
  filter(analysis_p1 == "ext" & analysis_p2 == "ext") %>%
  select(-c(rels_p1, MHQ_p1)) %>%
  mutate(subgroup1 = NA) %>%
  filter(heritability == 1) ## Added

# Only get the correct rels, MHQ and remove h2 rows
triangle_data_ext <- triangle_data_ext %>%
  filter(rels_p1 == rels) %>%
  filter(MHQ_p1 == MHQ) %>%
  filter(analysis_p1 != "ext") %>%
  select(-c(rels_p1, MHQ_p1)) %>%
  distinct()

# Add h2 rows
triangle_data_ext <- rbind(triangle_data_ext,h2_rows)

# Merge data with ext information
triangle_data <- rbind(triangle_data_rg_N, triangle_data_ext, fill = TRUE)

# Get the subgroups
subgroups <- c("Comorbid anxiety","Onset","Recurrence","Suicidality","Severity","Childhood Trauma", "Sleep or weight increase")

# Function to change subgroup1 name from ext to subgroups, so they will be added to the df when using group_by
add_ext_h2_df <- lapply(subgroups, function(x) {
  modified_h2_rows <- h2_rows %>%
    mutate(subgroup1 = x) %>%
    return(modified_h2_rows)}) %>%
  bind_rows()

# Add h2 to each subgroup
triangle_data <- bind_rows(triangle_data, add_ext_h2_df)




# 2. Prepare data for triangle functions ----------------------------------------------------------------------------------------------------------

## 2.1 Put each subgroup in a separate list ----------------------------------------------------------------------------


# Group data by all subgroups
triangle_data <- triangle_data %>%
  filter(!is.na(subgroup1)) %>%  # Filter out CD as subgroup
  group_by(subgroup1) 

# Put each subgroup in a different list
group_list <- group_split(triangle_data)



## 2.2 Combine each subgroup with each external trait -----------------------------------------



# Function to further divide the groups so that there is a df for each subgroup with each ext trait
create_group_list_ext <- function(group_list_tibble) {

  # Go over all the subgroups and then for each subgroup:
  lapply(ext_traits, function(trait) {

    # Get all original subgroup rows
    list_tibble_ext1 <- group_list_tibble %>%
      filter(analysis_p2 %in% c("wcontrols", "subsub", "allcases"))

    # Get the ext rows
    list_tibble_ext2 <- group_list_tibble %>%
      filter(GWAS2 == trait)

    # Merge back together
    list_tibble_ext <- rbind(list_tibble_ext1,list_tibble_ext2)

    return(list_tibble_ext)})}


# Apply function
group_list_ext <- lapply(group_list, create_group_list_ext)



## 2.3 Make input lists for the triangle function  ------------------------------------------------------



# Make function to transform the data on subgroups to the correct input data for the function
prepare_input_list <- function(data) {
  input.list <- list()
  
  # Subgroup info
  input.list$h2_sub1.con <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$h2_se_sub1.con <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$name_sub1 <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$N_sub1 <- data %>% select(N_sub1) %>% filter(row_number() ==1) %>% pull()
  input.list$h2_sub2.con <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$h2_se_sub2.con <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$name_sub2 <- data %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$N_sub2 <- data %>% select(N_sub2) %>% filter(row_number() ==1) %>% pull()
  input.list$name_allcases <- "all MDD cases"
  input.list$name_con <- "MDD controls"
  
  # Rg info
  input.list$rg_sub1.con_sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg) %>% filter(row_number() ==1) %>% pull()
  input.list$rg_se_sub1.con_sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg_se) %>% filter(row_number() ==1) %>% pull()
  
  # Check info
  input.list$optional_LDSC_rg_allcases.con_sub1.con <- data %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_allcases.con_sub1.con <- data %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_rg_allcases.con_sub2.con <- data %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_allcases.con_sub2.con <- data %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_h2_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1) %>% pull()
  input.list$optional_LDSC_h2_se_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1_se) %>% pull()
  input.list$optional_LDSC_rg_sub1.con_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_sub1.con_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_rg_sub2.con_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_sub2.con_sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_h2_allcases.con <- data %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1) %>% pull()
  input.list$optional_LDSC_h2_se_allcases.con <- data %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1_se) %>% pull()
  
  # General info
  input.list$plot_title <- data %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  if (rels == "unrels")          {input.list$folder_location <- "analyses/GDVIS/3D/unrels"}
  if (MHQ == 1 & rels == "rels") {input.list$folder_location <- "analyses/GDVIS/3D/MHQ"}
  if (MHQ == 0)                  {input.list$folder_location <- "analyses/GDVIS/3D/Nguyen"}
  input.list$filename <- data %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  input.list$pop.prev_case <- data %>% select(pop.prev_case) %>% filter(row_number() ==1) %>% pull()
  
  # 3D info
  input.list$plot_3D <- TRUE
  input.list$name_ext <- data %>% filter(analysis_p2 == "ext") %>% select(GWAS2) %>% filter(row_number() ==1) %>% pull()
  input.list$rg_sub1.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% select(rg) %>% pull()
  input.list$rg_sub2.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% select(rg) %>% pull()
  input.list$rg_se_sub1.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% select(rg_se) %>% pull()
  input.list$rg_se_sub2.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_rg_sub1.sub2_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "subsub") %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_sub1.sub2_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "subsub") %>% select(rg_se) %>% pull()
  input.list$optional_LDSC_rg_allcases.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "allcases") %>% select(rg) %>% pull()
  input.list$optional_LDSC_rg_se_allcases.con_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(analysis_p1 == "allcases") %>% select(rg_se) %>% pull()
  input.list$h2_ext <- data %>% filter(analysis_p2 == "ext" & heritability == 1) %>% select(h2_p1) %>% pull()
  input.list$h2_se_ext <- data %>% filter(analysis_p2 == "ext" & heritability == 1) %>% select(h2_p1_se) %>% pull()
  input.list$pop.prev_ext <- data %>% filter(analysis_p2 == "ext") %>% filter(row_number() ==1) %>% pull()
  
  return(input.list)}

# Apply prepare_input_list to each dataframe in the nested list
processed_input_lists <- lapply(group_list_ext, function(sub_list) {
  lapply(sub_list, prepare_input_list) })

# Give new names
processed_input_lists[[1]] <- lapply(processed_input_lists[[1]], function(element) {
  element$name_sub1 <- "With CT"
  element$name_sub2 <- "Without CT"
  return(element) })
processed_input_lists[[2]] <- lapply(processed_input_lists[[2]], function(element) {
  element$name_sub1 <- "With anxiety"
  element$name_sub2 <- "Without anxiety"
  return(element) })
processed_input_lists[[3]] <- lapply(processed_input_lists[[3]], function(element) {
  element$name_sub1 <- "With early onset"
  element$name_sub2 <- "Without early onset"
  element$filename <- "Early onset"
  element$plot_title <- "Early onset (<30 yo)"
  return(element) })
processed_input_lists[[4]] <- lapply(processed_input_lists[[4]], function(element) {
  element$name_sub1 <- "With recurrent episodes"
  element$name_sub2 <- "Without recurrent episodes"
  element$filename <- "Recurrent episodes"
  element$plot_title <- "Recurrent episodes"
  return(element) })
processed_input_lists[[5]] <- lapply(processed_input_lists[[5]], function(element) {
  element$name_sub1 <- "With severity"
  element$name_sub2 <- "Without severity"
  return(element) })
processed_input_lists[[6]] <- lapply(processed_input_lists[[6]], function(element) {
  element$name_sub1 <- "With S or W increase"
  element$name_sub2 <- "Without S or W increase"
  element$filename <- "Sleep or weight increase"
  element$plot_title <- "Sleep or weight increase"
  return(element) })
processed_input_lists[[7]] <- lapply(processed_input_lists[[7]], function(element) {
  element$name_sub1 <- "With suicidality"
  element$name_sub2 <- "Without suicidality"
  return(element) })

## Save
if (MHQ == 1) {  saveRDS(processed_input_lists, file = paste0("analyses/GDVIS/processed_input_lists_MHQ_", rels, ".rds")) }
if (MHQ == 0) {  saveRDS(processed_input_lists, file = paste0("analyses/GDVIS/processed_input_lists_Nguyen_", rels,".rds")) }


## 2.4 Make 2D.2D input info ---------------------------



group_list_2D.2D <- combn(seq_along(group_list), 2, function(indices) {
  bind_rows(group_list[[indices[1]]] %>% mutate(source = "Triangle1")  %>% filter(analysis_p2 != "ext", analysis_p1 != "ext") %>% select(-c("pop.prev_ext")),
    group_list[[indices[2]]] %>% mutate(source = "Triangle2") %>% filter(analysis_p2 != "ext", analysis_p1 != "ext")%>% select(-c("pop.prev_ext")))}, simplify = FALSE)

# Get the extra data on the relations between the triangles
rg_data_subtype_subtype <- fread("analyses/rg_data.txt") %>%
  filter(rels_p1 == "rels" & rels_p2 == "rels") %>%
  filter(MHQ_p1 == 1 & MHQ_p2 == 1) %>%
  mutate(heritability = case_when(subgroup_p1 == subgroup_p2 ~ 1, .default = 0)) %>%
  rename(GWAS1 = subgroup_p1,GWAS2 = subgroup_p2) %>%
  mutate(subgroup1 = case_when(
    str_detect(GWAS1, "anx") == T ~ "Comorbid anxiety",
    str_detect(GWAS1, "SW") == T ~ "Sleep or weight increase",
    str_detect(GWAS1, "onset") == T ~ "Onset",
    str_detect(GWAS1, "rec") == T ~ "Recurrence",
    str_detect(GWAS1, "suicidality") == T ~ "Suicidality",
    str_detect(GWAS1, "severity") == T ~ "Severity",
    str_detect(GWAS1, "CT") & analysis_p1 != "ext" ~ "Childhood Trauma",
    .default = NA)) %>%
  mutate(subgroup2 = case_when(
    str_detect(GWAS2, "anx") == T ~ "Comorbid anxiety",
    str_detect(GWAS2, "SW") == T ~ "Sleep or weight increase",
    str_detect(GWAS2, "onset") == T ~ "Onset",
    str_detect(GWAS2, "rec") == T ~ "Recurrence",
    str_detect(GWAS2, "suicidality") == T ~ "Suicidality",
    str_detect(GWAS2, "severity") == T ~ "Severity",
    str_detect(GWAS2, "CT") & analysis_p1 != "ext" ~ "Childhood Trauma",
    .default = NA)) %>%
  mutate(
    split_result = str_split(GWAS1, "_"), # Only need the one (for h2 name plotting)
    GWAS_label1 = map_chr(split_result, ~ .[1]),
    GWAS_label2 = map_chr(split_result, ~ .[2])) %>%
  select(-c(split_result)) %>%
  select(subgroup1,subgroup2,rg,rg_se,analysis_p1,analysis_p2,GWAS1,GWAS2) %>%
  distinct()

# Make function to transform the data on subgroups to the correct input data for the function
add_extra_relations <- function(data) {
 
  sub1 <- data %>% count(subgroup1) %>% slice(1) %>% select(subgroup1) %>% pull()
  sub2 <- data %>% count(subgroup1) %>% slice(2) %>% select(subgroup1) %>% pull()
  extra_data <- rg_data_subtype_subtype %>% filter(subgroup1 == sub1 & subgroup2 == sub2) %>% mutate(heritability = 0) %>% mutate(source = "Triangle1_Triangle2")
  data_full <- bind_rows(data, extra_data)
  
  return(data_full)}

group_list_2D.2D <- lapply(group_list_2D.2D, add_extra_relations)

prepare_input_list_2D.2D <- function(data) {
  input.list<- list()
  
  # Subgroup info triangle 1
  input.list$triangle1.h2_sub1.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$triangle1.h2_se_sub1.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$triangle1.name_sub1 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$triangle1.N_sub1 <- data %>% filter(source == "Triangle1") %>% select(N_sub1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle1.h2_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$triangle1.h2_se_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$triangle1.name_sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$triangle1.N_sub2 <- data %>% filter(source == "Triangle1") %>% select(N_sub2) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle1.name_allcases <- "all MDD cases"
  input.list$triangle1.name_con <- "MDD controls"
  # Subgroup info triangle 2
  input.list$triangle2.h2_sub1.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$triangle2.h2_se_sub1.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$triangle2.name_sub1 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("yes", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$triangle2.N_sub1 <- data %>% filter(source == "Triangle2") %>% select(N_sub1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle2.h2_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1) %>% pull()
  input.list$triangle2.h2_se_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(h2_p1_se) %>% pull()
  input.list$triangle2.name_sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", heritability == 1) %>% filter(grepl("no", GWAS1)) %>% select(GWAS_label1) %>% pull()
  input.list$triangle2.N_sub2 <- data %>% filter(source == "Triangle2") %>% select(N_sub2) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle2.name_allcases <- "all MDD cases"
  input.list$triangle2.name_con <- "MDD controls"
  
  # Rg info triangle 1
  input.list$triangle1.rg_sub1.con_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle1.rg_se_sub1.con_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg_se) %>% filter(row_number() ==1) %>% pull()
  # Rg info triangle 2
  input.list$triangle2.rg_sub1.con_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle2.rg_se_sub1.con_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols", heritability == 0) %>% select(rg_se) %>% filter(row_number() ==1) %>% pull()
  
  # Check info triangle 1
  input.list$triangle1.optional_LDSC_rg_allcases.con_sub1.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle1.optional_LDSC_rg_se_allcases.con_sub1.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle1.optional_LDSC_rg_allcases.con_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle1.optional_LDSC_rg_se_allcases.con_sub2.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle1.optional_LDSC_h2_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1) %>% pull()
  input.list$triangle1.optional_LDSC_h2_se_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1_se) %>% pull()
  input.list$triangle1.optional_LDSC_rg_sub1.con_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle1.optional_LDSC_rg_se_sub1.con_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle1.optional_LDSC_rg_sub2.con_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle1.optional_LDSC_rg_se_sub2.con_sub1.sub2 <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle1.optional_LDSC_h2_allcases.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1) %>% pull()
  input.list$triangle1.optional_LDSC_h2_se_allcases.con <- data %>% filter(source == "Triangle1") %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1_se) %>% pull()
  # Check info triangle 2
  input.list$triangle2.optional_LDSC_rg_allcases.con_sub1.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle2.optional_LDSC_rg_se_allcases.con_sub1.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle2.optional_LDSC_rg_allcases.con_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle2.optional_LDSC_rg_se_allcases.con_sub2.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", analysis_p2 == "wcontrols", heritability == 0) %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle2.optional_LDSC_h2_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1) %>% pull()
  input.list$triangle2.optional_LDSC_h2_se_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub") %>% select(h2_p1_se) %>% pull()
  input.list$triangle2.optional_LDSC_rg_sub1.con_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle2.optional_LDSC_rg_se_sub1.con_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle2.optional_LDSC_rg_sub2.con_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg) %>% pull()
  input.list$triangle2.optional_LDSC_rg_se_sub2.con_sub1.sub2 <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "subsub" & analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS2)) %>% select(rg_se) %>% pull()
  input.list$triangle2.optional_LDSC_h2_allcases.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1) %>% pull()
  input.list$triangle2.optional_LDSC_h2_se_allcases.con <- data %>% filter(source == "Triangle2") %>% filter(analysis_p1 == "allcases", heritability == 1) %>% select(h2_p1_se) %>% pull()
  
  # General info triangle 1
  input.list$triangle1.plot_title <- data %>% filter(source == "Triangle1") %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle1.folder_location <- "analyses/GDVIS/2D_2D"
  input.list$triangle1.filename <- data %>% filter(source == "Triangle1") %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle1.pop.prev_case <- data %>% filter(source == "Triangle1") %>% select(pop.prev_case) %>% filter(row_number() ==1) %>% pull()
  # General info triangle 2
  input.list$triangle2.plot_title <- data %>% filter(source == "Triangle2") %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle2.folder_location <- "analyses/GDVIS/2D_2D"
  input.list$triangle2.filename <- data %>% filter(source == "Triangle2") %>% select(subgroup1) %>% filter(row_number() ==1) %>% pull()
  input.list$triangle2.pop.prev_case <- data %>% filter(source == "Triangle2") %>% select(pop.prev_case) %>% filter(row_number() ==1) %>% pull()
  
  # Extract the data on triangle relations 
  input.list$rg_triangle1.sub1.sub2_triangle2.sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub" & heritability != 1) %>% filter(source == "Triangle1_Triangle2") %>% select(rg) %>% pull()
  input.list$rg_se_triangle1.sub1.sub2_triangle2.sub1.sub2 <- data %>% filter(analysis_p1 == "subsub" & analysis_p2 == "subsub" & heritability != 1) %>% filter(source == "Triangle1_Triangle2") %>% select(rg_se) %>% pull()
  input.list$rg_triangle1.sub1.con_triangle2.sub1.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% filter(grepl("yes", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg) %>% pull()
  input.list$rg_se_triangle1.sub1.con_triangle2.sub1.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% filter(grepl("yes", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg_se) %>% pull()
  input.list$rg_triangle1.sub2.con_triangle2.sub1.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% filter(grepl("yes", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg) %>% pull()
  input.list$rg_se_triangle1.sub2.con_triangle2.sub1.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% filter(grepl("yes", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg_se) %>% pull()
  input.list$rg_triangle1.sub1.con_triangle2.sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% filter(grepl("no", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg) %>% pull()
  input.list$rg_se_triangle1.sub1.con_triangle2.sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("yes", GWAS1)) %>% filter(grepl("no", GWAS2))  %>% filter(source == "Triangle1_Triangle2") %>% select(rg_se) %>% pull()
  input.list$rg_triangle1.sub2.con_triangle2.sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% filter(grepl("no", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg) %>% pull()
  input.list$rg_se_triangle1.sub2.con_triangle2.sub2.con <- data %>% filter(analysis_p1 == "wcontrols", analysis_p2 == "wcontrols") %>% filter(grepl("no", GWAS1)) %>% filter(grepl("no", GWAS2)) %>% filter(source == "Triangle1_Triangle2") %>% select(rg_se) %>% pull()
                           
  # Type info
  input.list$plot_2D.2D <- TRUE
  
  return(input.list)}


# Apply prepare_input_list to each dataframe in the list
processed_input_lists2D.2D <- lapply(group_list_2D.2D, prepare_input_list_2D.2D)

# Save
saveRDS(processed_input_lists2D.2D, file = paste0("analyses/GDVIS/processed_input_lists_2D.2D_", rels, ".rds")) 



