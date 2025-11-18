# 1. Extract variables

library(data.table)
library(tidyr)
library(tidyverse)

# Variables used
# 2090: Seen doctor for nerves, anxiety, tension or depression
# 2100: Seen psychiatrist for nerves, anxiety, tension or depression
# 20126: BIP and MDD status
# 20002: Non-cancer illness code
# 41202: ICD10 diagnoses main
# 41204: ICD10 diagnoses secondary
# 20003: treatment/medication code
# 31: sex
# 21022: Age at recruitment
# 2734: Number of live births
# 20445: Depression possibly related to childbirth
# 20544: Mental health problems even diagnosed by a professional
# 20441: Ever had prolonged loss of interest in normal activities
# 20446: Ever had prolonged feelings of sadness or depression
# 20433: Age at first episode of depression
# 20536: Weight change during worst episode of depression
# 20532: Did your sleep change
# 20449: Feelings of tiredness during worst episode of depression
# 20450: Feelings of worthlessness during worst period of depression
# 20435: Difficulty concentrating during worst depression
# 20437: Thoughts of death during worst depression
# 20440: Impact on normal roles during worst period of depression
# 20510: Recent feelings of depression
# 20514: Recent lack of interest or pleasure in doing things
# 20511: Recent poor appetite or overeating
# 20517: Trouble falling or staying asleep, or sleeping too much
# 20518: Recent changes in speed/amount of moving or speaking
# 20519: Recent feelings of tiredness or low energy
# 20507: Recent feelings of inadequacy
# 20508: Recent trouble concentrating on things
# 20513: Recent thoughts of suicide or self-harm
# 20442: Lifetime number of depressed periods
# 20447: Depression possibly related to stressful or traumatic event
# 20534: Sleeping too much
# 20488: Physical abuse
# 20487: Emotional abuse
# 20490: Sexual abuse
# 20491: Physical neglect
# 20489: Emotional neglect

# Extra: 
# 29020: Change in appetite during worst episode of depression

# the below doesn't currently work for me, so I made an extract_dep_het_vars.sh file
# run it with sbatch extract_dep_het_vars.sh
# However, doesn't work because it says I don't have permission to the folder with the new data

# create symbolic links (folder shortcuts)
ln -s /gpfs/work5/0/gusr0487/UKBAUMC/genotypes/HM3/ HM3
ln -s /gpfs/work5/0/gusr0487/UKBAUMC/genotypes/HRC/ HRC
ln -s /gpfs/work5/0/gusr0487/UKBAUMC/GRM/ GRM
ln -s /gpfs/work5/0/gusr0487/UKBAUMC/software/ software
ln -s /gpfs/work5/0/gusr0487/UKBAUMC/phenotypes/ phenotypes
ln -s /gpfs/work5/0/gusr0487/david/AMC_UKB/full_release/phenotypes/ phenotypesnew

# Activate Anaconda
export PATH="/home/anais1/anaconda2/bin:$PATH"

# New way
module load 2022
module load SciPy-bundle/2022.05-intel-2022a

# Extract phenotypes for all parts
python3 phenotypes/extract_ukbb_variables.py \
phenotypesnew/ukb673875.csv \
data/UKB_variables_dep_het_partA.in.csv \
data/UKB_variables_dep_het_partA.out.csv

python3 phenotypes/extract_ukbb_variables.py \
phenotypesnew/ukb673875.csv \
data/UKB_variables_dep_het_partB.in.csv \
data/UKB_variables_dep_het_partB.out.csv

python3 phenotypes/extract_ukbb_variables.py \
phenotypesnew/ukb673875.csv \
data/height.in.csv \
data/height.out.csv

# veg extra
python3 phenotypes/extract_ukbb_variables.py \
phenotypes/measurements.nov.2023/ukb675855.v2.csv \
UKB_variables_dep_het_veg_extra.in.csv \
UKB_variables_dep_het_veg_extra.out.csv

# SW extra
python3 phenotypes/extract_ukbb_variables.py \
phenotypes/measurements.nov.2023/ukb675855.v2.csv \
UKB_variables_dep_het_SW_extra.in.csv \
UKB_variables_dep_het_SW_extra.out.csv

# Combine different parts into one file
part1 <- fread("data/UKB/UKB_variables_dep_het_part1.out.csv")
part2 <- fread("data/UKB/UKB_variables_dep_het_part2.out.csv")
part3 <- fread("data/UKB/UKB_variables_dep_het_part3.out.csv")
part4 <- fread("data/UKB/UKB_variables_dep_het_part4.out.csv")

variables_all_dep_het <- part1 %>%
  merge(.,part2, by = "eid") %>%
  merge(.,part3, by = "eid") %>%
  merge(.,part4, by = "eid")

partA <- fread("data/UKB/UKB_variables_dep_het_partA.out.csv")
partB <- fread("data/UKB/UKB_variables_dep_het_partB.out.csv")

variables_all_dep_het <- partA %>%
  merge(.,partB, by = "eid")

# Save output (and manually delete parts in folders)
write.table(variables_all_dep_het, "data/UKB/variables_all_dep_het.txt", quote = FALSE, row.names = FALSE, sep = "\t")

## MHQ

# Extract phenotypes 
python3 phenotypes/extract_ukbb_variables.py \
phenotypesnew/ukb673875.csv \
data/extract_UKB/UKB_variables_dep_het_Joni_20413.in.csv \
data/extract_UKB/UKB_variables_dep_het_Joni_20413.out.csv

python3 phenotypes/extract_ukbb_variables.py \
phenotypes/ukb30545.v2.csv \
data/extract_UKB/UKB_variables_dep_het_Joni_extra.in.csv \
data/extract_UKB/UKB_variables_dep_het_Joni_extra.out.csv

part1 <- fread("data/UKB/Joni/UKB_variables_dep_het_Joni_part1.out.csv")
part2 <- fread("data/UKB/Joni/UKB_variables_dep_het_Joni_part2.out.csv")
part3 <- fread("data/UKB/Joni/UKB_variables_dep_het_Joni_part3b.out.csv")
part4 <- fread("data/UKB/Joni/UKB_variables_dep_het_Joni_part4.out.csv")
extra <- fread("data/UKB/Joni/UKB_variables_dep_het_Joni_extra.out.csv")

# Part 3b kept getting killed, so take that variable from other df
variables_all <- fread("data/UKB/variables_all_dep_het.txt") %>%
  select(eid,`41204-0.0`:`41204-0.209`)

variables_all_MHQ <- part1 %>%
  merge(.,part2, by = "eid") %>%
  merge(.,part3, by = "eid") %>%
  merge(.,part4, by = "eid") %>%
  merge(.,variables_all, by = "eid") %>%
  merge(.,extra, by = "eid")

header <- names(variables_all_MHQ) %>%
  str_replace("-", ".")
header2 <- paste0("f.", header)
names(variables_all_MHQ) <- header2
write.table(variables_all_MHQ, "data/UKB/Joni/MHQ_variables.txt", quote = FALSE, row.names = FALSE, sep = "\t")
