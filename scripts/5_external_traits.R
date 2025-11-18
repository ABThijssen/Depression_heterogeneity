#############################
## 5. Clean external GWAS 
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

library(data.table)
library(tidyverse)


### 1. Anxiety disorder --------------------------------------------------------


# ANX 2020 from Purves, PMID: 31748690
ANX <- fread("analyses/GWAS/external_traits/raw/META_UKBB_iPSYCH_ANGST_wNcol.sumstats")
ref<-fread("analyses/GWAS/external_traits/reference.1000G.maf.0.005.txt") %>% select(SNP, MAF) # Read un references to get MAF
ANX<-inner_join(ANX,ref,by="SNP")
ANX$Neff<-4/((2*ANX$MAF*(1-ANX$MAF))*ANX$StdErr^2) #calculate effective sample size implied by GWAS summary statistics (from https://github.com/GenomicSEM/GenomicSEM/wiki/2.1-Calculating-Sum-of-Effective-Sample-Size-and-Preparing-GWAS-Summary-Statistics)
Ncases<-31977 
Ncontrols<-82114
v<-Ncases/(Ncases+Ncontrols)
TotalNeff<-4*v*(1-v)*(Ncases+Ncontrols) #calculate total effective N to cap backed out Neff
ANX$Neff<-ifelse(ANX$Neff > 1.1*TotalNeff, 1.1*TotalNeff, ANX$Neff) #cap at 1.1 of total effective N
ANX$Neff<-ifelse(ANX$Neff < 0.5*TotalNeff, 0.5*TotalNeff, ANX$Neff) #lower limit of 0.5 of total effective N
ANX$TotalSampleSize<-NULL #remove sample size column so munge knows to use Neff column 
ANX <- ANX %>% rename(N = Neff) # Rename Neff to N for munge

# Save
fwrite(ANX, "analyses/GWAS/external_traits/ANX.sumstats_Neff.txt", quote = F, sep = "\t", row.names = F, col.names = T)


# system ("bash munge_GWAS.sh external_traits/ANX.sumstats.txt 18045.98 external_traits/ANX.LDSC")
# system ("bash h2_LDSC.sh external_traits/ANX.LDSC.sumstats.gz external_traits/ANX.h2")
# f.obs_to_liab(0.07, 0.1, 0.5)



### 2. Bipolar disorder --------------------------------------------------------


# BIP 2025 from O'Connell, PMID: 39843750
BIP <- fread("analyses/GWAS/external_traits/raw/daner_pgc4_bd_eur_no23andMe_neff75_dentrem_HRCfrq")

# Change Neff_half to Neff and rename N for munge
BIP <- BIP %>% 
  mutate(N = 2* Neff_half) %>%
  select(-c("Neff_half"))

# Save
fwrite(BIP, "analyses/GWAS/external_traits/BIP.sumstats_Neff.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 3. MDD ---------------------------------------------------------------------


# MDD 2025 from McIntosh, PMID 39814019
MDD <- fread("analyses/GWAS/external_traits/raw/pgc-mdd2025_no23andMe_eur_v3-49-24-11.tsv")

# Rename columns and rename N for munge
MDD <- MDD %>%
  rename(CHR = `#CHROM`, SNP = ID, B = BETA, P = PVAL, A1 = EA, A2 = NEA, N = NEFF) 

# Save
fwrite(MDD, "analyses/GWAS/external_traits/MDD.sumstats_Neff.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 4. SCZ ---------------------------------------------------------------------


# SCZ 2022 from Trubetskoy, PMID: 35396580
SCZ <- fread("analyses/GWAS/external_traits/raw/PGC3_SCZ_wave3.european.autosome.public.v3.vcf.tsv")

# Rename columns and rename N for munge
SCZ <- SCZ %>%
  rename(CHR = CHROM, SNP = ID, B = BETA, P = PVAL) %>%
  mutate(N = 117498.3) %>% # Neff is 58749.13, which is NeffDIV2, so real is 117498.3
  select(-c(NEFF)) 

# Save
fwrite(SCZ, "analyses/GWAS/external_traits/SCZ.sumstats_Neff.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 5. CT ----------------------------------------------------------------------


# Childhood trauma 2020, from Dalvie, PMID: 32066696
CT <- fread("analyses/GWAS/external_traits/raw/Freeze2_CT1_eur_samplesize_info_frq_ordinal_AND_linear_maf5_MAF_FILTER1.tbl")

# Rename and add N
CT <- CT %>%
  rename(SNP = MarkerName, A1 = Allele1, A2 = Allele2) %>%
  select(-c("Weight")) %>%
  mutate(N = 151001) # From manuscript

# Save
fwrite(CT, "analyses/GWAS/external_traits/CT.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 6. BMI ---------------------------------------------------------------------


# BMI 2019, from Yenco et al, PMID: 30124842
BMI <- fread("analyses/GWAS/external_traits/raw/Meta-analysis_Locke_et_al+UKBiobank_2018_UPDATED.txt")

# Rename
BMI <- BMI %>% rename(A1 = Tested_Allele, A2 = Other_Allele)

# Save
fwrite(BMI, "analyses/GWAS/external_traits/BMI.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 7. Educational attainment --------------------------------------------------


# EA 2022 (EA4), from Okbay, PMID: 35361970
EA <- fread("analyses/GWAS/external_traits/raw/EA4_additive_excl_23andMe.txt")

# Rename and add N
EA <- EA %>% 
  rename(SNP = rsID, A1 = Effect_allele, A2 = Other_allele) %>%
  mutate(N = 765283) # N from paper: 324162 EA3, 441121 new UKB EA coding (2272216 from 23andMe is not counted) = 765283

# Save
fwrite(EA, "analyses/GWAS/external_traits/EA.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 8. Wellbeing ---------------------------------------------------------------


# Wellbeing 2019, from Baselmans, PMID: 30643256
WB <- fread("analyses/GWAS/external_traits/raw/N_GWAMA_WBspectrum_no23andME.txt_04072019.txt")

# Rename
WB <- WB %>% 
  select(-c(Z, SNP)) %>% rename(SNP = MarkerName)

# Save
fwrite(WB, "analyses/GWAS/external_traits/WB.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)


### 9. Neuroticism -------------------------------------------------------------


# Neuroticism 2018, from Nagel, PMID: 29942085
Neuroticism <- fread("analyses/GWAS/external_traits/raw/sumstats_neuroticism_ctg_format.txt") 

# Rename
Neuroticism <- Neuroticism %>% 
  select(-c(SNP)) %>% rename(SNP = RSID)

# Save
fwrite(Neuroticism, "analyses/GWAS/external_traits/Neuroticism.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)



### 10. Internalizing Factor ---------------------------------------------------
# N_hat formula: https://github.com/GenomicSEM/GenomicSEM/wiki/4.-Common-Factor-GWAS

INT_factor <- fread("analyses/GWAS/external_traits/raw/Internalizing_Factor.dat")
INT_factor2 <-subset(INT_factor, INT_factor$MAF <= .4 & INT_factor$MAF >= .1)
N_hat_INT <- mean(1/((2*INT_factor2$MAF*(1-INT_factor2$MAF))*INT_factor2$SE^2))
INT_factor <- INT_factor %>% 
  rename(Z = Z_Estimate, 
         P = Pval_Estimate) %>%
  mutate(N = N_hat_INT)

# Save
fwrite(INT_factor, "analyses/GWAS/external_traits/INT_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)


### 11. SUD Factpr -------------------------------------------------------------

SUD_factor <- fread("analyses/GWAS/external_traits/raw/SUD_Factor.dat")
SUD_factor2 <-subset(SUD_factor, SUD_factor$MAF <= .4 & SUD_factor$MAF >= .1)
N_hat_SUD<-mean(1/((2*SUD_factor2$MAF*(1-SUD_factor2$MAF))*SUD_factor2$SE^2))
SUD_factor <- SUD_factor %>% 
  rename(Z = Z_Estimate, P = Pval_Estimate) %>%
  mutate(N = N_hat_SUD)

# Save
fwrite(SUD_factor, "analyses/GWAS/external_traits/SUD_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)


### 12. NEURO Factor -----------------------------------------------------------

NEURO_factor <- fread("analyses/GWAS/external_traits/raw/Neurodevelopmental_Factor.dat")
NEURO_factor2 <- subset(NEURO_factor, NEURO_factor$MAF <= .4 & NEURO_factor$MAF >= .1)
N_hat_NEURO<-mean(1/((2*NEURO_factor2$MAF*(1-NEURO_factor2$MAF))*NEURO_factor2$SE^2))
NEURO_factor <- NEURO_factor %>% 
  rename(Z = Z_Estimate, P = Pval_Estimate) %>%
  mutate(N = N_hat_NEURO)

# Save
fwrite(NEURO_factor, "analyses/GWAS/external_traits/NEURO_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)

### 13. Thought disorders Factor -----------------------------------------------

TD_factor <- fread("analyses/GWAS/external_traits/raw/ThoughtDisorders_Factor.dat")
TD_factor2 <- subset(TD_factor, TD_factor$MAF <= .4 & TD_factor$MAF >= .1)
N_hat_TD<-mean(1/((2*TD_factor2$MAF*(1-TD_factor2$MAF))*TD_factor2$SE^2))
TD_factor <- TD_factor %>% 
  rename(Z = Z_Estimate, P = Pval_Estimate) %>%
  mutate(N = N_hat_TD)

# Save
fwrite(TD_factor, "analyses/GWAS/external_traits/TD_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)


### 14. Compulsive Factor ------------------------------------------------------


COMP_factor <- fread("analyses/GWAS/external_traits/raw/Compulsive_Factor.dat")
COMP_factor2 <- subset(COMP_factor, COMP_factor$MAF <= .4 & COMP_factor$MAF >= .1)
N_hat_COMP<-mean(1/((2*COMP_factor2$MAF*(1-COMP_factor2$MAF))*COMP_factor2$SE^2))
COMP_factor <- COMP_factor %>% 
  rename(Z = Z_Estimate, P = Pval_Estimate) %>%
  mutate(N = N_hat_COMP)

# Save
fwrite(COMP_factor, "analyses/GWAS/external_traits/COMP_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)


### 15. Hierarchical Factor ----------------------------------------------------

HIER_factor <- fread("analyses/GWAS/external_traits/raw/Hierarchical_Factor.dat")
HIER_factor2 <- subset(HIER_factor, HIER_factor$MAF <= .4 & HIER_factor$MAF >= .1)
N_hat_HIER<-mean(1/((2*HIER_factor2$MAF*(1-HIER_factor2$MAF))*HIER_factor2$SE^2))
HIER_factor <- HIER_factor %>% 
  rename(Z = Z_Estimate, P = Pval_Estimate) %>%
  mutate(N = N_hat_HIER)

# Save
fwrite(HIER_factor, "analyses/GWAS/external_traits/HIER_factor.sumstats.txt", quote = F, sep = "\t", row.names = F, col.names = T)








