#############################
## 9. Pheno-geno correlations
## Script for GDVIS paper
## Created by: AB Thijssen
#############################


## Libraries
library(dplyr)
library(data.table)
library(corrplot)
library(psych)
library(tidyr)
library(tibble)
library(vcmeta)
library(polycor)
library(reshape2)
library(ggcorplot)


# 1. Make phenotypic correlation matrices --------------------------------------


# Read in the dichotomous subgroups
subgroups <- fread("complete/data/UKB/UKB/subgroups_GWAS_MHQ.txt") 
SW <- fread("complete/data/UKB/UKB/subgroups_subsub_rels_MHQ_SW.txt") 
subgroups <- merge(subgroups, SW, by = c("IID", "FID"))  

# Clean data
subgroups <- subgroups %>%
filter(Depressed.Ever == 1) %>%
  select(contains("ssMHQ")) %>%
  rename( `Sleep or weight increase` = ssMHQ_SW,
         `Comorbid anxiety` = ssMHQ_com_anx,
         Suicidality = ssMHQ_suicidality,
         `Early onset` = ssMHQ_onset_early,
         `Childhood trauma` = ssMHQ_CT,
         `Recurrence` = ssMHQ_recurrent,
         `Severity` = ssMHQ_severity)
  
# # Pearson correlations (same as phi, which is used for correlations between binary variables) (phi(table(subgroups$suicidality, subgroups$`Comorbid anxiety`)))
# cor_pearson = cor(subgroups,use='pairwise.complete.obs',method = "pearson")
# ordered_names <- sort(rownames(cor_pearson))  # Sort row names alphabetically
# cor_pearson <- cor_pearson[ordered_names, ordered_names]  # Reorder matrix
# corrplot(cor_pearson, method = 'number') # Plot
# 
# # Spearman correlations (same as pearson due to the binary nature)
# cor_spearman = cor(subgroups,use='pairwise.complete.obs',method = "spearman")
# ordered_names <- sort(rownames(cor_spearman))  # Sort row names alphabetically
# cor_spearman <- cor_spearman[ordered_names, ordered_names]  # Reorder matrix
# corrplot(cor_spearman, method = 'number') # Plot

# Pearson correlations with different package to get se's
out_hetcor <- hetcor(subgroups, ML = TRUE)
cor_pearson <- out_hetcor$correlations
se_pearson <- out_hetcor$std.errors
ordered_names <- sort(rownames(cor_pearson))  # Sort row names alphabetically
cor_pearson <- cor_pearson[ordered_names, ordered_names]  # Reorder matrix
se_pearson <- se_pearson[ordered_names, ordered_names]  # Reorder matrix
corrplot(cor_pearson, method = 'number') # Plot

# Tetra correlations
tetra_matrix = tetrachoric(subgroups)[1]$rho # Make pheno matrix
tetra_matrix <- tetra_matrix[order(rownames(tetra_matrix)), order(colnames(tetra_matrix))] # Order alphabetically
corrplot(tetra_matrix, method = 'number') # Make the corplot



### 2. Make genetic correlation matrices ---------------------------------------

# Read in the rg data
rg_subgroups <- fread("analyses/rg_data.txt") %>%
  filter(analysis_p1 == "subsub" & analysis_p2 == "subsub",
         rels_p1 == "rels" & rels_p2 == "rels",
         MHQ_p1 == 1 & MHQ_p2 == 1,
         !grepl("veg", subgroup_p1),
         !grepl("veg", subgroup_p2)) %>%
  select(subgroup_p1,subgroup_p2,rg)

# Read in the se data
rg_se_subgroups <- fread("analyses/rg_data.txt") %>%
  filter(analysis_p1 == "subsub" & analysis_p2 == "subsub",
         rels_p1 == "rels" & rels_p2 == "rels",
         MHQ_p1 == 1 & MHQ_p2 == 1,
         !grepl("veg", subgroup_p1),
         !grepl("veg", subgroup_p2)) %>%
  select(subgroup_p1,subgroup_p2,rg_se)

# Get the subtype names
subgroup_names <- rg_subgroups %>% 
  pull(subgroup_p1) %>% 
  unique() %>% 
  c()

# Extract unique subgroup names and prepare a matrix
rg_matrix <- matrix(NA, nrow = length(subgroup_names), ncol = length(subgroup_names))
rownames(rg_matrix) <- subgroup_names
colnames(rg_matrix) <- subgroup_names
se_matrix <- matrix(NA, nrow = length(subgroup_names), ncol = length(subgroup_names))
rownames(se_matrix) <- subgroup_names
colnames(se_matrix) <- subgroup_names

# Populate the rg matrix with correlation values
for(i in 1:nrow(rg_subgroups)) {
  row <- match(rg_subgroups$subgroup_p1[i], subgroup_names)
  col <- match(rg_subgroups$subgroup_p2[i], subgroup_names)
  rg_matrix[row, col] <- rg_subgroups$rg[i]
  rg_matrix[col, row] <- rg_subgroups$rg[i] }# Assuming symmetry

# Populate the sematrix with correlation values
for(i in 1:nrow(rg_se_subgroups)) {
  row <- match(rg_se_subgroups$subgroup_p1[i], subgroup_names)
  col <- match(rg_se_subgroups$subgroup_p2[i], subgroup_names)
  se_matrix[row, col] <- rg_se_subgroups$rg_se[i]
  se_matrix[col, row] <- rg_se_subgroups$rg_se[i] }# Assuming symmetry

# Replace values greater than 1 with 1.00
rg_matrix <- pmin(rg_matrix, 1.00)

# Create name mapping
name_mapping <- c("SW.yes_SW.no" = "Sleep or weight increase",
                  "anx.yes_anx.no" = "Comorbid anxiety",
                  "onset.early.yes_onset.early.no" = "Early onset",
                  "suicidality.yes_suicidality.no" = "Suicidality",
                  "severity.yes_severity.no" = "Severity",
                  "CT.yes_CT.no" = "Childhood trauma",
                  "recurrence.yes_recurrence.no" = "Recurrence")

# Rename matrix rows and columns
rownames(rg_matrix) <- name_mapping[rownames(rg_matrix)]
colnames(rg_matrix) <- name_mapping[colnames(rg_matrix)]
rownames(se_matrix) <- name_mapping[rownames(se_matrix)]
colnames(se_matrix) <- name_mapping[colnames(se_matrix)]

# Order alphabetically
rg_matrix <- rg_matrix[order(rownames(rg_matrix)), order(colnames(rg_matrix))]
se_matrix <- se_matrix[order(rownames(se_matrix)), order(colnames(se_matrix))]

# Make initial plot
corrplot(rg_matrix, method = 'number', tl.cex = 0.8, cl.pos = "n")  # cl.pos = "n" hides legend



### 3. Create combined ggplot --------------------------------------------------


# Convert matrices to data frame 
geno_df <- reshape2::melt(rg_matrix) %>% rename(cor_geno = value)
geno_se_df <- reshape2::melt(se_matrix) %>% rename(cor_se_geno = value)
geno_df <- merge(geno_df, geno_se_df, by = c("Var1", "Var2")) 
pheno_df <- reshape2::melt(cor_pearson) %>% rename(cor_pheno = value)
pheno_se_df <- reshape2::melt(se_pearson) %>% rename(cor_se_pheno = value)
pheno_df <- merge(pheno_df, pheno_se_df, by = c("Var1", "Var2"))

# Merge pheno and geno into a single dataframe and create labels
combined_df_pearson <- full_join(geno_df, pheno_df, by = c("Var1", "Var2")) %>%
  mutate(label_rg = paste0(formatC(cor_geno, format = "f", digits = 2), "\n(SE=", formatC(cor_se_geno, format = "f", digits = 2), ")")) %>%
  mutate(label_pheno = paste0(formatC(cor_pheno, format = "f", digits = 2), "\n(SE=", formatC(cor_se_pheno, format = "f", digits = 2), ")"))

# Create an index number for each subtype so that the triangle can be populated
subgroup_index <- setNames(seq_along(sort(names(subgroups))),names(subgroups))

# Add index to df
combined_df_pearson <- combined_df_pearson %>%
  mutate(i = subgroup_index[Var1],
         j = subgroup_index[Var2])

# Every entry appears twice, so can use numerical comparison for triangle assignment
# Ggplot will later just automatically plot e.g. suicidality-severity to the upper triangle and severit-suicidality as lower 
combined_df_pearson <- combined_df_pearson %>%
  mutate(Correlation = ifelse(i > j, cor_geno, cor_pheno),
         Label = ifelse(i > j, label_rg, label_pheno)) %>%
  mutate(Label = ifelse(i == j, 1, Label))

# Reverse order to have diagonal go from top left to bottom right
combined_df_pearson$Var1 <- factor(combined_df_pearson$Var1, levels = rev(unique(combined_df_pearson$Var1)))

# Make the ggplot
ggplot(combined_df_pearson, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile() +  
  geom_text(aes(label = Label), size = 4, show.legend = FALSE) +  # Ensure text is not in the legend
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0) + 
  scale_x_discrete(position = "top") +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 0, vjust = -0.2, size = 12),  
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(vjust = 35),
        panel.grid = element_blank()) +
  labs(x = NULL, y = NULL, fill = "Correlation") 



### 4. Make the tetra matric ---------------------------------------------------


# Convert tetra matrix to data frame 
tetra_df <- reshape2::melt(tetra_matrix) %>% rename(cor_pheno = value) 

# Merge tetra and geno into a single dataframe and create labels
combined_df_tetra <- full_join(geno_df, tetra_df, by = c("Var1", "Var2")) %>%
  mutate(label_rg = paste0(formatC(cor_geno, format = "f", digits = 2), "\n(SE=", formatC(cor_se_geno, format = "f", digits = 2), ")")) %>%
  mutate(label_pheno = formatC(cor_pheno, format = "f", digits = 2))

# Add index to df
combined_df_tetra <- combined_df_tetra %>%
  mutate(i = subgroup_index[Var1],
         j = subgroup_index[Var2])

# Every entry appears twice, so can use numerical comparison for triangle assignment
# Ggplot will later just automatically plot e.g. suicidality-severity to the upper triangle and severity-suicidality as lower 
combined_df_tetra <- combined_df_tetra %>%
  mutate(Correlation = ifelse(i > j, cor_geno, cor_pheno),
         Label = ifelse(i > j, label_rg, label_pheno)) %>%
  mutate(Label = ifelse(i == j, 1, Label))

# Reverse order to have diagonal go from top left to bottom right
combined_df_tetra$Var1 <- factor(combined_df_tetra$Var1, levels = rev(unique(combined_df_tetra$Var1)))

# Make the ggplot
ggplot(combined_df_tetra, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile() +  
  geom_text(aes(label = Label), size = 4, show.legend = FALSE) +  # Ensure text is not in the legend
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0) + 
  scale_x_discrete(position = "top") +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 0, vjust = -0.2, size = 12),  
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(vjust = 35),
        panel.grid = element_blank()) +
  labs(x = NULL, y = NULL, fill = "Correlation") 
