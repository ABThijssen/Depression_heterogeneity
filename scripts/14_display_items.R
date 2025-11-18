#############################
## 14. Create display items
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

library(data.table)
library(tidyverse)
library(flextable)
library(officer)
library(scales)
library(openxlsx)



## Figure 1. [ppt] ------------------------


## Figure 2. [ppt] ------------------------


## Table 1. 2D Input + double checks --------------

# Read in the parameters in lists
parameter_files <- list.files(path = "analyses/GDVIS/2D/MHQ", pattern = "2D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files)) {
  load(parameter_files[i])
  triangle.output.combined.temp <- list2DF(triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp) }

# Round everything to three decimals
triangle.output.combined <- triangle.output.combined %>% mutate_if(is.numeric, ~ formatC(., digits = 3, format = 'f'))

# Double check table
triangle.dubbelchecks <- triangle.output.combined %>%
  mutate(LDSC_h2_sub1.sub2 = paste0(optional_LDSC_h2_sub1.sub2, " (", optional_LDSC_h2_se_sub1.sub2, ")"),
         LDSC_h2_allcases.con = paste0(optional_LDSC_h2_allcases.con, " (", optional_LDSC_h2_se_allcases.con, ")"),
         LDSC_rg_sub1.con_sub1.sub2 = paste0(optional_LDSC_rg_sub1.con_sub1.sub2, " (", optional_LDSC_rg_se_sub1.con_sub1.sub2,  ")"),
         LDSC_rg_sub2.con_sub1.sub2 = paste0(optional_LDSC_rg_sub2.con_sub1.sub2, " (", optional_LDSC_rg_se_sub2.con_sub1.sub2,  ")"),
         LDSC_rg_allcases.con_sub1.con = paste0(optional_LDSC_rg_allcases.con_sub1.con," (", optional_LDSC_rg_se_allcases.con_sub1.con,")" ),
         LDSC_rg_allcases.con_sub2.con = paste0(optional_LDSC_rg_allcases.con_sub2.con," (", optional_LDSC_rg_se_allcases.con_sub2.con,")" )) %>%
  select("filename",
         "LDSC_h2_sub1.sub2", "h2_sub1.sub2", "check1_difference_h2_sub1.sub2_and_optional_LDSC_h2_sub1.sub2", "check1.propSE", 
         "LDSC_h2_allcases.con", "h2_allcases.con" , "check2_difference_h2_allcases.con_and_optional_LDSC_h2_allcases.con", "check2.propSE" ,
         "LDSC_rg_sub1.con_sub1.sub2","rg_sub1.con_sub1.sub2" , "check3a_difference_rg_sub1.con_sub1.sub2_and_optional_LDSC_rg_sub1.con_sub1.sub2", "check3a.propSE", 
         "LDSC_rg_sub2.con_sub1.sub2", "rg_sub2.con_sub1.sub2" , "check3b_difference_rg_sub2.con_sub1.sub2_and_optional_LDSC_rg_sub2.con_sub1.sub2", "check3b.propSE",
         "LDSC_rg_allcases.con_sub1.con", "rg_allcases.con_sub1.con", "check4a_difference_rg_sub1.con_allcases.con_and_optional_LDSC_rg_sub1.con_allcases.con", "check4a.propSE",
         "LDSC_rg_allcases.con_sub2.con", "rg_allcases.con_sub2.con", "check4b_difference_rg_sub2.con_allcases.con_and_optional_LDSC_rg_sub2.con_allcases.con", "check4b.propSE") %>%
  rename(Subgroup = filename) %>%
  filter(Subgroup != "Sleep and weight increase") %>%
  mutate(Subgroup = ifelse(Subgroup == "Severity", "High severity", Subgroup))

# Make the table
table.2D.dubbelchecks <- triangle.dubbelchecks %>%
  flextable() %>%
  delete_part(part = "header") %>%
  add_header_row(values = c("Subtype: with (sub1)-without(sub2)",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta", "delta / SE",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta","delta / SE",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta","delta / SE",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta","delta / SE",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta","delta / SE",
                            "LDSC estimated (SE)", "GDVIS-derived", "Delta","delta / SE")) %>%
  add_header_row(values = c("", 
                            "", "h2 sub1.sub2", "", "", 
                            "", "h2 allcases.con", "","", 
                            "", "rg sub1.con sub1.sub2", "", "", 
                            "", "rg sub2.con sub1.sub2", "", "", 
                            "", "rg allcases.con sub1.con", "", "", 
                            "", "rg allcases.con sub2.con", "","")) %>% 
  hline(i = 1, part = "header", border = fp_border(color = "black")) %>%
  hline(i = 2, part = "header", border = fp_border(color = "black")) %>%
  vline(j = c(1, 5, 9, 13, 17, 21, 25), border = fp_border(color = "black")) %>%
  align(align = "center", part = "all") %>%
  bold(i = c(1,2), part = "header") %>%
  autofit() 


table.2D.dubbelchecks
table.2D.dubbelchecks_excel <- table.2D.dubbelchecks$body$dataset
write.xlsx(table.2D.dubbelchecks_excel, "display_items/Table_1_output_part.xlsx")

# Get average and range
delta_h2 <- triangle.output.combined %>%
  select(check1_difference_h2_sub1.sub2_and_optional_LDSC_h2_sub1.sub2, check2_difference_h2_allcases.con_and_optional_LDSC_h2_allcases.con) %>%
  pivot_longer(cols = everything(), values_to = "value") %>%
  select(-"name") %>%
  mutate(value = as.numeric(value)) %>%
  mutate(value = abs(value))
delta_h2_mean_range <- delta_h2 %>% 
  summarize(mean = mean(value),
            max = max(value),
            min = min(value)  )

delta_rg <- triangle.output.combined %>%
  select(check3a_difference_rg_sub1.con_sub1.sub2_and_optional_LDSC_rg_sub1.con_sub1.sub2,
         check3b_difference_rg_sub2.con_sub1.sub2_and_optional_LDSC_rg_sub2.con_sub1.sub2,
         check4a_difference_rg_sub1.con_allcases.con_and_optional_LDSC_rg_sub1.con_allcases.con,
         check4b_difference_rg_sub2.con_allcases.con_and_optional_LDSC_rg_sub2.con_allcases.con) %>%
  pivot_longer(cols = everything(), values_to = "value") %>%
  select(-"name") %>%
  mutate(value = as.numeric(value)) %>%
  mutate(value = abs(value))
delta_rg_mean_range <- delta_rg %>% 
  summarize(mean = mean(value),
            max = max(value),
            min = min(value)  )

# Input dubbelcheck table 
triangle.input <- triangle.output.combined %>%
  mutate(LDSC_h2_sub1.con = paste0(h2_sub1.con, " (", h2_se_sub1.con, ")"),
         LDSC_h2_sub2.con = paste0(h2_sub2.con, " (", h2_se_sub2.con, ")"),
         LDSC_rg_sub1.con_sub2.con = paste0(rg_sub1.con_sub2.con, " (", rg_se_sub1.con_sub2.con,  ")"),
         pop.prev_case = 0.16,
         prop.with = round(as.numeric(N_sub1) / (as.numeric(N_sub1) + as.numeric(N_sub2)),2)) %>%
  select("filename","LDSC_h2_sub1.con","LDSC_h2_sub2.con", "LDSC_rg_sub1.con_sub2.con", "pop.prev_case", "prop.with" ) %>%
  rename(Subgroup = filename) %>%
  filter(Subgroup != "Sleep and weight increase")
table.2D.input <- triangle.input %>%
  flextable() %>%
  autofit() 

table.2D.input_excel <- table.2D.input$body$dataset
write.xlsx(table.2D.input_excel, "display_items/Table_1_input_part.xlsx")




## Figure 3. 7 2D plots ----------------------------


source("C:/Users/P085279/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/R/GDVIS_plot_2D.R")
library(gridExtra)
library(grid)

# Read in the parameters in lists
parameter_files <- list.files(path = paste0("analyses/GDVIS/2D/MHQ"),    pattern = "2D.triangle_parameters", full.names = T)

# Use function to plot 2D triangles and save them in the plots object (Note that they are also saved as individual figures through the function)
plots2D <- lapply(parameter_files, GDVIS_plot_2D, x_lower = -0.35, x_upper = 0.35, y_lower = -0.15, y_upper = 0.45) 

# Arrange the plots in a grid 
grid_layout <- do.call(grid.arrange, c(plots2D, ncol = 2, nrow = 4))

# Save the combined plots file
ggsave(paste0("display_items/Figure_3_2D_plots.png"), grid_layout, width = 13, height = 21, dpi = 300)   


## Figure 4. 3D sub-ext check ----------------------------


# Read in the parameters in lists
parameter_files_3D <- list.files(path = "analyses/GDVIS/3D/MHQ", pattern = "3D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files_3D)) {
  print(i)
  load(parameter_files_3D[i])
  triangle.output.combined.temp <- list2DF(triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp)}


# Make the corplot
triangle.output.combined <- triangle.output.combined %>%
  mutate(Subtype = filename)
ggplot(data = triangle.output.combined, aes(x = rg_sub1.sub2_ext, y = optional_LDSC_rg_sub1.sub2_ext)) +
  geom_abline(slope = 1, intercept = 0, linetype = "solid", color = "gray") +
  geom_errorbar(aes(ymin = optional_LDSC_rg_sub1.sub2_ext - optional_LDSC_rg_se_sub1.sub2_ext,ymax = optional_LDSC_rg_sub1.sub2_ext + optional_LDSC_rg_se_sub1.sub2_ext), width = 0.02, linewidth = 0.15, color = "gray") +
  geom_point(aes(color = Subtype), stat = "identity", size = 1.5) +
  coord_cartesian(xlim = c(-1,1), ylim = c(-1,1), expand = T) +
  theme(panel.background = element_rect(fill = "white")) +
  theme(strip.background=element_rect(fill="white")) +
  theme(panel.grid.major=element_blank()) +
  theme(panel.grid.minor=element_blank()) +
  theme(legend.key = element_rect(fill = "white")) +
  labs(x = "\nGDVIS-derived rg value of {sub1 vs sub2} vs {external trait}", y = "LDSC-estimated rg value of {sub1 vs sub2} vs {external trait}\n") +
  theme(axis.title.x = element_text(size =10)) +
  theme(axis.title.y = element_text(size =10)) +
  theme(axis.text=element_text(size=11)) +
  theme(strip.text = element_text(size = 11)) +
  theme(strip.text.y.right = element_text(angle = 0)) +
  theme(axis.ticks.y.left = element_blank()) +
  scale_color_brewer(palette = "Dark2") + # Other options: "Dark2", "Paired", "Pastel1", etc.
  theme(
    legend.position = c(0.05, 0.95),          # relative coordinates inside plot
    legend.justification = c(0, 1))           # align legend's top-left corner

ggsave(plot = last_plot(), file = "display_items/Figure_4_subsub_ext.png", height = 5.5, width = 6,dpi = 300)


## Figure 5. Heatmap of subtypes with ext -------------------------------------------



# Read in the parameters in lists
parameter_files_3D <- list.files(path = "analyses/GDVIS/3D/MHQ", pattern = "3D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files_3D)) {
  print(i)
  load(parameter_files_3D[i])
  triangle.output.combined.temp <- list2DF(triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp)}

# There is no output for triangles that are not possible, however do want to show the input, so add that
rg_data <- fread("analyses/rg_data.txt") %>%
  filter(MHQ_p1 == 1, rels_p1 == "rels") 

CT_CT_rg_sub1.con_ext <- rg_data %>% filter(subgroup_p2 == "CT", subgroup_p1 == "CT.yes_controls") %>% select(rg) %>% pull()
# cap to 1
CT_CT_rg_sub1.con_ext <- 1
CT_CT_rg_sub2.con_ext <- rg_data %>% filter(subgroup_p2 == "CT", subgroup_p1 == "CT.no_controls") %>% select(rg) %>% pull()
CT_sev_rg_sub1.con_ext <- rg_data %>% filter(subgroup_p2 == "CT", subgroup_p1 == "severity.yes_controls") %>% select(rg) %>% pull()
CT_sev_rg_sub2.con_ext <- rg_data %>% filter(subgroup_p2 == "CT", subgroup_p1 == "severity.no_controls") %>% select(rg) %>% pull()

## Make heatmap
triangle.heatmap.long1 <- triangle.output.combined %>%
  select(filename, rg_sub1.con_ext,rg_sub2.con_ext, rg_sub1.sub2_ext, rg_allcases.con_ext, name_ext) %>%
  mutate(name_ext = case_when(
    name_ext == "ANX" ~ "Anxiety disorder",
    name_ext == "BIP" ~ "Bipolar disorder",
    name_ext == "BMI" ~ "Body mass index",
    name_ext == "COMP_factor" ~ "Compulsive factor",
    name_ext == "CT" ~ "Childhood trauma",
    name_ext == "EA" ~ "Educational attainment",
    name_ext == "HIER_factor" ~ "Hierarchical factor",
    name_ext == "INT_factor" ~ "Internalizing factor",
    name_ext == "MDD" ~ "Major depressive disorder",
    name_ext == "NEURO_factor" ~ "Neurodevelopmental factor",
    name_ext == "SCZ" ~ "Schizophrenia",
    name_ext == "SUD_factor" ~ "Substance use disorder factor",
    name_ext == "TD_factor" ~ "Thought disorders factor",
    name_ext == "WB" ~ "Wellbeing",
    TRUE ~ name_ext)) 
triangle.heatmap.wide <- triangle.heatmap.long1 %>%
  pivot_wider(names_from = filename,
              values_from = c(rg_sub1.con_ext, rg_sub2.con_ext, rg_sub1.sub2_ext, rg_allcases.con_ext),
              names_glue = "{filename}_{.value}") %>%
  rename("X All MDD cases rg_allcases.con_ext" = "Comorbid anxiety_rg_allcases.con_ext") %>%
  select("name_ext",
         "Childhood Trauma_rg_sub1.con_ext", "Childhood Trauma_rg_sub2.con_ext", "Childhood Trauma_rg_sub1.sub2_ext",
         "Comorbid anxiety_rg_sub1.con_ext", "Comorbid anxiety_rg_sub2.con_ext", "Comorbid anxiety_rg_sub1.sub2_ext",
         "Early onset_rg_sub1.con_ext", "Early onset_rg_sub2.con_ext", "Early onset_rg_sub1.sub2_ext",
         "Severity_rg_sub1.con_ext", "Severity_rg_sub2.con_ext", "Severity_rg_sub1.sub2_ext",
         "Sleep or weight increase_rg_sub1.con_ext", "Sleep or weight increase_rg_sub2.con_ext", "Sleep or weight increase_rg_sub1.sub2_ext",
         "Suicidality_rg_sub1.con_ext", "Suicidality_rg_sub2.con_ext", "Suicidality_rg_sub1.sub2_ext",
         "X All MDD cases rg_allcases.con_ext") 

desired_order <- c(
  "Childhood Trauma_rg_sub1.con_ext", "Childhood Trauma_rg_sub2.con_ext", "Childhood Trauma_rg_sub1.sub2_ext",
  "Comorbid anxiety_rg_sub1.con_ext", "Comorbid anxiety_rg_sub2.con_ext", "Comorbid anxiety_rg_sub1.sub2_ext",
  "Early onset_rg_sub1.con_ext", "Early onset_rg_sub2.con_ext", "Early onset_rg_sub1.sub2_ext",
  "Severity_rg_sub1.con_ext", "Severity_rg_sub2.con_ext", "Severity_rg_sub1.sub2_ext",
  "Sleep or weight increase_rg_sub1.con_ext", "Sleep or weight increase_rg_sub2.con_ext", "Sleep or weight increase_rg_sub1.sub2_ext",
  "Suicidality_rg_sub1.con_ext", "Suicidality_rg_sub2.con_ext", "Suicidality_rg_sub1.sub2_ext",
  "X All MDD cases rg_allcases.con_ext")

# Make sure to preserve `name_ext` and reorder other columns
triangle.heatmap.wide <- triangle.heatmap.wide[, c("name_ext", desired_order)]

triangle.heatmap.long <- triangle.heatmap.wide %>%
  pivot_longer(cols = -name_ext, 
               names_to = "Subtype_ext_combination", 
               values_to = "rg")

# Add missing data
triangle.heatmap.long <- triangle.heatmap.long %>%
  mutate(rg = case_when(
    Subtype_ext_combination == "Childhood Trauma_rg_sub1.con_ext" & name_ext == "Childhood trauma" ~ CT_CT_rg_sub1.con_ext,
    Subtype_ext_combination == "Childhood Trauma_rg_sub2.con_ext" & name_ext == "Childhood trauma" ~ CT_CT_rg_sub2.con_ext,
    Subtype_ext_combination == "Severity_rg_sub1.con_ext" & name_ext == "Childhood trauma" ~ CT_sev_rg_sub1.con_ext,
    Subtype_ext_combination == "Severity_rg_sub2.con_ext" & name_ext == "Childhood trauma" ~ CT_sev_rg_sub2.con_ext,
    TRUE ~ rg  ))

# Change ext trait labels
ext_order <- c("Anxiety disorder", "Bipolar disorder", "Major depressive disorder", "Schizophrenia", "Childhood trauma", "Body mass index", "Educational attainment", "Wellbeing", "Neuroticism", "Compulsive factor","Internalizing factor", "Neurodevelopmental factor", "Substance use disorder factor", "Thought disorders factor", "Hierarchical factor")
triangle.heatmap.long$name_ext <- factor(triangle.heatmap.long$name_ext, levels = rev(ext_order))  # reversed for top-down 

# Change subtype labels that will be used for the facet grid
triangle.heatmap.long <- triangle.heatmap.long %>%
  mutate(SubtypeGroup = str_extract(Subtype_ext_combination, "^[^_]+(?: [^_]+)*")) 
triangle.heatmap.long$Subtype_ext_combination <- factor(triangle.heatmap.long$Subtype_ext_combination,levels = desired_order )

# Change x-axis labels
repeating_labels <- rep(c("sub1.cases(with)_con", "sub2.cases(without)_con", "sub1.cases(with)_sub2.cases(without)"), times = 6)  
repeating_labels <- c(repeating_labels, "all.cases_con")
levels(triangle.heatmap.long$Subtype_ext_combination) <- repeating_labels

# Make the heatmap
ggplot(triangle.heatmap.long, aes(x = Subtype_ext_combination, y = name_ext, fill = rg)) +
  geom_tile(color = "white") +
  facet_grid(. ~ SubtypeGroup, scales = "free_x", space = "free_x",
             labeller = labeller(SubtypeGroup = c("X All MDD cases rg" = "All cases",
                                                  "Childhood Trauma" = "Childhood trauma",
                                                  "Comorbid anxiety" = "Comorbid anxiety",
                                                  "Early onset" = "Early onset",
                                                  "Severity" = "Severity",
                                                  "Sleep or weight increase" = "Sleep or weight increase",
                                                  "Suicidality" = "Suicidality"))) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0, na.value = "grey90") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.spacing.x = unit(0.1, "lines"),  # controls spacing between groups
    strip.background = element_blank(),
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "white", colour = NA), 
    plot.background  = element_rect(fill = "white", colour = NA)     ) +
  geom_text(
    aes(label = ifelse(is.na(rg), "-", formatC(rg, format = "f", digits = 2))),
    size = 3,
    color = "black"
  ) +
  labs(x = NULL, y = NULL)

ggsave(plot = last_plot(), file = "display_items/Figure_5_heatmap.png", height = 7, width = 12, dpi = 300)



## Figure 6. [ppt] -----------------



## Figure 7. 2D.2D sub sub check -----------------------------------------------


# Read in the parameters
parameter_files_2D.2D <- list.files(path = "analyses/GDVIS/2D_2D", pattern = "2D_2D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files_2D.2D)) {
  load(parameter_files_2D.2D[i])
  triangle.output.combined.temp <- list2DF(double.triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp)}

# Select needed data
triangle.2D_2D.dubbelchecks.plot <- triangle.output.combined %>%
  select(triangle1.filename, triangle2.filename,rg_triangle1.sub1.sub2_triangle2.sub1.sub2, rg_se_triangle1.sub1.sub2_triangle2.sub1.sub2, rg_rsub1.rsub2_sub1.sub2) %>%
  mutate(Subtypes = paste0(triangle1.filename, " vs. ", triangle2.filename))

# Make the plot
ggplot(data = triangle.2D_2D.dubbelchecks.plot, aes(x = rg_rsub1.rsub2_sub1.sub2, y = rg_triangle1.sub1.sub2_triangle2.sub1.sub2)) +
  geom_abline(slope = 1, intercept = 0, linetype = "solid", color = "gray") +
  geom_errorbar(aes(ymin = rg_triangle1.sub1.sub2_triangle2.sub1.sub2 - rg_se_triangle1.sub1.sub2_triangle2.sub1.sub2,ymax = rg_triangle1.sub1.sub2_triangle2.sub1.sub2 + rg_se_triangle1.sub1.sub2_triangle2.sub1.sub2), width = 0.02, linewidth = 0.15, color = "gray") +
  geom_point(aes(color = Subtypes), stat = "identity", size = 1.5) +
  coord_cartesian(xlim = c(-1,1), ylim = c(-1,1), expand = F) +
  theme(panel.background = element_rect(fill = "white")) +
  theme(strip.background=element_rect(fill="white")) +
  theme(panel.grid.major=element_blank()) +
  theme(panel.grid.minor=element_blank()) +
  theme(legend.key = element_rect(fill = "white")) +
  labs(x = "\nGDVIS-derived rg value of {subA1 vs subA2} vs {subB1 vs subB2}", y = "LDSC estimatedrg value of {subA1 vs subA2} vs {subB1 vs subB2}\n") +
  theme(axis.title.x = element_text(size =10)) +
  theme(axis.title.y = element_text(size =10)) +
  theme(axis.text=element_text(size=11)) +
  theme(strip.text = element_text(size = 11)) +
  theme(strip.text.y.right = element_text(angle = 0)) +
  theme(axis.ticks.y.left = element_blank())


ggsave(plot = last_plot(), file = "display_items/Figure_7_2D_2D_subsub_check.png", height = 4.5, width = 7.5, dpi = 300)



## Figure S1. Liab to obs conversion ------------------


# Function to convert from liab to obs
f.liab_to_obs <- function(h2_liab, K, P = 0.5) {
  zv <- dnorm(qnorm(K))
  h2_obs <- h2_liab * P * (1 - P) * zv^2 / (K^2 * (1 - K)^2)
  return(h2_obs)}

# Simple plot with curve
curve(f.liab_to_obs(x, K = 0.01), from = 0, to = 1, 
      col = "red", lwd = 2, ylim = c(0, 1), 
      xlab = expression(h^2), ylab = "Liability h^2")
curve(f.liab_to_obs(x, K = 0.05), from = 0, to = 1, 
      col = "blue", lwd = 2, add = TRUE)
curve(f.liab_to_obs(x, K = 0.10), from = 0, to = 1, 
      col = "green", lwd = 2, add = TRUE)
legend("topleft", legend = c("K=0.01", "K=0.05", "K=0.10"),
       col = c("red", "blue", "green"), lwd = 2, bty = "n")

# Generate data for ggplot
k01 <- tibble(h2_liab = seq(0,1, length.out = 10000)) %>%
  mutate(h2_obs = f.liab_to_obs(h2_liab = h2_liab, K = 0.01),
         K = "K = 0.01")
k05 <- tibble(h2_liab = seq(0,1, length.out = 10000)) %>%
  mutate(h2_obs = f.liab_to_obs(h2_liab = h2_liab, K = 0.05),
         K = "K = 0.05")
k15 <- tibble(h2_liab = seq(0,1, length.out = 10000)) %>%
  mutate(h2_obs = f.liab_to_obs(h2_liab = h2_liab, K = 0.15),
         K = "K = 0.15")
k30 <- tibble(h2_liab = seq(0,1, length.out = 10000)) %>%
  mutate(h2_obs = f.liab_to_obs(h2_liab = h2_liab, K = 0.30),
         K = "K = 0.30")
data <- rbind(k01,k05,k15,k30)

# Make ggplot
plot<- ggplot(data, aes(x = h2_liab, y = h2_obs, color = K)) +
  # draw the lines
  geom_line(linewidth = 1.2) +
  # Create the number of ticks on the axes
  scale_x_continuous(breaks = seq(0, 1, 0.25)) +  
  scale_y_continuous(breaks = seq(0, 2, 0.25)) +
  theme_minimal() +
  # Titles
  labs(x = expression(h^2~"liability scale"),
       y = expression(h^2~"observed 50/50 scale"),
       color = "Prevalence (K)") +
  # Limit to just over 1 (so the 1.00 is fully readable)
  coord_cartesian(xlim = c(0, 1.015), expand = F) + 
  # Specify colors
  scale_color_manual(values = c(
    "K = 0.01" = "#00AFBB",
    "K = 0.05" = "#E7B800",
    "K = 0.15" = "#FC4E07",
    "K = 0.30" = "#33A02C")) +
  # Change gridlines
  theme(
    panel.grid.major.x = element_line(color = "grey70", linewidth = 0.25), 
    panel.grid.minor.x = element_line(color = "gray80", linewidth = 0.1), 
    panel.grid.major.y = element_line(color = "grey70", linewidth = 0.25), 
    panel.grid.minor.y = element_line(color = "gray80", linewidth = 0.1)) +
  # Move legend inside plot and five it a box
  theme(
    legend.position = c(0.25, 0.8),      # place inside plot: (x,y) in npc coords
    legend.background = element_rect(fill = "white", color = "white"), # white box, black border
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)  ) +
  # Dwar axis lines
  theme(
    axis.line.x = element_line(color = "black", linewidth = 0.6),
    axis.line.y = element_line(color = "black", linewidth = 0.6)) +
  # make background white
  theme(
    panel.background = element_rect(fill = "white", color = NA), 
    plot.background  = element_rect(fill = "white", color = NA) )

# Save plot
ggsave("display_items/SF1_liab_to_obs5050.png", plot, width = 3, height = 4.5, dpi = 300)


## Figure S2. 7 2D for unrels -----------------------------------------------------


source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_2D.R")
library(gridExtra)
library(grid)

# Read in the parameters in lists
parameter_files <- list.files(path = paste0("analyses/GDVIS/2D/MHQ_unrels"),    pattern = "2D.triangle_parameters", full.names = T)

# Use function to plot 2D triangles and save them in the plots object (Note that they are also saved as individual figures through the function)
plots2D <- lapply(parameter_files, GDVIS_plot_2D, x_lower = -0.35, x_upper = 0.35, y_lower = -0.15, y_upper = 0.45) 

# Arrange the plots in a grid 
grid_layout <- do.call(grid.arrange, c(plots2D, ncol = 2, nrow = 4))

# Save the combined plots file
ggsave(paste0("display_items/Figure_S2.png"), grid_layout, width = 13, height = 21, dpi = 300)    


## Figure S3. 7 2D for Nguyen -----------------------------------------------------


source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_2D.R")
library(gridExtra)
library(grid)

# Read in the parameters in lists
parameter_files <- list.files(path = paste0("analyses/GDVIS/2D/Nguyen"),    pattern = "2D.triangle_parameters", full.names = T)

# Use function to plot 2D triangles and save them in the plots object (Note that they are also saved as individual figures through the function)
plots2D <- lapply(parameter_files, GDVIS_plot_2D, x_lower = -0.35, x_upper = 0.35, y_lower = -0.15, y_upper = 0.45) 

# Arrange the plots in a grid 
grid_layout <- do.call(grid.arrange, c(plots2D, ncol = 2, nrow = 4))

# Save the combined plots file
ggsave(paste0("display_items/Figure_S3_plots_Nguyen.png"), grid_layout, width = 13, height = 21, dpi = 300)    


## Table S1. Sample sizes and heritabilities of subgroups -----------------------------


# Read in data
subgroups_MHQ <- fread("analyses/subgroups/subgroups_MHQ.txt") # Contains both cases and controls
subgroups_Nguyen <- fread("analyses/subgroups/subgroups_Nguyen.txt")
N_Nguyen_controls <- fread("analyses/cases/broad_controls_Nguyen.txt")
rg_data <- fread("analyses/rg_data.txt")

# Make lists of external traits 
ext <- c("Compulsive_Factor", "Internalizing_Factor","Neurodevelopmental_Factor","SUD_Factor","ThoughtDisorders_Factor", "Hierarchical_Factor","SCZ","BIP","MDD", "ANX", "Neuroticism", "BMI", "EA", "CT", "WB")

# Select needed rows and rename them
rg_data <- rg_data %>%
  filter(subgroup_p1 == subgroup_p2 & rels_p1 == rels_p2, MHQ_p1 == MHQ_p2) %>% # Because that is where the heritability value estimated from two sumstats is the accurate one 
  filter(!subgroup_p1 %in% ext) %>%
  mutate(Subtype = case_when(
    grepl("CT", subgroup_p1) ~ "Childhood trauma",
    grepl("impairment", subgroup_p1) ~ "Impairment",
    grepl("anx", subgroup_p1)  ~ "Comorbid anxiety",
    grepl("onset", subgroup_p1)  ~ "Early onset (<30 yo)",
    grepl("recurrence", subgroup_p1) ~ "Recurrent episodes",
    grepl("severity", subgroup_p1) ~ "Severity",
    grepl("suicidality", subgroup_p1) ~ "Suicidality",
    grepl("SW", subgroup_p1) ~ "Sleep or weight increase")) %>%
  mutate(h2_p1 = format(round(h2_p1, digits = 3), nsmall = 3)) %>%
  mutate(h2_p1_se = format(round(h2_p1_se, digits = 3), nsmall = 3)) %>%
  mutate(h2 = paste0(h2_p1, " (", h2_p1_se, ")")) %>%
  mutate(h2_type = case_when(
    grepl("yes",subgroup_p1) & grepl("controls",subgroup_p1) & !(grepl("no",subgroup_p1)) ~ "h2.yes_controls",
    grepl("no",subgroup_p1) & grepl("controls",subgroup_p1) & !(grepl("yes",subgroup_p1)) ~ "h2.no_controls",
    grepl("yes.no",subgroup_p1) ~ "h2.allcases_controls",
    grepl("yes",subgroup_p1) & grepl("no",subgroup_p1) & !(grepl("controls",subgroup_p1)) ~ "h2.yes_no")) 


## Get all MHQ rels data 

# Prepare the heritability data
rels_h2_data <- rg_data %>%
  filter(rels_p1 == "rels") %>%
  filter(MHQ_p1 == 1) %>% 
  select(Subtype,h2,h2_type) %>%
  pivot_wider(
    names_from = h2_type,
    values_from = h2) %>%
  arrange(Subtype) %>%
  add_row(Subtype = "Subtypes based MHQ MDD definition", .before = 1) 

# Read in MHQ subgroups
subgroups_MHQ_all <- subgroups_MHQ %>% 
  rename( "Comorbid anxiety" = com_anx,
          "Childhood trauma" = CT,
          "Early onset (<30 yo)" = onset,
          "Recurrent episodes" = recurrence,
          "Severity" = severity_CIDI,
          "Suicidality" = suicidality,
          "Sleep or weight increase" = S_W_increase) 

subgroups_MHQ <- subgroups_MHQ_all %>%
  filter(Depressed.Ever == 1) %>%
  select(`Comorbid anxiety`, `Childhood trauma`, `Early onset (<30 yo)`, `Recurrent episodes`, `Severity`, `Suicidality`, `Sleep or weight increase`) 

# Get N's for subgroups and controls
N_controls <- subgroups_MHQ_all %>%
  filter(Depressed.Ever == 0) %>%
  nrow()
N_rels <- pivot_longer(subgroups_MHQ, cols=everything(), names_to = "Subtype", values_to = "value") %>%
  group_by(Subtype, value) %>%
  summarise(count = n())  %>%
  group_by(Subtype) %>%
  summarise(Without = sum(count[value == 0]),
            With = sum(count[value == 1])) %>%
  mutate(Controls = N_controls)

# Add N to heritabilty data
data_rels <- left_join(rels_h2_data, N_rels, by = "Subtype") 


## Get all Nguyen rels data 

# Prepare the heritability data
Nguyen_h2_data <- rg_data %>%
  filter(MHQ_p1 == 0) %>% 
  select(Subtype,h2,h2_type) %>%
  # filter(!if_any(everything(), is.na)) %>%
  # distinct() %>%
  pivot_wider(
    names_from = h2_type,
    values_from = h2) %>%
  # mutate(across(everything(), ~ifelse(is.na(.), "-", .))) %>%
  arrange(Subtype) %>%
  add_row(Subtype = "Subtypes based on Nguyen et al. MDD definition", .before = 1)

# Read in Nguyen subgroups
subgroups_Nguyen <- subgroups_Nguyen %>% 
  rename( "Comorbid anxiety" = com_anx,
          "Childhood trauma" = CT,
          "Early onset (<30 yo)" = onset,
          "Recurrent episodes" = recurrence,
          "Severity" = severity_CIDI,
          "Suicidality" = suicidality,
          "Sleep or weight increase" = S_W_increase) %>%
  select(`Comorbid anxiety`, `Childhood trauma`, `Early onset (<30 yo)`, `Recurrent episodes`, `Severity`, `Suicidality`, `Sleep or weight increase`) 

# Get N's for subgroups and controls
N_Nguyen_controls <- N_Nguyen_controls %>% nrow()
N_Nguyen_rels <- pivot_longer(subgroups_Nguyen, cols=everything(), names_to = "Subtype", values_to = "value") %>%
  group_by(Subtype, value) %>%
  summarise(count = n())  %>%
  filter(!is.na(value)) %>%
  group_by(Subtype) %>%
  summarise(Without = sum(count[value == 0]),
            With = sum(count[value == 1])) %>%
  mutate(Controls = N_Nguyen_controls)

# Add N to heritabilty data
data_Nguyen <- left_join(Nguyen_h2_data, N_Nguyen_rels, by = "Subtype") 


## Get unrels data 


# Prepare the heritability data
unrels_h2_data <- rg_data %>%
  filter(rels_p1 == "unrels") %>% 
  select(Subtype,h2,h2_type) %>%
  # filter(!if_any(everything(), is.na)) %>%
  # distinct() %>%
  pivot_wider(
    names_from = h2_type,
    values_from = h2) %>%
  # mutate(across(everything(), ~ifelse(is.na(.), "-", .))) %>%
  arrange(Subtype) %>%
  add_row(Subtype = "Subtypes based MHQ MDD definition (unrelated individuals only)", .before = 1)

# Get N data
subgroups_MHQ_unrels <- subgroups_MHQ_all %>%
  filter(Depressed.Ever == 1 & unrels == 1) %>%
  select(`Comorbid anxiety`, `Childhood trauma`, `Early onset (<30 yo)`, `Recurrent episodes`, `Severity`, `Suicidality`, `Sleep or weight increase`) 

# Get N's for subgroups and controls
N_controls_unrels <- subgroups_MHQ_all %>%
  filter(Depressed.Ever == 0 & unrels == 0) %>%
  nrow()
N_unrels <- pivot_longer(subgroups_MHQ_unrels, cols=everything(), names_to = "Subtype", values_to = "value") %>%
  group_by(Subtype, value) %>%
  summarise(count = n())  %>%
  group_by(Subtype) %>%
  summarise(Without = sum(count[value == 0]),
            With = sum(count[value == 1])) %>%
  mutate(Controls = N_controls_unrels)

# Add N to heritabilty data
data_unrels <- left_join(unrels_h2_data, N_unrels, by = "Subtype") 


## Combine data and make table 

# Combine data and change order of columns
table_data <- bind_rows(data_rels, data_unrels, data_Nguyen) %>%
  select(Subtype, With, Without, Controls, h2.yes_controls, h2.no_controls, h2.yes_no,h2.allcases_controls) %>%
  rename("With vs Controls" = h2.yes_controls,
         "Without vs Controls" = h2.no_controls,
         "With vs Without" = h2.yes_no,
         "All cases vs Controls" = h2.allcases_controls,
         " " = Subtype) %>%
  mutate(.blank = "") %>%           # add empty column
  relocate(.blank, .after = 4)  

# Make the table
table <- table_data %>%
  flextable() %>%

  # Format subheaders
  merge_at(i = 1, j = 1:9, part = "body") %>%
  merge_at(i = 9, j = 1:9, part = "body") %>%
  merge_at(i = 17, j = 1:9, part = "body") %>%
  italic(i = c(1, 9, 17), j = 1) %>%
  padding(i = c(2:8, 10:16, 18:24), j = 1, padding.left = 20) %>% 
 
  # Header
  bold(j = c(2:9), part = "header") %>%
  border(i = c(1), border.top = fp_border_default(color = "white"), part = "header") %>% # remove thick lines
  border(i = c(1), border.bottom = fp_border_default(color = "white"), part = "header") %>% # remove thick lines
  add_header_row(values = c("Subtype",  "Sample size", "", "Heritability"), colwidths = c(1,3,1,4)) %>% 
  hline(i = 2, border = fp_border(width = 0), part = "header") %>%  # Remove hline at the first header row
  border(i = c(1,2), border.top = fp_border_default(color = "white"), part = "header") %>% # remove thick lines
  border(i = 1, j = 2:4, part = "header", border.bottom = fp_border_default()) %>% # Add line under sample size
  border(i = 1, j = 6:9, part = "header", border.bottom = fp_border_default()) %>% # Add line under heritability
  width(j = ".blank", width = 0.05) %>% 
  set_header_labels(.blank = " ") %>%
  
  # Title
  add_header_row(values = c("", "", "", "", "", "", "", "", "")) %>% 
  merge_h(part = "header", i = 1) %>%
  compose(i = 1, j = 1,
          as_paragraph(as_b("Table SX. "), "Sample sizes and heritability values of subgroups."),
          part = "header") %>%
  border(i = c(1), border.top = fp_border_default(color = "white"), part = "header") %>% # remove thick lines
  border(i = c(1,3), border.bottom = fp_border_default(), part = "header") %>% # Add thin APA line
  bold(i = 2, part = "header") %>% # Make this header part only bold now so that the title is not bold
  
  # Footer
  add_footer_row(values = " ", colwidths = 9) %>%
  compose(i = 1, j = 1,
          as_paragraph(as_i("Note: "),"Heritabilities are based on 50:50 case-control ascertainment. For the subtypes based on the MHQ MDD definition, it was required that all cases had complete data on all subtypes, to allow for subtype-subtype visualization in GDVIS. This was not required for the subtypes based on the Nguyen definition" ),
          part = "footer") %>%
  border(i = 24, border.bottom = fp_border_default(), part = "body") %>% # Add APA-style bottom border
  
  # Align and autofit
  align(align = "center", part = "body", j = c(2:9)) %>%
  align(align = "center", part = "header", j = c(2:9)) %>%
  autofit() 

table

# Save
save_as_image(table, "display_items/table_SX_subgroups.png", bg = "white", zoom = 3)


## Table S2. External GWAS -----------------------------------------------------




# Make lists of external traits 
ext_traits <- c("COMP_factor", "INT_factor","NEURO_factor","SUD_factor","TD_factor", "HIER_factor",
                "SCZ","BIP","MDD", "ANX", "Neuroticism", "BMI", "EA", "CT", "WB")

# Read in the ext data
ext_h2_data <- fread("analyses/rg_data.txt") %>%
  filter(subgroup_p1 %in% ext_traits) %>%
  filter(subgroup_p1 == subgroup_p2) %>%
  select(subgroup_p1, h2_p1, h2_p1_se) %>%
  rename(Trait = subgroup_p1) 

# Add pop prev for dich trait
ext_h2_data <- ext_h2_data %>%
  mutate(pop.prev = case_when(
    Trait == "ANX" ~ 0.2,
    Trait == "BIP" ~ 0.02,
    Trait == "MDD" ~ 0.15,
    Trait == "SCZ" ~ 0.01,
    TRUE ~NA  ))

# Convert heritability obs to heritability liab
f.obs_to_liab = function(h2, K, P) {
  zv <- dnorm(qnorm(K))
  liab <- h2 * K^2 * ( 1 - K)^2 / P / (1-P) / zv^2
  return(liab) }

# Add liab h2
ext_h2_data <- ext_h2_data %>%
  mutate(h2_liab = round(f.obs_to_liab(h2 = h2_p1, K = pop.prev, P = 0.5),2))

# Clean df
ext_h2_data <- ext_h2_data %>%
  mutate(Heritability = ifelse(is.na(h2_liab), h2_p1, h2_liab)) %>%
  mutate(Heritability = round(Heritability,2)) %>%
  select(Trait, Heritability) %>%
  mutate(Trait = case_when(
    Trait == "ANX" ~ "Anxiety disorder",
    Trait == "BIP" ~ "Bipolar disorder",
    Trait == "MDD" ~ "Major depressive disorder",
    Trait == "SCZ" ~ "Schizophrenia",
    Trait == "CT" ~ "Childhood trauma",
    Trait == "BMI" ~ "Body mass index",
    Trait == "EA" ~ "Educational attainment",
    Trait == "WB" ~ "Wellbeing",
    Trait == "COMP_factor" ~ "Compulsive Factor",
    Trait == "INT_factor" ~"Internalizing Factor",
    Trait == "NEURO_factor" ~ "Neurodevelopmental Factor",
    Trait == "SUD_factor" ~ "Substance use disorder Factor",
    Trait == "TD_factor" ~ "Thought disorders Factor",
    Trait == "HIER_factor" ~ "Hierarchical Factor",
    TRUE ~ Trait)) 

# Get data ready
ext_GWAS <- tibble(
  Trait = c("Anxiety disorder", "Bipolar disorder", "Major depressive disorder", "Schizophrenia", "Childhood trauma", "Body mass index", "Educational attainment", "Wellbeing", "Neuroticism", "Compulsive Factor","Internalizing Factor", "Neurodevelopmental Factor", "Substance use disorder Factor", "Thought disorders Factor", "Hierarchical Factor"),
  `Sample size` = c(101264,163367,1152650,117498,151001,795640,765283,2311184,390278, 17843, 370651, 37492, 39696, 127486, 737456),
  Paper = c("Purves et al., 2020", "O'Connell et al., 2025", "Adams et al., 2025", "Trubetskoy et al., 2020", "Dalvie et al., 2020", "Yenco et al., 2018", "Okbay et al., 2022", "Baselmans et al., 2019", "Nagel et al., 2018", "Grotzinger et al., 2023", "Grotzinger et al., 2023","Grotzinger et al., 2023","Grotzinger et al., 2023","Grotzinger et al., 2023","Grotzinger et al., 2023"),
  PMID = c(31748690,39843750,39814019,35396580,32066696,30124842,35361970,30643256, 29942085, 37314780, 37314780, 37314780, 37314780, 37314780, 37314780)) %>%
  mutate(PMID = as.character(PMID))

# Merge with h2 data
ext_GWAS <- merge(ext_GWAS, ext_h2_data, by = "Trait") %>%
  select(Trait, `Sample size`, Heritability, Paper, PMID)

# Change order
trait_order <- c("Anxiety disorder", "Bipolar disorder", "Major depressive disorder", "Schizophrenia", "Childhood trauma", "Body mass index", "Educational attainment", "Wellbeing", "Neuroticism", "Compulsive Factor","Internalizing Factor", "Neurodevelopmental Factor", "Substance use disorder Factor", "Thought disorders Factor", "Hierarchical Factor")
ext_GWAS <- ext_GWAS %>%
  mutate(Trait = factor(Trait, levels = trait_order)) %>%
  arrange(Trait)

# Make the table
table_ext_GWAS <- ext_GWAS %>%
  flextable() %>%
  
  # Footer
  add_footer_row(values = " ", colwidths = 5) %>%
  compose(i = 1, j = 1,
          as_paragraph(as_i("Note: "),"For continuous traits the sample size refers to the total sample size, for binary traits the sample size is the effective sample size. The cross-disorder factors are based on genomic-SEM, where the sample size corresponds to the N^, which is derived following (ref Mallard et al., 2022). The heritability is on the observerd scale using the sample size from this table (which results in a heritability on the 50/50 case:control ascertainment scale for binary traits." ),
          part = "footer") %>%
  
  # Align and autofit
  align(align = "left", part = "body", j = c(1:5)) %>%
  align(align = "left", part = "header", j = c(1:5)) %>%
  autofit() 

# Show flextable
table_ext_GWAS

# Save to excel
table_ext_GWAS_excel <- table_ext_GWAS$body$dataset
write.xlsx(table_ext_GWAS_excel, "display_items/Table_S2.xlsx")





## Table S3. GDVIS checks ext --------------------------------------------------



# Read in the parameters in lists
parameter_files_3D <- list.files(path = "analyses/GDVIS/3D/MHQ", pattern = "3D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files_3D)) {
  print(i)
  load(parameter_files_3D[i])
  triangle.output.combined.temp <- list2DF(triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp)}

# Check on difference of sub1 with ext and sub2 with ext
triangle_difference <- triangle.output.combined %>%
  select("filename", "name_ext", "rg_sub1.con_ext", "rg_se_sub1.con_ext","rg_sub2.con_ext","rg_se_sub2.con_ext","rg_sub1.sub2_ext", "optional_LDSC_rg_sub1.sub2_ext", "optional_LDSC_rg_se_sub1.sub2_ext") %>%
  mutate(rg_sub1.con_ext = as.numeric(rg_sub1.con_ext),
         rg_sub2.con_ext = as.numeric(rg_sub2.con_ext)) %>%
  mutate(sub_diff = rg_sub1.con_ext - rg_sub2.con_ext)

# Get mean delta subsub_ext GDVIS vs LDSC
mean(abs(as.numeric(triangle.output.combined$check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext)), na.rm = T)
min(abs(as.numeric(triangle.output.combined$check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext)), na.rm = T)
max(abs(as.numeric(triangle.output.combined$check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext)), na.rm = T)

# Get needed data from the df for table
triangle.dubbelchecks <- triangle.output.combined %>%
  mutate(optional_LDSC_rg_sub1.sub2_ext = case_when(
    !is.na(optional_LDSC_rg_sub1.sub2_ext_original) ~ optional_LDSC_rg_sub1.sub2_ext_original,
    TRUE ~ optional_LDSC_rg_sub1.sub2_ext)) %>%
  mutate(optional_LDSC_rg_allcases.con_ext = case_when(
    !is.na(optional_LDSC_rg_allcases.con_ext_original) ~ optional_LDSC_rg_allcases.con_ext_original,
    TRUE ~ optional_LDSC_rg_allcases.con_ext)) %>%
  mutate(LDSC_rg_sub1.sub2_ext = paste0(optional_LDSC_rg_sub1.sub2_ext," (", optional_LDSC_rg_se_sub1.sub2_ext,")" ),
         LDSC_rg_allcases.con_ext = paste0(optional_LDSC_rg_allcases.con_ext," (", optional_LDSC_rg_se_allcases.con_ext,")" )) %>%
  mutate(LDSC_rg_sub1.con_ext = paste0(rg_sub1.con_ext, " (", rg_se_sub1.con_ext, ")"),
         LDSC_rg_sub2.con_ext = paste0(rg_sub2.con_ext, " (", rg_se_sub2.con_ext, ")")) %>%
  mutate(LDSC_h2_sub1.con = paste0(h2_sub1.con, " (", h2_se_sub1.con, ")"),
         LDSC_h2_sub2.con = paste0(h2_sub2.con, " (", h2_se_sub2.con, ")"),
         LDSC_rg_sub1.con_sub2.con = paste0(rg_sub1.con_sub2.con, " (", rg_se_sub1.con_sub2.con, ")"),
         LDSC_h2_ext = paste0(h2_ext, " (", h2_se_ext, ")")) %>%
  mutate(rg_sub1.con_ext_diff = abs(internal_check_rg_sub1.con_ext  -  rg_sub1.con_ext),
         rg_sub2.con_ext_diff = abs(internal_check_rg_sub2.con_ext  -  rg_sub2.con_ext)) %>%
  mutate(pop.prev = 0.16) %>%
  select("filename", "pop.prev", "N_sub1", "N_sub2", "LDSC_h2_sub1.con", "LDSC_h2_sub2.con", "LDSC_rg_sub1.con_sub2.con", # 2D input
         "name_ext", "LDSC_h2_ext", "pop.prev_ext", "LDSC_rg_sub1.con_ext", "LDSC_rg_sub2.con_ext", # Extra 3D input
         "LDSC_rg_sub1.sub2_ext","rg_sub1.sub2_ext","check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext",  "check5.propSE", # Check subsub-ext
         "LDSC_rg_allcases.con_ext","rg_allcases.con_ext","check6_difference_rg_allcases.con_ext_and_optional_LDSC_rg_allcases.con_ext", "check6.propSE",# Check allcases-ext
         "rg_sub1.con_ext",  "internal_check_rg_sub1.con_ext", "rg_sub1.con_ext_diff", "rg_sub2.con_ext",  "internal_check_rg_sub2.con_ext", "rg_sub2.con_ext_diff" ) %>% # Extra internal checks
  mutate(filename = case_when(filename == "Early onset" ~ "Early onset (<30 yo)",  TRUE ~ filename )) %>%
  mutate(name_ext = case_when(
    name_ext == "ANX" ~ "Anxiety disorder",
    name_ext == "BIP" ~ "Bipolar disorder",
    name_ext == "BMI" ~ "Body mass index",
    name_ext == "COMP_factor" ~ "Compulsive factor",
    name_ext == "CT" ~ "Childhood trauma",
    name_ext == "EA" ~ "Educational attainment",
    name_ext == "HIER_factor" ~ "Hierarchical factor",
    name_ext == "INT_factor" ~ "Internalizing factor",
    name_ext == "MDD" ~ "Major depressive disorder",
    name_ext == "NEURO_factor" ~ "Neurodevelopmental factor",
    name_ext == "SCZ" ~ "Schizophrenia",
    name_ext == "SUD_factor" ~ "Substance use disorder factor",
    name_ext == "TD_factor" ~ "Thought disorders factor",
    name_ext == "WB" ~ "Wellbeing",
    TRUE ~ name_ext)) 

# Round everything to three decimals
triangle.dubbelchecks <- triangle.dubbelchecks %>% 
  mutate_if(is.numeric, ~ formatC(., digits = 3, format = 'f'))
triangle.dubbelchecks <- triangle.dubbelchecks %>%
  mutate(N_sub1 = round(as.numeric(N_sub1), 0),
         N_sub2 = round(as.numeric(N_sub2), 0),
         pop.prev_ext = round(as.numeric(pop.prev_ext), 2),
         pop.prev = round(as.numeric(pop.prev), 2))

# Change to continuous
triangle.dubbelchecks <- triangle.dubbelchecks %>% mutate(pop.prev_ext = ifelse(pop.prev_ext == 0.50, "-", pop.prev_ext))

# remove internal checks
triangle.dubbelchecks <- triangle.dubbelchecks %>%
  select(-c("rg_sub1.con_ext",  "internal_check_rg_sub1.con_ext", "rg_sub1.con_ext_diff", "rg_sub2.con_ext",  "internal_check_rg_sub2.con_ext", "rg_sub2.con_ext_diff"))

# Change the order
triangle.dubbelchecks <- triangle.dubbelchecks %>%
  mutate(name_ext = factor(name_ext, levels = c("Anxiety disorder", "Bipolar disorder", "Major depressive disorder", "Schizophrenia", "Childhood trauma", "Body mass index", "Educational attainment", "Wellbeing", "Neuroticism", "Compulsive factor","Internalizing factor", "Neurodevelopmental factor", "Substance use disorder factor", "Thought disorders factor", "Hierarchical factor"))) %>%
  arrange(filename, name_ext)

# Make the table
table.3D.dubbelchecks <- triangle.dubbelchecks %>%
  flextable() %>%
  delete_part(part = "header") %>%
  add_header_row(values = c("Subtype (with - without)", "pop prev", "N with", "N without", "h2 with vs con", "h2 without vs con", "rg {with vs con}\nvs {without vs con}", # 2D input
                            "Trait name","h2 (se)","pop. prev.","LDSC (SE)", "LDSC (SE)", # Extra 3D input
                            "LDSC (SE)", "GDVIS-inferred","Delta", "Delta / SE", # Check subsub-ext
                            "LDSC (SE)", "GDVIS-inferred","Delta", "Delta / SE")) %>% # Check allcases-ext
  #  "rg_sub1.con_ext",  "internal_check_rg_sub1.con_ext", "rg_sub1.con_ext_diff", "rg_sub2.con_ext",  "internal_check_rg_sub2.con_ext", "a_sub2.con_ext_diff")) %>% # Extra internal checks
  add_header_row(values = c("", "", "","", "","", "",
                            "External trait","", "",
                            "rg {with vs con}\nvs {External trait}","rg {without vs con}\nvs {External trait}",
                            "rg {with vs. without} vs. {External trait}", "", "","", 
                            "rg {all cases vs. controls} vs. {External trait}", "", "","" )) %>%
  #   "", "", "","","", "" )) %>%# Extra internal checks
  hline(i = c(1,2), part = "header", border = fp_border(color = "black")) %>%
  vline(j = c(1,7,12,16), border = fp_border(color = "black")) %>%
  merge_at(i = 1, j = c(8:10), part = "header") %>% # External trait
  merge_at(i = 1, j = c(13:16), part = "header") %>% # rg ext
  merge_at(i = 1, j = c(17:20), part = "header") %>% # rg allcases
  add_header_row(values = c("", "2D input", "", "", "", "", "",
                            "Extra 3D input","", "",
                            "","",
                            "Checks on 3D output", "", "","", 
                            "", "", "","")) %>%
  # "", "", "","","", "" )) %>%# Extra internal checks
  merge_at(i = 1, j = c(2:7), part = "header") %>% # 2D input
  merge_at(i = 1, j = c(8:12), part = "header") %>% # Extra 3D input
  merge_at(i = 1, j = c(13:20), part = "header") %>% # 3D checks
  # merge_at(i = c(1:14), j = 1) %>%
  # merge_at(i = c(15:29), j =1) %>%
  # merge_at(i = c(30:44), j = 1) %>%
  # merge_at(i = c(45:58), j = 1) %>%
  # merge_at(i = c(59:73), j = 1) %>%
  # merge_at(i = c(74:88), j = 1) %>%
  hline(i = c(14, 29, 44, 58, 73), part = "body", border = fp_border(color = "black")) %>%
  hline(i = 1, border = officer::fp_border(color = "white", width = 1), part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = 8, align = "left", part = "body") %>%
  align(j = 8,i=3, align = "left", part = "header") %>%
  bold(i = c(1,2,3), part = "header") %>%
  bg(part = "all", bg = "white")  %>%
  autofit() 

# Create a continuous color scale from white to red
#color_scale <- col_numeric(palette = c("#FFFFFF", "#FF0000"), domain = c(0, 2))
#na_color <- "white"

# Get the correct colors for each value
#colors.check5 <- ifelse(is.na(abs(as.numeric(triangle.dubbelchecks$check5.propSE))),na_color,color_scale(abs(as.numeric(triangle.dubbelchecks$check5.propSE))))
#colors.check6 <- ifelse(is.na(abs(as.numeric(triangle.dubbelchecks$check6.propSE))),na_color,color_scale(abs(as.numeric(triangle.dubbelchecks$check6.propSE))))

# Apply the background colors 
#for (i in seq_along(colors.check5)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 16, bg = colors.check5[i], part = "body")}
#for (i in seq_along(colors.check6)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 20, bg = colors.check6[i], part = "body")}

### Colors for cut-off diff 
# Define color scale with clear threshold at 0.05
#color_scale <- function(value) {    ifelse(value > 0.05, "#FF0000", "#FFFFFF")      }

# Convert values and apply color mapping
#colors.a_sub1.con_ext_diff <- ifelse(  is.na(abs(as.numeric(triangle.dubbelchecks$a_sub1.con_ext_diff))),  na_color,   color_scale(abs(as.numeric(triangle.dubbelchecks$a_sub1.con_ext_diff)))    )
#colors.a_sub2.con_ext_diff <- ifelse(  is.na(abs(as.numeric(triangle.dubbelchecks$a_sub2.con_ext_diff))),  na_color,   color_scale(abs(as.numeric(triangle.dubbelchecks$a_sub2.con_ext_diff)))    )
#colors.check5_diff <- ifelse(  is.na(abs(as.numeric(triangle.dubbelchecks$check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext))),  na_color,   color_scale(abs(as.numeric(triangle.dubbelchecks$check5_difference_rg_sub1.sub2_ext_and_optional_LDSC_rg_sub1.sub2_ext)))    )
#colors.check6_diff <- ifelse(  is.na(abs(as.numeric(triangle.dubbelchecks$check6_difference_rg_allcases.con_ext_and_optional_LDSC_rg_allcases.con_ext))),  na_color,   color_scale(abs(as.numeric(triangle.dubbelchecks$check6_difference_rg_allcases.con_ext_and_optional_LDSC_rg_allcases.con_ext)))    )

# Apply background colors in the table
#for (i in seq_along(colors.a_sub1.con_ext_diff)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 23, bg = colors.a_sub1.con_ext_diff[i],   part = "body"    )    }
#for (i in seq_along(colors.a_sub2.con_ext_diff)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 26, bg = colors.a_sub2.con_ext_diff[i],   part = "body"    )    }
#for (i in seq_along(colors.check5_diff)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 15, bg = colors.check5_diff[i],   part = "body"    )    }
#for (i in seq_along(colors.check6_diff)) {table.3D.dubbelchecks <- bg(table.3D.dubbelchecks, i = i, j = 19, bg = colors.check6_diff[i],   part = "body"    )    }


# Show the table
table.3D.dubbelchecks

# Save as PNG
save_as_image(table.3D.dubbelchecks, path = "display_items/FigureS3_GDVIS_ext.png", res = 800, zoom = 2, webshot = "webshot2", background = "white")

# Save to excel
table.3D.dubbelchecks_excel <- table.3D.dubbelchecks$body$dataset
write.xlsx(table.3D.dubbelchecks_excel, "display_items/Table_S3.xlsx")


## Table S4. 2D.2D -------------------------------------------------------------


# Read in the parameters
parameter_files_2D.2D <- list.files(path = "analyses/GDVIS/2D_2D", pattern = "2D_2D.triangle_parameters", full.names = T)

# Combine all output in the df
triangle.output.combined <- tibble()
for (i in 1:length(parameter_files_2D.2D)) {
  load(parameter_files_2D.2D[i])
  triangle.output.combined.temp <- list2DF(double.triangle.output.list)
  triangle.output.combined <- rbind(triangle.output.combined, triangle.output.combined.temp)}

# Check mean rg's
triangle.output.mean <- triangle.output.combined %>%
  select(rg_triangle1.sub1.con_triangle2.sub1.con, rg_triangle1.sub2.con_triangle2.sub1.con, rg_triangle1.sub1.con_triangle2.sub2.con, rg_triangle1.sub2.con_triangle2.sub2.con)
mean(as.matrix(abs(triangle.output.mean)), na.rm = TRUE)
triangle.output.mean.subsub <- triangle.output.combined %>%
  select(rg_triangle1.sub1.sub2_triangle2.sub1.sub2)

# Round everything to three decimals
triangle.output.combined <- triangle.output.combined %>% mutate_if(is.numeric, ~ formatC(., digits = 3, format = 'f'))

# Get needed data from the df
triangle.2D_2D.dubbelchecks <- triangle.output.combined %>%
  mutate(LDSC_rg_triangle1.sub1.sub2_triangle2.sub1.sub2 = paste0(rg_triangle1.sub1.sub2_triangle2.sub1.sub2," (", rg_se_triangle1.sub1.sub2_triangle2.sub1.sub2,")" ),
         LDSC_rg_triangle1.sub1.con_triangle2.sub1.con = paste0(rg_triangle1.sub1.con_triangle2.sub1.con," (", rg_se_triangle1.sub1.con_triangle2.sub1.con,")" ),
         LDSC_rg_triangle1.sub2.con_triangle2.sub1.con = paste0(rg_triangle1.sub2.con_triangle2.sub1.con," (", rg_se_triangle1.sub2.con_triangle2.sub1.con,")" ),
         LDSC_rg_triangle1.sub1.con_triangle2.sub2.con = paste0(rg_triangle1.sub1.con_triangle2.sub2.con," (", rg_se_triangle1.sub1.con_triangle2.sub2.con,")" ),
         LDSC_rg_triangle1.sub2.con_triangle2.sub2.con = paste0(rg_triangle1.sub2.con_triangle2.sub2.con," (", rg_se_triangle1.sub2.con_triangle2.sub2.con,")" )) %>%
  select(triangle1.filename, triangle2.filename, 
         LDSC_rg_triangle1.sub1.sub2_triangle2.sub1.sub2,rg_rsub1.rsub2_sub1.sub2,  delta.rsub1.rsub2_sub1.sub2,  propSE.rsub1.rsub2_sub1.sub2,
         LDSC_rg_triangle1.sub1.con_triangle2.sub1.con,rg_rsub1.con_sub1.con,       delta.rsub1.con_sub1.con,     propSE.rsub1.con_sub1.con,
         LDSC_rg_triangle1.sub2.con_triangle2.sub1.con,rg_rsub1.con_sub2.con,       delta.rsub1.con_sub2.con,     propSE.rsub1.con_sub2.con,
         LDSC_rg_triangle1.sub1.con_triangle2.sub2.con,rg_rsub2.con_sub1.con,       delta.rsub2.con_sub1.con,     propSE.rsub2.con_sub1.con,
         LDSC_rg_triangle1.sub2.con_triangle2.sub2.con,rg_rsub2.con_sub2.con,       delta.rsub2.con_sub2.con,     propSE.rsub2.con_sub2.con) %>%
  mutate(triangle1.filename = case_when(
    triangle1.filename == "Onset" ~ "Early onset",
    TRUE ~ triangle1.filename  )) %>%
  mutate(triangle2.filename = case_when(
    triangle2.filename == "Onset" ~ "Early onset",
    TRUE ~ triangle2.filename  ))


table.2D_2D.dubbelchecks <- triangle.2D_2D.dubbelchecks %>%
  flextable() %>%
  delete_part(part = "header") %>%
  add_header_row(values = c("Subtype-definition A", "Subtype-definition B",
                            "LDSC (SE)", "GDVIS-inferred","Delta", "Delta / SE",
                            "LDSC (SE)", "GDVIS-inferred","Delta", "Delta / SE",
                            "LDSC (SE)", "GDVIS-inferred","Delta","Delta / SE",
                            "LDSC (SE)", "GDVIS-inferred","Delta","Delta / SE", 
                            "LDSC (SE)", "GDVIS-inferred","Delta","Delta / SE")) %>%
  add_header_row(values = c("", "",
                            "rg|subA1.cases_subA2.cases,subB1.cases_subB2.cases","", "", "",
                            "rg|subA1.cases_con,subB1.cases_con","", "","",
                            "rg|subA2.cases_con,subB1.cases_con","", "","",
                            "rg|subA1.cases_con,subB2.cases_con","", "","",
                            "rg|subA2.cases_con,subB2.cases_con","", "","")) %>%
  hline(i = c(2), part = "header", border = fp_border(color = "black")) %>%
  vline(j = c(2, 6,10,14,18), border = fp_border(color = "black")) %>%
  merge_at(j = c(3:6), i = 1, part = "header") %>% 
  merge_at(j = c(7:10), i = 1, part = "header") %>% 
  merge_at(j = c(11:14), i = 1, part = "header") %>% 
  merge_at(j = c(15:18), i = 1, part = "header") %>% 
  merge_at(j = c(19:22), i = 1, part = "header") %>% 
  align(align = "center", part = "header") %>%
  align(align = "center", part = "body") %>%
  align(j = c(1,2), align = "left", part = "body") %>%
  align(j = c(1,2),align = "left", part = "header") %>%
  bold(i = c(1,2), part = "header") %>%
  bg(part = "all", bg = "white")  %>%
  autofit()

table.2D_2D.dubbelchecks

# # Create a continuous color scale from white to red
# color_scale <- col_numeric(palette = c("#FFFFFF", "#FF0000"), domain = c(0, 2))
# 
# # List of column names and corresponding indices
# columns <- c("propSE.rsub1.rsub2_sub1.sub2", "propSE.rsub1.con_sub1.con", "propSE.rsub1.con_sub2.con", "propSE.rsub2.con_sub1.con", "propSE.rsub2.con_sub2.con")
# indices <- c(6, 10, 14, 18, 22)
# 
# # Loop over the columns and apply background colors
# for (j in seq_along(columns)) { colors <- color_scale(abs(as.numeric(triangle.2D_2D.dubbelchecks[[columns[j]]]))) 
# for (i in seq_along(colors)) { table.2D_2D.dubbelchecks <- bg(table.2D_2D.dubbelchecks, i = i, j = indices[j], bg = colors[i], part = "body")    } } 
# 

# Save as PNG
save_as_image(table.2D_2D.dubbelchecks, path = "display_items/Figure_S4_GDVIS_2D_2D.png", res = 300, zoom = 2, webshot = "webshot2", background = "white")


# Save to excel
table.2D_2D.dubbelchecks_excel <- table.2D_2D.dubbelchecks$body$dataset
write.xlsx(table.2D_2D.dubbelchecks_excel, "display_items/Table_S4.xlsx")


# Check mean and range of differences
diff <- triangle.2D_2D.dubbelchecks %>%
  select("delta.rsub1.con_sub1.con", "delta.rsub1.con_sub2.con", "delta.rsub2.con_sub1.con", "delta.rsub2.con_sub2.con") %>%
  mutate(across(everything(), ~as.numeric(.))) %>%
  mutate(across(everything(), abs)) %>%
  summarise(mean = mean(as.matrix(.)),
            min = min(as.matrix(.)),
            max = max(as.matrix(.)))
diff_subsubs <- triangle.2D_2D.dubbelchecks %>%
  select("delta.rsub1.rsub2_sub1.sub2") %>%
  mutate(across(everything(), ~as.numeric(.))) %>%
  mutate(across(everything(), abs)) %>%
  summarise(mean = mean(as.matrix(.)),
            min = min(as.matrix(.)),
            max = max(as.matrix(.)))
diff_subsubs.propSE <- triangle.2D_2D.dubbelchecks %>%
  select("propSE.rsub1.rsub2_sub1.sub2") %>%
  mutate(across(everything(), ~as.numeric(.))) %>%
  mutate(across(everything(), abs)) %>%
  summarise(mean = mean(as.matrix(.)),
            min = min(as.matrix(.)),
            max = max(as.matrix(.)))





## Table S5. Compare MHQ vs Nguyen -----------------------------------------------

# Read in data
rg_data <- fread("analyses/rg_data.txt") 

# Prepare the df
table_data_MHQ_Nguyen_comparisons <- rg_data %>%
  filter(rels_p1 == rels_p2 & MHQ_p1 != MHQ_p2) %>% 
  filter(rels_p1 == "rels") %>% 
  filter(!subgroup_p1 %in% c("COMP_factor", "INT_factor","NEURO_factor","SUD_factor","TD_factor", "HIER_factor",
                    "SCZ","BIP","MDD", "ANX", "Neuroticism", "BMI", "EA", "CT", "WB")) %>%
  mutate(Subtype = case_when(
    grepl("CT", subgroup_p1) ~ "Childhood trauma",
    grepl("impairment", subgroup_p1) ~ "Impairment",
    grepl("anx", subgroup_p1)  ~ "Comorbid anxiety",
    grepl("onset", subgroup_p1)  ~ "Early onset (<30 yo)",
    grepl("recurrence", subgroup_p1) ~ "Recurrent episodes",
    grepl("severity", subgroup_p1) ~ "Severity",
    grepl("suicidality", subgroup_p1) ~ "Suicidality",
    grepl("SW", subgroup_p1) ~ "Sleep or weight increase")) %>%
  filter(subgroup_p1 == subgroup_p2) %>%
  mutate(rg = formatC(rg, digits = 3, format = "f")) %>%
  mutate(rg_se = formatC(rg_se, digits = 3, format = "f")) %>%
  mutate(rg = paste0(rg, " (", rg_se, ")")) %>%
  select(Subtype,subgroup_p1,analysis_p1,rg) %>%
  distinct() %>%
  mutate(GWAS = case_when(
    grepl("subsub", analysis_p1) ~ "With vs. without",
    grepl("no", subgroup_p1) & grepl("wcontrols", analysis_p1) ~ "Without vs. controls",
    grepl("yes", subgroup_p1) & grepl("wcontrols", analysis_p1) ~ "With vs. controls" )) %>%
  select(Subtype, GWAS, rg) %>%
  group_by(Subtype) %>%
  pivot_wider(
    names_from = GWAS,
    values_from = rg) %>%
  select(Subtype, `With vs. controls`, `Without vs. controls`, `With vs. without`)

# Make the table
table_comp_MHQ_Nguyen <- table_data_MHQ_Nguyen_comparisons %>%
  flextable() %>%
  align(align = "center", part = "body", j = c(2:4)) %>%
  bg(part = "all", bg = "white")  %>%
  autofit() 

# Show the table
table_comp_MHQ_Nguyen

# Save as PNG
save_as_image(table_comp_MHQ_Nguyen, path = "display_items/Table_S5_rg_with_Nguyen_original.png",background = "white")

# Save to excel
table_comp_MHQ_Nguyen_excel <- table_comp_MHQ_Nguyen$body$dataset
write.xlsx(table_comp_MHQ_Nguyen_excel, "display_items/Table_S5.xlsx")


## Table S6. Compare Nguyen vs Nguyen original sumstats -----------------------


# Load function
source("scripts/extract_rg_function.R")

# List all the logfiles
log_files <- list.files(path ="analyses/rg_Nguyen_compare", full.names = T) 

# Use function to extract all rg values into a df
rg_Nguyen_orig_extensive <- extract_rg_function(log_files)

# Extract needed data
rg_Nguyen_orig <- rg_Nguyen_orig_extensive %>%
  mutate(Subtype = case_when(
    grepl("anx", p1)  ~ "Comorbid anxiety",
    grepl("onset", p1)  ~ "Early onset (<30 yo)",
    grepl("recurrent", p1) ~ "Recurrent episodes",
    grepl("severity", p1) ~ "Severity",
    grepl("suicidality", p1) ~ "Suicidality",
    grepl("SW", p1) ~ "Sleep or weight increase")) %>%
  mutate(rg = formatC(rg, digits = 3, format = "f")) %>%
  mutate(rg_se = formatC(rg_se, digits = 3, format = "f")) %>%
  mutate(rg = paste0(rg, " (", rg_se, ")")) %>%
  select(Subtype,p1,rg) %>%
  mutate(GWAS = case_when(
    grepl("no", p1)  ~ "Without vs. controls",
    grepl("yes", p1) ~ "With vs. controls" )) %>%
  select(Subtype, GWAS, rg) %>%
  group_by(Subtype) %>%
  pivot_wider(
    names_from = GWAS,
    values_from = rg) %>%
  select(Subtype, `With vs. controls`, `Without vs. controls`)

# Make the table
table_comp_Nguyen_orig <- rg_Nguyen_orig %>%
  flextable() %>%
  align(align = "center", part = "body", j = c(2:3)) %>%
  bg(part = "all", bg = "white")  %>%
  autofit() 

# Show the table
table_comp_Nguyen_orig

# Save as PNG
save_as_image(table_comp_Nguyen_orig, path = "display_items/Table_S6_rg_with_Nguyen_original.png",background = "white")

# Save to excel
table_comp_Nguyen_orig_excel <- table_comp_Nguyen_orig$body$dataset
write.xlsx(table_comp_Nguyen_orig_excel, "display_items/Table_S6.xlsx")


## Table S7. rels vs. unrels --------------------------------------------------


# Read in data
rg_data <- fread("analyses/rg_data.txt") 

# Prepare df
table_data_rels_vs_unrels <- rg_data %>%
  filter(rels_p1 != rels_p2) %>%
  filter(analysis_p1 == analysis_p2) %>%
  filter(subgroup_p1 == subgroup_p2) %>%
  filter(MHQ_p1 == 1 & MHQ_p2 == 1) %>%
  select(subgroup_p1,rg,rg_se,analysis_p1) %>%
  mutate(rg = format(round(rg, digits = 3), nsmall = 3)) %>%
  mutate(rg_se = format(round(rg_se, digits = 3), nsmall = 3)) %>%
  mutate(rg = paste0(rg, " (", rg_se, ")")) %>%
  mutate(GWAS = case_when(
    grepl("subsub", analysis_p1) ~ "With vs. without",
    grepl("no", subgroup_p1) & grepl("wcontrols", analysis_p1) ~ "Without vs. controls",
    grepl("yes", subgroup_p1) & grepl("wcontrols", analysis_p1) ~ "With vs. controls" )) %>%
  filter(!grepl("veg", subgroup_p1)) %>%
  mutate(Subtype = case_when(
    grepl("CT", subgroup_p1) ~ "Childhood trauma",
    grepl("impairment", subgroup_p1) ~ "Impairment",
    grepl("anx", subgroup_p1)  ~ "Comorbid anxiety",
    grepl("onset", subgroup_p1)  ~ "Early onset (<30 yo)",
    grepl("recurrence", subgroup_p1) ~ "Recurrent episodes",
    grepl("severity", subgroup_p1) ~ "Severity",
    grepl("suicidality", subgroup_p1) ~ "Suicidality",
    grepl("SW", subgroup_p1) ~ "Sleep or weight increase")) %>%
  select(Subtype, GWAS, rg) %>%
  group_by(Subtype) %>%
  pivot_wider(
    names_from = GWAS,
    values_from = rg) %>%
  select(Subtype, `With vs. controls`, `Without vs. controls`, `With vs. without`)

# Make the table
table_rels_vs_unrels <- table_data_rels_vs_unrels %>%
  flextable() %>%
  align(align = "center", part = "body", j = c(2:4)) %>%
  bg(part = "all", bg = "white")  %>%
  autofit() 

# Show the table
table_rels_vs_unrels

# Save as PNG
save_as_image(table_rels_vs_unrels, path = "display_items/Table_S7_rg_rels_unrels.png",background = "white")

# Save to excel
table_rels_vs_unrels_excel <- table_rels_vs_unrels$body$dataset
write.xlsx(table_rels_vs_unrels_excel, "display_items/Table_S7.xlsx")







