#############################
## 11. Run GDVIS 2D
## Script for GDVIS paper
## Created by: AB Thijssen
#############################


## Libraries
library(purrr)
library(htmltools)
library(flextable)
library(officer)
library(scales)
library(tidyverse)
library(gridExtra)
library(grid)
library(ggplot2)

# Load triangle function (path depends on the laptop)
source("C:/Users/P085279/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_calc.R")
source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_calc.R")
source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_2D.R")


# For loop for MHQ and Nguyen
for (Type in c("MHQ", "Nguyen", "MHQ_unrels")) {

  # Load data 
  if(Type == "MHQ" | Type == "Nguyen") {
  processed_input_lists <- readRDS(paste0("analyses/GDVIS/processed_input_lists_", Type,"_rels.rds")) }
  if(Type == "MHQ_unrels") {  processed_input_lists <- readRDS("analyses/GDVIS/processed_input_lists_MHQ_unrels.rds")    }
  
  

### 1.1 Calculate 2D parameters ------------------------------------------------- 


# Apply GDVIS_calc to each first list in the nested list (only need one 2D triangle per subgroup)
lapply(processed_input_lists, function(sub_list) {
  # Use try to ensure errors are silently skipped
  tryCatch({
    # Take the first occurrence of the subtype
    sublist <- sub_list[[1]]
    
    # Remove all 3D info
    sublist$plot_3D <- FALSE
    sublist$name_ext <- NA
    sublist$name_con <- "Controls"
    sublist$rg_sub1.con_ext <- NA
    sublist$rg_sub2.con_ext <- NA
    sublist$rg_se_sub1.con_ext <- NA
    sublist$rg_se_sub2.con_ext <- NA
    sublist$optional_LDSC_rg_sub1.sub2_ext <- NA
    sublist$optional_LDSC_rg_se_sub1.sub2_ext <- NA
    sublist$optional_LDSC_rg_allcases.con_ext <- NA
    sublist$optional_LDSC_rg_se_allcases.con_ext <- NA
    sublist$h2_ext <- NA
    sublist$h2_se_ext <- NA
    sublist$pop.prev_ext <- NA
    sublist$folder_location <- paste0("analyses/GDVIS/2D/", Type)
    
    # Calculate the triangle parameters
    GDVIS_calc(sublist)
  })
})



## 1.2 Plot 2D triangles -------------------------------------------------------------------------



# Read in the parameters in lists
parameter_files <- list.files(path = paste0("analyses/GDVIS/2D/", Type),    pattern = "2D.triangle_parameters", full.names = T)

# Use function to plot 2D triangles and save them in the plots object (Note that they are also saved as individual figures through the function)
plots2D <- lapply(parameter_files, GDVIS_plot_2D, x_lower = -0.35, x_upper = 0.35, y_lower = -0.15, y_upper = 0.45) 

# Arrange the plots in a grid 
grid_layout <- do.call(grid.arrange, c(plots2D, ncol = 2, nrow = 4))

# Save the combined plots file
ggsave(paste0("analyses/GDVIS/2D/combined_triangles.2D.plot_",Type,".png"), grid_layout, width = 10, height = 18, dpi = 300)    




}
