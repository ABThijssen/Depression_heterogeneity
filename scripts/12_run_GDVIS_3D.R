#############################
## 12. Run GDVIS 3D
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

# Libraries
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
source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_3D.R")


### 1. Calculate 3D parameters -------------------------------------------------


# Read in processed input lists
processed_input_lists <- readRDS("analyses/GDVIS/processed_input_lists_MHQ_rels.rds")

# Apply GDVIS_calc to each element in the nested list 
lapply(processed_input_lists, function(sub_list) {
  lapply(sub_list, GDVIS_calc)})

# Or with tryCatch
lapply(processed_input_lists, function(sub_list) {
  lapply(sub_list, function(item) {
    tryCatch( GDVIS_calc(item),
              error = function(e) {
                message("Error in GDVIS_calc: ", e$message)
                return(NULL)   }  )   })  })

# Run just one
GDVIS_calc(processed_input_lists[[1]][[1]]) # CT + COMP
GDVIS_calc(processed_input_lists[[4]][[1]]) # recurrence
processed_input_lists<- processed_input_lists[4]
temp <- processed_input_lists[[4]][[1]]




### 2. Plot 3D triangles -------------------------------------------------------


# Read in the parameters in lists
parameter_files_3D <- list.files(path = "analyses/GDVIS/3D/MHQ", pattern = "3D.triangle_parameters", full.names = T)

# Create the plots without showing them
lapply(parameter_files_3D, function(file) {
  GDVIS_plot_3D(file, show.rendering = FALSE)})

# Or create them one by one to see them
GDVIS_plot_3D(parameter_files_3D[52], show.rendering = T, show.names = F)



