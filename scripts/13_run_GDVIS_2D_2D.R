#############################
## 12. Run GDVIS 2D.2D
## Script for GDVIS paper
## Created by: AB Thijssen
#############################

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
source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_2D_2D.R")



## 1. Calculate 2D-2D parameters ------------------------------------------------


# Load data 
processed_input_lists2D.2D <- readRDS("analyses/GDVIS/processed_input_lists_2D.2D_rels.rds")

# Run all
lapply(processed_input_lists2D.2D, function(x) {
  tryCatch(
    GDVIS_calc(x),
    error = function(e) {
      message("Error processing item: ", e$message)
      return(NULL)  }  )})

# Or run 1
GDVIS_calc(processed_input_lists2D.2D[15][[1]]) # onset-suic --> runs
GDVIS_calc(processed_input_lists2D.2D[4][[1]]) # CT - sev --> no
GDVIS_calc(processed_input_lists2D.2D[13][[1]]) # onset - sev --> no
GDVIS_calc(processed_input_lists2D.2D[20][[1]]) # suic - sev --> no
GDVIS_calc(processed_input_lists2D.2D[17][[1]]) # rec - SW --> no
GDVIS_calc(processed_input_lists2D.2D[19][[1]]) # sev - SW --> yes
GDVIS_calc(processed_input_lists2D.2D[20][[1]]) # sev - suic --> no
GDVIS_calc(processed_input_lists2D.2D[18][[1]]) # rec - suic --> no




## 2. Plot 2D-2D triangles -----------------------------------------------------



# Load triangle function
source("C:/Users/abthijssen/OneDrive - Amsterdam UMC/Documents/repositories/GDVIS/GDVIS_plot_2D_2D.R")

# Read in the parameters in lists
parameter_files_2D.2D <- list.files(path = "analyses/GDVIS/2D_2D", pattern = "2D_2D.triangle_parameters", full.names = T)

# Create the plots without showing them
lapply(parameter_files_2D.2D, function(file) {
  GDVIS_plot_2D_2D(file, show.rendering = FALSE)})

# Or create them one by one to see them
GDVIS_plot_2D_2D(parameter_files_2D.2D[1])



