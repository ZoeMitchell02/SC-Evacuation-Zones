# 01_Setup.R

# Author: Zoe Mitchell
# Created: Aug 15, 2025
# Last modified: Aug 15, 2025
# Purpose: This script sets up everything that is needed to run the analysis.



###### 1. Load Required Packages ######

rm(list = ls()) # Clear the environment
if (!require("pacman")) install.packages("pacman")
library("pacman") # Load pacman for package management

# Load the packages

pacman::p_load(
  dbscan,
  httr, lubridate, raster, sf, curl, terra, scales, reshape2, knitr,
  xtable, arrow, tmap, rmapshaper, ggplot2, dplyr, extrafont, rvest,
  concaveman, igraph, ggpubr, gtable, grid, gridExtra, cowplot,
  osmdata, tidyverse, tigris, httr2, rlang, esri2sf
)


###### 2. Set Directories ######


main_dir <- file.path('/Users/zoemitchell/The Lab Dropbox/Zoe Mitchell')
output_dir <- file.path(main_dir, "/SC Brief/output")
data_dir <- file.path(main_dir, "/SC Brief/data")

# EIF

eif_loc_age <- paste0(main_dir, "/Environmental Inequality Lab Shared Workspace/Data/Gridded_EIF/Age_Race_Sex/")

eif_loc_inc <- paste0(main_dir, "/Environmental Inequality Lab Shared Workspace/Data/Gridded_EIF/Race_Income/")

# Shape Files

shapefiles_loc <- paste0(main_dir, "/Environmental Inequality Lab Shared Workspace/Real-Time/shapefiles/")
if (!dir.exists(shapefiles_loc)) dir.create(shapefiles_loc, recursive = TRUE)



###### 3. Set User-Defined Inputs ######




###### 4. Set Color Palette ######


# Define the color palette for the race-income distribution plots

race_inc_dist_colors <- c("Exposed" = "#1a3e59", "County" = "#4682b4", "State" = "#5ba3d1", "National" = "#87CEEB")




###### 5. Define Functions ######


# source(file.path(code_dir, "defining_functions.R"))