#------------------------------------------------------------------------------#
# Cost-effectiveness analysis of blood-based tests dissemination 
# for colorectal cancer screening code repository
#
# Author: Pedro Nascimento de Lima (modified by Mohamed Albirair)
# See README.md for information on usage and licensing
#------------------------------------------------------------------------------#


# load standard packages --------------------------------------------------

# library(lubridate)
# library(randplot)
# library(dtplyr)
# library(showtext)
# library(yaml)
# library(readxl)
# library(janitor)
# library(svglite)
# library(officer)
# library(rvg)
# library(patchwork)

library(tidyverse)
# library(data.table)
#library(data.table, lib.loc="/app/software/R-Tidyverse/4.4.0-gfbf-2023b")
# conflicted::conflicts_prefer(dplyr::filter())
# conflicted::conflicts_prefer(data.table::first())
# conflicted::conflicts_prefer(data.table::hour())
# conflicted::conflicts_prefer(data.table::isoweek())
# conflicted::conflicts_prefer(data.table::mday())
# conflicted::conflicts_prefer(data.table::minute())
# conflicted::conflicts_prefer(data.table::month())
# conflicted::conflicts_prefer(data.table::quarter())
# conflicted::conflicts_prefer(data.table::second())
# conflicted::conflicts_prefer(data.table::wday())
# conflicted::conflicts_prefer(data.table::week())
# conflicted::conflicts_prefer(data.table::yday())
# conflicted::conflicts_prefer(data.table::year())

# load github packages ----------------------------------------------------

# library(crcspin)
# library(crcscreen)


# load settings
s <- yaml::read_yaml(here::here("settings.yml"))

# Home folder
s$home_dir <- here::here()

# R code
if (!exists("r_root")){
      r_root       <- here::here("R")
}
s$hpc_scripts_dir  <- here::here(r_root, "/hpc_scripts")
s$user_fns_dir     <- here::here(r_root, "/fnx")
s$user_scripts_dir <- here::here(r_root, "/scripts")

# Data
s$inputs_dir       <- here::here("./data")
if (!exists("dta_root")) {
      dta_root     <- here::here(s$home_dir, "data")
}
s$output_dir       <- here::here(dta_root, "/outputs")

# Source functions
invisible(sapply(X   = paste0(list.files(path       = s$user_fns_dir,
                                         pattern    = "*.R",
                                         full.names = T)),
                 FUN = source, echo = F))


# s$cisnet_crc_col   <- c("#66CD00", "#E9967A", "gray")
s$crc_output_col <- c(loss_imperf_adh = "#CCAD8F",
                      loss_perf_adh   = "#DE6E4B",
                      gain_imperf_adh = "#7C9885",
                      gain_perf_adh   = "#28666E")

s$crc_gradient <- c("#C55A38", "#DE6E4B", "#E48D69", "#EBAC87", "#F1CBA4", "#F7EAC2",
                    # "#C5F9D7", "#9ED4BD", "#77B0A3", "#4F8B88", "#28666E", "#1B494F")
                    # "#C5F9D7", "#A5E4BE", "#85D0A6", "#65BB8E", "#396A50", "#28666E", "#1B494F",
                    
                    "#C5F9D7", "#A8E6CF", "#8BCCB8", "#6EB2A2", "#51988C",
                    "#347E76", "#1B645F", "#1B494F")

# Scenario-defining parameters
s$scen_def_param <- c("scen_id", "scen_lab", "cohort",
                      "p_test", "p_adh", "f_test", "f_adh", "fucol_adh",
                      "scen_ctg")

# Full scenario labels
s$scen_lab_full <- c("no-screening",
                     "stay-the-course",
                     "blood-test-new-uptake",
                     "blood-test-switch")


# Load ggplot theme recursive function (reset ggplot theme specifications)
# Credit: https://github.com/tidyverse/ggplot2/issues/5694
source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/viz_ggplot/theme_recursive.R")


## Load functions/scripts from URLs
#-----check if connected to the internet:
# https://stackoverflow.com/questions/5076593/how-to-determine-if-you-have-an-internet-connection-in-r
if (curl::has_internet()) {
      # `not it`
      source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/misc/notin.R")
      
      # ggplot theme_caviz
      source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/viz_ggplot/theme_caviz.R")
      
      # Load decimal-to-ratio converter
      source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/misc/decimal_to_ratio.R")
            
      # Explore an .RData file
      source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/misc/explore_rdata_obj.R")
      
      # Save/Update an .RData file
      source("https://raw.githubusercontent.com/Mohamed-Albirair/my-R-functions/refs/heads/main/R/misc/save_rdata.R")
      
} else {
      # `not it`
      source(s$notin)
      
      # ggplot theme_caviz
      source(s$caviz_theme)
      
      # Load decimal-to-ratio converter
      source(s$decimal_to_ratio)
      
      # Explore an .RData file
      source(s$explore_rdata)
      
      # Save/update an .RData file
      source(s$save_rdata_file)
}