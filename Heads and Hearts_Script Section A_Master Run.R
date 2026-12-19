####                                                                                       
###   The Heads and Hearts of Reducing Educational Inequities in Undergraduate STEM         #
###   Author list: Shangmou Xu, Anne M. Colgan, Carly A. Busch, Madison Meuler,             ##
##                Rachel B. Potter, Emilee A Baker, Linnea Bostrom, Yoon Ha Choi           ##
##                Vicente Velasco, Sarah L. Eddy, and Elli J. Theobald(1)                 ###
##                1:To whom correspondence should be addressed: ellij@uw.edu              ###
#                             Date: Dec. 18th, 2026                                       ###
####


# # # # # # # # # # # # # Script Section A: Master Run # # # # # # # # # # # #

###
# This script contains codes that 1) load all packages and 2) load all necessary files.  


# loading all packages needed
library(bayesplot)
library(blavaan)
library(broom.mixed)
library(brms)
library(cowplot)
library(DHARMa)
library(dplyr)
library(DT)
library(factoextra)
library(FactoMineR)
library(fedmatch)
library(fs)
library(gargle)
library(GGally)
library(ggbiplot)
library(ggdist)
library(ggpattern)
library(ggplot2)
library(ggstance)
library(googlesheets4)
library(gridExtra)
library(here)
library(hms)
library(khroma)
library(knitr)
library(lavaan)
library(lme4)
library(lmerTest)
library(maps)
library(missMDA)
library(modelsummary)
library(MuMIn)
library(openxlsx)
library(paletteer)
library(pandoc)
library(patchwork)
library(performance)
library(purrr)
library(readxl)
library(semTools)
library(shiny)
library(skimr)
library(stats)
library(stringr)
library(tibble)
library(tidygeocoder)
library(tidyr)
library(tidytext)
library(tidyverse)
library(wec)

# Loading data frames and RDS files; actual data is not provided, per Human Subject protections. 
MasterMerge <- read.csv("C:\\~path~\\MASTER_MERGE.csv")    # the student-level Master data with survey, gradebook, and video data
MasterMerge_out <- read.csv("C:\\~path~\\MASTER_MERGE_out.csv")   #out-of-sample master data
combined_LOO <- read.csv("C:\\~path~\\combined_LOO.csv")  # the classroom-level prediction output data and simulation output data with the classes that are within our main sample
combined_out <- read.csv("C:\\~path~\\combined_out.csv")  # the classroom-level prediction output data with our out-of-sample classes
combined_all <- read.csv("C:\\~path~\\combined_all.csv")  # the classroom-level prediction output data with both LOO and out-of-sample classes
summary <- read.csv("C:\\~path~\\summary.csv")  # the classroom-level summary of basic sample information
simulation <- read.csv("C:\\~path~\\SimuResults.csv")
instructor_effect <- read.csv("C:\\~path~\\ALInstructorEffects.csv")

All_CGN <- readRDS("C:\\~path~\\All_CGN.RDS") # the BSEM output for CGN students
All_FGN <- readRDS("C:\\~path~\\All_FGN.RDS")  # the BSEM output for FGN students
