# PI Dustin Siegel 
# *Eurycea bislineata* (Northern Two-lined Salamander)
# skeletal elements and mating condition

# please direct any questions about 
# the code to Tyler Steven Coleman

##### ----------------------------------------------------------------------------------------------
##### HYPOTHESES TO BE TESTED #####
##### ----------------------------------------------------------------------------------------------
# from Chris Murray's email:
#' (1) how much variation exists in skeletal 
#'     elements of the head in E. bislineata
#' (2) are any variations within skeletal elements
#'     of the head dependent on each other; (correlation matrix)
#' (3) are variations in skeletal element structures
#'     of the head dependent on mating condition; (glms)
#' (4) are variations in skeletal element structures
#'     of the head dependent on snout through vent length (glms)

# teeth size in microns (um)





##### ----------------------------------------------------------------------------------------------
##### PACKAGES NEEDED #####
##### ----------------------------------------------------------------------------------------------
# install.packages("dplyr")
# install.packages("fitdistrplus")

library(dplyr)
library(fitdistrplus)





##### ----------------------------------------------------------------------------------------------
##### DATA #####
##### ----------------------------------------------------------------------------------------------
dat <- read.csv("dustin_2025_data.csv",
                header = TRUE)
head(dat)
summary(dat)

# make ID a factor
dat$ID <- as.factor(dat$ID)

# make maxillary teeth size numeric
dat$maxillary_teeth_size <- as.numeric(dat$maxillary_teeth_size)

# make mating condition a factor
dat$mating_condition <- as.factor(dat$mating_condition)

summary(dat) # everything looks good





##### ----------------------------------------------------------------------------------------------
##### HYPO 1 #####
##### ----------------------------------------------------------------------------------------------
# (1) how much variation exists in skeletal elements of the head
# summary stats; mean, sd, and range

dat_summary <- dat %>%
  summarise(
    mean_otic = mean(otic_crest_number, na.rm = TRUE),
    sd_otic = sd(otic_crest_number, na.rm = TRUE),
    min_otic = min(otic_crest_number, na.rm = TRUE),
    max_otic = max(otic_crest_number, na.rm = TRUE),
    
    mean_max_teeth = mean(maxillary_teeth_number, na.rm = TRUE),
    sd_max_teeth = sd(maxillary_teeth_number, na.rm = TRUE),
    min_max_teeth = min(maxillary_teeth_number, na.rm = TRUE),
    max_max_teeth = max(maxillary_teeth_number, na.rm = TRUE),
    
    mean_den_teeth = mean(dentary_teeth_number, na.rm = TRUE),
    sd_den_teeth = sd(dentary_teeth_number, na.rm = TRUE),
    min_den_teeth = min(dentary_teeth_number, na.rm = TRUE),
    max_den_teeth = max(dentary_teeth_number, na.rm = TRUE),
    
    mean_max_size = mean(maxillary_teeth_size, na.rm = TRUE),
    sd_max_size = sd(maxillary_teeth_size, na.rm = TRUE),
    min_max_size = min(maxillary_teeth_size, na.rm = TRUE),
    max_max_size = max(maxillary_teeth_size, na.rm = TRUE),
    
    mean_den_size = mean(dentary_teeth_size, na.rm = TRUE),
    sd_den_size = sd(dentary_teeth_size, na.rm = TRUE),
    min_den_size = min(dentary_teeth_size, na.rm = TRUE),
    max_den_size = max(dentary_teeth_size, na.rm = TRUE)
  )
dat_summary





##### ----------------------------------------------------------------------------------------------
##### HYPO 2 #####
##### ----------------------------------------------------------------------------------------------
# (2) is any variation within skeletal elements dependent on each other
# correlation matrix; Pearson's R





##### ----------------------------------------------------------------------------------------------
##### HYPO 3 #####
##### ----------------------------------------------------------------------------------------------
# (3) is variation in skeletal element structure dependent on mating condition
# glmm





##### ----------------------------------------------------------------------------------------------
##### HYPO 4 #####
##### ----------------------------------------------------------------------------------------------
# (3) is variation in skeletal element structure dependent on SVL
# glmm
