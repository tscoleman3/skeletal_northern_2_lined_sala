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

# create an individual-level dataset
ind_dat <- dat %>%
  group_by(ID) %>%
  summarise(
    SVL = mean(SVL, na.rm = TRUE),
    otic_crest_number = first(otic_crest_number),
    maxillary_teeth_number = first(maxillary_teeth_number),
    dentary_teeth_number = first(dentary_teeth_number),
    mating_condition = first(mating_condition)
  ) %>% 
  as.data.frame()
# now ind_dat has one row per individual

# otic crest variation
mean(ind_dat$otic_crest_number)
sd(ind_dat$otic_crest_number)
range(ind_dat$otic_crest_number)

# maxillary teeth count variation
mean(ind_dat$maxillary_teeth_number)
sd(ind_dat$maxillary_teeth_number)
range(ind_dat$maxillary_teeth_number)

# dentary teeth count variation
mean(ind_dat$dentary_teeth_number)
sd(ind_dat$dentary_teeth_number)
range(ind_dat$dentary_teeth_number)

# maxillary tooth size variation
mean(dat$maxillary_teeth_size, na.rm = TRUE)
sd(dat$maxillary_teeth_size, na.rm = TRUE)
range(dat$maxillary_teeth_size, na.rm = TRUE)

# dentary tooth size variation
mean(dat$dentary_teeth_size, na.rm = TRUE)
sd(dat$dentary_teeth_size, na.rm = TRUE)
range(dat$dentary_teeth_size, na.rm = TRUE)

# coefficient of variation helps compare traits with different units
cv <- function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE) * 100
cv(ind_dat$otic_crest_number)
cv(ind_dat$maxillary_teeth_number)
cv(ind_dat$dentary_teeth_number)
cv(dat$maxillary_teeth_size)
cv(dat$dentary_teeth_size)

# dat_summary <- dat %>%
#   summarise(
#     mean_max_size = mean(maxillary_teeth_size, na.rm = TRUE),
#     sd_max_size = sd(maxillary_teeth_size, na.rm = TRUE),
#     min_max_size = min(maxillary_teeth_size, na.rm = TRUE),
#     max_max_size = max(maxillary_teeth_size, na.rm = TRUE),
#     
#     mean_den_size = mean(dentary_teeth_size, na.rm = TRUE),
#     sd_den_size = sd(dentary_teeth_size, na.rm = TRUE),
#     min_den_size = min(dentary_teeth_size, na.rm = TRUE),
#     max_den_size = max(dentary_teeth_size, na.rm = TRUE)
#   )
# dat_summary





##### ----------------------------------------------------------------------------------------------
##### HYPO 2 #####
##### ----------------------------------------------------------------------------------------------
# (2) is any variation within skeletal elements dependent on each other
# correlation matrix; Pearson's R

ind_dat <- dat %>%
  group_by(ID) %>%
  summarise(
    SVL = mean(SVL),
    otic_crest_number = mean(otic_crest_number),
    maxillary_teeth_number = mean(maxillary_teeth_number),
    dentary_teeth_number = mean(dentary_teeth_number),
    maxillary_teeth_size = mean(maxillary_teeth_size),
    dentary_teeth_size = mean(dentary_teeth_size)
  )

cor_matrix <- cor(ind_dat[, 2:6], use = "complete.obs")

cor_matrix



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
