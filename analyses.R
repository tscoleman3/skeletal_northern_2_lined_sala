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
# install.packages("Hmisc")
# install.packages("corrplot")
# install.packages("ggcorrplot")
# install.packages("reshape2")
# install.packages("glmmTMB")

library(dplyr)
library(fitdistrplus)
library(Hmisc)
library(corrplot)
library(ggcorrplot)
library(reshape2)
library(glmmTMB)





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

# create a dataset that includes one row per individ;
# avoids giving individs w/ more teeth measurements extra statistical weight
corr_dat <- dat %>%
  group_by(ID) %>%
  summarise(
    SVL = mean(SVL),
    otic_crest_number = first(otic_crest_number),
    maxillary_teeth_number = first(maxillary_teeth_number),
    dentary_teeth_number = first(dentary_teeth_number),
    maxillary_teeth_size = mean(maxillary_teeth_size, na.rm = TRUE),
    dentary_teeth_size = mean(dentary_teeth_size, na.rm = TRUE)
  )
summary(corr_dat)
head(corr_dat)
# now each individ contributes exactly one observation

# calculate correlation matrix
cor_matrix <- cor(corr_dat[, 2:7], use = "complete.obs")
cor_matrix

# obtain correlation tests (p-values)
cor_results <- rcorr(as.matrix(corr_dat[, 2:7]), type = "pearson")
cor_results$r # correlation coefficients
cor_results$P # p-values

# make correlation heatmap figure
corrplot(cor_matrix,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         tl.col = "black")

### nicer figure ###
# correlation matrix and p-value matrix
cor_r <- cor_results$r
cor_p <- cor_results$P

# change names for figure
colnames(cor_r) <- c("SVL",
                     "Otic\ncrest\ncount",
                     "Maxillary\ncount",
                     "Dentary\ncount",
                     "Maxillary\nsize",
                     "Dentary\nsize")

rownames(cor_r) <- colnames(cor_r)
colnames(cor_p) <- colnames(cor_r)
rownames(cor_p) <- rownames(cor_r)

# make heatmap

p <- ggcorrplot(cor_r,
                method = "square",
                type = "upper",
                lab = TRUE,
                lab_size = 3.6,
                outline.color = "white",
                colors = c("#B2182B", "white", "#2166AC")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 0, hjust = 0, vjust = 1),
        axis.text.y = element_text(),
        legend.position = "right") +
  labs(fill = "Pearson's r")
p


# convert matrices to long format
cor_df <- melt(cor_r, varnames = c("Var1", "Var2"), value.name = "r")
p_df   <- melt(cor_p,   varnames = c("Var1", "Var2"), value.name = "p")

plot_df <- left_join(cor_df, p_df, by = c("Var1", "Var2"))

# keep upper triangle only
nice_names <- c("SVL",
                "Otic\ncrest\ncount",
                "Maxillary\ncount",
                "Dentary\ncount",
                "Maxillary\nsize",
                "Dentary\nsize")
plot_df <- plot_df %>%
  mutate(
    Var1 = factor(Var1, levels = nice_names),
    Var2 = factor(Var2, levels = nice_names)
  ) %>%
  filter(as.numeric(Var1) <= as.numeric(Var2))

# significance labels
plot_df <- plot_df %>%
  mutate(sig = case_when(
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE      ~ ""
  ))

p2 <- ggplot(plot_df, aes(Var2, Var1, fill = r)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f%s", r, sig)), size = 5) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-1, 1), name = "Pearson's r") +
  coord_fixed() +
  theme_minimal(base_size = 17) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text.x = element_text(angle = 0, hjust = 0.5, vjust = 1),
    axis.text.y = element_text()
  )
p2

# save the figure
# ggsave("correlation_heatmap_publication.png",
#        plot = p2,
#        width = 8,
#        height = 6.5,
#        dpi = 600,
#        bg = "white")





##### ----------------------------------------------------------------------------------------------
##### HYPO 3 #####
##### ----------------------------------------------------------------------------------------------
# (3) is variation in skeletal element structure dependent on mating condition
# "do mating and non-mating individuals differ in cranial morphology?"
# glmm

# Response vars:
# •	otic crest number (ind)
# •	maxillary teeth count (ind)
# •	dentary teeth count (ind)
# •	maxillary tooth size (dat w/ random effect)
# •	dentary tooth size (dat w/ random effect)
# Predictor:
#   •	mating condition

mean(ind_dat$maxillary_teeth_number)
var(ind_dat$maxillary_teeth_number)
mean(ind_dat$dentary_teeth_number)
var(ind_dat$dentary_teeth_number)
# data are overdispersed

# check dists of response vars
descdist(ind_dat$otic_crest_number,
         discrete = FALSE,
         boot = 500)
descdist(ind_dat$maxillary_teeth_number,
         discrete = TRUE,
         boot = 500)
descdist(ind_dat$dentary_teeth_number,
         discrete = TRUE,
         boot = 500)
descdist(dat$dentary_teeth_size,
         discrete = FALSE,
         boot = 500)
# assuming a normal

### fit models ###
fit_otic_crest <- lm(otic_crest_number ~ mating_condition, 
                     data = ind_dat)
fit_max_count <- lm(maxillary_teeth_number ~ mating_condition, 
                    data = ind_dat)
fit_den_count <- lm(dentary_teeth_number ~ mating_condition, 
                    data = ind_dat)
fit_max_size <- glmmTMB(maxillary_teeth_size ~ mating_condition + (1 | ID), 
                        family = gaussian(),
                        data = dat)
fit_den_size <- glmmTMB(dentary_teeth_size ~ mating_condition + (1 | ID),
                        family = gaussian(),
                        data = dat)

summary(fit_otic_crest)
summary(fit_max_count)
summary(fit_den_count)
confint(fit_den_count)
summary(fit_max_size)
confint(fit_max_size)
summary(fit_den_size)

##### ----------------------------------------------------------------------------------------------
##### HYPO 4 #####
##### ----------------------------------------------------------------------------------------------
# (3) is variation in skeletal element structure dependent on SVL
# glmm
