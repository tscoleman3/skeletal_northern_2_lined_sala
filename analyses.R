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
# install.packages("emmeans")
# install.packages("patchwork")

library(dplyr)
library(fitdistrplus)
library(Hmisc)
library(corrplot)
library(ggcorrplot)
library(reshape2)
library(glmmTMB)
library(emmeans)
library(patchwork)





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
    dentary_teeth_size = mean(dentary_teeth_size, na.rm = TRUE))
summary(corr_dat)
head(corr_dat)
# now each individ contributes exactly one observation

# calculate correlation matrix
cor_matrix <- cor(corr_dat[, 3:7], use = "complete.obs")
cor_matrix

# obtain correlation tests (p-values)
cor_results <- rcorr(as.matrix(corr_dat[, 3:7]), type = "pearson")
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
colnames(cor_r) <- c("Otic/\nsquamosal\ncrest\nnumber",
                     "Maxillary\nnumber",
                     "Dentary\nnumber",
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
nice_names <- c("Otic/\nsquamosal\ncrest\nnumber",
                "Maxillary\nnumber",
                "Dentary\nnumber",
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
# ggsave("figure3.pdf",
#        plot = p2,
#        width = 8,
#        height = 6.5,
#        device = cairo_pdf,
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
confint(fit_den_size)

### make figure ###
# make individ level plotting dataset
plot_dat <- dat %>%
  group_by(ID) %>%
  summarise(
    mating_condition = first(mating_condition),
    otic_crest_number = first(otic_crest_number),
    maxillary_teeth_number = first(maxillary_teeth_number),
    dentary_teeth_number = first(dentary_teeth_number),
    maxillary_teeth_size = mean(maxillary_teeth_size, na.rm = TRUE),
    dentary_teeth_size = mean(dentary_teeth_size, na.rm = TRUE))

# relabel x-axis categories so they look nice
plot_dat$mating_condition <- factor(plot_dat$mating_condition,
                                    levels = c("mating", "non_mating"),
                                    labels = c("Mating", "Non-mating"))

# extract estiamted means and 95% CIs from models
emm_otic <- emmeans(fit_otic_crest, ~ mating_condition)
emm_max_count <- emmeans(fit_max_count, ~ mating_condition)
emm_den_count <- emmeans(fit_den_count, ~ mating_condition)
emm_max_size <- emmeans(fit_max_size, ~ mating_condition)
emm_den_size <- emmeans(fit_den_size, ~ mating_condition)

otic_df <- as.data.frame(emm_otic)
max_count_df <- as.data.frame(emm_max_count)
den_count_df <- as.data.frame(emm_den_count)
max_size_df <- as.data.frame(emm_max_size)
den_size_df <- as.data.frame(emm_den_size)

# relabel x-axis categories so they look nice
otic_df$mating_condition <- factor(otic_df$mating_condition,
                                   levels = c("mating", "non_mating"),
                                   labels = c("Mating", "Non-mating"))
max_count_df$mating_condition <- factor(max_count_df$mating_condition,
                                        levels = c("mating", "non_mating"),
                                        labels = c("Mating", "Non-mating"))
den_count_df$mating_condition <- factor(den_count_df$mating_condition,
                                        levels = c("mating", "non_mating"),
                                        labels = c("Mating", "Non-mating"))
max_size_df$mating_condition <- factor(max_size_df$mating_condition,
                                       levels = c("mating", "non_mating"),
                                       labels = c("Mating", "Non-mating"))
den_size_df$mating_condition <- factor(den_size_df$mating_condition,
                                       levels = c("mating", "non_mating"),
                                       labels = c("Mating", "Non-mating"))

# make each plot within figure
count_range <- range(c(plot_dat$maxillary_teeth_number,
                       plot_dat$dentary_teeth_number))

size_range <- range(c(plot_dat$maxillary_teeth_size,
                      plot_dat$dentary_teeth_size))

# otic crest
p_otic <- ggplot(plot_dat, aes(x = mating_condition, 
                               y = otic_crest_number,
                               color = mating_condition)) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.25, size = 2) +
  geom_point(data = otic_df, aes(x = mating_condition, y = emmean,
                                 color = mating_condition),
             inherit.aes = FALSE, size = 4, shape = 15) +
  geom_errorbar(data = otic_df,
                aes(x = mating_condition, ymin = lower.CL, ymax = upper.CL,
                    color = mating_condition),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.8) +
  scale_color_manual(values = c("Mating" = "black",
                                "Non-mating" = "gray50")) +
  labs(x = NULL, y = "Otic/Squamosal\n Crest Number") +
  theme_classic(base_size = 14) + 
  theme(legend.position = "none")
p_otic
# max count
p_max_count <- ggplot(plot_dat, aes(x = mating_condition, 
                                    y = maxillary_teeth_number,
                                    color = mating_condition)) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.25, size = 2) +
  geom_point(data = max_count_df, aes(x = mating_condition, y = emmean,
                                      color = mating_condition),
             inherit.aes = FALSE, size = 4, shape = 15) +
  geom_errorbar(data = max_count_df,
                aes(x = mating_condition, ymin = lower.CL, ymax = upper.CL,
                    color = mating_condition),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.8) +
  scale_color_manual(values = c("Mating" = "black",
                                "Non-mating" = "gray50")) +
  ylim(count_range) +
  labs(x = NULL, y = "Maxillary Number") +
  theme_classic(base_size = 14) + 
  theme(legend.position = "none")
p_max_count
# den count
p_den_count <- ggplot(plot_dat, aes(x = mating_condition, 
                                    y = dentary_teeth_number,
                                    color = mating_condition)) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.25, size = 2) +
  geom_point(data = den_count_df, aes(x = mating_condition, y = emmean,
                                      color = mating_condition),
             inherit.aes = FALSE, size = 4, shape = 15) +
  geom_errorbar(data = den_count_df,
                aes(x = mating_condition, ymin = lower.CL, ymax = upper.CL,
                    color = mating_condition),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.8) +
  scale_color_manual(values = c("Mating" = "black",
                                "Non-mating" = "gray50")) +
  ylim(count_range) +
  labs(x = NULL, y = "Dentary Number") +
  theme_classic(base_size = 14) + 
  theme(legend.position = "none")
p_den_count
# max size
p_max_size <- ggplot(plot_dat, aes(x = mating_condition, 
                                   y = maxillary_teeth_size,
                                   color = mating_condition)) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.25, size = 2) +
  geom_point(data = max_size_df, aes(x = mating_condition, y = emmean,
                                     color = mating_condition),
             inherit.aes = FALSE, size = 4, shape = 15) +
  geom_errorbar(data = max_size_df,
                aes(x = mating_condition, ymin = asymp.LCL, ymax = asymp.UCL,
                    color = mating_condition),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.8) +
  scale_color_manual(values = c("Mating" = "black",
                                "Non-mating" = "gray50")) +
  ylim(size_range) +
  labs(x = NULL, y = expression("Maxillary Size ("*mu*"m)")) +
  annotate("text", x = 1.5, 
           y = max(plot_dat$maxillary_teeth_size, na.rm = TRUE),
           label = "*", size = 10) +
  theme_classic(base_size = 14) + 
  theme(legend.position = "none")
p_max_size
# den size
p_den_size <- ggplot(plot_dat, aes(x = mating_condition,
                                   y = dentary_teeth_size, 
                                   color = mating_condition)) +
  geom_jitter(width = 0.08, height = 0, alpha = 0.25, size = 2) +
  geom_point(data = den_size_df, aes(x = mating_condition, y = emmean,
                                     color = mating_condition),
             inherit.aes = FALSE, size = 4, shape = 15) +
  geom_errorbar(data = den_size_df,
                aes(x = mating_condition, ymin = asymp.LCL, ymax = asymp.UCL,
                    color = mating_condition),
                inherit.aes = FALSE, width = 0.12, linewidth = 0.8) +
  scale_color_manual(values = c("Mating" = "black",
                                "Non-mating" = "gray50")) +
  ylim(size_range) +
  annotate("text", x = 1.5, 
           y = max(plot_dat$maxillary_teeth_size, na.rm = TRUE),
           label = "*", size = 10) +
  labs(x = NULL, y = expression("Dentary Size ("*mu*"m)")) +
  theme_classic(base_size = 14) + 
  theme(legend.position = "none")
p_den_size

# arrange the layout
top_row <- plot_spacer() + p_otic + plot_spacer()
mid_row <- p_max_count + p_den_count
bot_row <- p_max_size + p_den_size

final_fig <- top_row / mid_row / bot_row +
  plot_layout(widths = c(1, 1, 1)) +
  plot_annotation(tag_levels = "A")

final_fig

# save figure
# ggsave("mating_condition_figure.png",
#        plot = final_fig,
#        width = 8,
#        height = 10,
#        dpi = 600,
#        bg = "white")
# ggsave("figure4.pdf",
#        plot = final_fig,
#        width = 8,
#        height = 10,
#        device = cairo_pdf,
#        bg = "white")


##### ----------------------------------------------------------------------------------------------
##### HYPO 4 #####
##### ----------------------------------------------------------------------------------------------
# (3) is variation in skeletal element structure dependent on SVL

# Response vars:
# •	otic crest number (ind)
# •	maxillary teeth count (ind)
# •	dentary teeth count (ind)
# •	maxillary tooth size (dat w/ random effect)
# •	dentary tooth size (dat w/ random effect)
# Predictor:
#   •	SVL

# already know the data because we used these response vars above

# fit models 
fit_otic_svl <- lm(otic_crest_number ~ SVL, data = ind_dat)
fit_max_count_svl <- lm(maxillary_teeth_number ~ SVL, data = ind_dat)
fit_den_count_svl <- lm(dentary_teeth_number ~ SVL, data = ind_dat)
fit_max_size_svl <- glmmTMB(maxillary_teeth_size ~ SVL + (1 | ID),
                            data = dat,
                            family = gaussian())
fit_den_size_svl <- glmmTMB(dentary_teeth_size ~ SVL + (1 | ID),
                            data = dat,
                            family = gaussian())

summary(fit_otic_svl)
confint(fit_otic_svl)
summary(fit_max_count_svl)
confint(fit_max_count_svl)
summary(fit_den_count_svl)
confint(fit_den_count_svl)
summary(fit_max_size_svl)
confint(fit_max_size_svl)
summary(fit_den_size_svl)
confint(fit_den_size_svl)

### create figure ###
# plotting dataset
plot_dat_svl <- dat %>%
  group_by(ID) %>%
  summarise(
    SVL = first(SVL),
    otic_crest_number = first(otic_crest_number),
    maxillary_teeth_number = first(maxillary_teeth_number),
    dentary_teeth_number = first(dentary_teeth_number),
    maxillary_teeth_size = mean(maxillary_teeth_size, na.rm = TRUE),
    dentary_teeth_size = mean(dentary_teeth_size, na.rm = TRUE))

# prediction data for smooth lines and 95% CIs
# sequence of SVL values for predictions
new_svl <- data.frame(
  SVL = seq(min(plot_dat_svl$SVL, na.rm = TRUE),
            max(plot_dat_svl$SVL, na.rm = TRUE),
            length.out = 200))

# LM predictions
pred_otic <- cbind(new_svl,
                   as.data.frame(predict(fit_otic_svl, newdata = new_svl,
                                         interval = "confidence")))

pred_max_count <- cbind(new_svl,
                        as.data.frame(predict(fit_max_count_svl, newdata = new_svl,
                                              interval = "confidence")))

pred_den_count <- cbind(new_svl,
                        as.data.frame(predict(fit_den_count_svl, newdata = new_svl,
                                              interval = "confidence")))

# glmmTMB predictions
pred_max_size <- new_svl
p1 <- predict(fit_max_size_svl, newdata = new_svl, se.fit = TRUE, re.form = NA)
pred_max_size$fit <- p1$fit
pred_max_size$lwr <- p1$fit - 1.96 * p1$se.fit
pred_max_size$upr <- p1$fit + 1.96 * p1$se.fit

pred_den_size <- new_svl
p2 <- predict(fit_den_size_svl, newdata = new_svl, se.fit = TRUE, re.form = NA)
pred_den_size$fit <- p2$fit
pred_den_size$lwr <- p2$fit - 1.96 * p2$se.fit
pred_den_size$upr <- p2$fit + 1.96 * p2$se.fit

# shared y-axis ranges
count_range <- range(c(plot_dat_svl$maxillary_teeth_number,
                       plot_dat_svl$dentary_teeth_number),
                     na.rm = TRUE)
size_range <- range(c(plot_dat_svl$maxillary_teeth_size,
                      plot_dat_svl$dentary_teeth_size),
                    na.rm = TRUE)

# otic crest
p_otic_svl <- ggplot(plot_dat_svl, aes(x = SVL, y = otic_crest_number)) +
  geom_point(alpha = 0.3, size = 2, color = "gray50") +
  geom_ribbon(data = pred_otic,
              aes(x = SVL, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pred_otic,
            aes(x = SVL, y = fit),
            inherit.aes = FALSE, linewidth = 2) +
  labs(x = "SVL (mm)", y = "Otic/Squamosal\n Crest Number") +
  theme_classic(base_size = 14)
p_otic_svl
# max count
p_max_count_svl <- ggplot(plot_dat_svl, aes(x = SVL, y = maxillary_teeth_number)) +
  geom_point(alpha = 0.3, size = 2, color = "gray50") +
  geom_ribbon(data = pred_max_count,
              aes(x = SVL, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pred_max_count,
            aes(x = SVL, y = fit),
            inherit.aes = FALSE, linewidth = 2) +
  coord_cartesian(ylim = count_range) +
  labs(x = "SVL (mm)", y = "Maxillary Number") +
  theme_classic(base_size = 14)
p_max_count_svl
# den count
p_den_count_svl <- ggplot(plot_dat_svl, aes(x = SVL, y = dentary_teeth_number)) +
  geom_point(alpha = 0.3, size = 2, color = "gray50") +
  geom_ribbon(data = pred_den_count,
              aes(x = SVL, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pred_den_count,
            aes(x = SVL, y = fit),
            inherit.aes = FALSE, linewidth = 2) +
  coord_cartesian(ylim = count_range) +
  labs(x = "SVL (mm)", y = "Dentary Number") +
  theme_classic(base_size = 14)
p_den_count_svl
# max size
p_max_size_svl <- ggplot(plot_dat_svl, aes(x = SVL, y = maxillary_teeth_size)) +
  geom_point(alpha = 0.3, size = 2, color = "gray50") +
  geom_ribbon(data = pred_max_size,
              aes(x = SVL, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pred_max_size,
            aes(x = SVL, y = fit),
            inherit.aes = FALSE, linewidth = 2) +
  coord_cartesian(ylim = size_range) +
  labs(x = "SVL (mm)", y = expression("Maxillary Size ("*mu*"m)")) +
  theme_classic(base_size = 14)
p_max_size_svl
# den size
p_den_size_svl <- ggplot(plot_dat_svl, aes(x = SVL, y = dentary_teeth_size)) +
  geom_point(alpha = 0.3, size = 2, color = "gray50") +
  geom_ribbon(data = pred_den_size,
              aes(x = SVL, ymin = lwr, ymax = upr),
              inherit.aes = FALSE, alpha = 0.15) +
  geom_line(data = pred_den_size,
            aes(x = SVL, y = fit),
            inherit.aes = FALSE, linewidth = 2) +
  coord_cartesian(ylim = size_range) +
  annotate("text", x = 39, 
           y = 350, na.rm = TRUE,
           label = "*", size = 10) +
  labs(x = "SVL (mm)", y = expression("Dentary Size ("*mu*"m)")) +
  theme_classic(base_size = 14)
p_den_size_svl

# arrange subplots
top_row <- plot_spacer() + p_otic_svl + plot_spacer()
mid_row <- p_max_count_svl + p_den_count_svl
bot_row <- p_max_size_svl + p_den_size_svl

final_fig_svl <- top_row / mid_row / bot_row +
  plot_layout(widths = c(1, 1, 1)) +
  plot_annotation(tag_levels = "A")

final_fig_svl

# save figure
# ggsave("svl_figure.png",
#        plot = final_fig_svl,
#        width = 8,
#        height = 10,
#        dpi = 600,
#        bg = "white")
# ggsave("figure5.pdf",
#        plot = final_fig_svl,
#        width = 8,
#        height = 10,
#        device = cairo_pdf,
#        bg = "white")


# dustin wants EPS files
# try saving EPS files
# ggsave("figure3.eps",
#        plot = p2,
#        width = 8,
#        height = 6.5,
#        device = cairo_ps,
#        fallback_resolution = 600,
#        bg = "white")
# ggsave("figure4.eps",
#        plot = final_fig,
#        width = 8,
#        height = 10,
#        device = cairo_ps,
#        fallback_resolution = 600,
#        bg = "white")
# ggsave("figure5.eps",
#        plot = final_fig_svl,
#        width = 8,
#        height = 10,
#        device = cairo_ps,
#        fallback_resolution = 600,
#        bg = "white")


