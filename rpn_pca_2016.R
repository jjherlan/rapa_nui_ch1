# Rapa Nui
# Benthic 2016
# Percent Cover

# Load packages
require(tidyverse)
require(vegan)
require(ggpubr)
require(broom)

setwd('E:/dissertation/ch1')

rpn_2016.multi1 <- read_csv("rpn_2016_main.sum1.csv")

rpn_2016.multi2 <- read_csv("rpn_2016_main.cover2.csv") %>%
  unite("site", location, depth) %>%
  mutate(
    #    coast = c('N', 'N', 'N', 'W', 'W', 'W',
    #              'W', 'W', 'W', 'S', 'S', 'S'),
    p05 = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "D (four)",
      site == "mtt_md" ~ "B (two)",
      site == "mtt_dp" ~ "B (two)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "C (three)",
      site == "se_sh" ~ "D (four)",
      site == "se_md" ~ "D (four)",
      site == "se_dp" ~ "C (three)"),
    p001 = case_when(
      site == "ana_sh" ~ "one",
      site == "ana_md" ~ "one",
      site == "ana_dp" ~ "one",
      site == "mtt_sh" ~ "two",
      site == "mtt_md" ~ "one",
      site == "mtt_dp" ~ "one",
      site == "man_sh" ~ "one",
      site == "man_md" ~ "one",
      site == "man_dp" ~ "two",
      site == "se_sh" ~ "two",
      site == "se_md" ~ "two",
      site == "se_dp" ~ "two")
  ) 

rpn_2016.multi1 <- read_csv("rpn_2016_main.sum1.csv")

# PCA p001, 2-groups

rpn_2016_env <-
  rpn_2016.multi1 %>%
  dplyr::select(-c(location, hard_coral_other, non_reef)) %>%
   mutate(#coast = c('N', 'N', 'N', 'W', 'W', 'W',
  #                  'W', 'W', 'W', 'S', 'S', 'S'),
         p05 = case_when(
           site == "ana_sh" ~ "one",
           site == "ana_md" ~ "one",
           site == "ana_dp" ~ "one",
           site == "mtt_sh" ~ "four",
           site == "mtt_md" ~ "two",
           site == "mtt_dp" ~ "two",
           site == "man_sh" ~ "one",
           site == "man_md" ~ "one",
           site == "man_dp" ~ "three",
           site == "se_sh" ~ "four",
           site == "se_md" ~ "four",
           site == "se_dp" ~ "three"),
         p001 = case_when(
           site == "ana_sh" ~ "one",
           site == "ana_md" ~ "one",
           site == "ana_dp" ~ "one",
           site == "mtt_sh" ~ "two",
           site == "mtt_md" ~ "one",
           site == "mtt_dp" ~ "one",
           site == "man_sh" ~ "one",
           site == "man_md" ~ "one",
           site == "man_dp" ~ "two",
           site == "se_sh" ~ "two",
           site == "se_md" ~ "two",
           site == "se_dp" ~ "two"),
         wave = case_when(
           site == "ana_sh" ~ "Low",
           site == "ana_md" ~ "Low",
           site == "ana_dp" ~ "Low",
           site == "mtt_sh" ~ "High",
           site == "mtt_md" ~ "Low",
           site == "mtt_dp" ~ "Low",
           site == "man_sh" ~ "Low",
           site == "man_md" ~ "Low",
           site == "man_dp" ~ "High",
           site == "se_sh" ~ "High",
           site == "se_md" ~ "High",
           site == "se_dp" ~ "High")
   )
  # ) %>%
  # mutate_at(vars(depth, site, p05, p001, wave), factor) %>%
  # pivot_longer(
  #   cols = abiotic:turf, 
  #   names_to = "group", 
  #   values_to = "cover_mean"
  # ) %>%
  # mutate_at(vars(group), factor)
#  relocate(coast, .before = depth) # %>%
#  relocate(site, .before = coast)

rpn_2016.multi1 <- read_csv("rpn_2016_main.sum1.csv")

rpn_2016.multi2 <- read_csv("rpn_2016_main.cover2.csv") %>%
  unite("site", location, depth) %>%
  mutate(
    #    coast = c('N', 'N', 'N', 'W', 'W', 'W',
    #              'W', 'W', 'W', 'S', 'S', 'S'),
    p05 = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "D (four)",
      site == "mtt_md" ~ "B (two)",
      site == "mtt_dp" ~ "B (two)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "C (three)",
      site == "se_sh" ~ "D (four)",
      site == "se_md" ~ "D (four)",
      site == "se_dp" ~ "C (three)"),
    p001 = case_when(
      site == "ana_sh" ~ "one",
      site == "ana_md" ~ "one",
      site == "ana_dp" ~ "one",
      site == "mtt_sh" ~ "two",
      site == "mtt_md" ~ "one",
      site == "mtt_dp" ~ "one",
      site == "man_sh" ~ "one",
      site == "man_md" ~ "one",
      site == "man_dp" ~ "two",
      site == "se_sh" ~ "two",
      site == "se_md" ~ "two",
      site == "se_dp" ~ "two")
  ) 
#%>%
#relocate(coast, .before = depth) %>%
#relocate(site, .before = coast)


rpn_2016.multi3 <- 
  rpn_2016.multi2 %>%
  dplyr::group_by(p001, group) %>%
  dplyr::summarise(mean = mean(cover), .groups = "drop")

rpn_2016.p05 <- 
  rpn_2016.multi2 %>%
  dplyr::group_by(p001, group) %>%
  dplyr::summarise(mean = mean(cover), .groups = "drop")

rpn_2016.multi2 <-
  rpn_2016.multi1 %>%
  mutate_at(vars(site, location, depth), factor) %>%
  dplyr::select(-c(location, depth, hard_coral_other, non_reef)) %>%
  relocate(site, .before = abiotic) %>%
  column_to_rownames(var = "site")

rpn_2016.multi3 <-
  rpn_2016.multi1 %>%
  dplyr::select(-c(location, hard_coral_other, non_reef)) %>%
  mutate(coast = c('N', 'N', 'N', 'W', 'W', 'W',
                   'W', 'W', 'W', 'S', 'S', 'S')) %>%
  relocate(coast, .before = depth) %>%
  relocate(site, .before = coast) 
# %>%
# column_to_rownames(var = "site")

# write_csv(rpn_2016.multi2, "rpn_2016.multi2.csv")
# write_csv(rpn_2016.multi3, "rpn_2016.multi3.csv")

# PCA p001, 2-groups
# PCA Set-up

rpn_benthic_2016.sqrt <- sqrt(rpn_2016.mat1)

rpn_2016.pca1.sqrt <- prcomp(rpn_benthic_2016.sqrt,  scale = TRUE)

rpn_2016_pca_data <- as.data.frame(
  rpn_2016.pca1.sqrt$x[, 1:2]
) # extract first two columns and convert to data frame

rpn_2016_pca_data2 <- cbind(rpn_2016_pca_data, 
                            #rpn_2016_env$coast, 
                            rpn_2016_env$depth,
                            # rpn_2016_env$site2,
                            # rpn_2016_env$p001,
                            rpn_2016_env$p05,
                            rpn_2016_env$p001,
                            rpn_2016_env$wave
) # bind by columns

colnames(rpn_2016_pca_data2) <- c("PC1", "PC2", "depth", "p05", "p001", "wave") # change column names

ggplot(rpn_2016_pca_data2) +
  aes(PC1, 
      PC2, 
      color = p001, 
      #shape = p001
      ) + # define plot area
  geom_point(size = 4) # adding data points

# PCA p001, 2-groups

# PCA Analysis
# The PCA code for farm stress data is shown below. Generally, any PCA’s first step is to scale the data so that each feature 
# is comparable, followed by mean centering, shifting the data on their axes without altering any stochastic properties. 
# In this specific case, but generally, not so, scaling isn’t necessary since each column is measured using the same Likert-type scale.

# We use the prcomp() function to do the PCA and subsequently extract the loadings, scores matrix, and feature importance as 
# measured by how much each of the variability each PC axis explains in the observed data.

# Make the features comparable by centering each column around its mean.  Since the data are already on the same scale, we do not need to also divide by their respective variance (e.g., scale = FALSE).
rpn_2016.pca1.sqrt <- scale(rpn_benthic_2016.sqrt, center = TRUE, scale = FALSE)

# This function does all of the math to create the PC matrix factorization.
rpn_2016.pca1.sqrt.prcomp <- prcomp(rpn_2016.pca1.sqrt, center = FALSE, scale. = FALSE, retx = TRUE)

#Scree Plot
fviz_eig(rpn_2016.pca1.sqrt.prcomp)
#princomp(rpn_2016.pca1.sqrt.prcomp)

# Pieces from the PCA used in the biplot.
rpn_2016.pca1.sqrt.prcomp_loadings <- rpn_2016.pca1.sqrt.prcomp$rotation # Loadings Matrix
rpn_2016.pca1.sqrt.prcomp_scores <- predict(rpn_2016.pca1.sqrt.prcomp) # Scores Matris
rpn_2016.pca1.sqrt.prcomp_importance <- summary(rpn_2016.pca1.sqrt.prcomp)$importance # Explained Variance

rpn_2016.pca <- abs(rpn_2016.pca1.sqrt.prcomp$rotation)
sweep(rpn_2016.pca, 2, colSums(rpn_2016.pca), "/")

# Tidy the data
# tidy(rpn_2016.pca1.sqrt.prcomp, matrix = "eigenvalues")
# tidy(rpn_2016.pca1.sqrt.prcomp, matrix = "d")
# tidy(rpn_2016.pca1.sqrt.prcomp, matrix = "pcs")

# Eigenvalues -- Don't worry anyomore, see below
# eigenvalues <- rpn_2016.pca1.sqrt.prcomp$sdev^2
# eigen(rpn_2016.pca1.sqrt)
# (0.3764294)^2
# rpn_2016.pca1.sqrt.prcomp$d[1]/sum(rpn_2016.pca1.sqrt.prcomp$d)
# (0.183119)^2
# p$sdev[i]^2

# The plot data includes occupation and the first two PC components

rpn_prcomp_scores <- cbind(# coast = rpn_2016_env$coast, 
                           # depth = rpn_2016_env$depth, 
                           # site = rpn_2016_env$site2,
                           # p001 = rpn_2016_env$p001,
                           # p05 = rpn_2016_env$p05,
                           p05 = rpn_2016_env$p05,
                           p001 = rpn_2016_env$p001,
                           wave = rpn_2016_env$wave,
                           as.data.frame(rpn_2016.pca1.sqrt.prcomp_scores[, c("PC1", "PC2")]
                           )
)

# We want to use min-max feature scaling on the scores so they are between zero and one, the same as the loadings.
normalize <- function(x) return ((x - min(x)) / (max(x) - min(x)))

rpn_prcomp_scores[, "PC1"] <- scale(normalize(rpn_prcomp_scores[, "PC1"]), center = TRUE, scale = FALSE)

rpn_prcomp_scores[, "PC2"] <- scale(normalize(rpn_prcomp_scores[, "PC2"]), center = TRUE, scale = FALSE)

rpn_prcomp_loadings <- as.data.frame(rpn_2016.pca1.sqrt.prcomp_loadings)

cols <- c("Low" = "lightblue", 
          "High" = "purple")

rpn_benthic_2016.pca_wave <-
  ggplot() +
  geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
                                              color = wave
  ), size = 5
  ) + 
  # scale_fill_manual(breaks = c("A (one)" = "red", 
  #                              "B (two)" = "yellow", 
  #                              "C (three)" = "green", 
  #                              "D (four)" = "lightblue",
  #                              "E (five)" = "darkblue",
  #                              "F (six)" = "purple"), 
  #                   values = cols) +
  scale_colour_manual(values = cols) +
  geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
               arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
  
  geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
                                                      label = rownames(rpn_prcomp_loadings)), 
            hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
  xlab(paste("PC1 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
  ylab(paste("PC2 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
  theme(axis.line = element_line(colour = "black"),
        panel.border = element_rect(colour = "black", fill = NA, size = 1),
        axis.text = element_text(size = 12),
        axis.text.x = element_text(angle = 50, hjust = 1),
        axis.title = element_text(size = 12),
        legend.title = element_blank(),
        legend.position = "right",
        panel.grid = element_line(color = "lightgray"),
        panel.background = element_rect(fill = "white", colour = "white"))

rpn_benthic_2016.pca_wave

#Statistical Analysis

cor(habk_df_scale$SALfold, habk_df_scale$pH0charge)

rpn_2016_sqrt_scale.pca1 <- data.frame(rpn_2016.pca1.sqrt)

cor(rpn_2016_sqrt_scale.pca1$plob, rpn_2016_sqrt_scale.pca1$poci)
cor(rpn_2016_sqrt_scale.pca1$macro, rpn_2016_sqrt_scale.pca1$cca)

rpn_2016.dist <- vegdist(rpn_benthic_2016.sqrt, 
                         method = "bray")
rpn_2016.dist

#PERMANOVA
#PERMANOVA (permutational multivariate analysis of variance; Anderson 2001) is non-parametric multivariate 
#statistical test used to quantify the impact of both continuous and categorical variables on dissimilarity 
#between communities. While it is valid to construct a PERMANOVA model which includes continuous variables, 
#in this instance we will use a simple PERMANOVA model to test the effect of ... . 

#The input for PERMANOVA is a dissimilarity matrix (Bray-Curtis dissimilarity in this case), 
#and corresponding environmental data. A resultant p-value < 0.05 indicates that centroid position and/or dispersion 
#differs between the groups in the model.

#As PERMANOVA is affected by both centroid position and disperison, we perform a homogeneity of dispersions 
#analysis using betadisper to establish whether dispersion is homogeneous between groups (in this case, silt 
#and sand sediment associated communities). We will then perform PERMANOVA analysis using the adonis function in 
#the R package vegan.

# Homogeneity of dispersion test

rpn_2016_p001.betadisper <- betadisper(rpn_2016.dist, rpn_2016_env$p001)

permutest(rpn_2016_p001.betadisper)

# rpn_2016_permanova1 <- adonis2(rpn_2016_simper1 ~ p05, data = rpn_2016.multi4, permutations = 999, 
#                                method = "bray")
# 
# rpn_2016_permanova2 <- adonis2(rpn_2016_simper1 ~ p001, data = rpn_2016.multi4, permutations = 999, 
#                                method = "bray")
# 
# rpn_2016_permanova1
# rpn_2016_permanova2

# PERMANOVA analysis

rpn_2016_permanova1 <- adonis2(rpn_benthic_2016.sqrt ~ p001, 
                               data = rpn_2016_env, 
                               permutations = 999, 
                               method = "bray")
rpn_2016_permanova1

com16 = rpn_2016_env[,2:8]
env16 = rpn_2016_env[,12]

#convert com to a matrix
m_com16 = as.matrix(com16)

#nmds code
set.seed(123)
nmds_com16 = metaMDS(m_com16, distance = "bray")
nmds_com16
summary(nmds_com16)

en16a = envfit(nmds_com16, env16, permutations = 999, na.rm = TRUE)
en16a

# Just run a PCA
com16.rda <- rda(rpn_benthic_2016.sqrt)

summary(com16.rda)

ev16b <- envfit(com16.rda ~ wave, data = env16,
             # choices = 1:2,
             # scaling = "symmetric",
             permutations = 999)

ev16b

summary(ev16b)

com16

com16_sqrt <- sqrt(com16)

ev16c <- envfit(com16.rda ~., data = com16_sqrt,
              choices = 1:2,
              scaling = "symmetric",
              permutations = 999)

ev16c

# Benthic Cover
# Barplot

rpn_2016_main <-
  rpn_2016.multi1 %>%
  dplyr::select(-c(location, hard_coral_other, non_reef)) %>%
  mutate(#coast = c('N', 'N', 'N', 'W', 'W', 'W',
    #                  'W', 'W', 'W', 'S', 'S', 'S'),
    p05 = case_when(
      site == "ana_sh" ~ "one",
      site == "ana_md" ~ "one",
      site == "ana_dp" ~ "one",
      site == "mtt_sh" ~ "four",
      site == "mtt_md" ~ "two",
      site == "mtt_dp" ~ "two",
      site == "man_sh" ~ "one",
      site == "man_md" ~ "one",
      site == "man_dp" ~ "three",
      site == "se_sh" ~ "four",
      site == "se_md" ~ "four",
      site == "se_dp" ~ "three"),
    p001 = case_when(
      site == "ana_sh" ~ "one",
      site == "ana_md" ~ "one",
      site == "ana_dp" ~ "one",
      site == "mtt_sh" ~ "two",
      site == "mtt_md" ~ "one",
      site == "mtt_dp" ~ "one",
      site == "man_sh" ~ "one",
      site == "man_md" ~ "one",
      site == "man_dp" ~ "two",
      site == "se_sh" ~ "two",
      site == "se_md" ~ "two",
      site == "se_dp" ~ "two"),
    wave = case_when(
      site == "ana_sh" ~ "Low",
      site == "ana_md" ~ "Low",
      site == "ana_dp" ~ "Low",
      site == "mtt_sh" ~ "High",
      site == "mtt_md" ~ "Low",
      site == "mtt_dp" ~ "Low",
      site == "man_sh" ~ "Low",
      site == "man_md" ~ "Low",
      site == "man_dp" ~ "High",
      site == "se_sh" ~ "High",
      site == "se_md" ~ "High",
      site == "se_dp" ~ "High"),
  ) %>%
  mutate_at(vars(depth, site, p05, p001, wave), factor) %>%
  pivot_longer(
    cols = abiotic:turf, 
    names_to = "group", 
    values_to = "cover_mean"
  ) %>%
  mutate_at(vars(group), factor)
#  relocate(coast, .before = depth) # %>%
#  relocate(site, .before = coast)

# Summary

rpn_benthic_2016.summary <-
  rpn_2016_main %>%
  as_tibble() %>%
  group_by(group, wave) %>%
  dplyr::summarize(mean = mean(cover_mean), 
                   sd = sd(cover_mean), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
  ) %>%
  mutate_at(vars(wave), factor) 
  # %>%
  # subset(group != "coral") #  %>%

rpn_benthic_2016.summary

rpn_2016.sig_letters <-
  rpn_benthic_2016.summary %>%
  add_column(
    cld = c('a', 'b', 'a', 'b', 'a', 'a', 'a', 'a', 'a', 'b', 'a', 'b', 'a', 'b')
  ) %>%
  mutate_at(vars(cld), factor)

cols <- c("Low" = "lightblue", 
          "High" = "purple")

rpn_2016.ggbarplot <- 
  rpn_2016.sig_letters %>%
  ggplot(aes(x = wave, y = mean, fill = wave)) +
  geom_bar(stat = "identity", 
           position = "dodge", 
           width = 0.75, 
           color = "black", 
           linewidth = 0.50, 
           alpha = 0.6) +
  #  geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
  #  geom_linerange(aes(ymin = mean, ymax = mean + sd), size = 0.75) +
  geom_linerange(aes(ymin = mean, ymax = mean + sd), size = 0.75) +
  geom_text(aes(label = cld, y = mean + sd), vjust = -0.5) +
  scale_y_continuous(expression(paste("Percent Cover (%)")), limits = c(0, 1), 
                     labels = function(x) paste0(x*100)) + 
  scale_x_discrete(expand = c(0, 1)
                   #,
                   #limits = p05
  ) +
  scale_fill_manual(breaks = c("Low" = "lightblue", 
                               "High" = "purple"), 
                    values = cols) +
  facet_grid( ~ group) +
  labs(x = NULL) +
  theme(strip.text = element_text(size = 10, color = "black", hjust = 0.50),
        strip.background = element_rect(fill = "#FFFFFF", color = NA),    
        panel.background = element_rect(fill = "#FFFFFF", color = NA),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_line(color = "#b2b2b2"),
        panel.spacing.x = unit(1, "cm"),
        panel.spacing.y = unit(0.5, "cm"),
        panel.spacing = unit(1, "lines"),
        axis.ticks = element_blank(),
        legend.position = 'right',
        plot.title = element_text(size = 11),
        axis.text.x = element_blank(),
        axis.title.y = element_text(size = 11),
        legend.title = element_blank())

rpn_2016.ggbarplot

# Compare Means


# Abiotic

cover_2016.sand <-
  rpn_2016_main %>%
  filter(group == "abiotic") %>%
  mutate(sand_sqrt = sqrt(cover_mean)
  )

compare_means(sand_sqrt ~ wave, data = cover_2016.sand)

cover_2016.sand <-
  rpn_2016_main %>%
   filter(group == "abiotic") 
  # %>%
  # mutate(sand_sqrt = sqrt(cover_mean)
  # )

compare_means(cover_mean ~ wave, data = cover_2016.sand)

# Biotic

cover_2016.biotic <-
  rpn_2016_main %>%
  filter(group == "biotic") %>%
  mutate(biotic_sqrt = sqrt(cover_mean)
  )

compare_means(biotic_sqrt ~ wave, data = cover_2016.biotic)

# CCA

cover_2016.cca <-
  rpn_2016_main %>%
  filter(group == "cca") %>%
  mutate(cca_sqrt = sqrt(cover_mean)
  )

compare_means(cca_sqrt ~ wave, data = cover_2016.cca)

# Macro

cover_2016.macro <-
  rpn_2016_main %>%
  filter(group == "macro") %>%
  mutate(macro_sqrt = sqrt(cover_mean)
  )

compare_means(macro_sqrt ~ wave, data = cover_2016.macro)

# PLOB

cover_2016.plob <-
  rpn_2016_main %>%
  filter(group == "plob") %>%
  mutate(plob_sqrt = sqrt(cover_mean)
  )

compare_means(plob_sqrt ~ wave, data = cover_2016.plob)

# POCI

cover_2016.poci <-
  rpn_2016_main %>%
  filter(group == "poci") %>%
  mutate(poci_sqrt = sqrt(cover_mean)
  )

compare_means(poci_sqrt ~ wave, data = cover_2016.poci)

# Turf

cover_2016.turf <-
  rpn_2016_main %>%
  filter(group == "turf") %>%
  mutate(turf_sqrt = sqrt(cover_mean)
  )

compare_means(turf_sqrt ~ wave, data = cover_2016.turf)




























