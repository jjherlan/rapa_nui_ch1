setwd('E:/dissertation/ch1')

# Rapa Nui
# Benthic 2011
# Percent Cove

require(tidyverse)
require(vegan)
require(ggpubr)
require(broom)

# cover_2011 <- read.csv('cover_2011b_main.csv') %>%
#   as_tibble()

cover_2011 <- read.csv('cover_2011c_main.csv') %>%
  as_tibble()
cover_2011

cover_2011b <-
  cover_2011 %>%
  mutate_at(vars(depth2, transect2), factor) %>%
  pivot_longer(
    cols = c(coral:sand),
    names_to = "group", 
    values_to = "cover") %>%
  mutate_at(vars(group), factor)
cover_2011b

summary_2011 <-
  cover_2011b %>%
  dplyr::group_by(site, depth2, group) %>%
  dplyr::summarise(mean = mean(cover), .groups = "drop") %>%
  pivot_wider(names_from = group, values_from = c(mean)
  )
summary_2011

# write.csv(summary_2011, 'rpn_benthic_summ_2011.csv')
rpn_benthic_summ_2011 <- read.csv('rpn_benthic_summ_2011.csv')

rpn_2011.main <-
  summary_2011 %>%
  dplyr::select(-c(coral)) %>%
  unite("site2", site, depth2)

rpn_2011.main

summary_2011.simper <-
  summary_2011 %>%
  dplyr::select(-c(coral)) %>%
  unite("site2", site, depth2) %>%
  column_to_rownames(var = "site2") %>%
  as.matrix()

summary_2011.simper

#Square-root transformation

summary_2011.simper.sqrt <- sqrt(summary_2011.simper)

# SIMPER

rpn_2011.simprof_sqrt_p05 <- simprof(summary_2011.simper.sqrt,
                                  num.expected = 1000, 
                                  num.simulated = 999,
                                  method.distance = "braycurtis",
                                  #method.transform = "squareroot", 
                                  alpha = 0.05,
                                  sample.orientation = "row", 
                                  const = 0,
                                  silent = FALSE, 
                                  increment = 100, 
                                  undef.zero = TRUE, 
                                  warn.braycurtis = FALSE)

simprof.plot(rpn_2011.simprof_sqrt_p05)

# rpn_2011.simprof_p05 <- simprof(summary_2011.simper,
#                                      num.expected = 1000, 
#                                      num.simulated = 999,
#                                      method.distance = "braycurtis",
#                                      method.transform = "squareroot", 
#                                      alpha = 0.05,
#                                      sample.orientation = "row", 
#                                      const = 0,
#                                      silent = FALSE, 
#                                      increment = 100, 
#                                      undef.zero = TRUE, 
#                                      warn.braycurtis = FALSE)
# 
# simprof.plot(rpn_2011.simprof_p05)

rpn_2011.simprof2_sqrt_p001 <- simprof(summary_2011.simper.sqrt,
                             num.expected = 1000, 
                             num.simulated = 999,
                             method.distance = "braycurtis",
                             #method.transform = "squareroot", 
                             alpha = 0.001,
                             sample.orientation = "row", 
                             const = 0,
                             silent = FALSE, 
                             increment = 100, 
                             undef.zero = TRUE, 
                             warn.braycurtis = FALSE)

simprof.plot(rpn_2011.simprof2_sqrt_p001)

# rpn_2011.simprof_p001 <- simprof(summary_2011.simper,
#                                        num.expected = 1000, 
#                                        num.simulated = 999,
#                                        method.distance = "braycurtis",
#                                        method.transform = "squareroot", 
#                                        alpha = 0.001,
#                                        sample.orientation = "row", 
#                                        const = 0,
#                                        silent = FALSE, 
#                                        increment = 100, 
#                                        undef.zero = TRUE, 
#                                        warn.braycurtis = FALSE)
# 
# simprof.plot(rpn_2011.simprof_p001)

#vegdist(summary_2011.simper, method = "bray", diag = FALSE, upper = FALSE)
distBray <- vegdist(summary_2011.simper, method = "bray", diag = FALSE, upper = FALSE)

# clust1 <- hclust(distBray, method = "ward.D2")
# summary(clust1)
# 
# #plot the cluster dendrogram with dendextend
# library(dendextend)
# library(ggdendro)
# library(ggplot2)
# 
# dend <- clust1 %>% as.dendrogram %>%
#   set("branches_k_color", k = 5) %>% set("branches_lwd", 0.5)  %>%  set("clear_leaves") %>% set("labels_colors", k = 5)  %>% set("leaves_cex", 0.5) %>%
#   set("labels_cex", 0.5)
# ggd1 <- as.ggdend(dend)
# ggplot(ggd1, horiz = TRUE)

# Matrix

summary_2011.simper <-
  summary_2011 %>%
  dplyr::select(-c(coral)) %>%
  unite("site2", site, depth2) %>%
  column_to_rownames(var = "site2") %>%
  as.matrix()

summary_2011.simper

# Dataframe

cover_2011.main <-
  cover_2011b %>%
  unite("site2", site, depth2) %>%
  dplyr::mutate(
    depth = case_when(
       site2 == "RN1a_sh" ~ "10 m",
       site2 == "RN1a_dp" ~ "20 m",
       site2 == "RN1b_dp1" ~ "20 m",
       site2 == "RN1b_dp2" ~ "20 m",
      site2 == "RN2_sh" ~ "10 m",
      site2 == "RN2_dp" ~ "20 m",
      site2 == "RN3_sh" ~ "10 m",
      site2 == "RN3_dp" ~ "20 m",
      site2 == "RN4_sh" ~ "10 m",
      site2 == "RN4_dp" ~ "20 m",
      site2 == "RN5_sh" ~ "10 m",
      site2 == "RN5_dp" ~ "20 m",
      site2 == "RN6_sh" ~ "10 m",
      site2 == "RN6_dp" ~ "20 m",
      site2 == "RN7_sh" ~ "10 m",
      site2 == "RN7_dp" ~ "20 m",
      site2 == "RN8_sh" ~ "10 m",
      site2 == "RN8_dp" ~ "20 m",
      site2 == "RN9_sh" ~ "10 m",
      site2 == "RN9_dp" ~ "20 m"),
    coast = case_when(
      site2 == "RN1a_sh" ~ "west",
      site2 == "RN1a_dp" ~ "west",
      site2 == "RN1b_dp1" ~ "west",
      site2 == "RN1b_dp2" ~ "west",
      site2 == "RN2_sh" ~ "west",
      site2 == "RN2_dp" ~ "west",
      site2 == "RN3_sh" ~ "north",
      site2 == "RN3_dp" ~ "north",
      site2 == "RN4_sh" ~ "north",
      site2 == "RN4_dp" ~ "north",
      site2 == "RN5_sh" ~ "west",
      site2 == "RN5_dp" ~ "west",
      site2 == "RN6_sh" ~ "southeast",
      site2 == "RN6_dp" ~ "southeast",
      site2 == "RN7_sh" ~ "southeast",
      site2 == "RN7_dp" ~ "southeast",
      site2 == "RN8_sh" ~ "southeast",
      site2 == "RN8_dp" ~ "southeast",
      site2 == "RN9_sh" ~ "southeast",
      site2 == "RN9_dp" ~ "southeast"),
    p05_sqrt = case_when(
      site2 == "RN1a_sh" ~ "B (two)",
      site2 == "RN1a_dp" ~ "B (two)",
      site2 == "RN1b_dp1" ~ "A (one)",
      site2 == "RN1b_dp2" ~ "A (one)",
      site2 == "RN2_sh" ~ "B (two)",
      site2 == "RN2_dp" ~ "A (one)",
      site2 == "RN3_sh" ~ "A (one)",
      site2 == "RN3_dp" ~ "A (one)",
      site2 == "RN4_sh" ~ "A (one)",
      site2 == "RN4_dp" ~ "A (one)",
      site2 == "RN5_sh" ~ "B (two)",
      site2 == "RN5_dp" ~ "A (one)",
      site2 == "RN6_sh" ~ "B (two)",
      site2 == "RN6_dp" ~ "B (two)",
      site2 == "RN7_sh" ~ "B (two)",
      site2 == "RN7_dp" ~ "B (two)",
      site2 == "RN8_sh" ~ "B (two)",
      site2 == "RN8_dp" ~ "B (two)",
      site2 == "RN9_sh" ~ "B (two)",
      site2 == "RN9_dp" ~ "A (one)"),
    wave = case_when(
      site2 == "RN1a_sh" ~ "High",
      site2 == "RN1a_dp" ~ "High",
      site2 == "RN1b_dp1" ~ "Low",
      site2 == "RN1b_dp2" ~ "Low",
      site2 == "RN2_sh" ~ "High",
      site2 == "RN2_dp" ~ "Low",
      site2 == "RN3_sh" ~ "Low",
      site2 == "RN3_dp" ~ "Low",
      site2 == "RN4_sh" ~ "Low",
      site2 == "RN4_dp" ~ "Low",
      site2 == "RN5_sh" ~ "High",
      site2 == "RN5_dp" ~ "Low",
      site2 == "RN6_sh" ~ "High",
      site2 == "RN6_dp" ~ "High",
      site2 == "RN7_sh" ~ "High",
      site2 == "RN7_dp" ~ "High",
      site2 == "RN8_sh" ~ "High",
      site2 == "RN8_dp" ~ "High",
      site2 == "RN9_sh" ~ "High",
      site2 == "RN9_dp" ~ "Low")) %>%
  mutate_at(vars(depth, coast, p05_sqrt, wave), factor)

cover_2011.main

# Summary

rpn_benthic_2011.summary <-
  cover_2011.main %>%
  as_tibble() %>%
  group_by(group, coast, depth) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
         ) %>%
  mutate_at(vars(group, coast, depth), factor) %>%
  subset(group != "coral") #  %>%

rpn_benthic_2011.summary

# Plot

x_labels = c("north", "west", "southeast")
cols <- c(north = "red", west = "darkgreen", southeast = "blue")

rpn_2011.ggbarplot1 <- 
  rpn_benthic_2011.summary %>%
  ggplot(aes(x = coast, y = mean, fill = coast)) +
  geom_bar(stat = "identity", 
           position = "dodge", 
           width = 0.75, 
           color = "black", 
           linewidth = 0.50, 
           alpha = 0.6) +
#  geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
  geom_linerange(aes(ymin = mean, ymax = mean + sd), size = 0.75) +
  scale_y_continuous(expression(paste("Percent Cover (%)")), limits = c(0, 1), 
                     labels = function(x) paste0(x*100)) + 
  scale_x_discrete(expand = c(0, 1), limits = x_labels) +
  scale_fill_manual(breaks = c("north", "west", "southeast"), 
                    values = cols) +
#  scale_fill_manual(values = cols) +
  facet_grid(~factor(depth, c("10 m", "20 m")) ~ group) +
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

rpn_2011.ggbarplot1

# Rapa Nui 2011 Environmental Factors

rpn_benthic_2011.multi <-
  cover_2011.main %>%
  group_by(site2, group) %>%
  dplyr::summarize(mean = mean(cover)) %>%
  pivot_wider(names_from = group, values_from = c(mean)) %>%
  dplyr::select(-c(coral))

rpn_benthic_2011.multi 

rpn_2011_env <-
  rpn_benthic_2011.multi %>%
mutate(
  depth = case_when(
    site2 == "RN1a_sh" ~ "10 m",
    site2 == "RN1a_dp" ~ "20 m",
    site2 == "RN1b_dp1" ~ "20 m",
    site2 == "RN1b_dp2" ~ "20 m",
    site2 == "RN2_sh" ~ "10 m",
    site2 == "RN2_dp" ~ "20 m",
    site2 == "RN3_sh" ~ "10 m",
    site2 == "RN3_dp" ~ "20 m",
    site2 == "RN4_sh" ~ "10 m",
    site2 == "RN4_dp" ~ "20 m",
    site2 == "RN5_sh" ~ "10 m",
    site2 == "RN5_dp" ~ "20 m",
    site2 == "RN6_sh" ~ "10 m",
    site2 == "RN6_dp" ~ "20 m",
    site2 == "RN7_sh" ~ "10 m",
    site2 == "RN7_dp" ~ "20 m",
    site2 == "RN8_sh" ~ "10 m",
    site2 == "RN8_dp" ~ "20 m",
    site2 == "RN9_sh" ~ "10 m",
    site2 == "RN9_dp" ~ "20 m"),
  coast = case_when(
    site2 == "RN1a_sh" ~ "west",
    site2 == "RN1a_dp" ~ "west",
    site2 == "RN1b_dp1" ~ "west",
    site2 == "RN1b_dp2" ~ "west",
    site2 == "RN2_sh" ~ "west",
    site2 == "RN2_dp" ~ "west",
    site2 == "RN3_sh" ~ "north",
    site2 == "RN3_dp" ~ "north",
    site2 == "RN4_sh" ~ "north",
    site2 == "RN4_dp" ~ "north",
    site2 == "RN5_sh" ~ "west",
    site2 == "RN5_dp" ~ "west",
    site2 == "RN6_sh" ~ "southeast",
    site2 == "RN6_dp" ~ "southeast",
    site2 == "RN7_sh" ~ "southeast",
    site2 == "RN7_dp" ~ "southeast",
    site2 == "RN8_sh" ~ "southeast",
    site2 == "RN8_dp" ~ "southeast",
    site2 == "RN9_sh" ~ "southeast",
    site2 == "RN9_dp" ~ "southeast"),
  p05_sqrt = case_when(
    site2 == "RN1a_sh" ~ "B (two)",
    site2 == "RN1a_dp" ~ "B (two)",
    site2 == "RN1b_dp1" ~ "A (one)",
    site2 == "RN1b_dp2" ~ "A (one)",
    site2 == "RN2_sh" ~ "B (two)",
    site2 == "RN2_dp" ~ "A (one)",
    site2 == "RN3_sh" ~ "A (one)",
    site2 == "RN3_dp" ~ "A (one)",
    site2 == "RN4_sh" ~ "A (one)",
    site2 == "RN4_dp" ~ "A (one)",
    site2 == "RN5_sh" ~ "B (two)",
    site2 == "RN5_dp" ~ "A (one)",
    site2 == "RN6_sh" ~ "B (two)",
    site2 == "RN6_dp" ~ "B (two)",
    site2 == "RN7_sh" ~ "B (two)",
    site2 == "RN7_dp" ~ "B (two)",
    site2 == "RN8_sh" ~ "B (two)",
    site2 == "RN8_dp" ~ "B (two)",
    site2 == "RN9_sh" ~ "B (two)",
    site2 == "RN9_dp" ~ "A (one)"),
  wave = case_when(
    site2 == "RN1a_sh" ~ "High",
    site2 == "RN1a_dp" ~ "High",
    site2 == "RN1b_dp1" ~ "Low",
    site2 == "RN1b_dp2" ~ "Low",
    site2 == "RN2_sh" ~ "High",
    site2 == "RN2_dp" ~ "Low",
    site2 == "RN3_sh" ~ "Low",
    site2 == "RN3_dp" ~ "Low",
    site2 == "RN4_sh" ~ "Low",
    site2 == "RN4_dp" ~ "Low",
    site2 == "RN5_sh" ~ "High",
    site2 == "RN5_dp" ~ "Low",
    site2 == "RN6_sh" ~ "High",
    site2 == "RN6_dp" ~ "High",
    site2 == "RN7_sh" ~ "High",
    site2 == "RN7_dp" ~ "High",
    site2 == "RN8_sh" ~ "High",
    site2 == "RN8_dp" ~ "High",
    site2 == "RN9_sh" ~ "High",
    site2 == "RN9_dp" ~ "Low")) %>%
  mutate_at(vars(depth, coast, p05_sqrt, wave), factor)

rpn_2011_env

# Original Data

# PCA Set-up

# Check sqrt transformation

summary_2011.simper.sqrt

# Same thing as above

rpn_benthic_2011.sqrt <- sqrt(summary_2011.simper)

# prcomp and PCA!

rpn_2011.pca1.sqrt <- prcomp(rpn_benthic_2011.sqrt,  scale = TRUE)

rpn_2011_pca_data <- as.data.frame(
  rpn_2011.pca1.sqrt$x[, 1:2]
) # extract first two columns and convert to data frame

rpn_2011_pca_data2 <- cbind(rpn_2011_pca_data, 
                            rpn_2011_env$coast, 
                            rpn_2011_env$wave, 
                            # rpn_2011_env$depth,
                            # rpn_2011_env$site2,
                            # rpn_2011_env$p001,
                            # rpn_2011_env$p05,
                            rpn_2011_env$p05_sqrt
) # bind by columns

colnames(rpn_2011_pca_data2) <- c("PC1", "PC2", "coast", "p05_sqrt", "wave") # change column names

ggplot(rpn_2011_pca_data2) +
  aes(PC1, PC2, color = coast, shape = p05_sqrt) + # define plot area
  geom_point(size = 4) # adding data points

# # PCA Original Data
# 
# # PCA Analysis
# # The PCA code for farm stress data is shown below. Generally, any PCA’s first step is to scale the data so that each feature 
# # is comparable, followed by mean centering, shifting the data on their axes without altering any stochastic properties. 
# # In this specific case, but generally, not so, scaling isn’t necessary since each column is measured using the same Likert-type scale.
# 
# # We use the prcomp() function to do the PCA and subsequently extract the loadings, scores matrix, and feature importance as 
# # measured by how much each of the variability each PC axis explains in the observed data.
# 
# # Make the features comparable by centering each column around its mean.  Since the data are already on the same scale, we do not need to also divide by their respective variance (e.g., scale = FALSE).
# rpn_2011.pca1.sqrt <- scale(rpn_benthic_2011.sqrt, center = TRUE, scale = FALSE)
# 
# # This function does all of the math to create the PC matrix factorization.
# rpn_2011.pca1.sqrt.prcomp <- prcomp(rpn_2011.pca1.sqrt, center = FALSE, scale. = FALSE, retx = TRUE)
# 
# # Pieces from the PCA used in the biplot.
# rpn_2011.pca1.sqrt.prcomp_loadings <- rpn_2011.pca1.sqrt.prcomp$rotation # Loadings Matrix
# rpn_2011.pca1.sqrt.prcomp_scores <- predict(rpn_2011.pca1.sqrt.prcomp) # Scores Matris
# rpn_2011.pca1.sqrt.prcomp_importance <- summary(rpn_2011.pca1.sqrt.prcomp)$importance # Explained Variance
# 
# # The plot data includes occupation and the first two PC components
# 
# rpn_prcomp_scores <- cbind(coast = rpn_2011_env$coast, 
#                            # depth = rpn_2011_env$depth, 
#                            # site = rpn_2011_env$site2,
#                            # p001 = rpn_2011_env$p001,
#                            # p05 = rpn_2011_env$p05,
#                            p05_sqrt = rpn_2011_env$p05_sqrt,
#                            as.data.frame(rpn_2011.pca1.sqrt.prcomp_scores[, c("PC1", "PC2")]
#                            )
# )
# 
# # We want to use min-max feature scaling on the scores so they are between zero and one, the same as the loadings.
# normalize <- function(x) return ((x - min(x)) / (max(x) - min(x)))
# 
# rpn_prcomp_scores[, "PC1"] <- scale(normalize(rpn_prcomp_scores[, "PC1"]), center = TRUE, scale = FALSE)
# 
# rpn_prcomp_scores[, "PC2"] <- scale(normalize(rpn_prcomp_scores[, "PC2"]), center = TRUE, scale = FALSE)
# 
# rpn_prcomp_loadings <- as.data.frame(rpn_2011.pca1.sqrt.prcomp_loadings)
# 
# cols <- c(north = "red", west = "darkgreen", southeast = "blue")
# 
# rpn_benthic_2011.pca_plot <-
#   ggplot() +
#   geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
#                                               color = coast,
#                                               shape = p05_sqrt
#                                              ), size = 5
#              ) + 
#   scale_colour_manual(values = cols) +
#   geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
#                arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
# 
#   geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
#                                                       label = rownames(rpn_prcomp_loadings)), 
#             hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
#   xlab(paste("PC1 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
#   ylab(paste("PC2 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
#   theme(axis.line = element_line(colour = "black"),
#         panel.border = element_rect(colour = "black", fill = NA, size = 1),
#         axis.text = element_text(size = 12),
#         axis.text.x = element_text(angle = 50, hjust = 1),
#         axis.title = element_text(size = 12),
#         legend.title = element_blank(),
#         legend.position = "right",
#         panel.grid = element_line(color = "lightgray"),
#         panel.background = element_rect(fill = "white", colour = "white"))
# 
# rpn_benthic_2011.pca_plot

# Original Data
# PCA Set-up

summary_2011.simper.sqrt

rpn_benthic_2011.sqrt <- sqrt(summary_2011.simper)

rpn_2011.pca1.sqrt <- prcomp(rpn_benthic_2011.sqrt,  scale = TRUE)

rpn_2011_pca_data <- as.data.frame(
  rpn_2011.pca1.sqrt$x[, 1:2]
) # extract first two columns and convert to data frame

rpn_2011_pca_data2 <- cbind(rpn_2011_pca_data, 
                            rpn_2011_env$coast, 
                            rpn_2011_env$depth,
                            # rpn_2011_env$site2,
                            # rpn_2011_env$p001,
                            # rpn_2011_env$p05,
                            rpn_2011_env$p05_sqrt,
                            rpn_2011_env$wave
) # bind by columns

colnames(rpn_2011_pca_data2) <- c("PC1", "PC2", "coast", "depth", "p05_sqrt", "wave") # change column names

ggplot(rpn_2011_pca_data2) +
  aes(PC1, PC2, color = coast, shape = depth) + # define plot area
  geom_point(size = 4) # adding data points

# PCA Original Data

# PCA Analysis
# The PCA code for farm stress data is shown below. Generally, any PCA’s first step is to scale the data so that each feature 
# is comparable, followed by mean centering, shifting the data on their axes without altering any stochastic properties. 
# In this specific case, but generally, not so, scaling isn’t necessary since each column is measured using the same Likert-type scale.

# We use the prcomp() function to do the PCA and subsequently extract the loadings, scores matrix, and feature importance as 
# measured by how much each of the variability each PC axis explains in the observed data.

# Make the features comparable by centering each column around its mean.  Since the data are already on the same scale, we do not need to also divide by their respective variance (e.g., scale = FALSE).
rpn_2011.pca1.sqrt <- scale(rpn_benthic_2011.sqrt, center = TRUE, scale = FALSE)

# This function does all of the math to create the PC matrix factorization.
rpn_2011.pca1.sqrt.prcomp <- prcomp(rpn_2011.pca1.sqrt, center = FALSE, scale. = FALSE, retx = TRUE)

#Scree Plot
fviz_eig(rpn_2011.pca1.sqrt.prcomp)
#princomp(rpn_2011.pca1.sqrt.prcomp)

# Pieces from the PCA used in the biplot.
rpn_2011.pca1.sqrt.prcomp_loadings <- rpn_2011.pca1.sqrt.prcomp$rotation # Loadings Matrix
rpn_2011.pca1.sqrt.prcomp_scores <- predict(rpn_2011.pca1.sqrt.prcomp) # Scores Matris
rpn_2011.pca1.sqrt.prcomp_importance <- summary(rpn_2011.pca1.sqrt.prcomp)$importance # Explained Variance

aload <- abs(rpn_2011.pca1.sqrt.prcomp$rotation)
sweep(aload, 2, colSums(aload), "/")

# Tidy the data
# tidy(rpn_2011.pca1.sqrt.prcomp, matrix = "eigenvalues")
# tidy(rpn_2011.pca1.sqrt.prcomp, matrix = "d")
# tidy(rpn_2011.pca1.sqrt.prcomp, matrix = "pcs")

# Eigenvalues -- Don't worry anyomore, see below
# eigenvalues <- rpn_2011.pca1.sqrt.prcomp$sdev^2
# eigen(rpn_2011.pca1.sqrt)
# (0.3764294)^2
# rpn_2011.pca1.sqrt.prcomp$d[1]/sum(rpn_2011.pca1.sqrt.prcomp$d)
# (0.183119)^2
# p$sdev[i]^2

# The plot data includes occupation and the first two PC components

rpn_prcomp_scores <- cbind(coast = rpn_2011_env$coast, 
                            depth = rpn_2011_env$depth, 
                           # site = rpn_2011_env$site2,
                           # p001 = rpn_2011_env$p001,
                           # p05 = rpn_2011_env$p05,
                            p05_sqrt = rpn_2011_env$p05_sqrt,
                            wave = rpn_2011_env$wave,
                            as.data.frame(rpn_2011.pca1.sqrt.prcomp_scores[, c("PC1", "PC2")]
                           )
)

# We want to use min-max feature scaling on the scores so they are between zero and one, the same as the loadings.
normalize <- function(x) return ((x - min(x)) / (max(x) - min(x)))

rpn_prcomp_scores[, "PC1"] <- scale(normalize(rpn_prcomp_scores[, "PC1"]), center = TRUE, scale = FALSE)

rpn_prcomp_scores[, "PC2"] <- scale(normalize(rpn_prcomp_scores[, "PC2"]), center = TRUE, scale = FALSE)

rpn_prcomp_loadings <- as.data.frame(rpn_2011.pca1.sqrt.prcomp_loadings)

cols <- c(north = "red", west = "darkgreen", southeast = "blue")

rpn_benthic_2011.pca_plot <-
  ggplot() +
  geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
                                              color = coast,
                                              shape = depth
  ), size = 5
  ) + 
  scale_colour_manual(values = cols) +
  geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
               arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
  
  geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
                                                      label = rownames(rpn_prcomp_loadings)), 
            hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
  xlab(paste("PC1 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
  ylab(paste("PC2 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
  theme(axis.line = element_line(colour = "black"),
        panel.border = element_rect(colour = "black", fill = NA, size = 1),
        axis.text = element_text(size = 12),
        axis.text.x = element_text(angle = 50, hjust = 1),
        axis.title = element_text(size = 12),
        legend.title = element_blank(),
        legend.position = "right",
        panel.grid = element_line(color = "lightgray"),
        panel.background = element_rect(fill = "white", colour = "white"))

rpn_benthic_2011.pca_plot

# Summary p = 0.05

# PCA p = 0.05 Square Root

rpn_benthic_2011_p05_sqrt.summary <-
  cover_2011.main %>%
  as_tibble() %>%
  group_by(group, p05_sqrt) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
  ) %>%
  mutate_at(vars(group, p05_sqrt), factor) %>%
  subset(group != "coral")  #%>%
#subset(group != "non_reef")

rpn_benthic_2011_p05_sqrt.summary

cols <- c("A (one)" = "red", 
          "B (two)" = "blue")

rpn_benthic_2011.pca_p05_sqrt <-
  ggplot() +
  geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
                                              color = p05_sqrt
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
  xlab(paste("PC1 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
  ylab(paste("PC2 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
  theme(axis.line = element_line(colour = "black"),
        panel.border = element_rect(colour = "black", fill = NA, size = 1),
        axis.text = element_text(size = 12),
        axis.text.x = element_text(angle = 50, hjust = 1),
        axis.title = element_text(size = 12),
        legend.title = element_blank(),
        legend.position = "right",
        panel.grid = element_line(color = "lightgray"),
        panel.background = element_rect(fill = "white", colour = "white"))

rpn_benthic_2011.pca_p05_sqrt

# PCA p = 0.05 and p = 0.001 Square Root yield same class trees

rpn_benthic_2011_p05_sqrt.summary <-
  cover_2011.main %>%
  as_tibble() %>%
  group_by(group, p05_sqrt) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
  ) %>%
  mutate_at(vars(group, p05_sqrt), factor) %>%
  subset(group != "coral")  #%>%
#subset(group != "non_reef")

# Plot

cols <- c("A (one)" = "red", 
          "B (two)" = "blue")

rpn_2011.ggbarplot4 <- 
  rpn_benthic_2011_p05_sqrt.summary %>%
  ggplot(aes(x = p05_sqrt, y = mean, fill = p05_sqrt)) +
  geom_bar(stat = "identity", 
           position = "dodge", 
           width = 0.75, 
           color = "black", 
           linewidth = 0.50, 
           alpha = 0.6) +
  geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
  scale_y_continuous(expression(paste("Mean Percent Cover (%)")), limits = c(0, 1), 
                     labels = function(x) paste0(x*100)) + 
  scale_x_discrete(expand = c(0, 1)
                   #,
                   #limits = p05
  ) +
  scale_fill_manual(breaks = c("A (one)" = "red", 
                               "B (two)" = "blue"), 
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

rpn_2011.ggbarplot4

#Plot 

rpn_benthic_2011_p05_sqrt.summary <-
  cover_2011.main %>%
  as_tibble() %>%
  group_by(group, wave) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
  ) %>%
  mutate_at(vars(group, wave), factor) %>%
  subset(group != "coral")  #%>%
#subset(group != "non_reef")

# Plot

rpn_2011.sig_letters <-
  rpn_benthic_2011_p05_sqrt.summary %>%
  add_column(
    cld = rep(c('a', 'b'), 
    times = 9)
  ) %>%
  mutate_at(vars(cld), factor)

cols <- c("Low" = "lightblue", 
          "High" = "purple")

rpn_2011.ggbarplot5 <- 
  rpn_2011.sig_letters %>%
  ggplot(aes(x = wave, y = mean, fill = wave)) +
  geom_bar(stat = "identity", 
           position = "dodge", 
           width = 0.75, 
           color = "black", 
           linewidth = 0.50, 
           alpha = 0.6) +
#  geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
  geom_linerange(aes(ymin = mean, ymax = mean + sd), size = 0.75) +
#  geom_linerange(aes(ymin = mean, ymax = mean + se), size = 0.75) +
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

rpn_2011.ggbarplot5

#PCA Wave

cols <- c("Low" = "lightblue", 
          "High" = "purple")

rpn_benthic_2011.pca_wave <-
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
  xlab(paste("PC1 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
  ylab(paste("PC2 (", round(rpn_2011.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
  theme(axis.line = element_line(colour = "black"),
        panel.border = element_rect(colour = "black", fill = NA, size = 1),
        axis.text = element_text(size = 12),
        axis.text.x = element_text(angle = 50, hjust = 1),
        axis.title = element_text(size = 12),
        legend.title = element_blank(),
        legend.position = "right",
        panel.grid = element_line(color = "lightgray"),
        panel.background = element_rect(fill = "white", colour = "white"))

rpn_benthic_2011.pca_wave

rpn_2011.pca1.sqrt

rpn_2011_sqrt_scale.pca1 <- data.frame(rpn_2011.pca1.sqrt)

cor(rpn_2011_sqrt_scale.pca1$plob, rpn_2011_sqrt_scale.pca1$poci)
cor(rpn_2011_sqrt_scale.pca1$macro, rpn_2011_sqrt_scale.pca1$cca)

# #Statistical Analysis
# 
rpn_2011.dist <- vegdist(summary_2011.simper, 
                          method = "bray")
rpn_2011.dist

nms.1 <- metaMDS(rpn_2011.dist, k = 2)
summary(nms.1)
plot(nms.1)
text(nms.1, adj = 0)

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

rpn_2011_p05_sqrt.betadisper <- betadisper(rpn_2011.dist, rpn_2011_env$p05_sqrt)

permutest(rpn_2011_p05_sqrt.betadisper)

plot(rpn_2011_p05_sqrt.betadisper, hull = FALSE, ellipse = TRUE)

# rpn_2011_p001.betadisper <- betadisper(rpn_2011.dist, rpn_2011_env$p001)
# 
# permutest(rpn_2011_p001.betadisper)

# PERMANOVA analysis

rpn_2011_permanova1 <- adonis2(summary_2011.simper.sqrt ~ p05_sqrt, data = rpn_2011_env, permutations = 999, 
                               method = "bray")

# rpn_2011_permanova2 <- adonis2(summary_2011.simper ~ p001, data = rpn_2011_env, permutations = 999, 
#                                method = "bray")

rpn_2011_permanova1
# rpn_2011_permanova2

#Statistical Analysis

#Square-root transformed data

rpn_2011.dist_sqrt <- vegdist(summary_2011.simper.sqrt, 
                         method = "bray")
rpn_2011.dist_sqrt

pca_results <- PCA(rpn_2011.dist_sqrt)

pca_results$call

# #PERMANOVA
# #PERMANOVA (permutational multivariate analysis of variance; Anderson 2001) is non-parametric multivariate 
# #statistical test used to quantify the impact of both continuous and categorical variables on dissimilarity 
# #between communities. While it is valid to construct a PERMANOVA model which includes continuous variables, 
# #in this instance we will use a simple PERMANOVA model to test the effect of ... . 
# 
# #The input for PERMANOVA is a dissimilarity matrix (Bray-Curtis dissimilarity in this case), 
# #and corresponding environmental data. A resultant p-value < 0.05 indicates that centroid position and/or dispersion 
# #differs between the groups in the model.
# 
# #As PERMANOVA is affected by both centroid position and disperison, we perform a homogeneity of dispersions 
# #analysis using betadisper to establish whether dispersion is homogeneous between groups (in this case, silt 
# #and sand sediment associated communities). We will then perform PERMANOVA analysis using the adonis function in 
# #the R package vegan.
# 
# # Homogeneity of dispersion test
# 
# rpn_2011_p05.betadisper_sqrt <- betadisper(rpn_2011.dist_sqrt, rpn_2011_env$p05_sqrt)
# 
# permutest(rpn_2011_p05.betadisper_sqrt)
# 
# rpn_2011_p001.betadisper <- betadisper(rpn_2011.dist, rpn_2011_env$p001)
# 
# permutest(rpn_2011_p001.betadisper)
# 
# # PERMANOVA analysis
# 
# rpn_2011_permanova1_sqrt <- adonis2(summary_2011.simper.sqrt ~ p05_sqrt, data = rpn_2011_env, permutations = 999, 
#                                method = "bray")
# 
# # rpn_2011_permanova2_sqrt <- adonis2(summary_2011.simper ~ p001, data = rpn_2011_env, permutations = 999, 
# #                                method = "bray")
# 
# rpn_2011_permanova1_sqrt
# #rpn_2011_permanova2_sqrt

# To perform this analysis, we use the PCA function of the FactoMineR package.
# Its main input parameters are: the dataset, whether or not the variables
# are standardised, the position of the quantitative supplementary variables
# in the dataset, and the position of the categorical variables in the dataset
# (supplementary by definition). By default, all of the variables are standardised
# (scale.unit=TRUE, a parameter that does not need to be defined), and none
# of the variables are supplementary (quanti.sup=NULL and quali.sup=NULL
# in other words, all the variables are both quantitative and active).

#pca1 <- PCA(am_sam_tut_simprof1_2018.sqrt_y2[,5:60], scale.unit = TRUE, ncp = 5, graph = TRUE)

#pca2 <- PCA(am_sam_tut_simprof1_2018.sqrt_y2[,5:60], quali.sup = c(2,4),
#            scale.unit = TRUE, ncp = 5, graph = TRUE)

# rpn_2011_env
# summary_2011.simper.sqrt
# bc_dist <- vegdist(summary_2011.simper.sqrt, method = "bray")

rpn_2011.dist_sqrt

require(FactoMineR)
pca_result <- PCA(rpn_2011.dist_sqrt)
summary(pca_result)

com = rpn_2011_env[,2:10]
env = rpn_2011_env[,11:13]

PCA <- rda(summary_2011.simper.sqrt)
PCA
summary(PCA)

# Perform the NMDS ordination, as discussed more in this tutorial

#convert com to a matrix
m_com = as.matrix(com)

#nmds code
set.seed(123)
nmds = metaMDS(m_com, distance = "bray")
nmds
summary(nmds)

en = envfit(nmds, env, permutations = 999, na.rm = TRUE)

en

en1 = envfit(nmds, env, permutations = 999, na.rm = TRUE)

en1

en2 = envfit(nmds, permutations = 999, na.rm = TRUE)

en2

summary_2011.simper.sqrt

com.hel <- decostand(com, method = "hellinger")
#com.rda <- rda(com.hel ~ ., data = env)

# Just run a PCA
com.rda <- rda(summary_2011.simper.sqrt) #~., data = env)

# rpn_2011.rda <- rda(com)

# summary(rpn_2011.rda)
summary(com.rda)

rpn_2011.rda_df <- as.data.frame(com)

ev <- envfit(rpn_2011.rda ~ p05_sqrt, data = env,
             # choices = 1:2,
             # scaling = "symmetric",
             permutations = 999)

ev
summary(ev)

summ_sq_root.df <- data.frame(summary_2011.simper)

ev3 <- envfit(com.rda ~., data = summ_sq_root.df,
             choices = 1:2,
             scaling = "symmetric",
             permutations = 999)

ev3

ev4 <- envfit(com.rda ~ p05_sqrt, data = env,
              choices = 1:2,
              scaling = "symmetric",
              permutations = 999)

ev4

envfit(pca_result)

require(factoextra)

com_sq <- sqrt(com)

rpn_2011.pca2 <- prcomp(com_sq, scale = TRUE)
summary(rpn_2011.pca2)
rpn_2011.pca2
plot(rpn_2011.pca2)
str(rpn_2011.pca2)
head(rpn_2011.pca2$x)

# rpn_benthic.pca3 <- rda(rpn_2016.mat.sqrt)
# summary(rpn_benthic.pca3)

fviz_pca_ind(rpn_2011.pca2)

fviz_pca_var(rpn_2011.pca2)
fviz_pca_biplot(rpn_2011.pca2)

fviz_pca_ind(rpn_2011.pca2, label = "none", habillage = env$p05_sqrt,
             addEllipses = TRUE) + #ellipse.level = 0.95) + 
  #scale_color_brewer(palette = "Set1") +
  theme_minimal()

fviz_pca_ind(rpn_benthic.pca2, label = "none", habillage = rpn_2016.env$wave,
             addEllipses = TRUE) + #ellipse.level = 0.95) + 
  #scale_color_brewer(palette = "Set1") +
  theme_minimal()

fviz_pca_var(rpn_2011.pca2, col.var="steelblue")+
  theme_minimal()

fviz_mca_biplot(rpn_2011.pca2,
                select.ind = list(contrib = 10)
                #,
                #select.var = list(contrib = 10)
                )

fviz_contrib(rpn_2011.pca2, choice ="var", axes = 1, top = 20)
fviz_contrib(rpn_2011.pca2, choice ="var", axes = 2, top = 20)
#fviz_contrib(rpn_2011.pca2, choice="var", axes = 1:2)

# Contributions of variables to PC1
fviz_contrib(rpn_2011.pca2, choice = "var", axes = 1, top = 10)
# Contributions of variables to PC2
fviz_contrib(rpn_2011.pca2, choice = "var", axes = 2, top = 10)

fviz_pca_var(rpn_2011.pca2, col.var="contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE # Avoid text overlapping
)

com.pca <- prcomp(com)
scores(com.pca, choices = c(1,2))

cover_2011.plob <-
  cover_2011.main %>%
  filter(group == "plob") %>%
  mutate(cover_sqrt = sqrt(cover)
  )

cover_2011.poci <-
  cover_2011.main %>%
  filter(group == "poci") %>%
  mutate(cover_sqrt = sqrt(cover)
  )

t.test(1:10, y = c(7:20))

t_plob <-  t.test(cover_sqrt ~ p05_sqrt, data = cover_2011.plob)
w_plob <-  wilcox.test(cover_sqrt ~ p05_sqrt, data = cover_2011.plob)

                  # alternative = c("two.sided"),
                  # mu = 0, paired = FALSE, 
                  # var.equal = FALSE,
                  # conf.level = 0.95)

t_plob <-  t.test(cover_sqrt ~ p05_sqrt,
                  data = cover_2011.plob, 
                  alternative = c("two.sided"),
                  mu = 0, paired = FALSE, 
                  var.equal = FALSE,
                  conf.level = 0.95)
t_plob

t_poci <-  t.test(x = cover_sqrt,
                  data = cover_2011.poci, 
                  alternative = c("two.sided"),
                  mu = 0, paired = FALSE, 
                  var.equal = FALSE,
                  conf.level = 0.95)
t_poci

# p.adjust(t_plob, method = "holm")
#          , n = length(p))

# Rock

cover_2011.main

cover_2011.rock <-
  cover_2011.main %>%
  filter(group == "rock") 

  # %>%
  # mutate(rock_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.rock)

cover_2011.rock <-
  cover_2011.main %>%
   filter(group == "rock")
   # mutate(rock_sqrt = sqrt(cover)
   #)

compare_means(cover ~ wave, data = cover_2011.rock)

# Sand

cover_2011.sand <-
  cover_2011.main %>%
  filter(group == "sand") 

  # %>%
  # mutate(sand_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.sand)

# Biotic

cover_2011.other_live <-
  cover_2011.main %>%
  filter(group == "other_live") 

  # %>%
  # mutate(other_live_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.other_live)

# CCA

cover_2011.cca <-
  cover_2011.main %>%
  filter(group == "cca") 

  # %>%
  # mutate(cca_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.cca)

# Macro

cover_2011.macro <-
  cover_2011.main %>%
  filter(group == "macro") 

  # %>%
  # mutate(macro_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.macro)

# PLOB

cover_2011.plob <-
  cover_2011.main %>%
  filter(group == "plob") 

  # %>%
  # mutate(plob_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2011.plob)

# POCI

cover_2011.poci <-
  cover_2011.main %>%
  filter(group == "poci") %>%
  mutate(poci_sqrt = sqrt(cover)
  )

compare_means(poci_sqrt ~ wave, data = cover_2011.poci)

# Turf

cover_2011.turf <-
  cover_2011.main %>%
  filter(group == "turf") %>%
  mutate(turf_sqrt = sqrt(cover)
  )

compare_means(turf_sqrt ~ wave, data = cover_2011.turf)

# student's -T

t_plob <-  t.test(cover_sqrt ~ p05_sqrt, data = cover_2011.plob)
w_plob <-  wilcox.test(cover_sqrt ~ p05_sqrt, data = cover_2011.plob)
























