# Rapa Nui
# Benthic 2016
# Percent Cover
# Coral Size

require(tidyverse)

rpn_2016.multi <- read_csv("rpn_2016_main.cover2.csv") %>%
  dplyr::select(location, photo, depth, group, cover) %>%
  unite("site", location, depth, remove = FALSE) %>%
  dplyr::mutate(
    depth2 = case_when(
      site == "ana_sh" ~ "8 m",
      site == "ana_md" ~ "15 m",
      site == "ana_dp" ~ "25 m",
      site == "mtt_sh" ~ "8 m",
      site == "mtt_md" ~ "15 m",
      site == "mtt_dp" ~ "25 m",
      site == "man_sh" ~ "8 m",
      site == "man_md" ~ "15 m",
      site == "man_dp" ~ "25 m",
      site == "se_sh" ~ "8 m",
      site == "se_md" ~ "15 m",
      site == "se_dp" ~ "25 m"),
    coast = case_when(
      site == "ana_sh" ~ "north",
      site == "ana_md" ~ "north",
      site == "ana_dp" ~ "north",
      site == "mtt_sh" ~ "northwest",
      site == "mtt_md" ~ "northwest",
      site == "mtt_dp" ~ "northwest",
      site == "man_sh" ~ "west",
      site == "man_md" ~ "west",
      site == "man_dp" ~ "west",
      site == "se_sh" ~ "southeast",
      site == "se_md" ~ "southeast",
      site == "se_dp" ~ "southeast"),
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
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "C (three)",
      site == "mtt_md" ~ "B (two)",
      site == "mtt_dp" ~ "B (two)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "C (three)",
      site == "se_sh" ~ "C (three)",
      site == "se_md" ~ "C (three)",
      site == "se_dp" ~ "C (three)")
  ) %>% 
  dplyr::relocate(photo, .before = location) %>%
  dplyr::relocate(coast, .before = depth) %>%
  dplyr::relocate(p05, .before = group) %>%
  dplyr::relocate(p001, .before = group)

# Summary

rpn_benthic_2016.summary <-
  rpn_2016.multi %>%
  as_tibble() %>%
  group_by(group, coast, depth2) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
         ) %>%
  mutate_at(vars(group, coast, depth2), factor) %>%
  subset(group != "hard_coral_other")  %>%
  subset(group != "non_reef")

 # Plot

x_labels = c("north", "northwest", "west", "southeast")
cols <- c(north = "red", northwest = "darkorange", west = "darkgreen", southeast = "blue")

rpn_2016.ggbarplot1 <- 
  rpn_benthic_2016.summary %>%
  ggplot(aes(x = coast, y = mean, fill = coast)) +
  geom_bar(stat = "identity", 
           position = "dodge", 
           width = 0.75, 
           color = "black", 
           linewidth = 0.50, 
           alpha = 0.6) +
  geom_linerange(aes(ymin = mean, ymax = mean + sd), size = 0.75) +
  scale_y_continuous(expression(paste("Percent Cover (%)")), limits = c(0, 1), 
                     labels = function(x) paste0(x*100)) + 
  scale_x_discrete(expand = c(0, 1), limits = x_labels) +
  scale_fill_manual(breaks = c("north", "northwest", "west", "southeast"), 
  values = cols) +
#  scale_fill_discrete(breaks = c("north", "northwest", "west", "southeast"), 
#                      values = cols) +
  facet_grid(~factor(depth2, c("8 m", "15 m", "25 m")) ~ group) +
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

rpn_2016.ggbarplot1

# Summary 2 Multivariate Statistics

rpn_benthic_2016.multi <-
  rpn_2016.multi %>%
  group_by(site, group) %>%
  dplyr::summarize(mean = mean(cover)) %>%
  pivot_wider(names_from = group, values_from = c(mean)) %>%
  dplyr::select(-c(hard_coral_other, non_reef)) %>%
  relocate(site, .before = abiotic) %>%
  column_to_rownames(var = "site")

rpn_benthic_2016.multi

# p = 0.05

rpn_2016.simprof1 <- simprof(rpn_benthic_2016.multi,
                             num.expected = 1000, num.simulated = 999,
                             method.distance = "braycurtis",
                             method.transform = "squareroot", alpha = 0.05,
                             sample.orientation = "row", const = 0,
                             silent = FALSE, increment = 100, 
                             undef.zero = TRUE, warn.braycurtis = FALSE)

simprof.plot(rpn_2016.simprof1)

# p = 0.001

rpn_2016.simprof2 <- simprof(rpn_benthic_2016.multi,
                             num.expected = 1000, num.simulated = 999,
                             method.distance = "braycurtis",
                             method.transform = "squareroot", alpha = 0.001,
                             sample.orientation = "row", const = 0,
                             silent = FALSE, increment = 100, 
                             undef.zero = TRUE, warn.braycurtis = FALSE)

simprof.plot(rpn_2016.simprof2)

# Square Root

summary_2016.simper.sqrt <- sqrt(rpn_benthic_2016.multi)

rpn_2016.simprof1_sqrt <- simprof(summary_2016.simper.sqrt,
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

simprof.plot(rpn_2016.simprof1_sqrt)

rpn_2016.simprof2_sqrt <- simprof(summary_2016.simper.sqrt,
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

simprof.plot(rpn_2016.simprof2_sqrt)

# Rapa Nui 2016 Environmental Factors

rpn_benthic_2016.multi2 <-
  rpn_2016.multi %>%
  group_by(site, group) %>%
  dplyr::summarize(mean = mean(cover)) %>%
  pivot_wider(names_from = group, values_from = c(mean)) %>%
  dplyr::select(-c(hard_coral_other, non_reef)) %>%
  relocate(site, .before = abiotic)

rpn_2016_env <- 
  rpn_benthic_2016.multi2 %>%
  dplyr::select(-c(abiotic:turf)) %>%
  mutate(
    depth = case_when(
      site == "ana_sh" ~ "shallow",
      site == "ana_md" ~ "middle",
      site == "ana_dp" ~ "deep",
      site == "mtt_sh" ~ "shallow",
      site == "mtt_md" ~ "middle",
      site == "mtt_dp" ~ "deep",
      site == "man_sh" ~ "shallow",
      site == "man_md" ~ "middle",
      site == "man_dp" ~ "deep",
      site == "se_sh" ~ "shallow",
      site == "se_md" ~ "middle",
      site == "se_dp" ~ "deep"),
    coast = case_when(
      site == "ana_sh" ~ "north",
      site == "ana_md" ~ "north",
      site == "ana_dp" ~ "north",
      site == "mtt_sh" ~ "northwest",
      site == "mtt_md" ~ "northwest",
      site == "mtt_dp" ~ "northwest",
      site == "man_sh" ~ "west",
      site == "man_md" ~ "west",
      site == "man_dp" ~ "west",
      site == "se_sh" ~ "southeast",
      site == "se_md" ~ "southeast",
      site == "se_dp" ~ "southeast"),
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
    p001_sqrt = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "B (two)",
      site == "mtt_md" ~ "A (one)",
      site == "mtt_dp" ~ "A (one)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "B (two)",
      site == "se_sh" ~ "B (two)",
      site == "se_md" ~ "B (two)",
      site == "se_dp" ~ "B (two)"),
    p001 = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "C (three)",
      site == "mtt_md" ~ "B (two)",
      site == "mtt_dp" ~ "B (two)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "C (three)",
      site == "se_sh" ~ "C (three)",
      site == "se_md" ~ "C (three)",
      site == "se_dp" ~ "C (three)")
  )

# PCA Set-up

rpn_benthic_2016.sqrt <- sqrt(rpn_benthic_2016.multi)

rpn_2016.pca1.sqrt <- prcomp(rpn_benthic_2016.sqrt,  scale = TRUE)

rpn_2016_pca_data <- as.data.frame(
  rpn_2016.pca1.sqrt$x[, 1:2]
) # extract first two columns and convert to data frame

rpn_2016_pca_data2 <- cbind(rpn_2016_pca_data, 
                            rpn_2016_env$coast, 
                            rpn_2016_env$depth,
                            rpn_2016_env$site,
                            rpn_2016_env$p001,
                            rpn_2016_env$p05,
                            rpn_2016_env$p001_sqrt
) # bind by columns

colnames(rpn_2016_pca_data2) <- c("PC1", "PC2", "coast", "depth", "site", "p001", "p05", "p001_sqrt") # change column names

ggplot(rpn_2016_pca_data2) +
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
rpn_2016.pca1.sqrt <- scale(rpn_benthic_2016.sqrt, center = TRUE, scale = FALSE)

# This function does all of the math to create the PC matrix factorization.
rpn_2016.pca1.sqrt.prcomp <- prcomp(rpn_2016.pca1.sqrt, center = FALSE, scale. = FALSE, retx = TRUE)

# Pieces from the PCA used in the biplot.
rpn_2016.pca1.sqrt.prcomp_loadings <- rpn_2016.pca1.sqrt.prcomp$rotation # Loadings Matrix
rpn_2016.pca1.sqrt.prcomp_scores <- predict(rpn_2016.pca1.sqrt.prcomp) # Scores Matris
rpn_2016.pca1.sqrt.prcomp_importance <- summary(rpn_2016.pca1.sqrt.prcomp)$importance # Explained Variance

# The plot data includes occupation and the first two PC components

rpn_prcomp_scores <- cbind(coast = rpn_2016_env$coast, 
                           depth = rpn_2016_env$depth, 
                           site = rpn_2016_env$site,
                           p001 = rpn_2016_env$p001,
                           p05 = rpn_2016_env$p05,
                           p001_sqrt = rpn_2016_env$p001_sqrt,
                           as.data.frame(rpn_2016.pca1.sqrt.prcomp_scores[, c("PC1", "PC2")]
                           )
)

# We want to use min-max feature scaling on the scores so they are between zero and one, the same as the loadings.
normalize <- function(x) return ((x - min(x)) / (max(x) - min(x)))

rpn_prcomp_scores[, "PC1"] <- scale(normalize(rpn_prcomp_scores[, "PC1"]), center = TRUE, scale = FALSE)

rpn_prcomp_scores[, "PC2"] <- scale(normalize(rpn_prcomp_scores[, "PC2"]), center = TRUE, scale = FALSE)

rpn_prcomp_loadings <- as.data.frame(rpn_2016.pca1.sqrt.prcomp_loadings)

cols <- c(north = "red", northwest = "darkorange", west = "darkgreen", southeast = "blue")

rpn_benthic_2016.pca_plot <-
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

rpn_benthic_2016.pca_plot

# # Summary p = 0.05
# 
# rpn_benthic_2016_p05.summary <-
#   rpn_2016.multi %>%
#   as_tibble() %>%
#   group_by(group, p05) %>%
#   dplyr::summarize(mean = mean(cover), 
#                    sd = sd(cover), 
#                    n = n(),
#                    se = sd/sqrt(n)
#   ) %>%
#   mutate(se = sd / sqrt(n),
#          lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
#          upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
#   ) %>%
#   mutate_at(vars(group, p05), factor) %>%
#   subset(group != "hard_coral_other")  %>%
#   subset(group != "non_reef")
# 
# rpn_benthic_2016_p05.summary
# 
# # Plot
# 
# cols <- c("A (one)" = "red", "B (two)" = "darkgreen", "C (three)" = "blue", "D (four)" = "purple")
# 
# rpn_2016.ggbarplot2 <- 
#   rpn_benthic_2016_p05.summary %>%
#   ggplot(aes(x = p05, y = mean, fill = p05)) +
#   geom_bar(stat = "identity", 
#            position = "dodge", 
#            width = 0.75, 
#            color = "black", 
#            linewidth = 0.50, 
#            alpha = 0.6) +
#   geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
#   scale_y_continuous(expression(paste("Mean Percent Cover (%)")), limits = c(0, 1), 
#                      labels = function(x) paste0(x*100)) + 
#   scale_x_discrete(expand = c(0, 1)) +
#   scale_colour_manual(values = cols) +
#   # scale_fill_manual(breaks = c("A (one)" = "red", "B (two)" = "darkgreen", "C (three)" = "blue", "D (four)" = "purple"), 
#   #         values = cols) +
#   facet_grid( ~ group) +
#   labs(x = NULL) +
#   theme(strip.text = element_text(size = 10, color = "black", hjust = 0.50),
#         strip.background = element_rect(fill = "#FFFFFF", color = NA),    
#         panel.background = element_rect(fill = "#FFFFFF", color = NA),
#         panel.grid.major.x = element_blank(),
#         panel.grid.minor.x = element_blank(),
#         panel.grid.minor.y = element_blank(),
#         panel.grid.major.y = element_line(color = "#b2b2b2"),
#         panel.spacing.x = unit(1, "cm"),
#         panel.spacing.y = unit(0.5, "cm"),
#         panel.spacing = unit(1, "lines"),
#         axis.ticks = element_blank(),
#         legend.position = 'right',
#         plot.title = element_text(size = 11),
#         axis.text.x = element_blank(),
#         axis.title.y = element_text(size = 11),
#         legend.title = element_blank())
# 
# rpn_2016.ggbarplot2

# # PCA p = 0.05
# 
# cols <- c("A (one)" = "red", "B (two)" = "darkgreen", "C (three)" = "blue", "D (four)" = "purple")
# 
# rpn_benthic_2016.pca_plot2 <-
#   ggplot() +
#   geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
#                                               color = p05
#   ), size = 5
#   ) + 
#   scale_colour_manual(values = cols) +
#   geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
#                arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
#   
#   geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
#                                                       label = rownames(rpn_prcomp_loadings)), 
#             hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
#   xlab(paste("PC1 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC1"]*100, 1),"%)", sep = "")) + 
#   ylab(paste("PC2 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", "PC2"]*100, 1),"%)", sep = "")) + 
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
# rpn_benthic_2016.pca_plot2
# 
# # Summary p = 0.05
# 
# rpn_benthic_2016_p05.summary <-
#   rpn_2016.multi %>%
#   as_tibble() %>%
#   group_by(group, p05) %>%
#   dplyr::summarize(mean = mean(cover), 
#                    sd = sd(cover), 
#                    n = n(),
#                    se = sd/sqrt(n)
#   ) %>%
#   mutate(se = sd / sqrt(n),
#          lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
#          upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
#   ) %>%
#   mutate_at(vars(group, p05), factor) %>%
#   subset(group != "hard_coral_other")  %>%
#   subset(group != "non_reef")
# 
# rpn_benthic_2016_p05.summary
# 
# # Plot
# 
# #x_labels = c("north", "northwest", "west", "southeast")
# 
# rpn_2016.ggbarplot2 <- 
#   rpn_benthic_2016_p05.summary %>%
#   ggplot(aes(x = p05, y = mean, fill = p05)) +
#   geom_bar(stat = "identity", 
#            position = "dodge", 
#            width = 0.75, 
#            color = "black", 
#            linewidth = 0.50, 
#            alpha = 0.6) +
#   geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
#   scale_y_continuous(expression(paste("Mean Percent Cover (%)")), limits = c(0, 1), 
#                      labels = function(x) paste0(x*100)) + 
#   scale_x_discrete(expand = c(0, 1)
#                    #,
#                    #limits = p05
#   ) +
#   facet_grid( ~ group) +
#   labs(x = NULL) +
#   theme(strip.text = element_text(size = 10, color = "black", hjust = 0.50),
#         strip.background = element_rect(fill = "#FFFFFF", color = NA),    
#         panel.background = element_rect(fill = "#FFFFFF", color = NA),
#         panel.grid.major.x = element_blank(),
#         panel.grid.minor.x = element_blank(),
#         panel.grid.minor.y = element_blank(),
#         panel.grid.major.y = element_line(color = "#b2b2b2"),
#         panel.spacing.x = unit(1, "cm"),
#         panel.spacing.y = unit(0.5, "cm"),
#         panel.spacing = unit(1, "lines"),
#         axis.ticks = element_blank(),
#         legend.position = 'right',
#         plot.title = element_text(size = 11),
#         axis.text.x = element_blank(),
#         axis.title.y = element_text(size = 11),
#         legend.title = element_blank())
# 
# rpn_2016.ggbarplot2
# 
# # Summary p = 0.001
# 
# rpn_benthic_2016_p001.summary <-
#   rpn_2016.multi %>%
#   as_tibble() %>%
#   group_by(group, p001) %>%
#   dplyr::summarize(mean = mean(cover), 
#                    sd = sd(cover), 
#                    n = n(),
#                    se = sd/sqrt(n)
#   ) %>%
#   mutate(se = sd / sqrt(n),
#          lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
#          upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se
#   ) %>%
#   mutate_at(vars(group, p001), factor) %>%
#   subset(group != "hard_coral_other")  %>%
#   subset(group != "non_reef")
# 
# rpn_benthic_2016_p001.summary
# 
# # Plot
# 
# #x_labels = c("north", "northwest", "west", "southeast")
# 
# cols <- c("A (one)" = "red", "B (two)" = "darkgreen", "C (three)" = "blue")
# 
# rpn_2016.ggbarplot3 <- 
#   rpn_benthic_2016_p001.summary %>%
#   ggplot(aes(x = p001, y = mean, fill = p001)) +
#   geom_bar(stat = "identity", 
#            position = "dodge", 
#            width = 0.75, 
#            color = "black", 
#            linewidth = 0.50, 
#            alpha = 0.6) +
#   geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
#   scale_y_continuous(expression(paste("Mean Percent Cover (%)")), limits = c(0, 1), 
#                      labels = function(x) paste0(x*100)) + 
#   scale_x_discrete(expand = c(0, 1)
#                    #,
#                    #limits = p05
#   ) +
#   scale_fill_manual(breaks = c("A (one)", "B (two)", "C (three)"), 
#                     values = cols) +
#   facet_grid( ~ group) +
#   labs(x = NULL) +
#   theme(strip.text = element_text(size = 10, color = "black", hjust = 0.50),
#         strip.background = element_rect(fill = "#FFFFFF", color = NA),    
#         panel.background = element_rect(fill = "#FFFFFF", color = NA),
#         panel.grid.major.x = element_blank(),
#         panel.grid.minor.x = element_blank(),
#         panel.grid.minor.y = element_blank(),
#         panel.grid.major.y = element_line(color = "#b2b2b2"),
#         panel.spacing.x = unit(1, "cm"),
#         panel.spacing.y = unit(0.5, "cm"),
#         panel.spacing = unit(1, "lines"),
#         axis.ticks = element_blank(),
#         legend.position = 'right',
#         plot.title = element_text(size = 11),
#         axis.text.x = element_blank(),
#         axis.title.y = element_text(size = 11),
#         legend.title = element_blank())
# 
# rpn_2016.ggbarplot3
# 
# # PCA p = 0.001
# 
# cols <- c("A (one)" = "red", "B (two)" = "darkgreen", "C (three)" = "blue")
# 
# rpn_benthic_2016.pca_plot3 <-
#   ggplot() +
#   geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
#                                               color = p001
#                                               #,
#                                               #shape = depth
#   ), size = 5
#   ) + 
#   scale_colour_manual(values = cols) +
#   geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
#                arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
#   
#   geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
#                                                       label = rownames(rpn_prcomp_loadings)), 
#             hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
#   xlab(paste("PC1 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", 
#                                                                  "PC1"]*100, 1),"%)", 
#              sep = "")) + 
#   ylab(paste("PC2 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", 
#                                                                  "PC2"]*100, 1),"%)", 
#              sep = "")) + 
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
# rpn_benthic_2016.pca_plot3

# PCA Square Root p001
# p001_sqrt

cols <- c("A (one)" = "red", 
          "B (two)" = "blue")

rpn_benthic_2016.pca_plot4 <-
  ggplot() +
  geom_point(rpn_prcomp_scores, mapping = aes(x = PC1, y = PC2,
                                              color = p001_sqrt
                                              #,
                                              #shape = depth
  ), size = 5
  ) + 
  scale_colour_manual(values = cols) +
  geom_segment(data = rpn_prcomp_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), 
               arrow = arrow(length = unit(0.03, "npc")), alpha = 0.2, colour = "darkgrey") + 
  
  geom_text(data = rpn_prcomp_loadings, mapping = aes(x = PC1, y = PC2, 
                                                      label = rownames(rpn_prcomp_loadings)), 
            hjust = 1, vjust = -0.2, colour = "black", size = 4, check_overlap = TRUE) + 
  xlab(paste("PC1 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", 
                                                                 "PC1"]*100, 1),"%)", 
             sep = "")) + 
  ylab(paste("PC2 (", round(rpn_2016.pca1.sqrt.prcomp_importance["Proportion of Variance", 
                                                                 "PC2"]*100, 1),"%)", 
             sep = "")) + 
  theme(axis.line = element_line(colour = "black"),
        panel.border = element_rect(colour = "black", fill = NA, size = 1),
        axis.text = element_text(size = 12),
        axis.text.x = element_text(angle = 50, hjust = 1),
        axis.title = element_text(size = 12),
        legend.title = element_blank(),
        legend.position = "right",
        panel.grid = element_line(color = "lightgray"),
        panel.background = element_rect(fill = "white", colour = "white"))

rpn_benthic_2016.pca_plot4

#Comparison Statistics

#Max. Diam
compare_means(a ~ p001_sqrt, data = poci_size2)

rpn_benthic_2016.p001_sqrt <- read_csv("rpn_2016_main.cover2.csv") %>%
  dplyr::select(location, photo, depth, group, cover) %>%
  unite("site", location, depth, remove = FALSE) %>%
   mutate(
  #   depth2 = case_when(
  #     site == "ana_sh" ~ "8 m",
  #     site == "ana_md" ~ "15 m",
  #     site == "ana_dp" ~ "25 m",
  #     site == "mtt_sh" ~ "8 m",
  #     site == "mtt_md" ~ "15 m",
  #     site == "mtt_dp" ~ "25 m",
  #     site == "man_sh" ~ "8 m",
  #     site == "man_md" ~ "15 m",
  #     site == "man_dp" ~ "25 m",
  #     site == "se_sh" ~ "8 m",
  #     site == "se_md" ~ "15 m",
  #     site == "se_dp" ~ "25 m"),
  #   coast = case_when(
  #     site == "ana_sh" ~ "north",
  #     site == "ana_md" ~ "north",
  #     site == "ana_dp" ~ "north",
  #     site == "mtt_sh" ~ "northwest",
  #     site == "mtt_md" ~ "northwest",
  #     site == "mtt_dp" ~ "northwest",
  #     site == "man_sh" ~ "west",
  #     site == "man_md" ~ "west",
  #     site == "man_dp" ~ "west",
  #     site == "se_sh" ~ "southeast",
  #     site == "se_md" ~ "southeast",
  #     site == "se_dp" ~ "southeast"),
  #   p05 = case_when(
  #     site == "ana_sh" ~ "A (one)",
  #     site == "ana_md" ~ "A (one)",
  #     site == "ana_dp" ~ "A (one)",
  #     site == "mtt_sh" ~ "D (four)",
  #     site == "mtt_md" ~ "B (two)",
  #     site == "mtt_dp" ~ "B (two)",
  #     site == "man_sh" ~ "A (one)",
  #     site == "man_md" ~ "A (one)",
  #     site == "man_dp" ~ "C (three)",
  #     site == "se_sh" ~ "D (four)",
  #     site == "se_md" ~ "D (four)",
  #     site == "se_dp" ~ "C (three)"),
    p001_sqrt = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "B (two)",
      site == "mtt_md" ~ "A (one)",
      site == "mtt_dp" ~ "A (one)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "B (two)",
      site == "se_sh" ~ "B (two)",
      site == "se_md" ~ "B (two)",
      site == "se_dp" ~ "B (two)"),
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
      site == "se_dp" ~ "High")) %>% 
  relocate(photo, .before = location) %>%
#  relocate(coast, .before = depth) %>%
  relocate(p001_sqrt, .before = group)

rpn_benthic_2016.p001 <- read_csv("rpn_2016_main.cover2.csv") %>%
  dplyr::select(location, photo, depth, group, cover) %>%
  unite("site", location, depth, remove = FALSE) %>%
  mutate(
    #   depth2 = case_when(
    #     site == "ana_sh" ~ "8 m",
    #     site == "ana_md" ~ "15 m",
    #     site == "ana_dp" ~ "25 m",
    #     site == "mtt_sh" ~ "8 m",
    #     site == "mtt_md" ~ "15 m",
    #     site == "mtt_dp" ~ "25 m",
    #     site == "man_sh" ~ "8 m",
    #     site == "man_md" ~ "15 m",
    #     site == "man_dp" ~ "25 m",
    #     site == "se_sh" ~ "8 m",
    #     site == "se_md" ~ "15 m",
    #     site == "se_dp" ~ "25 m"),
    #   coast = case_when(
    #     site == "ana_sh" ~ "north",
    #     site == "ana_md" ~ "north",
    #     site == "ana_dp" ~ "north",
    #     site == "mtt_sh" ~ "northwest",
    #     site == "mtt_md" ~ "northwest",
    #     site == "mtt_dp" ~ "northwest",
    #     site == "man_sh" ~ "west",
    #     site == "man_md" ~ "west",
    #     site == "man_dp" ~ "west",
    #     site == "se_sh" ~ "southeast",
    #     site == "se_md" ~ "southeast",
    #     site == "se_dp" ~ "southeast"),
    #   p05 = case_when(
    #     site == "ana_sh" ~ "A (one)",
    #     site == "ana_md" ~ "A (one)",
    #     site == "ana_dp" ~ "A (one)",
    #     site == "mtt_sh" ~ "D (four)",
    #     site == "mtt_md" ~ "B (two)",
    #     site == "mtt_dp" ~ "B (two)",
    #     site == "man_sh" ~ "A (one)",
    #     site == "man_md" ~ "A (one)",
    #     site == "man_dp" ~ "C (three)",
    #     site == "se_sh" ~ "D (four)",
    #     site == "se_md" ~ "D (four)",
    #     site == "se_dp" ~ "C (three)"),
    p001 = case_when(
      site == "ana_sh" ~ "A (one)",
      site == "ana_md" ~ "A (one)",
      site == "ana_dp" ~ "A (one)",
      site == "mtt_sh" ~ "B (two)",
      site == "mtt_md" ~ "A (one)",
      site == "mtt_dp" ~ "A (one)",
      site == "man_sh" ~ "A (one)",
      site == "man_md" ~ "A (one)",
      site == "man_dp" ~ "B (two)",
      site == "se_sh" ~ "B (two)",
      site == "se_md" ~ "B (two)",
      site == "se_dp" ~ "B (two)"),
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
      site == "se_dp" ~ "High")) %>%
  relocate(photo, .before = location) %>%
  #  relocate(coast, .before = depth) %>%
  mutate_at(vars(site, photo, depth, p001, group, wave), factor) %>%
  relocate(p001, .before = group)

rpn_benthic_2016.p001

rpn_cover_2016_p001.summ <-
  rpn_benthic_2016.p001 %>%
  as_tibble() %>%
  group_by(group, p001, wave) %>%
  dplyr::summarize(mean = mean(cover), 
                   sd = sd(cover), 
                   n = n(),
                   se = sd/sqrt(n)
  ) %>%
  mutate(se = sd / sqrt(n),
         lower.ci = mean - qt(1 - (0.05 / 2), n - 1) * se,
         upper.ci = mean + qt(1 - (0.05 / 2), n - 1) * se) %>%
mutate_at(vars(group, p001), factor) %>%
subset(group != "hard_coral_other")  %>%
subset(group != "non_reef")

rpn_cover_2016_p001.summ

rpn_2016.sig_letters <-
  rpn_cover_2016_p001.summ %>%
  add_column(
    cld = c('b', 'a', 'b', 'a', 'b', 'a', 'b', 'a', 'b', 'a', 'b', 'a', 'b', 'a')
  ) %>%
  mutate_at(vars(cld), factor)

rpn_2016.sig_letters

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

# Abiotic

cover_2016.abiotic <-
  rpn_benthic_2016.p001 %>%
  filter(group == "abiotic") 

  # %>%
  # mutate(abiotic_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.abiotic)

# Biotic

cover_2016.biotic <-
  rpn_benthic_2016.p001 %>%
   filter(group == "biotic") 

  # %>%
  # mutate(biotic_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.biotic)

# CCA

cover_2016.cca <-
  rpn_benthic_2016.p001 %>%
  filter(group == "cca") 

  # %>%
  # mutate(cca_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.cca)

# Macro

cover_2016.macro <-
  rpn_benthic_2016.p001 %>%
  filter(group == "macro") 

  # %>%
  # mutate(macro_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.macro)

# PLOB

cover_2016.plob <-
  rpn_benthic_2016.p001 %>%
  filter(group == "plob") 

  # %>%
  # mutate(plob_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.plob)

# POCI

cover_2016.poci <-
  rpn_benthic_2016.p001 %>%
  filter(group == "poci") 

  # %>%
  # mutate(poci_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.poci)

# Turf

cover_2016.turf <-
  rpn_benthic_2016.p001 %>%
  filter(group == "turf") 

  # %>%
  # mutate(turf_sqrt = sqrt(cover)
  # )

compare_means(cover ~ wave, data = cover_2016.turf)

# cols <- c("A (one)" = "red", 
#           "B (two)" = "blue")
# 
# rpn_2016.p001_sqrt <- 
#   rpn_cover_2016_p001_sqrt.summ %>%
#   add_column(
#     cld = rep(c('a', 'b'), times = 7, each = 1)
#     ) %>%
# #  rep(1:4, times = 3, each = 3) 
#   # add_column(
#   #   cld = c('a', 'b')
#   # ) %>%
#   mutate_at(vars(cld), factor)
# 
# # w<-rep(c("A","B","C","D","E"),times=4)
# # w
# 
# x_labels = c("Low", "High")
# 
# rpn_2016.ggbarplot_p001_sqrt <- 
# #  rpn_cover_2016_p001_sqrt.summ  %>%
#   rpn_2016.p001_sqrt %>%
#   ggplot(aes(x = p001_sqrt, y = mean, fill = wave)) +
#   geom_bar(stat = "identity",
#            position = "dodge",
#            width = 0.75,
#            color = "black",
#            linewidth = 0.50,
#            alpha = 0.6) +
#   geom_linerange(aes(ymin = lower.ci, ymax = upper.ci), size = 0.75) +
#   scale_y_continuous(expression(paste("Mean Percent Cover (%)")), limits = c(0, 1),
#                      labels = function(x) paste0(x*100)) +
#   # scale_x_discrete(expand = c(0, 1)
#   #                  #,
#   #                  #limits = p05
#   # ) +
#   scale_x_discrete(expand = c(0, 1), labels = x_labels) + 
#   scale_fill_manual(values = c("#82A5C0", "#FFC74E")) +
#   # scale_x_discrete(expand = c(0, 1), labels = x_labels) +
#   # # scale_fill_manual(limits = c("Low", "High"),
#   # #                   values = c("#FFC74E", "#82A5C0")) +
#   # scale_fill_manual(breaks = c("Low", "High"),
#   #                   values = c("#FFC74E", "#82A5C0")) +
# #  ggtitle(expression(paste(" Poritid "))) +
#   geom_text(aes(label = cld, y = upper.ci), vjust = -0.5) +
#   facet_wrap(vars(group)) +
#   labs(x = NULL) +
#   theme(strip.text = element_text(size = 10, color = "black", hjust = 0.50),
#         strip.background = element_rect(fill = "#FFFFFF", color = NA),
#         panel.background = element_rect(fill = "#FFFFFF", color = NA),
#         panel.grid.major.x = element_blank(),
#         panel.grid.minor.x = element_blank(),
#         panel.grid.minor.y = element_blank(),
#         panel.grid.major.y = element_line(color = "#b2b2b2"),
#         panel.spacing.x = unit(1, "cm"),
#         panel.spacing.y = unit(0.5, "cm"),
#         panel.spacing = unit(1, "lines"),
#         axis.ticks = element_blank(),
#         legend.position = 'right',
#         plot.title = element_text(size = 11),
#         axis.text.x = element_blank(),
#         axis.title.y = element_text(size = 11),
#         legend.title = element_blank())
# 
# rpn_2016.ggbarplot_p001_sqrt






















