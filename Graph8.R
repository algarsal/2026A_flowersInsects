#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-
#18-25th graph pollination visitation rate vs Irrigation

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)
library(emmeans)
library(ggh4x)

load("Data/Flowers.Rdata")

#pollination visitation rate vs origin
Flowers$Honeybees
Flowers$Bumblebees
Flowers$Carpenterbees
Flowers$Other.bees
Flowers$Wasps
Flowers$Diptera
Flowers$Lepidoptera
Flowers$Other.insects
Flowers$Irrigation

#Making one data frame for each insect group, together with Irrigation
i_honey <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                      Insects = Flowers$Honeybees)

i_bumble <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                       Insects = Flowers$Bumblebees)

i_carpenter <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                          Insects = Flowers$Carpenterbees)

i_otherbees <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                          Insects = Flowers$Other.bees)

i_wasps <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                      Insects = Flowers$Wasps)

i_diptera <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                        Insects = Flowers$Diptera)

i_lepidoptera <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                            Insects = Flowers$Lepidoptera)

i_otherinsects <- data.frame(Irrigation = as.factor(Flowers$Irrigation),
                             Insects = Flowers$Other.insects)

# See which irrigation groups we have (should be Full and Partial)
levels(i_honey$Irrigation)

# Look at one of them
head(i_honey)

# Put all 8 data frames in a list, so we can use ONE for loop for all of them
all_data_irri <- list(Honeybees     = i_honey,
                      Bumblebees    = i_bumble,
                      Carpenterbees = i_carpenter,
                      Other.bees    = i_otherbees,
                      Wasps         = i_wasps,
                      Diptera       = i_diptera,
                      Lepidoptera   = i_lepidoptera,
                      Other.insects = i_otherinsects)

#pollinators8 for the panel titles (same order as the list above)
pollinators8 <- c("Honey bees", "Bumble bees", "Carpenter bees", "Other bees",
                  "Wasps", "Flies", "Butterflies and moths", "Other insects")

# Empty table where we will collect the results of all 8 groups
all_means_irri <- data.frame()

#For each insect group: mean + SE, a simple test, and a star
for (k in 1:length(all_data_irri)) {
  
  name <- names(all_data_irri)[k]
  d <- all_data_irri[[k]]        # take the data frame of this insect group
  
  # a. Empty table: one row for each Irrigation group
  d_mean <- data.frame(Irrigation = levels(d$Irrigation),
                       Insects = NA,
                       SE = NA)
  
  # b. Fill in mean and SE, one Irrigation group at a time
  for (i in 1:nrow(d_mean)) {
    ss <- d$Insects[d$Irrigation == d_mean$Irrigation[i]]   # values of this group
    ss <- ss[!is.na(ss)]                                    # remove missing values
    d_mean$Insects[i] <- mean(ss)                           # mean
    d_mean$SE[i] <- sd(ss) / sqrt(length(ss))               # standard error
  }
  
  # c. Simple test: are the visits different between Irrigation groups?
  m <- lm(Insects ~ Irrigation, data = d)
  p_value <- anova(m)$"Pr(>F)"[1]
  print(name)
  print(p_value)
  
  # d. Turn the p-value into stars
  star <- ""                                 # empty = not significant
  if (p_value < 0.05)   star <- "*"
  if (p_value < 0.01)   star <- "**"
  if (p_value < 0.001)  star <- "***"
  if (p_value < 0.0001) star <- "****"
  
  # e. Add the group name and the star, then add to the big table
  d_mean$Group <- pollinators8[k]
  d_mean$Star <- star
  all_means_irri <- rbind(all_means_irri, d_mean)
}

# Look at the big table
all_means_irri

# Keep the panels in the same order as the article (A to H)
all_means_irri$Group <- factor(all_means_irri$Group, levels = pollinators8)

# Only one star per panel -> keep the first row of each group
star_table_irri <- all_means_irri[!duplicated(all_means_irri$Group), ]

# Stars as in the article (our lm() test can give different stars, the article used another model)
star_table_irri$Star <- ""
star_table_irri$Star[star_table_irri$Group == "Butterflies and moths"] <- "**"
star_table_irri$Star[star_table_irri$Group == "Other insects"] <- "***"


# ONE figure with 8 panels
fig_irri <- ggplot(all_means_irri, aes(x = Irrigation, y = Insects, fill = Irrigation)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = Insects - SE,
                    ymax = Insects + SE), width = 0.2) +
  geom_text(data = star_table_irri, aes(x = 1.5, y = Inf, label = Star),
            inherit.aes = FALSE, size = 5, vjust = 1.4) +
  facet_wrap(~ Group, nrow = 2, scales = "free_y") +    # 8 panels, 2 rows, own y-axis each
  scale_fill_manual(values = c("#3A7798", "#E8632B")) +  # blue (Full) and orange (Partial) like the article
  facetted_pos_scales(
    y = list(
      Group == "Honey bees" ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5), limits = c(0, 9), expand = c(0, 0)),
      Group == "Bumble bees" ~ scale_y_continuous(breaks = c(0, 5, 10, 15), limits = c(0, 17.5), expand = c(0, 0)),
      Group == "Carpenter bees" ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(0, 2.5), expand = c(0, 0)),
      Group == "Other bees" ~ scale_y_continuous(breaks = c(0, 5, 10, 15, 20), limits = c(0, 22.5), expand = c(0, 0)),
      Group == "Wasps" ~ scale_y_continuous(breaks = c(0, 2, 4, 6), limits = c(0, 6.8), expand = c(0, 0)),
      Group == "Flies" ~ scale_y_continuous(breaks = c(0, 2, 4, 6), limits = c(0, 7.5), expand = c(0, 0)),
      Group == "Butterflies and moths" ~ scale_y_continuous(breaks = c(0, 1, 2, 3), limits = c(0, 3.8), expand = c(0, 0)),
      Group == "Other insects" ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(0, 2.3), expand = c(0, 0)))) +
  
  ylab("Pollinator visitation rate (per plot per sampling day)") +
  xlab("Irrigation treatment") +
  theme_bw() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(size = 6.5, margin = margin(t = 2, b = 2)),
        axis.text.x = element_text(size = 7),
        panel.spacing.x = unit(0.4, "lines"))

print(fig_irri)

# Save the figure
ggsave(
  "Figures/Pollinators_visitations_Irrigation_all.tiff",
  plot = fig_irri,
  width = 24,
  height = 16,
  units = "cm",
  dpi = 600
)






