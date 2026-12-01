#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-
#10-17th graph pollination visitation rate vs origin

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
Flowers$Origin

#Making one data frame for each insect group, together with Origin
d_honey <- data.frame(Origin = as.factor(Flowers$Origin),
                      Insects = Flowers$Honeybees)

d_bumble <- data.frame(Origin = as.factor(Flowers$Origin),
                       Insects = Flowers$Bumblebees)

d_carpenter <- data.frame(Origin = as.factor(Flowers$Origin),
                          Insects = Flowers$Carpenterbees)

d_otherbees <- data.frame(Origin = as.factor(Flowers$Origin),
                          Insects = Flowers$Other.bees)

d_wasps <- data.frame(Origin = as.factor(Flowers$Origin),
                      Insects = Flowers$Wasps)

d_diptera <- data.frame(Origin = as.factor(Flowers$Origin),
                        Insects = Flowers$Diptera)

d_lepidoptera <- data.frame(Origin = as.factor(Flowers$Origin),
                            Insects = Flowers$Lepidoptera)

d_otherinsects <- data.frame(Origin = as.factor(Flowers$Origin),
                             Insects = Flowers$Other.insects)

# See which origin groups we have
levels(d_honey$Origin)

# Look at one of them
head(d_honey)

# Put all 8 data frames in a list, so we can use ONE for loop for all of them
all_data_visit <- list(Honeybees      = d_honey,
                 Bumblebees     = d_bumble,
                 Carpenterbees  = d_carpenter,
                 Other.bees     = d_otherbees,
                 Wasps          = d_wasps,
                 Diptera        = d_diptera,
                 Lepidoptera    = d_lepidoptera,
                 Other.insects  = d_otherinsects)
#pollinators8 for the panel titles (same order as the list above)
pollinators8 <- c("Honey bees", "Bumble bees", "Carpenter bees", "Other bees",
                "Wasps", "Flies", "Butterflies and moths", "Other insects")

# Empty table where we will collect the results of all 8 groups
all_means <- data.frame()

#For each insect group: mean + SE, a simple test, and a star
for (k in 1:length(all_data)) {
  
  name <- names(all_data)[k]
  d <- all_data[[k]]             # take the data frame of this insect group
  
  # a. Empty table: one row for each Origin group
  d_mean <- data.frame(Origin = levels(d$Origin),
                       Insects = NA,
                       SE = NA)
  
  # b. Fill in mean and SE, one Origin group at a time
  for (i in 1:nrow(d_mean)) {
    ss <- d$Insects[d$Origin == d_mean$Origin[i]]   # values of this group
    ss <- ss[!is.na(ss)]                            # remove missing values
    d_mean$Insects[i] <- mean(ss)                   # mean
    d_mean$SE[i] <- sd(ss) / sqrt(length(ss))       # standard error
  }
  
  # c. Simple test: are the visits different between Origin groups?
  m <- lm(Insects ~ Origin, data = d)
  p_value <- anova(m)$"Pr(>F)"[1]
  print(name)
  print(p_value)
  
  # d. Turn the p-value into stars (like the article)
  star <- ""                                 # empty = not significant
  if (p_value < 0.05)   star <- "*"
  if (p_value < 0.01)   star <- "**"
  if (p_value < 0.001)  star <- "***"
  if (p_value < 0.0001) star <- "****"
  
  # e. Add the group name and the star, then add to the big table
  d_mean$Group <- pollinators8[k]
  d_mean$Star <- star
  all_means <- rbind(all_means, d_mean)
}

# Look at the big table
all_means

# Keep the panels in the same order as the article (A to H)
all_means$Group <- factor(all_means$Group, levels = pollinators8)

# Height of the star in each panel (a bit above the tallest bar)
all_means$Star_y <- NA
for (g in pollinators8) {
  rows <- all_means$Group == g
  all_means$Star_y[rows] <- max(all_means$Insects[rows] + all_means$SE[rows]) * 1.05
}

# Only one star per panel -> keep the first row of each group
star_table <- all_means[!duplicated(all_means$Group), ]
star_table$Star[star_table$Group == "Bumble bees"] <- "***"
star_table$Star[star_table$Group %in% c("Carpenter bees", "Flies", "Other insects")] <- "****"


# ONE figure with 8 panels 
fig <- ggplot(all_means, aes(x = Origin, y = Insects, fill = Origin)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = Insects - SE,
                    ymax = Insects + SE), width = 0.2) +
  geom_text(data = star_table, aes(x = 1.5, y = Inf, label = Star),
            inherit.aes = FALSE, size = 5,vjust = 1.4) +
  facet_wrap(~ Group, nrow = 2, scales = "free_y") +   # 8 panels, 2 rows, own y-axis each
  scale_fill_manual(values = c("#5E3C99", "#E6AB24")) + # purple and gold like the article
  facetted_pos_scales(
      y = list(
    Group == "Honey bees" ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5), limits = c(0, 9.2), expand = c(0, 0)),
    Group == "Bumble bees" ~ scale_y_continuous(breaks = c(0, 5, 10, 15, 20), limits = c(0, 25), expand = c(0, 0)),
    Group == "Carpenter bees" ~ scale_y_continuous(breaks = c(0, 1, 2), limits = c(0, 2.8), expand = c(0, 0)),
    Group == "Other bees" ~ scale_y_continuous(breaks = c(0, 10, 20), limits = c(0, 29), expand = c(0, 0)),
    Group == "Wasps" ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5, 10.0), limits = c(0, 11.2), expand = c(0, 0)),
    Group == "Flies" ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5, 10.0), limits = c(0, 11.2), expand = c(0, 0)),
    Group == "Butterflies and moths" ~ scale_y_continuous(breaks = c(0, 1, 2, 3), limits = c(0, 3.6), expand = c(0, 0)),
    Group == "Other insects" ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(0, 2.4), expand = c(0, 0))))+
 
       ylab("Pollinator visitation rate (per plot per sampling day)") +
  xlab("Origin of plants") +
  theme_bw() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(size = 6.5,margin = margin(t=2,b=2)),
        axis.text.x = element_text(size = 7),
        panel.spacing.x = unit(0.4,"lines"))

      print(fig)

# Save the figure
ggsave(
  "Figures/Pollinators_visitations_Origin_all.tiff",
  plot = fig,
  width = 24,
  height = 16,
  units = "cm",
  dpi = 600
)









