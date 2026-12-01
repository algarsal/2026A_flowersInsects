#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the first graph Flower density per plot vs. Origin of plants (native, origin)

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)
library(emmeans)

load("Data/Flowers.Rdata")

# Pollen Protein Amount vs. irrigation
Pollen_Protein$Protein_amount
Pollen_Protein$Irrigation

#---- 2. Make the data frame ----
d6 <- data.frame(
  Pollen_Protein = Pollen_Protein$Protein_amount,
  Irrigation      = as.factor(Pollen_Protein$Irrigation)
)
# See which irrigation groups we have
levels(d6$Irrigation)

# Step 6: A quick boxplot to see the data
plot(Pollen_Protein ~ Irrigation, data = d6)

# Step 7: Calculate the mean and the standard error (SE) for each group
# We make an empty table first, with one row for each irrigation group
d7 <- data.frame(Irrigation = levels(d6$Irrigation),
                 Pollen_Protein = NA,
                 SE = NA)

# Then we fill it in, one group at a time
# (1:2 because we have 2 irrigation groups - change it if levels(d6$Irrigation) shows more)
for (i in 1:2) {
  ss <- d6$Pollen_Protein[d6$Irrigation == d7$Irrigation[i]]  # values of this group
  ss <- ss[!is.na(ss)]                                        # remove missing values
  d7$Pollen_protein[i] <- mean(ss)                            # mean
  d7$SE[i] <- sd(ss) / sqrt(length(ss))                       # standard error
}

# Look at the result
d7
# Step 8: Simple test - is protein amount different between irrigation groups?
m2 <- lm(Pollen_Protein ~ Irrigation, data = d6)
anova(m2)
# Look at the p-value (Pr(>F)):
#   p < 0.05  -> "*"
#   p < 0.01  -> "**"
#   p < 0.001 -> "***"
#   p > 0.05  -> "ns" (not significant)

# Step 9: Make the bar plot with SE error bars
d8 <- ggplot(d7, aes(x = Irrigation, y = Pollen_protein, fill = Irrigation)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = Pollen_protein- SE,
                    ymax = Pollen_protein + SE), width = 0.2) +
  # Write the star by hand after you look at the p-value in Step 8.
  annotate("text", x = 1.5, y = 4,
           label = "**", size = 5) +
  scale_y_continuous(breaks = c(0,1,2,3,4),limits = c(0,4.4))+
  ylab("Pollen protein amount") +
  xlab("Irrigation") +
  scale_fill_viridis_d(option = "E") +
  theme_bw() +
  theme(legend.position = "none")

print(d8)

# Step 10: Save the figure in the Figures folder
ggsave(
  "Figures/Protein_amount_Irrigation.tiff",
  plot = d8,
  width = 15,
  height = 12,
  units = "cm",
  dpi = 600
)









