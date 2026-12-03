#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-
#4th graph Nectar volume per plot vs. irrigation 

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)
library(ggsignif)
library(ggpubr)
install.packages("glmmTMB")
library (glmmTMB)
install.packages("viridis")

load("Data/Flowers.Rdata")

#Nectar volume per plot vs. irrigation 

Plot_Nectar$nectar_per_plot
Plot_Nectar$Irrigation

#---- 2. Make the data frame ----
  d4 <- data.frame(
    nectar_per_plot = Plot_Nectar$nectar_per_plot,
    Irrigation      = as.factor(Plot_Nectar$Irrigation)
  )

# Remove missing values (NA would make mean/sd return NA)
d4 <- d4[!is.na(d4$nectar_per_plot) & !is.na(d4$Irrigation), ]

# Quick look
plot(nectar_per_plot ~ Irrigation, data = d4)

# See which irrigation groups we have
levels(d4$Irrigation)

# Step 6: A quick boxplot to see the data
plot(nectar_per_plot ~ Irrigation, data = d4)

# Step 7: Calculate the mean and the standard error (SE) for each group
# We make an empty table first, with one row for each irrigation group
d5 <- data.frame(Irrigation = levels(d4$Irrigation),
                 nectar_per_plot = NA,
                 SE = NA)

# Then we fill it in, one group at a time
# (1:2 because we have 2 irrigation groups - change it if levels(d4$Irrigation) shows more)
for (i in 1:2) {
  ss <- d4$nectar_per_plot[d4$Irrigation == d5$Irrigation[i]]  # values of this group
  ss <- ss[!is.na(ss)]                                         # remove missing values
  d5$nectar_per_plot[i] <- mean(ss)                            # mean
  d5$SE[i] <- sd(ss) / sqrt(length(ss))                        # standard error
}

# Look at the result
d5

# Step 8: Simple test - is nectar different between irrigation groups?
# (If you have only 2 groups, this is the same idea as a t-test)
m1 <- lm(nectar_per_plot ~ Irrigation, data = d4)
anova(m1)

Plot_Nectar$nectar_per_plot <- Plot_Nectar$nectar_per_plot + 0.001

(m2 <- glmmTMB(nectar_per_plot ~ Origin + Origin * Irrigation + (1 | Plot),
               family = Gamma (link = "log"), data = Plot_Nectar))

(m2 <- glmmTMB(nectar_per_plot ~ Origin * Irrigation + (1 | Plot),
               family = Gamma (link = "log"), data = Plot_Nectar))

summary(m2) #This one is the important and from where we will get the p-values
predict(m2)

#No significant, no real differences in any of them

# Look at the p-value (Pr(>F)):
#   p < 0.05  -> "*"
#   p < 0.01  -> "**"
#   p < 0.001 -> "***"
#   p > 0.05  -> "ns" (not significant)

# Step 9: Make the bar plot with SE error bars
ad5 <- ggplot(d5, aes(x = Irrigation, y = nectar_per_plot, fill = Irrigation)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = nectar_per_plot - SE,
                    ymax = nectar_per_plot + SE), width = 0.2) +
  # Write the star by hand after you look at the p-value in Step 8.
  # Change y = ... so the star sits just above the tallest bar.
  annotate("text", x = 1.5, y = max(d5$nectar_per_plot + d5$SE) * 1.1,
           label = "*", size = 5) +
  ylab("Nectar per plot") +
  xlab("Irrigation") +
  scale_fill_viridis_d(option = "E") +
  theme_bw() +
  theme(legend.position = "none")

print(ad5)

# Step 10: Save the figure in the Figures folder
ggsave(
  "Figures/Nectar_per_plot_Irrigation.tiff",
  plot = ad5,
  width = 15,
  height = 12,
  units = "cm",
  dpi = 600
)






