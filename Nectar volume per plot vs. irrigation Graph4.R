#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#4th graph: Nectar volume per plot vs. irrigation (Fig. 2D of the article)
#Model of the article: Tweedie GLMM,
#  fixed effects Origin, Irrigation, Origin x Irrigation; random effects (1 | Site/Plot) + (1 | Year)
#  significance with ANOVA (car); article: Irrigation Chisq = 3.64, p = 0.05 (*)
library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)
library(ggsignif)
library(ggpubr)
#install.packages("glmmTMB")
library (glmmTMB)
#install.packages("viridis")

load("Data/Flowers.Rdata")

#Nectar volume per plot vs. irrigation 

Plot_Nectar$nectar_per_plot
Plot_Nectar$Irrigation

# Make the data frame 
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

#  A quick boxplot to see the data
plot(nectar_per_plot ~ Irrigation, data = d4)

# Calculate the mean and the standard error (SE) for each group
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

# The statistics: the model of the article
# Tweedie accepts zeros (plots without flowers have 0 nectar),
# so we do NOT add 0.001 as we did for the Gamma model before.
# (The Gamma model with (1 | Plot) is the article's model for nectar PER FLOWER, not per plot.)
m_nectar <- glmmTMB(nectar_per_plot ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                    family = tweedie(link = "log"), data = Plot_Nectar)
summary(m_nectar)

m_nectar$sdr$pdHess        # TRUE = model fitted well

# ANOVA (chi-square), as in the article
aov_nectar <- Anova(m_nectar)
aov_nectar
# Article: Origin Chisq = 0.58 (p = 0.45), Irrigation Chisq = 3.64 (p = 0.05),
#          Origin x Irrigation Chisq = 0.01 (p = 0.94)

# Our results next to the article
comparison_nectar <- data.frame(
  Effect        = c("Origin", "Irrigation", "Origin x Irrigation"),
  Our_Chisq     = round(aov_nectar$Chisq, 2),
  Our_p         = signif(aov_nectar$`Pr(>Chisq)`, 2),
  Article_Chisq = c(0.58, 3.64, 0.01),
  Article_p     = c(0.45, 0.05, 0.94)
)
comparison_nectar


# Star with the ARTICLE's scale 
#   **** p < 0.001, *** p < 0.01, ** p < 0.05, * p < 0.1, nothing if p >= 0.1
p_irri <- aov_nectar["Irrigation", "Pr(>Chisq)"]
star_irri <- ""
if (p_irri < 0.1)   star_irri <- "*"
if (p_irri < 0.05)  star_irri <- "**"
if (p_irri < 0.01)  star_irri <- "***"
if (p_irri < 0.001) star_irri <- "****"
star_irri


# Bar plot with SE error bars (like Fig. 2D) 
ad5 <- ggplot(d5, aes(x = Irrigation, y = nectar_per_plot, fill = Irrigation)) +
  geom_col(width = 0.5) +
  geom_errorbar(aes(ymin = nectar_per_plot - SE,
                    ymax = nectar_per_plot + SE), width = 0.1) +
  # star from the model, just above the highest error bar
  annotate("text", x = 1.5, y = max(d5$nectar_per_plot + d5$SE) * 1.08,
           label = star_irri, size = 6) +
  ylab("Nectar volume per plot (µL)") +
  xlab("Irrigation treatment") +
  scale_fill_manual(values = c("Full" = "#2F668C", "Partial" = "#E0561E")) +
  theme_bw() +
  theme(legend.position = "none")

print(ad5)


#. Save the figure in the Figures folder
ggsave(
  "Figures/Nectar_per_plot_Irrigation.tiff",
  plot = ad5,
  width = 10,
  height = 10,
  units = "cm",
  dpi = 600
)


