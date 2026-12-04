#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the floral display per plot (average size of floral unit * number of individual floral units per plot, mm2)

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

# Create a folder for all figures
if (!dir.exists("Figures")) {
  dir.create("Figures")
}

load("Data/Flowers.Rdata")

#Flower density per plot vs. Origin of plants (native, origin)
Flowers$Display
Flowers$Origin

# Factors for the model (grouping variables must be factors)
Flowers$Origin     <- as.factor(Flowers$Origin)       # Native, Nonnative
Flowers$Irrigation <- as.factor(Flowers$Irrigation)   # Full, Partial
Flowers$Site       <- as.factor(Flowers$Site)
Flowers$Plot       <- as.factor(Flowers$Plot)
Flowers$Year       <- as.factor(Flowers$Year)


# Make the data frame
d6 <- data.frame(
  Display = Flowers$Display,
  Origin  = Flowers$Origin
)

# Remove missing values
d6 <- d6[!is.na(d6$Display) & !is.na(d6$Origin), ]

# Share of plots with display = 0 (no flowers)
mean(d6$Display == 0)

# See which origin groups we have
levels(d6$Origin)

# A quick boxplot to see the data
plot(Display ~ Origin, data = d6)

# Mean and SE for each origin
d7 <- data.frame(Origin = levels(d6$Origin),
                 Display = NA,
                 SE = NA)

for (i in 1:2) {
  ss <- d6$Display[d6$Origin == d7$Origin[i]]   # values of this group
  ss <- ss[!is.na(ss)]                          # remove missing values
  d7$Display[i] <- mean(ss)                     # mean
  d7$SE[i] <- sd(ss) / sqrt(length(ss))         # standard error
}
d7

# How many times larger is the display of native plants?
d7$Display[d7$Origin == "Native"] / d7$Display[d7$Origin == "Nonnative"]

# The statistics: the model of the article
m_display <- glmmTMB(Display ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                     family = tweedie(link = "log"), data = Flowers)
summary(m_display)

m_display$sdr$pdHess        # TRUE = model fitted well

# ANOVA (chi-square), as in the article
aov_display <- Anova(m_display)
aov_display

# Star with the ARTICLE's scale
#   **** p < 0.001, *** p < 0.01, ** p < 0.05, * p < 0.1, nothing if p >= 0.1
p_origin <- aov_display["Origin", "Pr(>Chisq)"]
star_origin <- ""
if (p_origin < 0.1)   star_origin <- "*"
if (p_origin < 0.05)  star_origin <- "**"
if (p_origin < 0.01)  star_origin <- "***"
if (p_origin < 0.001) star_origin <- "****"
star_origin

comparison_display <- data.frame(
  Effect        = c("Origin", "Irrigation", "Origin x Irrigation"),
  Our_Chisq     = round(aov_display$Chisq, 2),
  Our_p         = signif(aov_display$`Pr(>Chisq)`, 2),
  Article_Chisq = c(35.36, 1.00, 0.00),
  Article_p     = c("<0.001", "0.32", "0.97")
)
kable(comparison_display,
      col.names = c("Effect", "Our χ²", "Our p-value", "Article χ²", "Article p-value"))

# Bar plot with SE error bars (like Fig. 2B)
ad7 <- ggplot(d7, aes(x = Origin, y = Display, fill = Origin)) +
  geom_col(width = 0.5) +
  geom_errorbar(aes(ymin = Display - SE,
                    ymax = Display + SE), width = 0.1) +
  # star from the model, just above the highest error bar
  annotate("text", x = 1.5, y = max(d7$Display + d7$SE) * 1.08,
           label = star_origin, size = 6) +
  ylab(expression("Floral display per plot (mm"^2*")")) +
  xlab("Origin of plants") +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_viridis_d(option = "E") +
  theme_bw() +
  theme(legend.position = "none")

print(ad7)

# Save the figure
ggsave(
  "Figures/Floral_display_Origin.tiff",
  plot = ad7,
  width = 10,
  height = 10,
  units = "cm",
  dpi = 600
)
