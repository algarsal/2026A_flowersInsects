#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Pollen quantity per plot vs. Origin of plants (Fig. 2C of the article)
#Model of the article (Supplemental Table S2): negative binomial GLMM,
#  fixed effects Origin, Irrigation, Origin x Irrigation; random effects (1 | Site/Plot) (only year 2 in the data)
#  significance with ANOVA (car); article: Origin Chisq = 23.84, p < 0.001 (****)

library(ggplot2)
library(glmmTMB)
library(knitr)
#install.packages(c("glmmTMB", "car"))   # run once in the console if needed

if (!dir.exists("Figures")) {
  dir.create("Figures")
}

load("Data/Flowers.Rdata")
library(car)   # Anova() = chi-square test, as in the article

# Look at the data
str(Pollen_Plot)
table(Pollen_Plot$Year)          # only year 2 -> Year cannot be a random effect
table(Pollen_Plot$Site)

# Remove Ilex (no pollen, excluded in the article)
Pollen_Plot <- Pollen_Plot[Pollen_Plot$Genera != "Ilex", ]

Pollen_Plot$Pollen <- Pollen_Plot$Pollen_per_plot   # simple name
summary(Pollen_Plot$Pollen)

# Factors for the model (grouping variables must be factors)
Pollen_Plot$Origin     <- as.factor(Pollen_Plot$Origin)       # Native, Nonnative
Pollen_Plot$Irrigation <- as.factor(Pollen_Plot$Irrigation)   # Full, Partial
Pollen_Plot$Site       <- as.factor(Pollen_Plot$Site)
Pollen_Plot$Plot       <- as.factor(Pollen_Plot$Plot)
Pollen_Plot$Year       <- as.factor(Pollen_Plot$Year)   # only one level (year 2)

# Make the data frame
d8 <- data.frame(
  Pollen = Pollen_Plot$Pollen,
  Origin = Pollen_Plot$Origin
)

# Remove missing values
d8 <- d8[!is.na(d8$Pollen) & !is.na(d8$Origin), ]

# Share of plots with 0 pollen (no flowers)
mean(d8$Pollen == 0)

# See which origin groups we have
levels(d8$Origin)

# A quick boxplot to see the data
plot(Pollen ~ Origin, data = d8)

# Mean and SE for each origin
d9 <- data.frame(Origin = levels(d8$Origin),
                 Pollen = NA,
                 SE = NA)

for (i in 1:2) {
  ss <- d8$Pollen[d8$Origin == d9$Origin[i]]   # values of this group
  ss <- ss[!is.na(ss)]                         # remove missing values
  d9$Pollen[i] <- mean(ss)                     # mean
  d9$SE[i] <- sd(ss) / sqrt(length(ss))        # standard error
}
d9

# How many times more pollen do native plants have?
d9$Pollen[d9$Origin == "Native"] / d9$Pollen[d9$Origin == "Nonnative"]

# The statistics: the model of the article
# (only one year in the data -> (1 | Year) is left out, as in the text of the article)
m_pollen <- glmmTMB(Pollen ~ Origin * Irrigation + (1 | Site/Plot),
                    family = nbinom2, data = Pollen_Plot)
summary(m_pollen)

m_pollen$sdr$pdHess        # TRUE = model fitted well

# ANOVA (chi-square), as in the article
aov_pollen <- Anova(m_pollen)
aov_pollen

# Star with the ARTICLE's scale
#   **** p < 0.001, *** p < 0.01, ** p < 0.05, * p < 0.1, nothing if p >= 0.1
p_origin_pollen <- aov_pollen["Origin", "Pr(>Chisq)"]
star_pollen <- ""
if (p_origin_pollen < 0.1)   star_pollen <- "*"
if (p_origin_pollen < 0.05)  star_pollen <- "**"
if (p_origin_pollen < 0.01)  star_pollen <- "***"
if (p_origin_pollen < 0.001) star_pollen <- "****"
star_pollen

comparison_pollen <- data.frame(
  Effect        = c("Origin", "Irrigation", "Origin x Irrigation"),
  Our_Chisq     = round(aov_pollen$Chisq, 2),
  Our_p         = signif(aov_pollen$`Pr(>Chisq)`, 2),
  Article_Chisq = c(23.84, 10.32, 0.47),
  Article_p     = c("<0.001", "0.01", "0.49")
)
kable(comparison_pollen,
      col.names = c("Effect", "Our χ²", "Our p-value", "Article χ²", "Article p-value"))

# Bar plot with SE error bars (like Fig. 2C)
ad9 <- ggplot(d9, aes(x = Origin, y = Pollen, fill = Origin)) +
  geom_col(width = 0.5) +
  geom_errorbar(aes(ymin = Pollen - SE,
                    ymax = Pollen + SE), width = 0.1) +
  # star from the model, just above the highest error bar
  annotate("text", x = 1.5, y = max(d9$Pollen + d9$SE) * 1.08,
           label = star_pollen, size = 6) +
  ylab("Pollen quantity per plot") +
  xlab("Origin of plants") +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_viridis_d(option = "E") +
  theme_bw() +
  theme(legend.position = "none")

print(ad9)

# Save the figure
ggsave(
  "Figures/Pollen_quantity_Origin.tiff",
  plot = ad9,
  width = 10,
  height = 10,
  units = "cm",
  dpi = 600
)
