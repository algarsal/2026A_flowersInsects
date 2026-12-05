#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Pollen quantity per plot vs. Irrigation (Full vs. Partial) (Fig. 2E of the article)
#Model of the article (Supplemental Table S2): negative binomial GLMM,
#  fixed effects Origin, Irrigation, Origin x Irrigation; random effects (1 | Site/Plot)
#  significance with ANOVA (car); article: Irrigation Chisq = 10.32, p = 0.01 (**)

#---- 1. Load packages ----
library(ggplot2)
library(dplyr)
library(glmmTMB)
library(car)
library(knitr)
library(scales)

if (!dir.exists("Figures")) {
  dir.create("Figures")
}

load("Data/Flowers.Rdata")

# Use Pollen_Plot if present; otherwise fall back to Pollen_Flower
df_pollen <- if (exists("Pollen_Plot")) Pollen_Plot else Pollen_Flower

# Inspect structure and levels
str(df_pollen)
table(df_pollen$Year)
table(df_pollen$Site)

# Remove Ilex (excluded in the article due to female-only cultivars / no pollen)
df_pollen <- df_pollen[df_pollen$Genera != "Ilex", ]

df_pollen$Pollen <- df_pollen$Pollen_per_plot
summary(df_pollen$Pollen)

# Convert grouping variables to factors
df_pollen$Origin     <- as.factor(df_pollen$Origin)
df_pollen$Irrigation <- factor(df_pollen$Irrigation, levels = c("Full", "Partial"))
df_pollen$Site       <- as.factor(df_pollen$Site)
df_pollen$Plot       <- as.factor(df_pollen$Plot)
df_pollen$Year       <- as.factor(df_pollen$Year)

# Filter complete cases for Irrigation analysis
d_irr <- df_pollen %>%
  filter(!is.na(Pollen), !is.na(Irrigation))

# Share of plots with 0 pollen
mean(d_irr$Pollen == 0)

# Mean and SE per Irrigation treatment
sum_irr <- d_irr %>%
  group_by(Irrigation) %>%
  summarise(
    n      = n(),
    Mean   = mean(Pollen),
    SD     = sd(Pollen),
    SE     = SD / sqrt(n),
    .groups = "drop"
  )
print(sum_irr)

# Fold-change: Full vs. Partial irrigation
sum_irr$Mean[sum_irr$Irrigation == "Full"] / sum_irr$Mean[sum_irr$Irrigation == "Partial"]

#---- 2. Statistical model (same GLMM as Origin script) ----
m_pollen <- glmmTMB(
  Pollen ~ Origin * Irrigation + (1 | Site/Plot),
  family = nbinom2,
  data   = df_pollen
)
summary(m_pollen)
m_pollen$sdr$pdHess

aov_pollen <- Anova(m_pollen)
aov_pollen

# Significance stars for Irrigation using the article's scale
p_irr_pollen <- aov_pollen["Irrigation", "Pr(>Chisq)"]
star_irr <- ""
if (p_irr_pollen < 0.1)   star_irr <- "*"
if (p_irr_pollen < 0.05)  star_irr <- "**"
if (p_irr_pollen < 0.01)  star_irr <- "***"
if (p_irr_pollen < 0.001) star_irr <- "****"
star_irr

comparison_pollen <- data.frame(
  Effect        = c("Origin", "Irrigation", "Origin x Irrigation"),
  Our_Chisq     = round(aov_pollen$Chisq, 2),
  Our_p         = signif(aov_pollen$`Pr(>Chisq)`, 2),
  Article_Chisq = c(23.84, 10.32, 0.47),
  Article_p     = c("<0.001", "0.01", "0.49")
)
kable(
  comparison_pollen,
  col.names = c("Effect", "Our χ²", "Our p-value", "Article χ²", "Article p-value")
)

#---- 3. Plot: Pollen quantity per plot vs. Irrigation ----
p_pollen_irr <- ggplot(sum_irr, aes(x = Irrigation, y = Mean, fill = Irrigation)) +
  geom_col(width = 0.5) +
  geom_errorbar(
    aes(ymin = pmax(Mean - SE, 0), ymax = Mean + SE),
    width = 0.1
  ) +
  annotate(
    "text",
    x     = 1.5,
    y     = max(sum_irr$Mean + sum_irr$SE) * 1.08,
    label = star_irr,
    size  = 6
  ) +
  ylab("Pollen quantity per plot") +
  xlab("Irrigation treatment") +
  scale_fill_manual(values = c("Full" = "#2F668C", "Partial" = "#E0561E")) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  theme_bw() +
  theme(legend.position = "none")

print(p_pollen_irr)

ggsave(
  "Figures/Pollen_quantity_Irrigation.tiff",
  plot   = p_pollen_irr,
  width  = 10,
  height = 10,
  units  = "cm",
  dpi    = 600
)
