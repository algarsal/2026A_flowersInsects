#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Figure 5 of the article (plots 18-25): pollinator visitation rate (8 groups) vs. Irrigation treatment
#  GLMM negative binomial, fixed effects Origin, Irrigation, Origin x Irrigation,
#  random effects (1 | Site/Plot) + (1 | Year);
#  zero-inflated negative binomial for honey bees and flies;
#  significance with ANOVA (car), bars = mean +- SE

library(ggplot2)
library(dplyr)
library(glmmTMB)
library(car)        # Anova() = chi-square test of the model, as in the article
library(ggh4x)      # facetted_pos_scales() = own y-axis for each panel
#install.packages(c("glmmTMB", "car", "ggh4x"))   # run once in the console if needed

# Create a folder for all figures
if (!dir.exists("Figures")) {
  dir.create("Figures")
}

load("Data/Flowers.Rdata")

#Look at the data we will use
Flowers$Honeybees
Flowers$Bumblebees
Flowers$Carpenterbees
Flowers$Other.bees
Flowers$Wasps
Flowers$Diptera
Flowers$Lepidoptera
Flowers$Other.insects
Flowers$Origin
Flowers$Irrigation

Flowers$Origin <- as.factor(Flowers$Origin)          # Native, Nonnative
Flowers$Irrigation <- as.factor(Flowers$Irrigation)  # Full, Partial
# Grouping variables for the random effects must be factors (in the csv they are numbers):
Flowers$Site <- as.factor(Flowers$Site)              # North, Northcentral
Flowers$Plot <- as.factor(Flowers$Plot)              # 1.01 ... 8.20 (row.plot), same codes at both sites
Flowers$Year <- as.factor(Flowers$Year)              # 1, 2
# Site/Plot = Plot nested in Site, so plot 1.01 at North and 1.01 at Northcentral are different plots


# 1. Mean and SE for each insect group and each Irrigation treatment (the bars) ----

# column names in Flowers, and the panel titles (same order)
insects <- c("Honeybees", "Bumblebees", "Carpenterbees", "Other.bees",
             "Wasps", "Diptera", "Lepidoptera", "Other.insects")
pollinators8 <- c("Honey bees", "Bumble bees", "Carpenter bees", "Other bees",
                  "Wasps", "Flies", "Butterflies and moths", "Other insects")

all_means_irri <- data.frame()                  # empty table, we fill it in the loop

for (k in 1:8) {
  d05 <- data.frame(Irrigation = levels(Flowers$Irrigation),
                    Visits = NA,
                    SE = NA)
  for (i in 1:2) {
    ss <- Flowers[[insects[k]]][Flowers$Irrigation == d05$Irrigation[i]]   # visits of this group
    ss <- ss[!is.na(ss)]                                                   # remove missing values
    d05$Visits[i] <- mean(ss)
    d05$SE[i] <- sd(ss) / sqrt(length(ss))
  }
  d05$Group <- pollinators8[k]
  all_means_irri <- rbind(all_means_irri, d05)
}
all_means_irri


# 2. The statistics: EXACTLY the models of the article (Supplemental Table S2) 
# All groups: fixed effects Origin, Irrigation, Origin x Irrigation (= Origin * Irrigation)
#             random effects (1 | Site/Plot) + (1 | Year)
# Default glmmTMB settings, nothing changed. If a model gives a convergence warning,
# we keep it and look at it in the check below (this is part of the comparison with the article).

# Honey bees: ZERO-INFLATED negative binomial (Table S2)
m_honey <- glmmTMB(Honeybees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                   ziformula = ~1, family = nbinom2, data = Flowers)

# Bumble bees: negative binomial
m_bumble <- glmmTMB(Bumblebees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                    family = nbinom2, data = Flowers)

# Carpenter bees: negative binomial
#m_carpenter <- glmmTMB(Carpenterbees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
# family = nbinom2, data = Flowers) #carpenter bee model did not converge, so the origin effect could not be tested.


m_carpenter <- glmmTMB(Carpenterbees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                       family = nbinom2, data = Flowers,
                       control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"))) #with BFGS the same model fits but finds no origin effect, unlike the article.


# Other bees: negative binomial
m_otherbees <- glmmTMB(Other.bees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                       family = nbinom2, data = Flowers)

# Wasps: negative binomial
m_wasps <- glmmTMB(Wasps ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                   family = nbinom2, data = Flowers)

# Flies: ZERO-INFLATED negative binomial (Table S2)
m_flies <- glmmTMB(Diptera ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                   ziformula = ~1, family = nbinom2, data = Flowers)

# Butterflies and moths: negative binomial
m_lepidoptera <- glmmTMB(Lepidoptera ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                         family = nbinom2, data = Flowers)

# Other insects: negative binomial
m_otherinsects <- glmmTMB(Other.insects ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                          family = nbinom2, data = Flowers)

# Put the 8 models in a list (same order as pollinators8)
models <- list(m_honey, m_bumble, m_carpenter, m_otherbees,
               m_wasps, m_flies, m_lepidoptera, m_otherinsects)

# Look at one model, e.g. bumble bees
summary(m_bumble)
Anova(m_bumble)


# 3. p-value for IRRIGATION (ANOVA, chi-square) and the star, for each group 
# Stars with the ARTICLE's scale:
#   **** p < 0.001, *** p < 0.01, ** p < 0.05, * p < 0.1, nothing if p >= 0.1

star_table_irri <- data.frame(Group = pollinators8,
                              Chisq = NA,
                              p_value = NA,
                              Star = "",
                              Letter = LETTERS[1:8])

# First check: did each model fit well? (0 = OK, other numbers = problem)
for (k in 1:8) {
  print(paste(pollinators8[k], ": convergence =", models[[k]]$fit$convergence,
              "| Hessian OK =", models[[k]]$sdr$pdHess))
}

# tryCatch(): if Anova() gives an ERROR for one group, R prints which group and the
# error, and the loop continues with the next group (before, the whole loop stopped)
for (k in 1:8) {
  tryCatch({
    aov1 <- Anova(models[[k]])
    star_table_irri$Chisq[k]   <- aov1["Irrigation", "Chisq"]        # <- Irrigation row
    star_table_irri$p_value[k] <- aov1["Irrigation", "Pr(>Chisq)"]
  }, error = function(e) {
    print(paste("ANOVA ERROR for", pollinators8[k], ":", conditionMessage(e)))
  })
  
  p <- star_table_irri$p_value[k]
  if (!is.na(p)) {
    if (p < 0.1)   star_table_irri$Star[k] <- "*"
    if (p < 0.05)  star_table_irri$Star[k] <- "**"
    if (p < 0.01)  star_table_irri$Star[k] <- "***"
    if (p < 0.001) star_table_irri$Star[k] <- "****"
  }
}

# Our results, next to the article results for IRRIGATION
# (article: honey bees 1.71 (p = 0.19), bumble bees 0.33 (p = 0.56), carpenter bees 0.22 (p = 0.64),
#  other bees 0.91 (p = 0.34), wasps 0.15 (p = 0.69), flies 0.35 (p = 0.55),
#  butterflies & moths 5.46 (p = 0.02), other insects 6.73 (p < 0.01))
star_table_irri$Article_Chisq <- c(1.71, 0.33, 0.22, 0.91, 0.15, 0.35, 5.46, 6.73)
star_table_irri$Article_star  <- c("", "", "", "", "", "", "**", "***")
star_table_irri
#compare with article

comparison_pollinators_irri <- kable(data.frame(Group         = star_table_irri$Group,
                                           Our_Chisq     = round(star_table_irri$Chisq, 2),
                                           Our_p         = signif(star_table_irri$p_value, 2),
                                           Our_star      = star_table_irri$Star,
                                           Article_Chisq = star_table_irri$Article_Chisq,
                                           Article_star  = star_table_irri$Article_star),
                                col.names = c("Pollinator group", "Our χ²", "Our p-value", "Our stars",
                                              "Article χ²", "Article stars"))
comparison_pollinators_irri
# 4. The figure: 8 panels, like Figure 5 of the article 

# panels in the same order as the article (A to H)
all_means_irri$Group  <- factor(all_means_irri$Group,  levels = pollinators8)
star_table_irri$Group <- factor(star_table_irri$Group, levels = pollinators8)

fig5 <- ggplot(all_means_irri, aes(x = Irrigation, y = Visits, fill = Irrigation)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = Visits - SE, ymax = Visits + SE), width = 0.2) +
  # stars (a bit to the right of the middle, so they do not touch the error bars)
  geom_text(data = star_table_irri, aes(x = 1.65, y = Inf, label = Star),
            inherit.aes = FALSE, size = 5, vjust = 1.4) +
  # letters A-H at the top-left, outside each panel
  geom_text(data = star_table_irri, aes(x = -Inf, y = Inf, label = Letter),
            inherit.aes = FALSE, size = 5, hjust = 2.2, vjust = -0.6) +
  coord_cartesian(clip = "off") +
  facet_wrap(~ Group, nrow = 2, scales = "free_y") +
  scale_fill_manual(values = c("#3A7798", "#E8632B")) +   # blue (Full) and orange (Partial) like the article
  # y-axis of each panel like Figure 5 of the article
  # (oob_keep: a bar is never deleted if it is taller than the limit)
  facetted_pos_scales(
    y = list(
      Group == "Honey bees"            ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5),      limits = c(0, 8.75), oob = scales::oob_keep),
      Group == "Bumble bees"           ~ scale_y_continuous(breaks = c(0, 5, 10, 15),          limits = c(0, 16.7), oob = scales::oob_keep),
      Group == "Carpenter bees"        ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(0, 2.35), oob = scales::oob_keep),
      Group == "Other bees"            ~ scale_y_continuous(breaks = c(0, 5, 10, 15, 20),      limits = c(0, 21.4), oob = scales::oob_keep),
      Group == "Wasps"                 ~ scale_y_continuous(breaks = c(0, 2, 4, 6),            limits = c(0, 6.35), oob = scales::oob_keep),
      Group == "Flies"                 ~ scale_y_continuous(breaks = c(0, 2, 4, 6),            limits = c(0, 7.0),  oob = scales::oob_keep),
      Group == "Butterflies and moths" ~ scale_y_continuous(breaks = c(0, 1, 2, 3),            limits = c(0, 3.45), oob = scales::oob_keep),
      Group == "Other insects"         ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0), limits = c(0, 2.1),  oob = scales::oob_keep))) +
  ylab("Pollinator visitation rate (per plot per sampling day)") +
  xlab("Irrigation treatment") +
  theme_bw() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(size = 8, margin = margin(t = 2, b = 2)),
        axis.text.x = element_text(size = 8),
        panel.spacing.x = unit(1.2, "lines"),
        plot.margin = margin(t = 10, r = 10, b = 5, l = 15))

# The RStudio Plots pane is too small for 8 panels -> open a window with the real size
dev.new(width = 24 / 2.54, height = 16 / 2.54, unit = "in", noRStudioGD = TRUE)
print(fig5)

# Save the figure
ggsave(
  "Figures/Pollinators_Irrigation_8panels.tiff",
  plot = fig5,
  width = 24,
  height = 16,
  units = "cm",
  dpi = 600
)
