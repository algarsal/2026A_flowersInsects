#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Figure 4 of the article: pollinator visitation rate (8 groups) vs. Origin of plants
#Model (article, Silva et al. 2026 PeerJ): GLMM negative binomial,
#  fixed effects Origin * Irrigation, random effects Plot nested in Site + Year
#  (zero-inflated negative binomial for honey bees and flies)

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

Flowers$Origin <- as.factor(Flowers$Origin)
Flowers$Irrigation <- as.factor(Flowers$Irrigation)


# ---- 1. Mean and SE for each insect group and each Origin (the bars) ----

# column names in Flowers, and the panel titles (same order)
insects <- c("Honeybees", "Bumblebees", "Carpenterbees", "Other.bees",
             "Wasps", "Diptera", "Lepidoptera", "Other.insects")
pollinators8 <- c("Honey bees", "Bumble bees", "Carpenter bees", "Other bees",
                  "Wasps", "Flies", "Butterflies and moths", "Other insects")

all_means <- data.frame()                       # empty table, we fill it in the loop

for (k in 1:8) {
  d03 <- data.frame(Origin = levels(Flowers$Origin),
                    Visits = NA,
                    SE = NA)
  for (i in 1:2) {
    ss <- Flowers[[insects[k]]][Flowers$Origin == d03$Origin[i]]   # visits of this group
    ss <- ss[!is.na(ss)]                                           # remove missing values
    d03$Visits[i] <- mean(ss)
    d03$SE[i] <- sd(ss) / sqrt(length(ss))
  }
  d03$Group <- pollinators8[k]
  all_means <- rbind(all_means, d03)
}
all_means


# ---- 2. The statistics: one GLMM per insect group ----
# (Origin * Irrigation is the same as Origin + Irrigation + Origin:Irrigation)

# Honey bees: zero-inflated negative binomial (ziformula = ~1)
m_honey <- glmmTMB(Honeybees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                   ziformula = ~1, family = nbinom2, data = Flowers)

m_bumble <- glmmTMB(Bumblebees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                    family = nbinom2, data = Flowers)

m_carpenter <- glmmTMB(Carpenterbees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                       family = nbinom2, data = Flowers,
                       control = glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS")))
#Using the model described by Silva et al. (2026), we reproduced their results for 7 of 8 pollinator groups. For carpenter bees we found no evidence of an origin effect (χ² = 0.74, p = 0.39), unlike the article (χ² = 11.75, p < 0.001)."

m_otherbees <- glmmTMB(Other.bees ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                       family = nbinom2, data = Flowers)

m_wasps <- glmmTMB(Wasps ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                   family = nbinom2, data = Flowers)

# Flies: zero-inflated negative binomial (ziformula = ~1)
m_flies <- glmmTMB(Diptera ~ Origin * Irrigation + Site + factor(Year) + (1 | Site:Plot),
                   family = nbinom2, data = Flowers)

m_lepidoptera <- glmmTMB(Lepidoptera ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                         family = nbinom2, data = Flowers)

m_otherinsects <- glmmTMB(Other.insects ~ Origin * Irrigation + (1 | Site/Plot) + (1 | Year),
                          family = nbinom2, data = Flowers)

# Put the 8 models in a list (same order as pollinators8)
models <- list(m_honey, m_bumble, m_carpenter, m_otherbees,
               m_wasps, m_flies, m_lepidoptera, m_otherinsects)

# Look at one model, e.g. bumble bees
summary(m_bumble)
Anova(m_bumble)


# ---- 3. p-value for Origin (ANOVA, chi-square) and the star, for each group ----
# Stars with the ARTICLE's scale:
#   **** p < 0.001, *** p < 0.01, ** p < 0.05, * p < 0.1, nothing if p >= 0.1

star_table <- data.frame(Group = pollinators8,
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
    star_table$Chisq[k]   <- aov1["Origin", "Chisq"]
    star_table$p_value[k] <- aov1["Origin", "Pr(>Chisq)"]
  }, error = function(e) {
    print(paste("ANOVA ERROR for", pollinators8[k], ":", conditionMessage(e)))
  })
  
  p <- star_table$p_value[k]
  if (!is.na(p)) {
    if (p < 0.1)   star_table$Star[k] <- "*"
    if (p < 0.05)  star_table$Star[k] <- "**"
    if (p < 0.01)  star_table$Star[k] <- "***"
    if (p < 0.001) star_table$Star[k] <- "****"
  }
}

# Our results, next to the article results
star_table$Article_Chisq <- c(0.06, 9.76, 11.75, 11.70, 19.57, 33.30, 0.07, 15.06)
star_table$Article_star  <- c("", "***", "****", "****", "****", "****", "", "****")
star_table


# ---- 4. The figure: 8 panels, like Figure 4 of the article ----

# panels in the same order as the article (A to H)
all_means$Group  <- factor(all_means$Group,  levels = pollinators8)
star_table$Group <- factor(star_table$Group, levels = pollinators8)

fig4 <- ggplot(all_means, aes(x = Origin, y = Visits, fill = Origin)) +
  geom_col(width = 0.6) +
  geom_errorbar(aes(ymin = Visits - SE, ymax = Visits + SE), width = 0.2) +
  # stars (a bit to the right of the middle, so they do not touch the error bars)
  geom_text(data = star_table, aes(x = 1.65, y = Inf, label = Star),
            inherit.aes = FALSE, size = 5, vjust = 1.4) +
  # letters A-H at the top-left, outside each panel
  geom_text(data = star_table, aes(x = -Inf, y = Inf, label = Letter),
            inherit.aes = FALSE, size = 5, hjust = 2.2, vjust = -0.6) +
  coord_cartesian(clip = "off") +
  facet_wrap(~ Group, nrow = 2, scales = "free_y") +
  scale_fill_manual(values = c("#5E3C99", "#E6AB24")) +   # purple and gold like the article
  # y-axis of each panel like the article
  # (oob_keep: a bar is never deleted if it is taller than the limit)
  facetted_pos_scales(
    y = list(
      Group == "Honey bees"            ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5),       limits = c(0, 8.7),  oob = scales::oob_keep),
      Group == "Bumble bees"           ~ scale_y_continuous(breaks = c(0, 5, 10, 15, 20),       limits = c(0, 23.5), oob = scales::oob_keep),
      Group == "Carpenter bees"        ~ scale_y_continuous(breaks = c(0, 1, 2),                limits = c(0, 2.8),  oob = scales::oob_keep),
      Group == "Other bees"            ~ scale_y_continuous(breaks = c(0, 10, 20),              limits = c(0, 27.3), oob = scales::oob_keep),
      Group == "Wasps"                 ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5, 10.0), limits = c(0, 10),   oob = scales::oob_keep),
      Group == "Flies"                 ~ scale_y_continuous(breaks = c(0, 2.5, 5.0, 7.5, 10.0), limits = c(0, 10.2), oob = scales::oob_keep),
      Group == "Butterflies and moths" ~ scale_y_continuous(breaks = c(0, 1, 2, 3),             limits = c(0, 3.3),  oob = scales::oob_keep),
      Group == "Other insects"         ~ scale_y_continuous(breaks = c(0, 0.5, 1.0, 1.5, 2.0),  limits = c(0, 2.25), oob = scales::oob_keep))) +
  ylab("Pollinator visitation rate (per plot per sampling day)") +
  xlab("Origin of plants") +
  theme_bw() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "white"),
        strip.text = element_text(size = 8, margin = margin(t = 2, b = 2)),
        axis.text.x = element_text(size = 8),
        panel.spacing.x = unit(1.2, "lines"),
        plot.margin = margin(t = 10, r = 10, b = 5, l = 15))

# The RStudio Plots pane is too small for 8 panels -> open a window with the real size
dev.new(width = 24 / 2.54, height = 16 / 2.54, unit = "in", noRStudioGD = TRUE)
print(fig4)

# Save the figure
ggsave(
  "Figures/Pollinators_Origin_8panels.tiff",
  plot = fig4,
  width = 24,
  height = 16,
  units = "cm",
  dpi = 600
)
