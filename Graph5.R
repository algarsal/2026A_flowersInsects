#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the first graph Flower density per plot vs. Origin of plants (native, origin)

#---- 1. Load packages ----

library(ggplot2)
library(dplyr)
library(glmmTMB)
library(car)

#---- 2. Create Figures folder ----

if (!dir.exists("Figures")) {
  dir.create("Figures")
}

#---- 3. Load data ----

load("Data/Flowers.Rdata")

#---- 4. Identify pollen quantity variable ----

pollen_cols <- names(Pollen_Plot)[
  grepl("pollen", names(Pollen_Plot), ignore.case = TRUE) &
    sapply(Pollen_Plot, is.numeric) &
    !grepl("protein", names(Pollen_Plot), ignore.case = TRUE)
]

preferred <- pollen_cols[
  grepl("quantity|number|grain|plot",
        pollen_cols, ignore.case = TRUE)
]

if (length(preferred) >= 1) {
  pollen_variable <- preferred[1]
} else if (length(pollen_cols) == 1) {
  pollen_variable <- pollen_cols[1]
} else {
  stop("Please check the pollen quantity column in Pollen_Plot.")
}

cat("Selected variable:", pollen_variable, "\n")

#---- 5. Prepare the data ----

d4 <- data.frame(
  Pollen_quantity = Pollen_Plot[[pollen_variable]],
  Irrigation = factor(Pollen_Plot$Irrigation),
  Origin = factor(Pollen_Plot$Origin),
  Site = factor(Pollen_Plot$Site),
  Plot = factor(Pollen_Plot$Plot)
)

d4 <- d4 %>%
  filter(
    complete.cases(.),
    Irrigation %in% c("Full", "Partial"),
    Pollen_quantity >= 0
  )

d4$Irrigation <- factor(
  d4$Irrigation,
  levels = c("Full", "Partial")
)

#---- 6. Calculate mean, SD and SE ----

d5 <- d4 %>%
  group_by(Irrigation) %>%
  summarise(
    Mean = mean(Pollen_quantity),
    SD = sd(Pollen_quantity),
    n = n(),
    SE = SD / sqrt(n),
    .groups = "drop"
  )

print(d5)

if (nrow(d5) != 2 || any(d5$n < 2)) {
  stop("Each irrigation treatment needs at least two observations to calculate SE.")
}

if (any(!is.finite(d5$SE))) {
  stop("SE could not be calculated. Check the pollen observations.")
}

#---- 7. Statistical analysis: GLMM ----

options(contrasts = c("contr.sum", "contr.poly"))

m1 <- glmmTMB(
  Pollen_quantity ~ Origin * Irrigation +
    (1 | Site/Plot),
  family = nbinom2,
  data = d4
)

print(summary(m1))

# Type III analysis of variance

anova_result <- car::Anova(m1, type = 3)

print(anova_result)

# Extract irrigation p-value

p_value <- anova_result[
  "Irrigation",
  "Pr(>Chisq)"
]

print(paste("Irrigation p-value:", p_value))

#---- 8. Determine significance ----

if (is.na(p_value)) {
  sig_label <- "NA"
} else if (p_value < 0.001) {
  sig_label <- "***"
} else if (p_value < 0.01) {
  sig_label <- "**"
} else if (p_value < 0.05) {
  sig_label <- "*"
} else if (p_value < 0.1) {
  sig_label <- "."
} else {
  sig_label <- "ns"
}

print(sig_label)

#---- 9. Calculate graph limits ----

lower_limit <- min(d5$Mean - d5$SE, na.rm = TRUE)
upper_limit <- max(d5$Mean + d5$SE, na.rm = TRUE)

y_range <- upper_limit - lower_limit

if (y_range <= 0) {
  y_range <- max(upper_limit, 1)
}

bracket_y <- upper_limit + y_range * 0.15
star_y <- upper_limit + y_range * 0.25
top_y <- upper_limit + y_range * 0.40

#---- 10. Create graph ----

ad5 <- ggplot(
  d5,
  aes(
    x = Irrigation,
    y = Mean,
    fill = Irrigation
  )
) +
  
  # Mean pollen quantity
  geom_col(
    width = 0.6
  ) +
  
  # Standard error bars
  geom_errorbar(
    aes(
      ymin = Mean - SE,
      ymax = Mean + SE
    ),
    width = 0.20,
    linewidth = 1.2,
    colour = "black"
  ) +
  
  # Significance bracket
  annotate(
    "segment",
    x = 1,
    xend = 2,
    y = bracket_y,
    yend = bracket_y,
    linewidth = 0.8
  ) +
  
  annotate(
    "segment",
    x = 1,
    xend = 1,
    y = bracket_y - y_range * 0.04,
    yend = bracket_y,
    linewidth = 0.8
  ) +
  
  annotate(
    "segment",
    x = 2,
    xend = 2,
    y = bracket_y - y_range * 0.04,
    yend = bracket_y,
    linewidth = 0.8
  ) +
  
  # Significance label
  annotate(
    "text",
    x = 1.5,
    y = star_y,
    label = sig_label,
    size = 5
  ) +
  
  # Axis labels
  ylab("Pollen quantity per plot") +
  xlab("Irrigation treatment") +
  
  # Colour palette
  scale_fill_viridis_d(option = "E") +
  
  # Keep all error bars and annotations visible
  coord_cartesian(
    ylim = c(min(0, lower_limit), top_y),
    clip = "off"
  ) +
  
  theme_bw() +
  
  theme(
    legend.position = "none",
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 10, 10, 10)
  )

#---- 11. Display graph ----

print(ad5)

#---- 12. Save graph ----

ggsave(
  "Figures/Pollen_quantity_per_plot_Irrigation.tiff",
  plot = ad5,
  width = 15,
  height = 12,
  units = "cm",
  dpi = 600
)

#---- 13. Display final results ----

cat("\nMean and SE:\n")
print(d5)

cat("\nIrrigation p-value:", p_value, "\n")
cat("Significance:", sig_label, "\n")
cat("Graph saved successfully in Figures folder.\n")

