#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#Trying to make the pollen quantity per plot vs. irrigation treatment (full, partial)

library(ggplot2)
library(dplyr)
library(glmmTMB)
library(car)

# Creating a folder named "Figures"
if (!dir.exists("Figures")) dir.create("Figures")

# Load the data file
load("Data/Flowers.Rdata")


# Identify pollen quantity variable
pollen_cols <- names(Pollen_Plot)[
  grepl("pollen", names(Pollen_Plot), ignore.case = TRUE) &
    sapply(Pollen_Plot, is.numeric) &
    !grepl("protein", names(Pollen_Plot), ignore.case = TRUE)
]

# Give priority to variables whose names suggest quantity, number, grain, or plot
preferred <- pollen_cols[
  grepl("quantity|number|grain|plot", pollen_cols, ignore.case = TRUE)
]

# Select the best pollen variable automatically
if (length(preferred) >= 1) {
  pollen_variable <- preferred[1]
} else if (length(pollen_cols) >= 1) {
  pollen_variable <- pollen_cols[1]
} else {
  stop("No numeric pollen quantity variable found in Pollen_Plot.")
}

# Print the selected variable name
cat("Using variable:", pollen_variable, "\n")

# Prepare data
d4 <- data.frame(
  Pollen_quantity = Pollen_Plot[[pollen_variable]],
  Irrigation = factor(Pollen_Plot$Irrigation),
  Origin = factor(Pollen_Plot$Origin),
  Site = factor(Pollen_Plot$Site),
  Plot = factor(Pollen_Plot$Plot)
)

# Remove missing values and keep only Full and Partial irrigation treatments
d4 <- d4 %>%
  filter(
    complete.cases(.),
    Irrigation %in% c("Full", "Partial"),
    Pollen_quantity >= 0
  )

# Set the irrigation order for plotting
d4$Irrigation <- factor(
  d4$Irrigation,
  levels = c("Full", "Partial")
)

# Calculate mean and SE
d5 <- d4 %>%
  group_by(Irrigation) %>%
  summarise(
    Pollen_quantity = mean(Pollen_quantity),
    SE = sd(Pollen_quantity) / sqrt(n()),
    .groups = "drop"
  )

# Print summary table
print(d5)

# GLMM analysis
m1 <- glmmTMB(
  Pollen_quantity ~ Origin * Irrigation +
    (1 | Site/Plot),
  family = nbinom2,
  data = d4
)

# Print model summar
print(summary(m1))

# Run Type III analysis of variance
anova_result <- car::Anova(m1, type = 3)
print(anova_result)

# Extract p-value for irrigation effect
p_value <- anova_result["Irrigation", "Pr(>Chisq)"]

# Assign significance label based on p-value
sig_label <- if (p_value < 0.001) {
  "***"
} else if (p_value < 0.01) {
  "**"
} else if (p_value < 0.05) {
  "*"
} else if (p_value < 0.1) {
  "."
} else {
  "ns"
}

# Create graph with SE error bars
ad5 <- ggplot(
  d5,
  aes(x = Irrigation, y = Pollen_quantity, fill = Irrigation)
) +
  geom_col(width = 0.6) +
  geom_errorbar(
    aes(
      ymin = pmax(0, Pollen_quantity - SE),
      ymax = Pollen_quantity + SE
    ),
    width = 0.2
  ) +
  annotate(
    "text",
    x = 1.5,
    y = max(d5$Pollen_quantity + d5$SE) * 1.12,
    label = sig_label,
    size = 5
  ) +
  ylab("Pollen quantity per plot") +
  xlab("Irrigation treatment") +
  scale_fill_viridis_d(option = "E") +
  theme_bw() +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 5)
  )

print(ad5)

# Save the graph as a high-resolution TIFF file
ggsave(
  "Figures/Pollen_quantity_per_plot_Irrigation.tiff",
  plot = ad5,
  width = 10,
  height = 10,
  units = "cm",
  dpi = 600
)
