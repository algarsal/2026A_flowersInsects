# Project: 2026A_flowersInsects
# Authors: Ana Vilaplana, Shabrin Jahan Shaili, Md. Asif Ibne Habib
# Purpose: Data prep, ANOVA/post-hoc, correlations, Hellinger PCA, and optional LDA

  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(ggrepel)
  library(GGally)
  library(multcomp)
  library(multcompView)
  library(factoextra)
  library(patchwork)
  library(vegan)
select <- dplyr::select

# 1. Load & validate data

load("Data/Flowers.Rdata")
stopifnot(exists("Flowers"), is.data.frame(Flowers))

Flowers$Plants <- as.factor(Flowers$Plants)
if ("Origin" %in% names(Flowers)) Flowers$Origin <- as.factor(Flowers$Origin)
if ("Irrigation" %in% names(Flowers)) Flowers$Irrigation <- as.factor(Flowers$Irrigation)

insects <- c(
  "Honeybees", "Bumblebees", "Carpenterbees", "Other.bees",
  "Wasps", "Diptera", "Lepidoptera", "Other.insects"
)
insects_labels <- c(
  "Honey bees", "Bumble bees", "Carpenter bees", "Other bees",
  "Wasps", "Flies", "Butterflies and moths", "Other insects"
)

missing_cols <- setdiff(insects, names(Flowers))
if (length(missing_cols) > 0) {
  stop("Missing insect columns in Flowers: ", paste(missing_cols, collapse = ", "))
}

# 2. Species-level summaries (mean abundance per plant species + metadata)
meta_cols <- intersect(c("Origin", "Irrigation"), names(Flowers))

plant_meta <- Flowers %>%
  group_by(Plants) %>%
  summarise(
    across(all_of(meta_cols), ~ dplyr::first(na.omit(.x))),
    .groups = "drop"
  )

flowers_summary <- Flowers %>%
  group_by(Plants) %>%
  summarise(across(all_of(insects), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  left_join(plant_meta, by = "Plants")

# 3. ANOVA + Tukey post-hoc (if Origin exists)
if ("Origin" %in% names(Flowers) && nlevels(Flowers$Origin) >= 2) 
  anova_rows <- lapply(insects, function(col) {
    df_tmp <- Flowers %>% dplyr::select(Origin,val= all_of(col)) %>% filter(!is.na(val))
    fit <- aov(val ~ Origin, data = df_tmp)
    p_val <- summary(fit)[[1]][["Pr(>F)"]][1]
    data.frame(Group = col, F_p_value = p_val, stringsAsFactors = FALSE)
  })
  anova_tbl <- bind_rows(anova_rows)

  flowers_long <- Flowers %>%
    dplyr::select(Origin, all_of(insects)) %>%
    pivot_longer(-Origin, names_to = "Group", values_to = "Count") %>%
    mutate(Group = factor(Group, levels = insects, labels = insects_labels))
  
  fig_anova <- ggplot(flowers_long, aes(x = Origin, y = Count, fill = Origin)) +
    geom_boxplot(outlier.alpha = 0.4) +
    facet_wrap(~ Group, scales = "free_y") +
    theme_minimal() +
    theme(
      legend.position = "none",
      axis.title.x = element_blank(),
      strip.text = element_text(face = "bold")
    )
 plot(fig_anova)

# 4. Hellinger transformation & PCA (species-level visitor composition)

flowers_matrix <- flowers_summary %>%
  select(Plants, all_of(insects)) %>%
  column_to_rownames("Plants")

flowers_hellinger <- decostand(flowers_matrix, method = "hellinger")
pca_flowers <- prcomp(flowers_hellinger, center = TRUE, scale. = FALSE)

var_exp <- summary(pca_flowers)$importance[2, ] * 100

# Correlation matrix plot (Hellinger guilds)
fig_corr <- ggpairs(
  as.data.frame(flowers_hellinger)[, 1:4],
  upper = list(continuous = wrap("cor", size = 3.5)),
  lower = list(continuous = wrap("smooth", alpha = 0.35, size = 0.5))
) +
  theme_minimal()

print(fig_corr)

# Scree plot & variable contributions (factoextra)
fig_eigen <- fviz_eig(pca_flowers, addlabels = TRUE, barfill = "steelblue", barcolor = "black")
fig_var <- fviz_pca_var(
  pca_flowers,
  col.var = "contrib",
  gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
  repel = TRUE
)
print(fig_eigen)
print(fig_var)

# 5. Combined PCA biplot + PC1 density plot 

plant_scores <- as.data.frame(pca_flowers$x[, 1:2]) %>%
  rownames_to_column("Plants") %>%
  left_join(plant_meta, by = "Plants")

loadings <- as.data.frame(pca_flowers$rotation[, 1:2])
loadings$Insects <- insects_labels
arrow_scale <- 0.7 * max(abs(as.matrix(plant_scores[, c("PC1", "PC2")]))) /
  max(abs(as.matrix(loadings[, c("PC1", "PC2")])))
loadings$PC1 <- loadings$PC1 * arrow_scale
loadings$PC2 <- loadings$PC2 * arrow_scale

has_origin <- "Origin" %in% names(plant_scores) && nlevels(plant_scores$Origin) >= 2

p_pca <- ggplot() +
  {
    if (has_origin) {
      list(
        geom_point(data = plant_scores, aes(x = PC1, y = PC2, color = Origin), size = 3.2),
        geom_text_repel(
          data = plant_scores, aes(x = PC1, y = PC2, label = Plants, color = Origin),
          size = 3, show.legend = FALSE, max.overlaps = 50
        )
      )
    } else {
      list(
        geom_point(data = plant_scores, aes(x = PC1, y = PC2), size = 3.2, colour = "darkgreen"),
        geom_text_repel(data = plant_scores, aes(x = PC1, y = PC2, label = Plants), size = 3, max.overlaps = 50)
      )
    }
  } +
  geom_segment(
    data = loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2),
    arrow = arrow(length = unit(0.25, "cm")), colour = "black", linewidth = 0.75
  ) +
  geom_text_repel(
    data = loadings, aes(x = PC1, y = PC2, label = Insects),
    colour = "black", size = 3.4, max.overlaps = 50
  ) +
  labs(
    x = if (has_origin) "" else paste0("PC1 (", round(var_exp[1], 2), "%)"),
    y = paste0("PC2 (", round(var_exp[2], 2), "%)"),
    title = "PCA: Plant species and insect visitors",
    color = "Plant origin"
  ) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))

plot(p_pca)

if (has_origin) {
  p_density <- ggplot(plant_scores, aes(x = PC1, fill = Origin, color = Origin)) +
    geom_density(alpha = 0.35) +
    labs(x = paste0("PC1 (", round(var_exp[1], 2), "%)"), y = NULL) +
    theme_bw() +
    theme(legend.position = "none", axis.text.y = element_blank(), axis.ticks.y = element_blank())
  fig_biplot <- p_pca / p_density + plot_layout(heights = c(8.5, 2.5))
} else {
  fig_biplot <- p_pca
}
print(fig_biplot)

if ("Irrigation" %in% names(plant_scores) && nlevels(plant_scores$Irrigation) >= 2) {
  fig_irr <- ggplot(plant_scores, aes(x = PC1, y = PC2, color = Irrigation)) +
    geom_point(size = 3.2) +
    geom_text_repel(aes(label = Plants), size = 3, show.legend = FALSE, max.overlaps = 50) +
    stat_ellipse(aes(group = Irrigation), level = 0.95, linewidth = 0.8) +
    labs(
      x = paste0("PC1 (", round(var_exp[1], 2), "%)"),
      y = paste0("PC2 (", round(var_exp[2], 2), "%)"),
      title = "PCA of plant species by irrigation treatment",
      color = "Irrigation"
    ) +
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5))
  print(fig_irr)
}

# 6. Optional LDA by Origin
if (requireNamespace("MASS", quietly = TRUE) && has_origin) {
  lda_fit <- MASS::lda(Origin ~ ., data = cbind(Origin = plant_scores$Origin, as.data.frame(flowers_hellinger)))
  print(lda_fit)
}
