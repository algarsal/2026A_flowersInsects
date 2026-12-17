#2026A_flowersInsects: Ana Vilaplana (vilapl-ana), Shabrin Jahan Shaili (Shabrin-Jahan) and Md.Asif Ibne Habib (asifih79-hue)
#PCA

library(ggplot2)
library(dplyr)
library(tidyr)
library(multcompView)
library(broom)
library(ggsignif)
library(ggpubr)
#install.packages("glmmTMB")
#install.packages("ggrepel")
library(ggrepel)
library (glmmTMB)
#install.packages("viridis")
#install.packages("vegan")
library(vegan)


load("Data/Flowers.Rdata")

# Prepare the data

# Prepare the data
Flowers$Plants <- as.factor(Flowers$Plants)

# Insect groups
insects <- c("Honeybees", "Bumblebees", "Carpenterbees", "Other.bees",
             "Wasps", "Diptera", "Lepidoptera", "Other.insects")

# Insect labels for the graph
insects_labels <- c("Honey bees", "Bumble bees", "Carpenter bees", 
                    "Other bees", "Wasps", "Flies", 
                    "Butterflies and moths", "Other insects")

# Check that all variables exist
setdiff(insects, names(Flowers))

# Create a matrix with plant species and insect groups

Flowers_PCA <- Flowers %>%
  group_by(Plants) %>%
  summarise(across(all_of(insects), 
                   ~sum(.x, na.rm = TRUE)),
            .groups = "drop")

# Set plant species as row names
Flowers_matrix <- as.data.frame(Flowers_PCA)
rownames(Flowers_matrix) <- Flowers_matrix$Plants

# Keep only numerical insect variables
Flowers_matrix <- Flowers_matrix[, insects]

head(Flowers_matrix)

# Hellinger transformation
Flowers_hellinger <- decostand(Flowers_matrix, 
                               method = "hellinger")

# Principal Component Analysis
PCA_Flowers <- prcomp(Flowers_hellinger, 
                      center = TRUE, 
                      scale. = FALSE)

# Summary of PCA
summary(PCA_Flowers)

# Extract plant scores
plant_scores <- as.data.frame(PCA_Flowers$x[, 1:2])
plant_scores$Plants <- rownames(plant_scores)

# Extract insect loadings
insect_scores <- as.data.frame(PCA_Flowers$rotation[, 1:2])
insect_scores$Insects <- insects_labels

# Adjust arrow length for visualization
arrow_scale <- 0.7 * 
  max(abs(as.matrix(plant_scores[, 1:2]))) /
  max(abs(as.matrix(insect_scores[, 1:2])))

insect_scores$PC1 <- insect_scores$PC1 * arrow_scale
insect_scores$PC2 <- insect_scores$PC2 * arrow_scale

# Percentage of variance explained
variance <- summary(PCA_Flowers)$importance[2, 1:2] * 100

# PCA plot
PCA_plot <- ggplot() +
  geom_point(data = plant_scores,
             aes(x = PC1, y = PC2),
             size = 3,
             colour = "darkgreen") +
  geom_text_repel(data = plant_scores,
                  aes(x = PC1, y = PC2, label = Plants),
                  size = 3.5) +
  geom_segment(data = insect_scores,
               aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.25, "cm")),
               colour = "red",
               linewidth = 0.7) +
  geom_text_repel(data = insect_scores,
                  aes(x = PC1, y = PC2, label = Insects),
                  colour = "red",
                  size = 3.5) +
  xlab(paste0("PC1 (", round(variance[1], 2), "%)")) +
  ylab(paste0("PC2 (", round(variance[2], 2), "%)")) +
  ggtitle("PCA: Plant species and insect visitors") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))

print(PCA_plot)

head(Flowers)
str(Flowers)


Flowers_PCA <- Flowers %>%
  group_by(Plants) %>%
  summarise(
    across(all_of(insects), ~mean(.x, na.rm = TRUE)),
    Origin = first(Origin),
    .groups = "drop"
  )

# Matriz de abundancia de insectos
Flowers_matrix <- as.data.frame(Flowers_PCA)

rownames(Flowers_matrix) <- as.character(Flowers_matrix$Plants)

Flowers_matrix <- Flowers_matrix[, insects]

# Transformación Hellinger
Flowers_hellinger <- decostand(
  Flowers_matrix,
  method = "hellinger"
)

# PCA
PCA_Flowers <- prcomp(
  Flowers_hellinger,
  center = TRUE,
  scale. = FALSE
)

# Coordenadas de las especies vegetales
plant_scores <- as.data.frame(PCA_Flowers$x[, 1:2])

plant_scores$Plants <- rownames(plant_scores)

# Añadir el origen de las plantas
plant_scores$Origin <- Flowers_PCA$Origin[
  match(plant_scores$Plants, as.character(Flowers_PCA$Plants))
]

variance <- summary(PCA_Flowers)$importance[2, 1:2] * 100

PCA_plot <- ggplot(
  plant_scores,
  aes(x = PC1, y = PC2, colour = Origin)
) +
  geom_point(size = 3.5) +
  geom_text_repel(
    aes(label = Plants),
    size = 3.2,
    show.legend = FALSE
  ) +
  stat_ellipse(
    aes(group = Origin),
    level = 0.95,
    linewidth = 0.8
  ) +
  xlab(paste0("PC1 (", round(variance[1], 2), "%)")) +
  ylab(paste0("PC2 (", round(variance[2], 2), "%)")) +
  labs(
    title = "PCA of plant species according to origin",
    colour = "Plant origin"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

print(PCA_plot)

#Good one: 
Flowers_PCA <- Flowers %>%
  group_by(Plants) %>%
  summarise(
    across(all_of(insects), ~mean(.x, na.rm = TRUE)),
    Origin = first(Origin),
    Irrigation = first(Irrigation),
    .groups = "drop"
  )
plant_scores <- as.data.frame(PCA_Flowers$x[, 1:2])

plant_scores$Plants <- rownames(plant_scores)

plant_scores$Origin <- Flowers_PCA$Origin[
  match(plant_scores$Plants, as.character(Flowers_PCA$Plants))
]

plant_scores$Irrigation <- Flowers_PCA$Irrigation[
  match(plant_scores$Plants, as.character(Flowers_PCA$Plants))
]
PCA_irrigation <- ggplot(
  plant_scores,
  aes(x = PC1, y = PC2, colour = Irrigation)
) +
  geom_point(size = 3.5) +
  geom_text_repel(
    aes(label = Plants),
    size = 3.2,
    show.legend = FALSE
  ) +
  stat_ellipse(
    aes(group = Irrigation),
    level = 0.95,
    linewidth = 0.8
  ) +
  xlab(paste0("PC1 (", round(variance[1], 2), "%)")) +
  ylab(paste0("PC2 (", round(variance[2], 2), "%)")) +
  labs(
    title = "PCA of plant species according to irrigation",
    colour = "Irrigation treatment"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

print(PCA_irrigation)

Flowers_PCA <- Flowers %>%
  group_by(Plants) %>%
  summarise(
    across(all_of(insects), ~mean(.x, na.rm = TRUE)),
    Origin = first(Origin),
    .groups = "drop"
  )

Flowers_matrix <- as.data.frame(Flowers_PCA)

rownames(Flowers_matrix) <- as.character(Flowers_PCA$Plants)

Flowers_matrix <- Flowers_matrix[, insects]
Flowers_hellinger <- decostand(
  Flowers_matrix,
  method = "hellinger"
)

PCA_Flowers <- prcomp(
  Flowers_hellinger,
  center = TRUE,
  scale. = FALSE
)
# Plant scores
plant_scores <- as.data.frame(PCA_Flowers$x[, 1:2])

plant_scores$Plants <- rownames(plant_scores)
plant_scores$Origin <- Flowers_PCA$Origin[
  match(plant_scores$Plants, as.character(Flowers_PCA$Plants))
]

# Insect loadings
insect_scores <- as.data.frame(PCA_Flowers$rotation[, 1:2])

insect_scores$Insects <- insects_labels

# Escalar las flechas
arrow_scale <- 0.7 *
  max(abs(as.matrix(plant_scores[, 1:2]))) /
  max(abs(as.matrix(insect_scores[, 1:2])))

insect_scores$PC1 <- insect_scores$PC1 * arrow_scale
insect_scores$PC2 <- insect_scores$PC2 * arrow_scale

# Variance explained
variance <- summary(PCA_Flowers)$importance[2, 1:2] * 100
PCA_plot <- ggplot() +
  
  # Plant species
  geom_point(
    data = plant_scores,
    aes(x = PC1, y = PC2, colour = Origin),
    size = 3.5
  ) +
  
  geom_text_repel(
    data = plant_scores,
    aes(x = PC1, y = PC2, label = Plants, colour = Origin),
    size = 3.2,
    show.legend = FALSE
  ) +
  
  # Insect groups
  geom_segment(
    data = insect_scores,
    aes(x = 0, y = 0, xend = PC1, yend = PC2),
    arrow = arrow(length = unit(0.25, "cm")),
    colour = "black",
    linewidth = 0.7
  ) +
  
  geom_text_repel(
    data = insect_scores,
    aes(x = PC1, y = PC2, label = Insects),
    colour = "black",
    size = 3.5
  ) +
  
  xlab(paste0("PC1 (", round(variance[1], 2), "%)")) +
  ylab(paste0("PC2 (", round(variance[2], 2), "%)")) +
  
  labs(
    title = "PCA: Plant species and insect visitors",
    colour = "Plant origin"
  ) +
  
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )

print(PCA_plot)

#we could do it with all the insects not separated by groups
# and also discriminant analysis taking into account origin
