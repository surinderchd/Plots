# Load required packages
library(dplyr)
library(tidyr)
library(ggplot2)


# WT data
sgRNA <- data.frame(
  C = c(1.2525,1.283096,1.362528,1.105405,1.362528,1.546244),
  OGD = c(0.565227,0.639285,0.603066,0.667696,0.607418,0.667696),
  R1 = c(1.131397,1.008455,1.417158,1.008455,1.319383,1.671341),
  R2 = c(1.003833,0.957021,1.007212,0.945999,0.933665,0.945999))
sgRNA$Group <- "sgRNA"
# KO data
IRE1αKO <- data.frame(
  C = c(1.299682,1.095845,1.088366,1.318459,0.975128,1.148794),
  OGD = c(0.718909,0.679335,0.70143,0.705096,0.640875,0.74427),
  R1 = c(0.844188,0.890678,0.797283,0.73955,0.994287,0.713479),
  R2 = c(0.965597,0.78866,0.717449,0.868382,0.777536,0.696416))
IRE1αKO$Group <- "IRE1αKO"

df <- bind_rows(sgRNA, IRE1αKO) %>%
  pivot_longer(cols = -Group, names_to = "Parameter", values_to = "Value")

#Calculate Mean and SEM
summary_df <- df %>%
  group_by(Group, Parameter) %>%
  summarise(
    Mean = mean(Value),
    SEM = sd(Value) / sqrt(n()),
    .groups = "drop"
  )



#plot
library(ggplot2)

ggplot(summary_df, aes(x = Parameter, y = Mean, group = Group, color = Group)) +
  geom_line(size = 2.2) +
  geom_point(aes(shape = Parameter), size = 6) +
  geom_errorbar(aes(ymin = Mean - SEM, ymax = Mean + SEM), width = 0.2, size = 0.8) +
  scale_shape_manual(values = c(15, 16, 17, 18)) +
  labs(
    title = "Mean ± SEM",
    #x = "Parameter",
    y = "ATP/ADP"
  ) +
  scale_y_continuous(
    limits = c(0, 1.6),
    breaks = seq(0, 3, by = 0.4)
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 24),
    axis.text.x = element_text(size = 20, face = "bold"),
    axis.text.y = element_text(size = 20,face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black", linewidth = 1.2)
  )



ggsave("20250719plot.png", width = 8, height = 5, dpi = 300)

