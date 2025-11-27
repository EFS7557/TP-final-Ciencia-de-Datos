# ===== ANOVA por marca =====
# Hipótesis ANOVA:
# H0: La media de symboling es igual entre todas las marcas (carCompany).
# H1: Al menos una marca tiene una media de symboling diferente.

library(readxl)
# ===== Leer la tabla df_modelo desde ruta relativa =====
df_modelo = read_excel("data/clean/df_modelo.xlsx")


anova_marca = aov(symboling ~ carCompany, data = df_modelo)
summary(anova_marca)

# ===== Resumen de medias e IC 95% por marca =====
library(dplyr)
library(ggplot2)

resumen_marca <- df_modelo %>%
  group_by(carCompany) %>%
  summarise(
    media = mean(symboling, na.rm = TRUE),
    sd    = sd(symboling, na.rm = TRUE),
    n     = dplyr::n(),
    se    = sd / sqrt(n),
    .groups = "drop"
  ) %>%
  mutate(
    ic_inf = media - 1.96 * se,
    ic_sup = media + 1.96 * se
  )

# ===== Gráfico final =====
ggplot(resumen_marca %>%
         mutate(color_group = case_when(
           media > 0 ~ "Mayor riesgo",
           media < 0 ~ "Menor riesgo",
           TRUE ~ "Riesgo neutro"
         )),
       aes(x = reorder(carCompany, media), y = media)) +
  geom_point(aes(color = color_group), size = 4) +
  geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0.3, color = "gray40") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") + # Línea horizontal en 0
  scale_color_manual(values = c("Mayor riesgo" = "#B22222", 
                                "Menor riesgo" = "#228B22", 
                                "Riesgo neutro" = "gray50")) +
  coord_flip() +
  labs(
    title = "Impacto de la marca en el riesgo asegurador (ANOVA significativo, p < 0.001)",
    subtitle = "Fuente: Base de datos Car Price Prediction Multiple Linear Regression (Kaggle)",
    x = "Marca del vehículo",
    y = "Riesgo asegurador (symboling)"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12),
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 11),
    legend.position = "none"  # Oculta la leyenda
  )

