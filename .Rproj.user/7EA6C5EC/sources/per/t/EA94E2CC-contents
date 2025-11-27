
library(dplyr)
library(ggplot2)
library(readxl)
library(scales)
# Leer datos
data = read_excel("data/clean/CarPrice_clean_v2.xlsx")


# Paleta de colores personalizada para symboling
symboling_colors = c("-3"="#006400", "-2"="#228B22", "-1"="#32CD32", "0"="#BEBEBE",
                     "1"="#FF7F7F", "2"="#FF4C4C", "3"="#B22222")

# Verificar si hay datos en -3 y 3
print(table(data$symboling))

# Histograma de symboling con ajustes finales
ggplot(data, aes(x = symboling, fill = factor(symboling))) +
  geom_bar(color = "black") +
  scale_fill_manual(values = symboling_colors) +
  scale_x_continuous(breaks = seq(-3, 3, 1)) +  # Quitamos limits para no eliminar datos
  labs(title = "Distribución de Symboling / Riesgo", 
       x = "Symboling / Riesgo", 
       y = "Cantidad de Autos") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),                     # Quita fondo cuadriculado
    axis.line = element_line(color = "black", linewidth = 0.8), # Líneas negras en ejes
    axis.ticks = element_line(color = "black")        # Ticks en negro
  )




library(scales)  # Para formatear números

# Calcular precio promedio por symboling
price_means = data %>%
  group_by(symboling) %>%
  summarise(mean_price = mean(price, na.rm = TRUE))

# 2 Boxplot con colores y etiquetas formateadas
ggplot(data, aes(x = factor(symboling), y = price, fill = factor(symboling))) +
  geom_boxplot() +
  scale_fill_manual(values = symboling_colors) +
  geom_text(data = price_means,
            aes(x = factor(symboling),
                y = mean_price,
                label = paste0("$", format(round(mean_price, 0),
                                           big.mark = ".", decimal.mark = ","))),
            vjust = -0.5, color = "black", size = 3) +
  labs(title = "Precio por nivel de Symboling/Riesgo",
       x = "Symboling/Riesgo",
       y = "Precio") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),                     # Quita fondo cuadriculado
    axis.line = element_line(color = "black", linewidth = 0.8), # Líneas negras en ejes
    axis.ticks = element_line(color = "black")        # Ticks en negro
  )

# 3. Estadísticas del precio
price_stats = data %>% summarise(
  media = mean(price, na.rm = TRUE),
  mediana = median(price, na.rm = TRUE),
  moda = {
    tb = table(price)
    as.numeric(names(tb)[which.max(tb)])
  }
)
print(price_stats)


# Calcular precio promedio y cantidad por marca
brand_stats <- data %>%
  group_by(carCompany) %>%
  summarise(
    precio_promedio = mean(price, na.rm = TRUE),
    cantidad = n()
  ) %>%
  arrange(precio_promedio)

# Crear categorías según ranking
brand_stats <- brand_stats %>%
  mutate(grupo_precio = case_when(
    row_number() > (n() - 4) ~ "Caras",
    row_number() > (n() - 10) ~ "Medias",
    TRUE ~ "Baratas"
  ))

# Paleta de colores
grupo_colors <- c("Baratas" = "#32CD32", "Medias" = "#1E90FF", "Caras" = "#B22222")

# Gráfico mejorado
ggplot(brand_stats, aes(x = reorder(carCompany, precio_promedio), y = precio_promedio, fill = grupo_precio)) +
  geom_col(width = 0.8, color = "black") +
  scale_fill_manual(values = grupo_colors, name = "Grupo Precio") +
  # Etiqueta con cantidad de autos (arriba)
  geom_text(aes(label = cantidad, y = precio_promedio * 1.05),
            vjust = 0, size = 3.5, fontface = "bold", color = "black") +
  # Etiqueta con precio promedio (dentro)
  geom_text(aes(label = paste0("$", format(round(precio_promedio, 0), big.mark = ".", decimal.mark = ",")),
                y = precio_promedio * 0.95),
            vjust = 1.5, size = 3, color = "white") +
  labs(title = "Precio promedio y cantidad de autos por marca",
       subtitle = "Cantidad sobre la barra, precio dentro",
       x = "Marca",
       y = "Precio promedio") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(),
        axis.line = element_line(color = "black", linewidth = 0.8),
        axis.ticks = element_line(color = "black"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 11))



