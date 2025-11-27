# 1. Librerías
library(dplyr)
library(ggplot2)
library(readxl)
library(car)
library(broom)
library(dplyr)
library(stringr)

# 2. Leer datos
data = read_excel("data/clean/CarPrice_clean_v2.xlsx")
df = read_excel("data/clean/CarPrice_clean_v2.xlsx")

# 3. Convertir categóricas a factor
df$fueltype = factor(df$fueltype)
df$carbody = factor(df$carbody)
df$enginelocation = factor(df$enginelocation)
df$drivewheel = factor(df$drivewheel)
df$cylindernumber = factor(df$cylindernumber)
df$carCompany = factor(df$carCompany)

# 4. Estandarizar numéricas para comparar efectos
num_cols = c("horsepower", "price", "enginesize", "curbweight")
df[num_cols] = lapply(df[num_cols], scale)

# 5. Dataset del modelo
df_modelo = df %>%
  select(symboling, all_of(num_cols),
         fueltype, carbody, enginelocation, drivewheel,
         cylindernumber, carCompany) %>%
  na.omit()

# 6. Modelo de regresión lineal
modelo = lm(symboling ~ horsepower + price + enginesize + curbweight +
              fueltype + carbody + enginelocation + drivewheel +
              cylindernumber + carCompany,
            data = df_modelo)

summary(modelo)

# 7. Coeficientes ordenados por impacto (t-value absoluto)
coef_tab = broom::tidy(modelo) %>%
  filter(term != "(Intercept)") %>%
  mutate(abs_t = abs(statistic)) %>%
  arrange(desc(abs_t))

print(coef_tab)
print(coef_tab, n = Inf)


# 8. Multicolinealidad
vif(modelo)



# ---- Utilidad: mapa inglés -> español para números de cilindros ----
num_en_a_es <- c(
  "two"   = "dos",
  "three" = "tres",
  "four"  = "cuatro",
  "five"  = "cinco",
  "six"   = "seis",
  "eight" = "ocho",
  "twelve"= "doce"
)

# Función auxiliar: dado 'cylindernumberX' devuelve 'Cilindros: <es>'
traducir_cilindros = function(term) {
  # extrae la parte después de 'cylindernumber'
  suf = sub("^cylindernumber", "", term)
  # mapea al español si existe
  es = if (suf %in% names(num_en_a_es)) num_en_a_es[suf] else suf
  paste0("Cilindros: ", es)
}



# Diccionario inglés -> español para cilindros
num_en_a_es = c(
  "two" = "dos",
  "three" = "tres",
  "four" = "cuatro",
  "five" = "cinco",
  "six" = "seis",
  "eight" = "ocho",
  "twelve" = "doce"
)

# Construcción de etiquetas en español
coef_tab = coef_tab %>%
  mutate(term_es = case_when(
    str_detect(term, "^horsepower")       ~ "Caballos de fuerza",
    str_detect(term, "^price")            ~ "Precio",
    str_detect(term, "^enginesize")       ~ "Tamaño del motor",
    str_detect(term, "^curbweight")       ~ "Peso en vacío",
    str_detect(term, "^fueltype")         ~ paste("Tipo de combustible:", str_remove(term, "^fueltype")),
    str_detect(term, "^carbody")          ~ paste("Carrocería:", str_remove(term, "^carbody")),
    str_detect(term, "^enginelocation")   ~ paste("Ubicación del motor:", str_remove(term, "^enginelocation")),
    str_detect(term, "^drivewheel")       ~ paste("Tracción:", str_remove(term, "^drivewheel")),
    str_detect(term, "^cylindernumber")   ~ paste("Cilindros:", str_replace_all(str_remove(term, "^cylindernumber"), num_en_a_es)),
    str_detect(term, "^carCompany")       ~ str_remove(term, "^carCompany"),
    TRUE ~ term
  ))

# Visualización: coeficientes estandarizados como barras en español
ggplot(coef_tab, aes(x = reorder(term_es, estimate), y = estimate)) +
  geom_col(aes(fill = estimate > 0), width = 0.6, show.legend = FALSE) +  # Oculta la leyenda
  scale_fill_manual(values = c("TRUE" = "red", "FALSE" = "green")) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  coord_flip() +
  labs(
    title = "Efectos estimados sobre el riesgo asegurador (betas estandarizadas)",
    subtitle = "Fuente: Base de datos Car Price Prediction Multiple Linear Regression (Kaggle)",
    x = "Predictor",
    y = "Coeficiente estandarizado"
  ) +
  theme_classic()

