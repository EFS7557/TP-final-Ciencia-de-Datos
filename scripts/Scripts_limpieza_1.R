# 1. Leer los datos


ruta = "data/raw/CarPrice_Assignment.csv"
df = read.csv(ruta, stringsAsFactors = FALSE)



# 2. Separar marca y modelo
# La columna original se llama CarName y contiene "marca modelo"
df$carCompany = tolower(sub(" .*", "", df$CarName))   # primera palabra como marca
df$carModel   = sub("^[^ ]* ", "", df$CarName)        # el resto como modelo

# 3. Normalizar nombres de marcas
correcciones = c(
  "maxda"    = "mazda",
  "porcshce" = "porsche",
  "toyouta"  = "toyota",
  "vw"       = "volkswagen",
  "nissan"   = "nissan",
  "Nissan"   = "nissan",
  "vokswagen"="volkswagen"
)

# aplicar correcciones
df$carCompany = ifelse(df$carCompany %in% names(correcciones),
                       correcciones[df$carCompany],
                       df$carCompany)

# 4. Verificar las marcas únicas después de la limpieza
unique(df$carCompany)

# 5. Guardar dataset limpio (opcional)
write.csv(df, "data/CarPrice_clean.csv", row.names = FALSE)

sort(unique(df$carCompany))

head(df[, c("CarName", "carCompany", "carModel")], 10)

# 1. Eliminar fila con modelo "Quadrifoglio"
df = df[df$carModel != "Quadrifoglio", ]

# 2. Unificar modelo "100ls" como "100 ls"
df$carModel[df$carCompany == "audi" & df$carModel == "100ls"] = "100 ls"

# 3. Reemplazar "mark ii" por "corona mark ii" en modelos de toyota
df$carModel[df$carCompany == "toyota" & df$carModel == "mark ii"] = "corona mark ii"

View(df)
head(df)

unique(df$carModel)
#Al verificar los modelos nos encontramos con uno que dice "diesel", decido borrarlo
df_diesel = df[grepl("diesel", df$carModel, ignore.case = TRUE), ]
View(df_diesel)
df = df[!(df$carCompany == "volvo" & tolower(df$carModel) == "diesel"), ]
CarPrice_clean_v2 <- df
