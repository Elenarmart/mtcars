# ==========================================
# Script: Análisis del dataset mtcars
# Uso de dplyr y tidyr para manipulación de datos
# ==========================================
# PRIMERO, instlamos los paquetes
install.packages("dplyr")
install.packages("tidyr")
no

# ==========================================
# 1. CARGAR LIBRERÍAS Y DATOS
# ==========================================

library(dplyr)
library(tidyr)

data(mtcars)
df <- as.data.frame(mtcars)

print("Dataset original:")
print(head(df))

# ==========================================
# 2. SELECCIÓN Y FILTRADO
# ==========================================
df_filtrado <- df %>%
  select(mpg, cyl, hp, gear) %>%
  filter(cyl > 4)

print("Datos filtrados:")
print(df_filtrado)

# ==========================================
# 3. ORDENACIÓN Y RENOMBRADO
# ==========================================
df_ordenado <- df_filtrado %>%
  arrange(desc(hp)) %>%
  rename(
    consumo = mpg,
    potencia = hp
  )

print("Datos ordenados y renombrados:")
print(df_ordenado)

# ==========================================
# 4. NUEVA COLUMNA Y AGREGACIÓN
# ==========================================
df_mutado <- df_ordenado %>%
  mutate(eficiencia = consumo / potencia)

print("Datos con nueva columna eficiencia:")
print(df_mutado)

agregado_cyl <- df_mutado %>%
  group_by(cyl) %>%
  summarise(
    consumo_medio = mean(consumo),
    potencia_max = max(potencia),
    .groups = "drop"
  )

print("Agregación por cilindros:")
print(agregado_cyl)

# ==========================================
# 5. CREAR SEGUNDO DATAFRAME Y JOIN
# ==========================================
df_transmision <- data.frame(
  gear = c(3, 4, 5),
  tipo_transmision = c("Manual", "Automática", "Semiautomática")
)

df_join <- df_mutado %>%
  left_join(df_transmision, by = "gear")

print("Datos tras el join:")
print(df_join)

# ==========================================
# 6. TRANSFORMACIÓN LONG
# ==========================================
df_long <- df_join %>%
  pivot_longer(
    cols = c(consumo, potencia, eficiencia),
    names_to = "medida",
    values_to = "valor"
  )

print("Formato long:")
print(df_long)

# ==========================================
# DETECTAR / MANEJAR DUPLICADOS
# ==========================================
df_wide <- df_long %>%
  group_by(cyl, gear, tipo_transmision, medida) %>%
  summarise(valor = mean(valor), .groups = "drop") %>%
  pivot_wider(
    names_from = medida,
    values_from = valor
  )

print("Formato wide final:")
print(df_wide)