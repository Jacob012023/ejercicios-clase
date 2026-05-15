# Asignatura - Electivo-BA
# Otoño 2026
# Profesor: Jacob Araya Castillo
# MODELAMIENTO PRONOSTICOS


#### MODELOS DE PRONOSTICOS ####


# 1. Cargar paquetes con Dependencias necesarias
if (!require("pacman")) install.packages("pacman")
pacman::p_load(readr, readxl, dplyr, tidyr, 
               stringr, scales, flextable,
               lubridate, ggplot2, openxlsx, 
               officer, arrow, janitor, ranger)


# 2. Definir carpeta de trabajo
getwd()

#setwd(" su carpeta ")



# 3. Cargar Base
# Leer el archivo Parquet de vuelta a R
df <- read_parquet("datos_ventas_predictivo.parquet")

str(df)
unique(df$Punto_Venta)
names(df)
nrow(df)


#----------- MODELO 01 -----------
# 1. Carga de Librerías
# 2. Cargar los datos
df

# Inspección rápida
glimpse(df)
names(df)
summary(df[,6:8])
nrow(df)

# 3. Visualización de las Distribuciones (Verificando el pedido)
# Distribución Log-Normal de Cantidades
ggplot(df, aes( x = Cantidad)) +
  geom_histogram(fill = "steelblue", bins = 50) +
  theme_minimal() +
  labs(title = "Distribución Log-Normal de Cantidades Vendidas", 
       subtitle = "Notar el sesgo positivo típico en ventas retail")

# Evolución de Precios (Distribución Beta)
df %>%
  group_by(Anio, Producto) %>%
  summarise(Precio_Promedio = mean(Precio), 
            .groups = "drop_last") %>%
  ggplot(aes(x = Anio, y = Precio_Promedio, color = Producto)) +
  geom_line(linewidth = 1) + geom_point() +
  scale_y_continuous(labels = dollar_format()) +
  labs(title = "Evolución Anual de Precios por Producto",
       subtitle = "precios mensuales") +
  theme(legend.position = "top")

# 4. Preparación para Modelo Predictivo
# Agregamos por mes para reducir el ruido y ver tendencias claras
df_mensual <- df %>%
  mutate(Mes_Fecha = floor_date(Fecha, "month")) %>%
  group_by(Mes_Fecha) %>%
  summarise(Ventas_Mes = sum(Venta_Total),
            Cantidades_Mes = sum(Cantidad)) %>%
  mutate(Time_Index = as.numeric(Mes_Fecha - min(Mes_Fecha))) # Indice numérico para regresión





# 5. Modelo Predictivo Simple (Regresión Lineal)
# Intentaremos predecir Ventas_Mes en función del tiempo
modelo <- lm(Ventas_Mes ~ Time_Index, data = df_mensual)

summary(modelo)

# 6. Proyección (Próximos 6 meses)
last_date <- max(df_mensual$Mes_Fecha)
futuro <- data.frame(
  Mes_Fecha = last_date + months(1:6)
) %>%
  mutate(Time_Index = as.numeric(Mes_Fecha - min(df_mensual$Mes_Fecha)))

futuro$Prediccion <- predict(modelo, futuro)

# 7. Visualización de la Predicción
ggplot() +
  geom_line(data = df_mensual, aes(x = Mes_Fecha, y = Ventas_Mes, color = "Histórico")) +
  geom_line(data = futuro, aes(x = Mes_Fecha, y = Prediccion, color = "Predicción"), linetype = "dashed", size = 1) +
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M", 
                                           big.mark = ".", decimal.mark = ",")) +
  theme_minimal() +
  labs(title = "Proyección Simple de Ventas Totales",
       x = "Fecha", y = "Ventas (en millones)", color = "Leyenda")



#----------- MODELO 02 ----------
# 1. Librerías

# 2. Cargar los datos (Asumiendo que ya creaste el .parquet de 7 años)
df 
names(df)
df$Anio
names(df_mod)
max(df$Anio)


# 3. Ingeniería de Características (Features)
# El modelo no entiende fechas, así que extraemos info numérica
df_mod <- df %>%
  mutate(
    Mes = month(Fecha),
    Dia_Semana = wday(Fecha),
    Anio_Factor = as.numeric(Anio)
  ) %>%
  select(Venta_Total, Producto, Punto_Venta, Mes, Dia_Semana, Anio_Factor)



# 4. División de la Base (Train / Test)
# Se usaran los primeros 6 años para entrenar y el último para testear
fecha_corte <- 2024 # Ajusta según rango de 7 años

train_set <- df %>% filter(Anio < fecha_corte)
test_set  <- df %>% filter(Anio >= fecha_corte)

cat("Registros Entrenamiento:", nrow(train_set), "\n")
cat("Registros Testeo:", nrow(test_set), "\n")

# 5. Entrenamiento del Modelo (Random Forest)
# Usamos 'ranger' porque es mucho más rápido para 388k registros
modelo_rf <- ranger(
  formula = Venta_Total ~ Producto + Punto_Venta + Mes + Anio,
  data = train_set,
  num.trees = 100,
  importance = 'impurity'
)

# 6. Generar Predicciones sobre el set de Testeo
predicciones <- predict(modelo_rf, data = test_set)
test_set$Prediccion <- predicciones$predictions

# 7. Evaluación del Error (RMSE y MAE)
error_mae <- mean(abs(test_set$Venta_Total - test_set$Prediccion))
cat("Error Medio Absoluto (MAE): $", round(error_mae, 2))


# 8. Visualización de Resultados: Real vs Predicho
# Agrupamos por mes para que el gráfico sea legible
comparativo <- test_set %>%
  group_by(Mes) %>%
  summarise(
    Real = sum(Venta_Total),
    Predicho = sum(Prediccion)
  ) %>%
  pivot_longer(cols = c(Real, Predicho), names_to = "Tipo", values_to = "Monto")

ggplot(comparativo, aes(x = factor(Mes), y = Monto, fill = Tipo)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M")) +
  theme_minimal() +
  labs(
    title = "Validación del Modelo: Real vs Predicho (Set de Testeo)",
    subtitle = "Basado en el último año de datos",
    x = "Mes", y = "Monto Total (Millones)"
  )



# 9. Proyección de Ventas para 2026
# a) Crear la estructura del año 2026
# Generamos todas las combinaciones posibles de Producto, Punto de Venta y Mes
proyeccion_2026 <- expand.grid(
  Anio = 2026,
  Mes = 1:12,
  Producto = unique(df$Producto),
  Punto_Venta = unique(df$Punto_Venta)
)

# b) Realizar la predicción con el modelo entrenado
# Usamos el objeto 'modelo_rf' (Random Forest) creado anteriormente
pred_2026 <- predict(modelo_rf, data = proyeccion_2026)

# c) Asignar las predicciones a nuestra tabla
proyeccion_2026$Venta_Predicha <- pred_2026$predictions

# d) Resumen mensual para visualización
resumen_2026 <- proyeccion_2026 %>%
  group_by(Mes) %>%
  summarise(Total_Mensual = sum(Venta_Predicha))

# e) Visualización de la Proyección Total Ventas 2026
ggplot(resumen_2026, aes(x = factor(Mes), y = Total_Mensual, group = 1)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_point(color = "darkgreen", size = 3) +
  geom_area(fill = "darkgreen", alpha = 0.1) +
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M", 
                                           big.mark = ".", decimal.mark = ",")) +
  theme_minimal() +
  labs(
    title = "Proyección de Ventas Totales - Año 2026",
    subtitle = "Estimación basada en modelo Random Forest (388k registros)",
    x = "Mes",
    y = "Monto Proyectado (Millones)"
  )

# 10. Predicción Detallada por Punto de Venta
# a) Agrupar la predicción por Mes y Punto de Venta
# Usamos el dataframe 'proyeccion_2026' que creamos en el paso anterior
resumen_pv_2026 <- proyeccion_2026 %>%
  group_by(Anio, Mes, Punto_Venta) %>%
  summarise(Total_Predicho = sum(Venta_Predicha), .groups = 'drop')

# b) Visualización Comparativa
ggplot(resumen_pv_2026, aes(x = factor(Mes), y = Total_Predicho, color = Punto_Venta, group = Punto_Venta)) +
  geom_line(size = 1) +
  geom_point() +
  # Creamos un gráfico por cada Punto de Venta
  facet_wrap(~Punto_Venta, scales = "free_y") + 
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M", 
                                           big.mark = ".", decimal.mark = ",")) +
  theme_minimal() +
  theme(
    legend.position = "none", # Quitamos leyenda porque el título de cada cuadro ya dice el PV
    axis.text.x = element_text(size = 8),
    strip.text = element_text(face = "bold", size = 12) # Estilo de las etiquetas de PV
  ) +
  labs(
    title = "Proyección Mensual 2026 por Punto de Venta",
    subtitle = "Basado en patrones históricos detectados por el modelo",
    x = "Mes",
    y = "Venta Proyectada (Millones)"
  )

# c) Mostrar la tabla de resultados (opcional)
# 1. Librerías
# 2. Transformar a formato Wide
tabla_gerencial <- resumen_pv_2026 %>%
  # Pasamos de formato largo a ancho
  pivot_wider(
    names_from = Punto_Venta, 
    values_from = Total_Predicho
  ) %>%
  # Añadir totales de filas y columnas automáticamente
  adorn_totals(where = c("row", "col"), name = "TOTAL") %>%
  # Opcional: Formatear como moneda para lectura rápida (en millones)
  adorn_rounding(digits = 0)

# 3. Mostrar tabla en consola
print(tabla_gerencial)

# 4. Guardar para Excel
write_csv(tabla_gerencial, "reporte_proyeccion_2026_wide.csv")




#----------- MODELO 03 ----------

# MODELO HIBRIDO (unidades * Precio)

# 1. Entrenar Modelo de Demanda (Unidades)
modelo_unidades <- ranger(
  formula = Cantidad ~ Producto + Punto_Venta + Mes + Anio,
  data = train_set,
  num.trees = 100
)

# 2. Entrenar Modelo de Precio (Para proyectar el valor de mercado)
modelo_precio <- ranger(
  formula = Precio ~ Producto + Anio + Mes,
  data = train_set,
  num.trees = 100
)

# 3. Generar el Future Frame 2026
proyeccion_hibrida <- expand.grid(
  Anio = 2026,
  Mes = 1:12,
  Producto = unique(df$Producto),
  Punto_Venta = unique(df$Punto_Venta)
)

# 4. Predecir ambos componentes
pred_u <- predict(modelo_unidades, data = proyeccion_hibrida)
pred_p <- predict(modelo_precio, data = proyeccion_hibrida)

proyeccion_hibrida <- proyeccion_hibrida %>%
  mutate(
    Unidades_Pred = pred_u$predictions,
    Precio_Pred = pred_p$predictions,
    # El resultado final es la multiplicación de ambos modelos
    Ingreso_Calculado = Unidades_Pred * Precio_Pred
  )


# 5. Ver Precios predichos
# Ver Tabla precio 2026
precios_2026_tab <- proyeccion_hibrida %>%
  group_by(Producto, Mes) %>%
  summarise(Precio_Estimado = mean(Precio_Pred), .groups = 'drop') %>%
  pivot_wider(names_from = Producto, values_from = Precio_Estimado) %>%
  mutate(across(where(is.numeric), round, 0)) # Redondear para consistencia

print(precios_2026_tab)

# Ver la Evolución Visual (Gráfico) precios
ggplot(proyeccion_hibrida, aes(x = factor(Mes), y = Precio_Pred, color = Producto, group = Producto)) +
  geom_line(size = 1) +
  geom_point() +
  scale_y_continuous(labels = dollar_format(prefix = "$", 
                                            big.mark = ".", decimal.mark = ",")) +
  theme_minimal() +
  labs(
    title = "Proyección de Precios por Producto - Año 2026",
    subtitle = "Valores estimados mediante Random Forest",
    x = "Mes",
    y = "Precio Predicho"
  )


# Ver la distribución de los precios
ggplot(proyeccion_hibrida, aes(x = Producto, y = Precio_Pred, fill = Producto)) +
  geom_boxplot() +
  theme_minimal() +
  theme(legend.position = "none") +
  labs(title = "Rango de Precios Predichos para 2026")


# Gráfico de Precios en Escala Log10
ggplot(proyeccion_hibrida, aes(x = factor(Mes), y = Precio_Pred, color = Producto, group = Producto)) +
  geom_line(linewidth = 1.2, alpha = 0.8) +
  geom_point(size = 2) +
  # Aplicamos escala logarítmica en el eje Y
  scale_y_log10(
    breaks = c(100, 200, 300, 400, 500, 600), # Marcas de referencia claras
    labels = dollar_format(prefix = "$", big.mark = ".", decimal.mark = ",")
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank() # Limpiamos líneas secundarias para evitar ruido
  ) +
  labs(
    title = "Evolución Logarítmica de Precios Proyectados (2026)",
    subtitle = "Permite comparar la volatilidad relativa entre productos de distinto valor",
    x = "Mes",
    y = "Precio (Escala Log10)"
  )


# 5. Listado de las predicciones
Tabla_Pronostico <- proyeccion_hibrida %>%
  filter(Anio == 2026) %>%
  # Forzamos a que los niveles del factor sigan el orden alfabético
  mutate(Punto_Venta = factor(Punto_Venta, levels = sort(unique(as.character(Punto_Venta))))) %>%
  group_by(Punto_Venta, Anio, Mes) %>%
  summarise(
    Unidades_Totales = sum(Unidades_Pred),
    Precio_Promedio = mean(Precio_Pred),
    Ingreso_Total = sum(Ingreso_Calculado),
    .groups = "drop"
  ) %>%
  arrange(Punto_Venta, Mes)

Tabla_Pronostico <- Tabla_Pronostico %>%
  mutate(
    Unidades_Totales = round(Unidades_Totales, 0),    # Unidades enteras
    Precio_Promedio = round(Precio_Promedio, 0),     # Precio sin centavos
    Ingreso_Total = Unidades_Totales * Precio_Promedio # Recalculamos para que cuadre perfecto
  )



# Ver el resultado
print(Tabla_Pronostico)



# 6. Crear Tabla Wide Combinada
reporte_hibrido <- proyeccion_hibrida %>%
  # 1. Primero redondeamos para asegurar consistencia P * Q
  mutate(
    Unidades_Pred = round(Unidades_Pred, 0),
    Precio_Pred = round(Precio_Pred, 0),
    Ingreso_Calculado = Unidades_Pred * Precio_Pred
  ) %>%
  # 2. Agrupamos
  group_by(Mes, Punto_Venta) %>%
  summarise(Total = sum(Ingreso_Calculado), .groups = 'drop') %>%
  # 3. Pasamos a formato Wide
  pivot_wider(names_from = Punto_Venta, values_from = Total) %>%
  # 4. Añadimos totales
  adorn_totals(where = c("row", "col")) %>%
  # 5. Formateo final para que en Excel se vea como número entero
  adorn_rounding(digits = 0)

# Ver resultado
print(reporte_hibrido)








print(reporte_hibrido)

# 7. Guardar para Excel
writexl::write_xlsx(Tabla_Pronostico, "Tabla_Pronostico_2026_wide.xlsx")
write_csv(reporte_hibrido, "reporte_proyeccionHibrida_2026_wide.csv")


#----------- MODELO 04 ----------

#----------- MODELO 05 ----------
