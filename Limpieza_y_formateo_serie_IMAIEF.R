# 1. Cargar librerías
library(tidyverse)
library(janitor)


#Limpieza del IMAIEF

# Leer el archivo maestro
imaief_total <- read_csv("Datos/conjunto_de_datos_imaief_entidad_nacional2025_12.csv")

# Transformar
imaief_nacional_limpio <- imaief_total %>%
  # Filtrar la fila nacional de Actividades Secundarias
  filter(`Descriptores` == "Índice de volumen físico base 2018=100|Actividades secundarias") %>%
  # Transformar de ancho a largo
  pivot_longer(cols = -`Descriptores`,
               names_to = "periodo_raw",
               values_to = "imaief") %>%
  # Limpiar la columna de periodo para extraer fecha
  mutate(
    # Separar año y mes: el formato es "2003|Enero"
    anio = str_extract(periodo_raw, "^\\d{4}"),
    mes_str = str_extract(periodo_raw, "(?<=\\|)[A-Za-z]+"),
    # Convertir la primera letra del mes a mayúscula
    mes_str_cap = str_to_title(mes_str),
    # Crear fecha estándar
    fecha = as.Date(paste(anio, mes_str_cap, "01", sep = "-"), format = "%Y-%b-%d")
  ) %>%
  # Seleccionar y ordenar columnas finales
  select(fecha, anio, mes = mes_str, imaief) %>%
  # Eliminar filas de totales anuales (no tienen fecha válida porque mes_str es NA o "Anual")
  filter(!is.na(fecha)) %>%
  # Ordenar por fecha
  arrange(fecha)

# Revisar el archivo limpio
print(head(imaief_nacional_limpio, 10))

# Archivo con series listas
write.csv(imaief_nacional_limpio, "Datos/imaief_nacional_limpio.csv")

###=============================================================================

# Leer SOLO la fila 6 (IGAE) y las columnas desde la 3 en adelante
igae_valores <- read_csv("Datos/igae_indice.csv",
                         skip = 5,
                         n_max = 1,
                         col_select = -c(1, 2))

# Crear la secuencia de fechas manualmente
# El primer valor es ENE 1993, el segundo FEB 1993, etc.
fechas <- seq(as.Date("1993-01-01"), 
              by = "month", 
              length.out = ncol(igae_valores))

# Armar el data.frame limpio
igae_clean <- data.frame(
  fecha = fechas,
  igae = as.numeric(igae_valores[1, ])
) %>%
  filter(!is.na(igae))

head(igae_clean, 20)

#Archivo con series listas
write.csv(igae_clean, "Datos/igae_clean.csv")

# Vamos a unir las 2 series
# Leer ambos archivos limpios
igae <- read_csv("Datos/igae_clean.csv")
imaief <- read_csv("Datos/imaief_nacional_limpio.csv")

# Unir por fecha
modelo_data <- igae %>%
  inner_join(imaief, by = "fecha")

# Ver el resultado
head(modelo_data, 10)

# Ver el rango de fechas del modelo
range(modelo_data$fecha)  # Debería ser 2003-01-01 a 2025-12-01

# Limpiar las columnas extras
modelo_data_limpio <- modelo_data %>%
  select(fecha, igae, imaief)

# Verificar
head(modelo_data_limpio, 10)

#Archivo con series listas (esto me causo líos, en principio iba a trabajar
# solo con 2 series, pero decidí agregar más)
write.csv(modelo_data_limpio, "Datos/igae_clean.csv")

###=============================================================================
##Tipo de cambio

# Leer el archivo crudo (sin procesar)
tc_raw <- read_csv("Datos/Serie_tipo_de_cambio.csv",
                   col_names = FALSE, skip = 19)  # Saltamos las primeras 13 filas de basura

# Ver las primeras filas para identificar la estructura
head(tc_raw, 5)

# Limpiar: seleccionar solo las columnas que nos interesan (fecha y tipo de cambio FIX)
# Asumiendo que la fecha está en la primera columna y el FIX en la segunda
tc_clean <- tc_raw %>%
  # Seleccionar columnas 1 y 2
  select(fecha_raw = X1, fix_raw = X2) %>%
  # Eliminar filas donde la fecha sea NA o el valor sea N/E
  filter(!is.na(fecha_raw), fix_raw != "N/E") %>%
  # Convertir fecha (formato "01/01/1993" a Date)
  mutate(
    fecha = as.Date(fecha_raw, format = "%d/%m/%Y"),
    tipo_cambio = as.numeric(fix_raw)
  ) %>%
  # Seleccionar columnas finales
  select(fecha, tipo_cambio) %>%
  # Eliminar NAs que hayan quedado
  drop_na() %>%
  # Ordenar por fecha
  arrange(fecha)

# Ver resultado
head(tc_clean, 20)
tail(tc_clean, 10)

#Archivo con tipos de cambio limpio
write.csv(tc_clean, "Datos/Tipo_de_cambio_clean.csv")

##==============================================================================
## Tasa de desocupación
# Leer el archivo forzando la codificación a UTF-8 y evitando el error de caracteres
desocupacion_raw <- read_csv("Datos/Serie_desocupacion.csv", 
                             skip = 4, 
                             locale = locale(encoding = "latin1")) 

desocupacion_clean <- desocupacion_raw %>%
  # Seleccionar y renombrar columnas
  select(periodo = 1, tasa_desocupacion = 2) %>%
  # Eliminar filas de notas al final
  filter(!is.na(periodo), !grepl("Notas:", periodo)) %>%
  # Limpiar la columna de periodo (ej. "2005/01" a "2005-01-01")
  mutate(
    anio_mes = str_replace(periodo, " /o1$", ""),  # Limpia el "/o1" si existe
    fecha = as.Date(paste0(anio_mes, "/01"), format = "%Y/%m/%d"),
    tasa_desocupacion = as.numeric(tasa_desocupacion)
  ) %>%
  select(fecha, tasa_desocupacion) %>%
  drop_na() %>%
  arrange(fecha)

#Archivo con desocupación limpio
write.csv(desocupacion_clean, "Datos/Desocupacion_clean.csv")

# Teniendo los archivos en limpios los unimos
igae           <- read_csv("Datos/igae_clean.csv")
imaief         <- read_csv("Datos/imaief_nacional_limpio.csv")
tipo_cambio    <- read_csv("Datos/Tipo_de_cambio_clean.csv")
desocupacion   <- read_csv("Datos/Desocupacion_clean.csv")

#    Para los demás, seleccionamos 'fecha' y el nombre de su variable (ej. 'imaief').
modelo_final <- igae %>%
  select(fecha, igae) %>%                         # Solo fecha e IGAE
  inner_join(imaief %>% select(fecha, imaief), by = "fecha") %>%
  inner_join(tipo_cambio %>% select(fecha, tipo_cambio), by = "fecha") %>%
  inner_join(desocupacion %>% select(fecha, tasa_desocupacion), by = "fecha")

# 4. Verificación de Calidad
print("::: RESULTADO FINAL DEL MODELO :::")
print(paste("Periodo de análisis:", min(modelo_final$fecha), "a", max(modelo_final$fecha)))
glimpse(modelo_final)  # ¡DEBE mostrar: fecha, igae, imaief, tipo_cambio, tasa_desocupacion!

# Crear variables rezagadas (esto es clave para el nowcasting)
#    Vamos a usar los valores pasados de los indicadores para predecir el IGAE actual
modelo_con_rezagos <- modelo_final %>%
  mutate(
    # Rezagos del IGAE (target)
    igae_lag1 = lag(igae, 1),
    igae_lag2 = lag(igae, 2),
    # Rezagos de los indicadores
    imaief_lag1 = lag(imaief, 1),
    imaief_lag2 = lag(imaief, 2),
    imaief_lag3 = lag(imaief, 3),
    tc_lag1 = lag(tipo_cambio, 1),
    tc_lag2 = lag(tipo_cambio, 2),
    tc_lag3 = lag(tipo_cambio, 3),
    desempleo_lag1 = lag(tasa_desocupacion, 1),
    desempleo_lag2 = lag(tasa_desocupacion, 2),
    desempleo_lag3 = lag(tasa_desocupacion, 3)
  ) %>%
  # Eliminar filas con NA (primeros meses donde no hay rezagos)
  drop_na()

# 4. Modelo de regresión lineal (nowcasting)
modelo_lm <- lm(igae ~ . - fecha, data = modelo_con_rezagos)

# 5. Ver el resumen del modelo
summary(modelo_lm)

# 6. Pronóstico para Febrero 2026
#    Necesitamos crear una fila con los valores de los indicadores para enero 2026
#    y los rezagos correspondientes (diciembre 2025, noviembre 2025, etc.)

# Primero, obtenemos los últimos valores reales
ultimos <- tail(modelo_final, 3)  # Últimos 3 meses (oct, nov, dic 2025)

# Construimos la fila para el pronóstico de febrero 2026
# Asumiendo que tenemos los indicadores de enero 2026 (que ya están en tus archivos)
nuevo_dato <- data.frame(
  fecha = as.Date("2026-02-01"),
  igae = NA,  # Lo vamos a predecir
  imaief = 97.82882215,      # IMAIEF enero 2026 (de tu archivo)
  tipo_cambio = 17.331,      # Tipo de cambio enero 2026
  tasa_desocupacion = 2.70326209,  # Desocupación enero 2026
  # Rezagos calculados manualmente con los valores reales de meses anteriores
  igae_lag1 = tail(modelo_final$igae, 1),      # Dic 2025 = 112.4
  igae_lag2 = tail(modelo_final$igae, 2)[1],  # Nov 2025 = 105.7
  imaief_lag1 = 98.43248491,  # IMAIEF dic 2025
  imaief_lag2 = 101.5794315,  # IMAIEF nov 2025
  imaief_lag3 = 104.8797628,  # IMAIEF oct 2025
  tc_lag1 = 18.0012,          # TC dic 2025
  tc_lag2 = 18.3075,          # TC nov 2025
  tc_lag3 = 18.5725,          # TC oct 2025
  desempleo_lag1 = 2.38889435,  # Desocupación dic 2025
  desempleo_lag2 = 2.66361901,  # Desocupación nov 2025
  desempleo_lag3 = 2.60845559   # Desocupación oct 2025
)

# Pronóstico
pronostico <- predict(modelo_lm, newdata = nuevo_dato)
print(paste("Pronóstico del IGAE para Febrero 2026:", round(pronostico, 2)))

# Intervalos de confianza
intervalo <- predict(modelo_lm, newdata = nuevo_dato, interval = "confidence")
print(intervalo)