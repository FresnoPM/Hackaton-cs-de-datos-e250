# =============================================================
# Comparación: Viajes realizados utilizando el sistema de bicicletas públicas "Ecobici" vs Viajes estimados anuales del público en general
# Ciudad de Buenos Aires — 2012 a 2017
# =============================================================

library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(scales)

# --- 1. Carga y conteo de fuentes de datos ------------------
rec_2012_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2012.csv")
rec_2013_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2013.csv")
rec_2014_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2014.csv")
rec_2015_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2015.csv")
rec_2016_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2016.csv")
rec_2017_ecobici_csv <- read_csv("Hackaton/csv-source/recorridos-realizados-2017.csv")
uso_de_bicicletas_en_general_por_anio_csv <- read_csv("Hackaton/csv-source/Conteocicilistas-GCBA.csv")

# --- 2. Selecciono las columnas de interés ------------------
rec_2012_ecobici <- rec_2012_ecobici_csv |>
  summarise(
    anio = 2012,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2012_ecobici_csv$id_estacion_origen)) +
      length(unique(rec_2012_ecobici_csv$id_estacion_destino))
  )

rec_2013_ecobici <- rec_2013_ecobici_csv |>
  summarise(
    anio = 2013,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2013_ecobici_csv$id_estacion_origen)) +
      length(unique(rec_2013_ecobici_csv$id_estacion_destino))
  )

rec_2014_ecobici <- rec_2014_ecobici_csv |>
  summarise(
    anio = 2014,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2014_ecobici_csv$NOMBRE_ORIGEN)) +
      length(unique(rec_2014_ecobici_csv$DESTINO_ESTACION))
  )

rec_2015_ecobici <- rec_2015_ecobici_csv |>
  summarise(
    anio = 2015,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2015_ecobici_csv$id_estacion_origen)) +
      length(unique(rec_2015_ecobici_csv$id_estacion_destino))
  )

rec_2016_ecobici <- rec_2016_ecobici_csv |>
  summarise(
    anio = 2016,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2016_ecobici_csv$id_estacion_origen)) +
      length(unique(rec_2016_ecobici_csv$id_estacion_destino))
  )

rec_2017_ecobici <- rec_2017_ecobici_csv |>
  summarise(
    anio = 2017,
    cant_recorridos_anuales_ecobici = n(),
    cant_estaciones_ecobici =
      length(unique(rec_2017_ecobici_csv$id_estacion_origen)) +
      length(unique(rec_2017_ecobici_csv$id_estacion_destino))
  )


recorridos_general_anual <- uso_de_bicicletas_en_general_por_anio_csv |>
  select(AÑO, `VIAJES ANUALES`) |>
  rename(
    anio = AÑO,
    cant_recorridos_anuales_general = `VIAJES ANUALES`
  ) |>
  mutate(
    cant_recorridos_anuales_general = as.numeric(gsub("\\.", "", cant_recorridos_anuales_general))
  )

# --- 3. Unimos los datos de cada año de recorridos de Ecobici registrados y los recorridos estimados en general generando una tabla donde estén todos los adtos relevantes por año ------------------

recorridos_ecobici_anual <-
  bind_rows(rec_2012_ecobici, rec_2013_ecobici, rec_2014_ecobici, rec_2015_ecobici, rec_2016_ecobici, rec_2017_ecobici)

recorridos_ecobici_anual <-
  merge(x = recorridos_ecobici_anual, y = recorridos_general_anual, by = "anio", all = TRUE)

# --- 4. Agrego datos comparativos ------------------------------
recorridos_ecobici_anual <- recorridos_ecobici_anual |>
  mutate(
      dif_gen_i_menos_ecobici_i  = cant_recorridos_anuales_general - cant_recorridos_anuales_ecobici
    , dif_gen_i_menos_ecobici_h =  cant_recorridos_anuales_general - dplyr::lag(cant_recorridos_anuales_ecobici, n=1)
    , dif_gen_i_menos_ecobici_j =  cant_recorridos_anuales_general - dplyr::lead(cant_recorridos_anuales_ecobici, n=1)
    , cobertura_pct = round((cant_recorridos_anuales_ecobici /  cant_recorridos_anuales_general) * 100, 1)
  ) |>
  drop_na(dif_gen_i_menos_ecobici_i, dif_gen_i_menos_ecobici_h, dif_gen_i_menos_ecobici_j)

recorridos_ecobici_anual

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# -- HAGO UNA PAUSA Y SIGO --
# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
#





cat("\n=== RESUMEN COMPARATIVO ===\n")
for (i in 1:nrow(resumen)) {
  f <- resumen[i, ]
  cat(sprintf(
    "Año %d | Estimado: %s | Registrado: %s (%s) | Cobertura: %s%%\n",
    f$anio,
    format(f$ cant_recorridos_anuales_general, big.mark = ".", scientific = FALSE),
    format(f$cant_recorridos_anuales_ecobici,   big.mark = ".", scientific = FALSE),
    f$tipo_dato,
    ifelse(is.na(f$cobertura_pct), "N/A", f$cobertura_pct)
  ))
}

write_csv(resumen, "resumen_comparativo.csv")
cat("\n✔ Exportada: resumen_comparativo.csv\n")

# --- 5. Gráfico (solo años con recorridos de Ecobici) ------------

datos_grafico <- comparacion %>%
  filter(tipo_dato == "Ecobici") %>%
  select(anio,  cant_recorridos_anuales_general, cant_recorridos_anuales_ecobici) %>%
  pivot_longer(
    cols      = c( cant_recorridos_anuales_general, cant_recorridos_anuales_ecobici),
    names_to  = "tipo",
    values_to = "cantidad"
  ) %>%
  mutate(tipo = recode(tipo,
                       " cant_recorridos_anuales_general" = "Estimación anual",
                       "cant_recorridos_anuales_ecobici"   = "Recorridos EcoBici"
  ))

grafico <- ggplot(datos_grafico, aes(x = factor(anio), y = cantidad, fill = tipo)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_y_continuous(labels = label_comma(big.mark = ".", decimal.mark = ",")) +
  scale_fill_manual(values = c(
    "Estimación anual"   = "#2196F3",
    "Recorridos EcoBici" = "#4CAF50"
  )) +
  labs(
    title    = "Viajes estimados vs recorridos EcoBici",
    subtitle = "Ciudad de Buenos Aires",
    x = "Año", y = "Cantidad de viajes", fill = NULL,
    caption  = "Fuente: datos abiertos GCBA"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))

ggsave("grafico_comparacion_viajes.png", grafico, width = 10, height = 6, dpi = 150)
cat("✔ Exportado: grafico_comparacion_viajes.png\n")