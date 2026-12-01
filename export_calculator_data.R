# ==============================================================================
# EXPORT_CALCULATOR_DATA.R
# Añadir al final de tu pipeline principal (ESP_pipeline.R), después de tener
# ya construidos: datos_inflacion_agr, resultado_hogar (con QUINTIL_label),
# y prop_df_agr (o el objeto equivalente con PROP a nivel COICOP-1 por hogar).
#
# Genera un único Excel con 4 tablas agregadas -- NUNCA microdatos de hogar --
# listo para colgar en un repositorio público (GitHub) y que la Shiny app lea
# directamente, sin volver a tocar la EPF ni el IPC crudos.
# ==============================================================================

library(dplyr)
library(writexl)   # mas ligero y rapido que openxlsx para solo escribir

# Nombres de categoria "amigables" para el usuario final (ajusta si tu
# clasificacion de COICOP-1 difiere; deben ser 12, igual que tu Tabla 1)
nombres_categoria <- c(
  "1"  = "Food and non-alcoholic beverages",
  "2"  = "Alcoholic beverages and tobacco",
  "3"  = "Clothing and footwear",
  "4"  = "Housing, water, electricity, gas",
  "5"  = "Household equipment",
  "6"  = "Health",
  "7"  = "Transport",
  "8"  = "Communications",
  "9"  = "Leisure and culture",
  "10" = "Education",
  "11" = "Hotels, cafes and restaurants",
  "12" = "Other goods and services",
  "13" = "Insurance and financial services"   # solo presente desde 2016 (ECOICOP ver.1)
)

# ------------------------------------------------------------------------
# 1. Inflacion por categoria y año (COICOP-1) -- ya la tienes calculada
# ------------------------------------------------------------------------
inflacion_categoria <- datos_inflacion_agr %>%
  filter(anio %in% 2007:2025) %>%   # 2006 no tiene inflacion (año base, sin lag)
  transmute(
    anio = as.integer(anio),
    categoria_id = as.character(COICOP),
    categoria = nombres_categoria[as.character(COICOP)],
    inflacion = round(inflacion, 4)   # como decimal (0.0234 = 2.34%), no *100
  ) %>%
  arrange(anio, categoria_id)

# ------------------------------------------------------------------------
# 2. Inflacion media por quintil y año -- tu resultado principal (brecha)
# ------------------------------------------------------------------------
inflacion_quintil <- resultado_hogar %>%
  filter(!is.na(QUINTIL_label)) %>%
  group_by(anio, QUINTIL_label) %>%
  summarise(inflacion_media = weighted.mean(INFLACION_HOGAR, w = FACTOR, na.rm = TRUE),
            .groups = "drop") %>%
  transmute(
    anio = as.integer(anio),
    quintil = as.integer(gsub("\\D", "", QUINTIL_label)),  # "Quintil 1" -> 1
    inflacion_media = round(inflacion_media, 4)
  ) %>%
  arrange(anio, quintil)

# ------------------------------------------------------------------------
# 3. Cesta media de gasto por quintil y categoria (para clasificar al
#    usuario y para ofrecerle "cestas de ejemplo" precargadas)
# ------------------------------------------------------------------------
cesta_media_quintil <- prop_df_agr %>%                     # PROP a nivel COICOP-1
  filter(!is.na(COICOP_1)) %>%                                # <- descarta gasto sin clasificar
  left_join(quintiles_df %>% select(hh_id, anio, QUINTIL_label),
            by = c("hh_id", "anio")) %>%                     # <- trae el quintil que faltaba
  filter(!is.na(QUINTIL_label)) %>%
  group_by(QUINTIL_label, COICOP_1) %>%
  summarise(share_medio = weighted.mean(PROP, w = FACTOR, na.rm = TRUE),
            .groups = "drop") %>%
  group_by(QUINTIL_label) %>%
  mutate(share_medio = share_medio / sum(share_medio)) %>%  # normaliza a 100%
  ungroup() %>%
  transmute(
    quintil = as.integer(gsub("\\D", "", QUINTIL_label)),
    categoria_id = as.character(COICOP_1),
    categoria = nombres_categoria[as.character(COICOP_1)],
    share_medio = round(share_medio, 4)
  ) %>%
  arrange(quintil, categoria_id)

# ------------------------------------------------------------------------
# 4. Umbrales de gasto equivalente por quintil y año (para poder decir
#    "con tu gasto, estarias en el Quintil X")
# ------------------------------------------------------------------------
umbrales_quintil <- resultado_hogar %>%
  filter(!is.na(QUINTIL_label)) %>%
  group_by(anio, QUINTIL_label) %>%
  summarise(gasto_percap_max = max(PERCAP, na.rm = TRUE), .groups = "drop") %>%
  transmute(
    anio = as.integer(anio),
    quintil = as.integer(gsub("\\D", "", QUINTIL_label)),
    gasto_percap_max = round(gasto_percap_max, 0)
  ) %>%
  arrange(anio, quintil)

# ------------------------------------------------------------------------
# 5. Inflacion nacional agregada, para la linea de comparacion "oficial"
# ------------------------------------------------------------------------
inflacion_nacional <- inflacion_categoria %>%
  # Aproximacion: media ponderada por el share medio de TODOS los hogares
  # (usa tu propia serie de indice general si ya la tienes calculada aparte,
  # esto es solo un fallback razonable si no)
  left_join(
    cesta_media_quintil %>% group_by(categoria_id) %>%
      summarise(share_nacional = mean(share_medio), .groups = "drop"),
    by = "categoria_id"
  ) %>%
  group_by(anio) %>%
  summarise(inflacion_nacional = weighted.mean(inflacion, w = share_nacional, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(inflacion_nacional = round(inflacion_nacional, 4))

# ------------------------------------------------------------------------
# Exportar todo a CSV (no Excel) -- Shinylive/WebAssembly no soporta bien
# readxl, ya que depende de librerias C++ que no siempre compilan a WASM.
# Cada CSV va dentro de la carpeta data/ de tu proyecto Shiny.
# ------------------------------------------------------------------------
dir.create("data", showWarnings = FALSE)

write.csv(inflacion_categoria, "data/inflacion_categoria.csv", row.names = FALSE)
write.csv(inflacion_quintil,   "data/inflacion_quintil.csv",   row.names = FALSE)
write.csv(cesta_media_quintil, "data/cesta_media_quintil.csv", row.names = FALSE)
write.csv(umbrales_quintil,    "data/umbrales_quintil.csv",    row.names = FALSE)
write.csv(inflacion_nacional,  "data/inflacion_nacional.csv",  row.names = FALSE)

cat("5 CSV exportados en la carpeta data/ -- listos para empaquetar con la app\n")
cat("(si además quieres conservar el Excel para otros usos, deja también\n")
cat(" el bloque write_xlsx() de más arriba; no estorba)\n")

# ------------------------------------------------------------------------
# 6. Efecto de la rebaja de IVA por quintil (para la "curiosidad" de la app)
#    Usa el objeto ahorro_hogar (nivel hogar) que ya construiste para el
#    ahorro en euros del capítulo de simulación. 'efecto' es la inflación
#    contrafactual menos la real, como fracción del gasto del hogar
#    (0.0018 = 0,18 p.p.). La app lo multiplica por el gasto mensual del
#    usuario para estimar el ahorro en euros.
# ------------------------------------------------------------------------
iva_quintil <- ahorro_hogar %>%
  filter(as.character(anio) %in% c("2023", "2024"), !is.na(QUINTIL_label)) %>%
  group_by(anio, QUINTIL_label) %>%
  summarise(efecto = weighted.mean(INFLACION_HOGAR_ESCENARIO - INFLACION_HOGAR,
                                   w = FACTOR, na.rm = TRUE),
            .groups = "drop") %>%
  transmute(
    anio = as.integer(anio),
    quintil = as.integer(gsub("\\D", "", QUINTIL_label)),
    efecto = round(efecto, 6)
  ) %>%
  arrange(anio, quintil)

write.csv(iva_quintil, "data/iva_quintil.csv", row.names = FALSE)
cat("iva_quintil.csv exportado\n")
