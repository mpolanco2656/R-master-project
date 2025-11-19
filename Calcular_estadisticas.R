library(tidyverse)

# =====================================================
# CARGAR DATOS COMPILADOS
# =====================================================
compilado_total <- read_csv("compilado_total_2008_2022.csv", show_col_types = FALSE)

# =====================================================
# FUNCIÓN AUXILIAR: CALCULAR MODA
# =====================================================
calcular_moda_num <- function(x) {
  x_clean <- x[!is.na(x)]
  if (length(x_clean) == 0) return(NA)
  uniq_vals <- unique(x_clean)
  tab_vals <- tabulate(match(x_clean, uniq_vals))
  uniq_vals[which.max(tab_vals)]
}

# =====================================================
# 1. ESTADÍSTICAS POR AÑO
# =====================================================
estadisticas_por_anio <- compilado_total %>%
  group_by(anio) %>%
  summarise(
    n_hogares = n(),
    
    # Gasto en salud
    salud_media = round(mean(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_mediana = round(median(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_moda = round(calcular_moda_num(gasto_salud_adulto_equiv), 2),
    salud_sd = round(sd(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_min = round(min(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_max = round(max(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    
    # Gasto en medicamentos
    med_media = round(mean(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_mediana = round(median(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_moda = round(calcular_moda_num(gasto_medicamentos_adulto_equiv), 2),
    med_sd = round(sd(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_min = round(min(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_max = round(max(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    
    # Gasto en alimentos
    alim_media = round(mean(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    alim_mediana = round(median(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    alim_moda = round(calcular_moda_num(gasto_alimentos_adulto_equiv), 2),
    alim_sd = round(sd(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    
    # Ingreso
    ing_media = round(mean(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_mediana = round(median(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_moda = round(calcular_moda_num(ingreso_adulto_equiv), 2),
    ing_sd = round(sd(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_min = round(min(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_max = round(max(ingreso_adulto_equiv, na.rm = TRUE), 2),
    
    prop_asegurado = round(mean(asegurado, na.rm = TRUE), 2),
    
    .groups = 'drop'
  )

write_csv(estadisticas_por_anio, "estadisticas_por_anio.csv")

# =====================================================
# 2. COBERTURA MÉDICA POR TIPO DE SEGURO Y AÑO
# =====================================================
cobertura_medica <- compilado_total %>%
  group_by(anio, tipo_seguro) %>%
  summarise(
    cantidad = n(),
    .groups = 'drop'
  ) %>%
  pivot_wider(
    names_from = tipo_seguro,
    values_from = cantidad,
    values_fill = 0
  ) %>%
  arrange(anio)

write_csv(cobertura_medica, "cobertura_medica_por_anio.csv")

# =====================================================
# 3. COBERTURA MÉDICA CON PROPORCIONES (%)
# =====================================================
cobertura_proporciones <- compilado_total %>%
  group_by(anio, tipo_seguro) %>%
  summarise(
    cantidad = n(),
    .groups = 'drop'
  ) %>%
  group_by(anio) %>%
  mutate(
    porcentaje = round(cantidad / sum(cantidad) * 100, 1)
  ) %>%
  ungroup() %>%
  pivot_wider(
    names_from = tipo_seguro,
    values_from = c(cantidad, porcentaje),
    names_glue = "{tipo_seguro}_{.value}"
  ) %>%
  arrange(anio)

write_csv(cobertura_proporciones, "cobertura_medica_proporciones.csv")

# =====================================================
# 4. ESTADÍSTICAS POR TIPO DE SEGURO Y AÑO
# =====================================================
resumen_seguro_anio <- compilado_total %>%
  group_by(anio, tipo_seguro) %>%
  summarise(
    n_hogares = n(),
    
    salud_media = round(mean(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_mediana = round(median(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    
    med_media = round(mean(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_mediana = round(median(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    
    alim_media = round(mean(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    alim_mediana = round(median(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    
    ing_media = round(mean(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_mediana = round(median(ingreso_adulto_equiv, na.rm = TRUE), 2),
    
    .groups = 'drop'
  ) %>%
  arrange(anio, desc(n_hogares))

write_csv(resumen_seguro_anio, "resumen_seguro_por_anio.csv")

# =====================================================
# 5. ESTADÍSTICAS AGREGADAS POR TIPO DE SEGURO
# =====================================================
resumen_seguro_total <- compilado_total %>%
  group_by(tipo_seguro) %>%
  summarise(
    n_hogares = n(),
    prop_total = round(n() / nrow(compilado_total) * 100, 1),
    
    salud_media = round(mean(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_sd = round(sd(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    salud_mediana = round(median(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    
    med_media = round(mean(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    med_sd = round(sd(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    
    alim_media = round(mean(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    alim_sd = round(sd(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    
    ing_media = round(mean(ingreso_adulto_equiv, na.rm = TRUE), 2),
    ing_sd = round(sd(ingreso_adulto_equiv, na.rm = TRUE), 2),
    
    .groups = 'drop'
  ) %>%
  arrange(desc(n_hogares))

write_csv(resumen_seguro_total, "resumen_seguro_total.csv")

# =====================================================
# 6. EVOLUCIÓN TEMPORAL DEL GASTO
# =====================================================
evolucion_temporal <- compilado_total %>%
  group_by(anio, tipo_seguro) %>%
  summarise(
    n_hogares = n(),
    gasto_salud_media = round(mean(gasto_salud_adulto_equiv, na.rm = TRUE), 2),
    gasto_med_media = round(mean(gasto_medicamentos_adulto_equiv, na.rm = TRUE), 2),
    gasto_alim_media = round(mean(gasto_alimentos_adulto_equiv, na.rm = TRUE), 2),
    ingreso_media = round(mean(ingreso_adulto_equiv, na.rm = TRUE), 2),
    .groups = 'drop'
  )

write_csv(evolucion_temporal, "evolucion_temporal_gasto.csv")