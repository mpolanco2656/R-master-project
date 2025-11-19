library(tidyverse)

# =====================================================
# CARGAR DATOS COMPILADOS
# =====================================================
compilado_total <- read_csv("compilado_total_2008_2022.csv", show_col_types = FALSE)

message("\n✅ Datos cargados:")
message("   Dimensiones: ", nrow(compilado_total), " observaciones × ", ncol(compilado_total), " variables")
message("   Años: ", paste(unique(compilado_total$anio), collapse = ", "))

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
# 1. ESTADÍSTICAS POR AÑO (sin moda de seguro)
# =====================================================
message("\n", strrep("═", 60))
message("CALCULANDO ESTADÍSTICAS POR AÑO")
message(strrep("═", 60))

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

message("\n✅ Estadísticas por año calculadas")
print(estadisticas_por_anio)

# Guardar
write_csv(estadisticas_por_anio, "estadisticas_por_anio.csv")
message("✅ Guardado: estadisticas_por_anio.csv")

# =====================================================
# 2. COBERTURA MÉDICA: CANTIDAD DE HOGARES POR TIPO DE SEGURO Y AÑO
# =====================================================
message("\n", strrep("═", 60))
message("COBERTURA MÉDICA POR TIPO DE SEGURO Y AÑO")
message(strrep("═", 60))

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

message("\n✅ Cobertura médica calculada")
print(cobertura_medica)

# Guardar
write_csv(cobertura_medica, "cobertura_medica_por_anio.csv")
message("✅ Guardado: cobertura_medica_por_anio.csv")

# =====================================================
# 3. COBERTURA MÉDICA CON PROPORCIONES
# =====================================================
message("\n", strrep("═", 60))
message("COBERTURA MÉDICA CON PROPORCIONES (%)")
message(strrep("═", 60))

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

message("\n✅ Cobertura con proporciones calculada")
print(cobertura_proporciones)

# Guardar
write_csv(cobertura_proporciones, "cobertura_medica_proporciones.csv")
message("✅ Guardado: cobertura_medica_proporciones.csv")

# =====================================================
# 4. ESTADÍSTICAS POR TIPO DE SEGURO Y AÑO
# =====================================================
message("\n", strrep("═", 60))
message("ESTADÍSTICAS POR SEGURO Y AÑO")
message(strrep("═", 60))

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

message("\n✅ Estadísticas por seguro y año calculadas")
print(resumen_seguro_anio)

# Guardar
write_csv(resumen_seguro_anio, "resumen_seguro_por_anio.csv")
message("✅ Guardado: resumen_seguro_por_anio.csv")

# =====================================================
# 5. ESTADÍSTICAS POR TIPO DE SEGURO (AGREGADO)
# =====================================================
message("\n", strrep("═", 60))
message("ESTADÍSTICAS AGREGADAS POR TIPO DE SEGURO (TODOS LOS AÑOS)")
message(strrep("═", 60))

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

message("\n✅ Estadísticas agregadas calculadas")
print(resumen_seguro_total)

# Guardar
write_csv(resumen_seguro_total, "resumen_seguro_total.csv")
message("✅ Guardado: resumen_seguro_total.csv")

# =====================================================
# 6. EVOLUCIÓN TEMPORAL DEL GASTO (para visualización)
# =====================================================
message("\n", strrep("═", 60))
message("EVOLUCIÓN TEMPORAL DEL GASTO POR SEGURO")
message(strrep("═", 60))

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

message("\n✅ Evolución temporal calculada")
print(evolucion_temporal %>% head(20))

# Guardar
write_csv(evolucion_temporal, "evolucion_temporal_gasto.csv")
message("✅ Guardado: evolucion_temporal_gasto.csv")

# =====================================================
# RESUMEN FINAL
# =====================================================
message("\n", strrep("█", 60))
message("█  PROCESAMIENTO COMPLETADO                              █")
message(strrep("█", 60))

message("\n Archivos generados:")
message("   1. estadisticas_por_anio.csv          - Estadísticas por año (sin seguro)")
message("   2. cobertura_medica_por_anio.csv      - Conteos de hogares por seguro")
message("   3. cobertura_medica_proporciones.csv  - Idem con proporciones %")
message("   4. resumen_seguro_por_anio.csv        - Por seguro y año (gasto/ingreso)")
message("   5. resumen_seguro_total.csv           - Agregado por seguro")
message("   6. evolucion_temporal_gasto.csv       - Series temporales")

message("\n Resumen de datos:")
message("   Total observaciones: ", nrow(compilado_total))
message("   Años cubiertos: ", paste(unique(compilado_total$anio), collapse = ", "))
message("   Tipos de seguro: ", paste(unique(compilado_total$tipo_seguro), collapse = ", "))