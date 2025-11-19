library(tidyverse)
library(readxl)

base_path <- "C:/Users/claud/OneDrive/Desktop/3 semestre/seminario/MORTALIDAD_IRVING/ENIGH"
setwd(base_path)

# =====================================================
# FUNCIÓN AUXILIAR: DETECTAR VARIABLES DE SEGURO
# =====================================================
detectar_vars_seguro <- function(df, anio) {
  # Función que busca variables de seguro independientemente del formato (inst_1, inst1, INST_1, etc.)
  
  nombres <- tolower(names(df))
  
  # Patrones posibles: inst_1, inst1, inst01, etc.
  vars_seguro <- list(
    imss = grep("^inst[_]?1$|^inst[_]?01$", nombres, value = TRUE)[1],
    issste = grep("^inst[_]?2$|^inst[_]?02$", nombres, value = TRUE)[1],
    pemex = grep("^inst[_]?4$|^inst[_]?04$", nombres, value = TRUE)[1],
    privado = grep("^inst[_]?6$|^inst[_]?06$", nombres, value = TRUE)[1],
    segpop = grep("^segpop$", nombres, value = TRUE)[1],
    insabi = grep("^insabi$", nombres, value = TRUE)[1]
  )
  
  # Convertir a nombres originales (mayúsculas)
  vars_seguro <- lapply(vars_seguro, function(x) {
    if (is.na(x)) return(NA)
    names(df)[match(tolower(x), tolower(names(df)))]
  })
  
  return(vars_seguro)
}

# =====================================================
# FUNCIÓN PRINCIPAL: PROCESAR UN AÑO DE ENIGH
# =====================================================
procesar_enigh <- function(anio, base_path) {
  path <- file.path(base_path, paste0("enigh_", anio))
  
  if (!dir.exists(path)) {
    warning("No existe carpeta para ", anio)
    return(NULL)
  }
  
  archivos <- list.files(path, full.names = TRUE)
  
  # --- Intentar leer archivos según su nombre ---
  leer_csv_seguro <- function(patron) {
    archivo <- archivos[str_detect(tolower(archivos), patron)][1]
    if (is.na(archivo)) return(NULL)
    tryCatch(read_csv(archivo, show_col_types = FALSE), error = function(e) NULL)
  }
  
  concentrado <- leer_csv_seguro("concentrado")
  poblacion   <- leer_csv_seguro("poblacion")
  gastos      <- leer_csv_seguro("gasto")
  hogares     <- leer_csv_seguro("hogar")
  
  if (all(sapply(list(concentrado, poblacion, gastos, hogares), is.null))) {
    return(NULL)
  }
  
  # Convertir nombres a minúsculas
  tolower_names <- function(df) { 
    if (is.null(df)) return(NULL)
    names(df) <- tolower(names(df))
    df 
  }
  
  poblacion <- tolower_names(poblacion)
  gastos <- tolower_names(gastos)
  concentrado <- tolower_names(concentrado)
  hogares <- tolower_names(hogares)
  
  # =====================================================
  # 1. CATALOGO ALIMENTOS
  # =====================================================
  catalogo_alimentos <- read_excel("alimento_Enigh.xlsx") %>%
    select(clave, nombre, nova, etiqueta) %>%
    rename(nombre_alimento = nombre, categoria_nova = nova, categoria_texto = etiqueta)
  
  # =====================================================
  # 2. ADULTOS EQUIVALENTES
  # =====================================================
  adultos_equiv <- poblacion %>%
    group_by(folioviv, foliohog) %>%
    summarise(
      n_personas = n(),
      n_adultos = sum(edad > 13, na.rm = TRUE),
      n_menores = sum(edad <= 13, na.rm = TRUE),
      adultos_equivalentes = 1 + (max(0, n_adultos - 1)) * 0.7 + n_menores * 0.5,
      .groups = 'drop'
    )
  
  # =====================================================
  # 3. DEMOGRAFÍA
  # =====================================================
  demografia <- poblacion %>%
    group_by(folioviv, foliohog) %>%
    summarise(
      edad_promedio = mean(edad, na.rm = TRUE),
      edad_jefe = edad[parentesco == 1][1],
      sexo_jefe = sexo[parentesco == 1][1],
      .groups = 'drop'
    )
  
  # =====================================================
  # 4. SEGURO MÉDICO - CON DETECCIÓN ROBUSTA
  # =====================================================
  vars_seg <- detectar_vars_seguro(poblacion, anio)

  seguro <- poblacion %>%
    mutate(
      tiene_imss = if (!is.na(vars_seg$imss)) {
        get(vars_seg$imss) %in% c(1, "01", "1")
      } else {
        FALSE
      },
      tiene_issste = if (!is.na(vars_seg$issste)) {
        get(vars_seg$issste) %in% c(2, "02", "2")
      } else {
        FALSE
      },
      tiene_pemex = if (!is.na(vars_seg$pemex)) {
        get(vars_seg$pemex) %in% c(4, "04", "4")
      } else {
        FALSE
      },
      tiene_privado = if (!is.na(vars_seg$privado)) {
        get(vars_seg$privado) %in% c(6, "06", "6")
      } else {
        FALSE
      },
      tiene_segpop = if (!is.na(vars_seg$segpop)) {
        get(vars_seg$segpop) == 1
      } else {
        FALSE
      },
      tiene_insabi = if (anio >= 2020 & !is.na(vars_seg$insabi)) {
        get(vars_seg$insabi) == 1
      } else {
        FALSE
      }
    ) %>%
    group_by(folioviv, foliohog) %>%
    summarise(
      tiene_imss = any(tiene_imss, na.rm = TRUE),
      tiene_issste = any(tiene_issste, na.rm = TRUE),
      tiene_pemex = any(tiene_pemex, na.rm = TRUE),
      tiene_privado = any(tiene_privado, na.rm = TRUE),
      tiene_segpop = any(tiene_segpop, na.rm = TRUE),
      tiene_insabi = any(tiene_insabi, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(
      tipo_seguro = case_when(
        tiene_imss ~ "IMSS",
        tiene_issste ~ "ISSSTE",
        tiene_pemex ~ "PEMEX",
        tiene_segpop & anio < 2020 ~ "Seguro Popular",
        tiene_insabi & anio >= 2020 ~ "INSABI",
        tiene_privado ~ "Privado",
        TRUE ~ "Sin seguro"
      ),
      asegurado = tipo_seguro != "Sin seguro"
    ) %>%
    select(folioviv, foliohog, tipo_seguro, asegurado)
  
  # =====================================================
  # 5. GASTOS
  # =====================================================
  if (!is.null(gastos)) {
    gastos <- gastos %>%
      mutate(clave = as.character(clave))
    
    gasto_alimentos_total <- gastos %>%
      filter(substr(toupper(clave), 1, 1) == "A", toupper(clave) <= "A238") %>%
      group_by(folioviv, foliohog) %>%
      summarise(
        gasto_alimentos_mensual = sum(gasto_tri, na.rm = TRUE) / 3,
        .groups = 'drop'
      )
    
    gastos_salud <- gastos %>%
      filter(substr(toupper(clave), 1, 1) == "J") %>%
      filter(!toupper(clave) %in% c("J041", "J042", "J043")) %>%
      group_by(folioviv, foliohog) %>%
      summarise(gasto_salud_mensual = sum(gasto_tri, na.rm = TRUE) / 3, .groups = 'drop')
    
    gastos_medicamentos <- gastos %>%
      filter(toupper(clave) %in% c("J001", "J002", "J003", "J018", "J020", "J024")) %>%
      group_by(folioviv, foliohog) %>%
      summarise(gasto_medicamentos_mensual = sum(gasto_tri, na.rm = TRUE) / 3, .groups = 'drop')
  } else {
    gasto_alimentos_total <- tibble(folioviv = character(), foliohog = character(), gasto_alimentos_mensual = numeric())
    gastos_salud <- tibble(folioviv = character(), foliohog = character(), gasto_salud_mensual = numeric())
    gastos_medicamentos <- tibble(folioviv = character(), foliohog = character(), gasto_medicamentos_mensual = numeric())
  }
  
  # =====================================================
  # 6. INGRESOS
  # =====================================================
  if (!is.null(concentrado)) {
    ingresos <- concentrado %>%
      select(folioviv, foliohog, ing_cor, gasto_mon) %>%
      mutate(
        ingreso_mensual = ing_cor / 3,
        gasto_total_mensual = gasto_mon / 3
      )
  } else {
    ingresos <- tibble(folioviv = character(), foliohog = character(), ingreso_mensual = numeric(), gasto_total_mensual = numeric())
  }
  
  # =====================================================
  # 7. UNIR TODO
  # =====================================================
  compilado <- adultos_equiv %>%
    left_join(demografia, by = c("folioviv", "foliohog")) %>%
    left_join(seguro, by = c("folioviv", "foliohog")) %>%
    left_join(gasto_alimentos_total, by = c("folioviv", "foliohog")) %>%
    left_join(gastos_salud, by = c("folioviv", "foliohog")) %>%
    left_join(gastos_medicamentos, by = c("folioviv", "foliohog")) %>%
    left_join(ingresos, by = c("folioviv", "foliohog")) %>%
    mutate(
      anio = anio,
      across(starts_with("gasto_"), ~replace_na(.x, 0)),
      gasto_alimentos_adulto_equiv = gasto_alimentos_mensual / adultos_equivalentes,
      gasto_salud_adulto_equiv = gasto_salud_mensual / adultos_equivalentes,
      gasto_medicamentos_adulto_equiv = gasto_medicamentos_mensual / adultos_equivalentes,
      ingreso_adulto_equiv = ingreso_mensual / adultos_equivalentes
    ) %>%
    select(anio, everything())

  return(compilado)
}
# =====================================================
# PROCESAMIENTO MULTIANUAL
# =====================================================
anios_serie <- c(2008, 2010, 2012, 2014, 2016, 2018, 2020, 2022)

compilado_total <- map_dfr(anios_serie, function(a) {
  resultado <- procesar_enigh(a, base_path)
  if (is.null(resultado)) return(tibble())
  return(resultado)
})

# Guardar datos compilados
write_csv(compilado_total, "compilado_total_2008_2022.csv")

