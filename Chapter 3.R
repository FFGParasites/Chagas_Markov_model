ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"

archivos_necesarios_markov <- c(
  "data_chagas_costos_directos_imputados.rds",
  "tabla_costos_por_perfil.rds",
  "tabla_final_agregada_costos_chagas.rds",
  "resumen_mortalidad_general.rds",
  "tabla_programatica_resultados_revisada.rds",
  "escenario_busqueda_activa_focalizada.rds",
  "yld_anual_exacta_burden.rds"
)

validacion_archivos <- data.frame(
  archivo = archivos_necesarios_markov,
  existe = file.exists(file.path(ruta_salida, archivos_necesarios_markov))
)

print(validacion_archivos)

# ============================================================
# 15_estructura_parametros_markov_chagas.R
# Capítulo 3
# Modelo Markov Chagas Chile
# Estructura, estados, estrategias, mortalidad Chagas y otras causas
# Versión modificada con D1 y D2
# ============================================================

library(dplyr)
library(tibble)
library(stringr)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"

ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

if (!dir.exists(ruta_markov)) {
  dir.create(ruta_markov)
}

# ------------------------------------------------------------
# 2. Función auxiliar para cargar RDS
# ------------------------------------------------------------

leer_rds <- function(nombre_archivo) {
  ruta <- file.path(ruta_salida, nombre_archivo)
  if (file.exists(ruta)) {
    readRDS(ruta)
  } else {
    warning(paste("No se encontró:", nombre_archivo))
    NULL
  }
}

# ------------------------------------------------------------
# 3. Cargar insumos del objetivo 2
# ------------------------------------------------------------

data_directos <- leer_rds("data_chagas_costos_directos_imputados.rds")
tabla_perfil <- leer_rds("tabla_costos_por_perfil.rds")
tabla_final_agregada <- leer_rds("tabla_final_agregada_costos_chagas.rds")
resumen_mortalidad_general <- leer_rds("resumen_mortalidad_general.rds")
tabla_programatica <- leer_rds("tabla_programatica_resultados_revisada.rds")
escenario_busqueda_activa <- leer_rds("escenario_busqueda_activa_focalizada.rds")
yld_anual_exacta <- leer_rds("yld_anual_exacta_burden.rds")

if (is.null(data_directos)) {
  stop("Falta data_chagas_costos_directos_imputados.rds.")
}

if (is.null(tabla_perfil)) {
  stop("Falta tabla_costos_por_perfil.rds.")
}

if (is.null(tabla_final_agregada)) {
  stop("Falta tabla_final_agregada_costos_chagas.rds.")
}

# ------------------------------------------------------------
# 4. Validación inicial de mortalidad
# ------------------------------------------------------------

columnas_mortalidad_necesarias <- c(
  "muerte_chagas",
  "muerte_otras",
  "fecha_def_df",
  "fecha_fallecimiento",
  "fecha_muerte_final"
)

faltan_columnas_mortalidad <- columnas_mortalidad_necesarias[
  !columnas_mortalidad_necesarias %in% names(data_directos)
]

if (length(faltan_columnas_mortalidad) > 0) {
  warning("Faltan estas columnas de mortalidad: ",
          paste(faltan_columnas_mortalidad, collapse = ", "))
}

validacion_mortalidad_base <- data_directos %>%
  summarise(
    n_total = n(),
    muertes_chagas = sum(muerte_chagas, na.rm = TRUE),
    muertes_otras = sum(muerte_otras, na.rm = TRUE),
    muertes_totales = sum(muerte_chagas | muerte_otras, na.rm = TRUE),
    vivos_estimados = sum(!(muerte_chagas | muerte_otras), na.rm = TRUE),
    con_fecha_def_df = sum(!is.na(fecha_def_df)),
    con_fecha_fallecimiento = sum(!is.na(fecha_fallecimiento)),
    con_fecha_muerte_final = sum(!is.na(fecha_muerte_final)),
    ambos_chagas_y_otras = sum(muerte_chagas & muerte_otras, na.rm = TRUE)
  )

if (validacion_mortalidad_base$ambos_chagas_y_otras > 0) {
  warning("Hay personas clasificadas simultáneamente como muerte Chagas y muerte otras. Revisar antes de avanzar.")
}

# ------------------------------------------------------------
# 5. Parámetros económicos generales
# ------------------------------------------------------------

tipo_cambio_clp_por_usd <- 950  # provisional; reemplazar por promedio anual dólar observado definitivo
productividad_anual_clp <- 6641529

costo_social_total_base <- tabla_final_agregada %>%
  filter(indicador == "Costo social total caso base") %>%
  pull(costo_clp)

costo_directo_sistema_base <- tabla_final_agregada %>%
  filter(indicador == "Costo directo sanitario total") %>%
  pull(costo_clp)

costo_indirecto_total_base <- tabla_final_agregada %>%
  filter(indicador == "Costo indirecto total") %>%
  pull(costo_clp)

# ------------------------------------------------------------
# 6. Definir estados Markov
# ------------------------------------------------------------
# D1 y D2 son absorbentes.
# S3 se define como estado severo amplio, no exclusivamente cardíaco.
# Aguda y congénita quedan fuera del Markov adulto crónico principal.

estados_markov <- tibble(
  estado_id = c("S1", "S2", "S3", "S4", "S5", "D1", "D2"),
  estado = c(
    "Crónica indeterminada/asintomática",
    "Cardíaca no severa",
    "Crónica severa/complicada u hospitalizada",
    "Digestiva",
    "Mixta/otros órganos",
    "Muerte asociada a Chagas",
    "Muerte por otras causas"
  ),
  tipo_estado = c(
    "Vivo",
    "Vivo",
    "Vivo",
    "Vivo",
    "Vivo",
    "Absorbente",
    "Absorbente"
  ),
  descripcion_operacional = c(
    "Persona infectada crónica sin evidencia basal de compromiso orgánico mayor",
    "Compromiso cardíaco crónico sin evento severo u hospitalario en el ciclo",
    "Compromiso crónico avanzado, complicación clínica severa o evento hospitalario asociado",
    "Compromiso digestivo crónico compatible con Chagas",
    "Compromiso mixto, otros órganos o perfil no especificado con probable carga clínica",
    "Defunción atribuible o compatible con enfermedad de Chagas",
    "Defunción por causas no atribuibles a Chagas"
  ),
  incluido_modelo_base = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
)

# ------------------------------------------------------------
# 7. Costos anuales por estado
# ------------------------------------------------------------

costo_anual_indeterminado <- 42930
costo_anual_cardiaco <- 236240
costo_anual_digestivo <- 104310
costo_anual_mixto <- costo_anual_cardiaco + costo_anual_digestivo

# Costo hospitalario promedio por episodio observado
if (all(c("costo_hospitalario_observado_clp", "n_hosp") %in% names(data_directos))) {
  
  costo_hosp_promedio_episodio <- sum(data_directos$costo_hospitalario_observado_clp, na.rm = TRUE) /
    sum(data_directos$n_hosp, na.rm = TRUE)
  
} else {
  
  costo_hosp_promedio_episodio <- 60379740 / 685
}

# S3 = estado severo/complicado/hospitalizado.
# Se aproxima como costo cardíaco anual + costo promedio de evento hospitalario observado.
costo_anual_severo_hospitalizado <- costo_anual_cardiaco + costo_hosp_promedio_episodio

# Pesos de discapacidad iniciales
# Estos provienen de la lógica del burden y deberán quedar documentados.
dw_indeterminado <- 0.000
dw_cardiaco_no_severo <- 0.072
dw_severo_hospitalizado <- 0.179
dw_digestivo <- 0.063
dw_mixto <- (0.7 * dw_cardiaco_no_severo) + (0.3 * dw_digestivo)

costos_estado_markov <- tibble(
  estado_id = c("S1", "S2", "S3", "S4", "S5", "D1", "D2"),
  estado = c(
    "Crónica indeterminada/asintomática",
    "Cardíaca no severa",
    "Crónica severa/complicada u hospitalizada",
    "Digestiva",
    "Mixta/otros órganos",
    "Muerte asociada a Chagas",
    "Muerte por otras causas"
  ),
  costo_directo_anual_clp = c(
    costo_anual_indeterminado,
    costo_anual_cardiaco,
    costo_anual_severo_hospitalizado,
    costo_anual_digestivo,
    costo_anual_mixto,
    0,
    0
  ),
  disability_weight = c(
    dw_indeterminado,
    dw_cardiaco_no_severo,
    dw_severo_hospitalizado,
    dw_digestivo,
    dw_mixto,
    0,
    0
  )
) %>%
  mutate(
    costo_discapacidad_anual_clp =
      disability_weight * productividad_anual_clp,
    
    costo_social_anual_clp =
      costo_directo_anual_clp + costo_discapacidad_anual_clp,
    
    costo_directo_anual_usd =
      costo_directo_anual_clp / tipo_cambio_clp_por_usd,
    
    costo_social_anual_usd =
      costo_social_anual_clp / tipo_cambio_clp_por_usd
  )

# ------------------------------------------------------------
# 8. Costos de eventos
# ------------------------------------------------------------

if (!is.null(resumen_mortalidad_general) &&
    "costo_promedio_por_muerte_chagas" %in% names(resumen_mortalidad_general)) {
  
  costo_muerte_chagas_promedio <- resumen_mortalidad_general %>%
    pull(costo_promedio_por_muerte_chagas) %>%
    first()
  
} else {
  
  costo_muerte_chagas_promedio <- 7508834
}

costos_eventos_markov <- tibble(
  evento = c(
    "Hospitalización promedio observada",
    "Muerte prematura promedio por Chagas"
  ),
  costo_clp = c(
    costo_hosp_promedio_episodio,
    costo_muerte_chagas_promedio
  ),
  costo_usd = costo_clp / tipo_cambio_clp_por_usd,
  fuente = c(
    "Objetivo 2: costo hospitalario observado / número de episodios",
    "Objetivo 2: costo mortalidad Chagas / muertes Chagas"
  )
)

# ------------------------------------------------------------
# 9. Distribución inicial observada por estado
# ------------------------------------------------------------
# Se usa perfil basal para el Markov adulto crónico.
# Aguda y congénita se excluyen del modelo base y quedan para submódulo.

distribucion_inicial_markov <- tabla_perfil %>%
  mutate(
    estado_id = case_when(
      estrato == "Indeterminada/asintomática" ~ "S1",
      estrato == "Cardíaca" ~ "S2",
      estrato == "Digestiva" ~ "S4",
      estrato == "Otros órganos/no especificada" ~ "S5",
      estrato == "Chagas no especificado" ~ "S1",
      TRUE ~ NA_character_
    ),
    incluir_modelo_adulto_cronico = !is.na(estado_id)
  ) %>%
  group_by(estado_id, incluir_modelo_adulto_cronico) %>%
  summarise(
    n = sum(n, na.rm = TRUE),
    persona_anios = sum(persona_anios, na.rm = TRUE),
    muertes_chagas = sum(muertes_chagas, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(incluir_modelo_adulto_cronico) %>%
  left_join(estados_markov %>% select(estado_id, estado), by = "estado_id") %>%
  mutate(
    proporcion_inicial = n / sum(n, na.rm = TRUE)
  ) %>%
  arrange(estado_id)

perfiles_excluidos_modelo_base <- tabla_perfil %>%
  mutate(
    estado_id = case_when(
      estrato == "Indeterminada/asintomática" ~ "S1",
      estrato == "Cardíaca" ~ "S2",
      estrato == "Digestiva" ~ "S4",
      estrato == "Otros órganos/no especificada" ~ "S5",
      estrato == "Chagas no especificado" ~ "S1",
      TRUE ~ NA_character_
    ),
    razon = case_when(
      estrato %in% c("Aguda no cardíaca", "Congénita/neonatal") ~
        "No incluido en Markov adulto crónico base; queda para submódulo programático/prenatal",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(is.na(estado_id)) %>%
  select(estrato, n, persona_anios, razon)

# ------------------------------------------------------------
# 10. Mortalidad anual por Chagas observada por estado
# ------------------------------------------------------------
# D1: muerte asociada a Chagas.
# Se estima desde tabla_perfil, que ya está validada contra el objetivo 2.
# p = 1 - exp(-tasa)

mortalidad_chagas_estado <- tabla_perfil %>%
  mutate(
    estado_id = case_when(
      estrato == "Indeterminada/asintomática" ~ "S1",
      estrato == "Cardíaca" ~ "S2",
      estrato == "Digestiva" ~ "S4",
      estrato == "Otros órganos/no especificada" ~ "S5",
      estrato == "Chagas no especificado" ~ "S1",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(estado_id)) %>%
  group_by(estado_id) %>%
  summarise(
    muertes_chagas = sum(muertes_chagas, na.rm = TRUE),
    persona_anios = sum(persona_anios, na.rm = TRUE),
    tasa_muerte_chagas_anual = muertes_chagas / persona_anios,
    p_muerte_chagas_anual = 1 - exp(-tasa_muerte_chagas_anual),
    .groups = "drop"
  ) %>%
  left_join(estados_markov %>% select(estado_id, estado), by = "estado_id") %>%
  arrange(estado_id)

# ------------------------------------------------------------
# 11. Mortalidad anual por otras causas observada por estado
# ------------------------------------------------------------
# D2: muerte por causas no atribuibles a Chagas.
# Se estima desde la cohorte observada usando muerte_otras.
# p = 1 - exp(-tasa)

mortalidad_otras_estado <- data_directos %>%
  mutate(
    estado_id = case_when(
      perfil_basal == "Indeterminada/asintomática" ~ "S1",
      perfil_basal == "Cardíaca" ~ "S2",
      perfil_basal == "Digestiva" ~ "S4",
      perfil_basal == "Otros órganos/no especificada" ~ "S5",
      perfil_basal == "Chagas no especificado" ~ "S1",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(estado_id)) %>%
  group_by(estado_id) %>%
  summarise(
    muertes_otras = sum(muerte_otras, na.rm = TRUE),
    persona_anios = sum(anios_observados, na.rm = TRUE),
    tasa_muerte_otras_anual = muertes_otras / persona_anios,
    p_muerte_otras_anual = 1 - exp(-tasa_muerte_otras_anual),
    .groups = "drop"
  ) %>%
  left_join(estados_markov %>% select(estado_id, estado), by = "estado_id") %>%
  arrange(estado_id)

# ------------------------------------------------------------
# 12. Extraer probabilidades de muerte por estado
# ------------------------------------------------------------

extraer_prob <- function(tabla, estado, columna) {
  valor <- tabla %>%
    filter(estado_id == estado) %>%
    pull({{ columna }})
  
  if (length(valor) == 0 || is.na(valor)) {
    return(0)
  } else {
    return(valor)
  }
}

p_muerte_S1 <- mortalidad_chagas_estado %>%
  filter(estado_id == "S1") %>%
  pull(p_muerte_chagas_anual)

p_muerte_S2 <- mortalidad_chagas_estado %>%
  filter(estado_id == "S2") %>%
  pull(p_muerte_chagas_anual)

p_muerte_S4 <- mortalidad_chagas_estado %>%
  filter(estado_id == "S4") %>%
  pull(p_muerte_chagas_anual)

p_muerte_S5 <- mortalidad_chagas_estado %>%
  filter(estado_id == "S5") %>%
  pull(p_muerte_chagas_anual)

p_otras_S1 <- mortalidad_otras_estado %>%
  filter(estado_id == "S1") %>%
  pull(p_muerte_otras_anual)

p_otras_S2 <- mortalidad_otras_estado %>%
  filter(estado_id == "S2") %>%
  pull(p_muerte_otras_anual)

p_otras_S4 <- mortalidad_otras_estado %>%
  filter(estado_id == "S4") %>%
  pull(p_muerte_otras_anual)

p_otras_S5 <- mortalidad_otras_estado %>%
  filter(estado_id == "S5") %>%
  pull(p_muerte_otras_anual)

p_muerte_S1 <- ifelse(length(p_muerte_S1) == 0, 0, p_muerte_S1)
p_muerte_S2 <- ifelse(length(p_muerte_S2) == 0, 0, p_muerte_S2)
p_muerte_S4 <- ifelse(length(p_muerte_S4) == 0, 0, p_muerte_S4)
p_muerte_S5 <- ifelse(length(p_muerte_S5) == 0, 0, p_muerte_S5)

p_otras_S1 <- ifelse(length(p_otras_S1) == 0, 0, p_otras_S1)
p_otras_S2 <- ifelse(length(p_otras_S2) == 0, 0, p_otras_S2)
p_otras_S4 <- ifelse(length(p_otras_S4) == 0, 0, p_otras_S4)
p_otras_S5 <- ifelse(length(p_otras_S5) == 0, 0, p_otras_S5)

# Para S3 no existe estado observado basal.
# Como aproximación inicial, se asigna mortalidad por otras causas igual a S2.
p_otras_S3 <- p_otras_S2

# ------------------------------------------------------------
# 13. Parámetros de transición base
# ------------------------------------------------------------
# Los parámetros de progresión clínica son iniciales.
# Las muertes D1 y D2 vienen desde la cohorte observada cuando es posible.

parametros_transicion_markov <- tibble(
  parametro = c(
    "p_S1_S2",
    "p_S1_S4",
    "p_S2_S3",
    "p_S3_D1",
    "p_S4_S5",
    "p_S5_S3",
    "p_S1_D1",
    "p_S2_D1",
    "p_S4_D1",
    "p_S5_D1",
    "p_S1_D2",
    "p_S2_D2",
    "p_S3_D2",
    "p_S4_D2",
    "p_S5_D2"
  ),
  desde = c(
    "S1", "S1", "S2", "S3", "S4", "S5",
    "S1", "S2", "S4", "S5",
    "S1", "S2", "S3", "S4", "S5"
  ),
  hacia = c(
    "S2", "S4", "S3", "D1", "S5", "S3",
    "D1", "D1", "D1", "D1",
    "D2", "D2", "D2", "D2", "D2"
  ),
  valor_base = c(
    0.015,
    0.003,
    0.030,
    0.050,
    0.010,
    0.015,
    p_muerte_S1,
    p_muerte_S2,
    p_muerte_S4,
    p_muerte_S5,
    p_otras_S1,
    p_otras_S2,
    p_otras_S3,
    p_otras_S4,
    p_otras_S5
  ),
  valor_bajo = c(
    0.010,
    0.001,
    0.015,
    0.025,
    0.005,
    0.005,
    NA, NA, NA, NA,
    NA, NA, NA, NA, NA
  ),
  valor_alto = c(
    0.020,
    0.006,
    0.060,
    0.100,
    0.020,
    0.030,
    NA, NA, NA, NA,
    NA, NA, NA, NA, NA
  ),
  fuente_estado = c(
    "Literatura/proyecto: progresión cardíaca 1-2% anual",
    "Literatura pendiente: progresión digestiva",
    "Supuesto inicial: progresión cardíaca a estado severo/hospitalizado",
    "Supuesto inicial: mortalidad por Chagas en estado severo",
    "Supuesto inicial: progresión digestiva a mixta",
    "Supuesto inicial: progresión mixta/otros a severidad",
    "Cohorte objetivo 2: mortalidad Chagas observada por perfil",
    "Cohorte objetivo 2: mortalidad Chagas observada por perfil",
    "Cohorte objetivo 2: mortalidad Chagas observada por perfil",
    "Cohorte objetivo 2: mortalidad Chagas observada por perfil",
    "Cohorte objetivo 2: muerte por otras causas observada por perfil",
    "Cohorte objetivo 2: muerte por otras causas observada por perfil",
    "Aproximación inicial: se usa mortalidad por otras causas de S2",
    "Cohorte objetivo 2: muerte por otras causas observada por perfil",
    "Cohorte objetivo 2: muerte por otras causas observada por perfil"
  ),
  requiere_revision_literatura = c(
    TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
    FALSE, FALSE, FALSE, FALSE,
    FALSE, FALSE, TRUE, FALSE, FALSE
  )
)

# ------------------------------------------------------------
# 14. Estrategias comparadas
# ------------------------------------------------------------

if (!is.null(tabla_programatica)) {
  
  costo_busqueda_baja <- tabla_programatica %>%
    filter(escenario == "Búsqueda activa focalizada baja") %>%
    pull(costo_programatico_total_clp)
  
  costo_busqueda_territorial <- tabla_programatica %>%
    filter(escenario == "Búsqueda activa territorial") %>%
    pull(costo_programatico_total_clp)
  
  costo_busqueda_intensiva <- tabla_programatica %>%
    filter(escenario == "Búsqueda activa intensiva") %>%
    pull(costo_programatico_total_clp)
  
} else {
  
  costo_busqueda_baja <- 7789516
  costo_busqueda_territorial <- 31576548
  costo_busqueda_intensiva <- 61597096
}

estrategias_markov <- tibble(
  estrategia_id = c(
    "E0",
    "E1",
    "E2",
    "E3"
  ),
  estrategia = c(
    "Atención habitual",
    "Búsqueda activa focalizada baja",
    "Búsqueda activa territorial",
    "Búsqueda activa intensiva"
  ),
  descripcion = c(
    "Trayectoria actual: detección principalmente por tamizaje obligatorio/rutinario y atención pasiva",
    "Búsqueda focalizada de baja escala en grupos no cubiertos por tamizaje obligatorio",
    "Búsqueda activa territorial con operativos, educación, capacitación, logística y seguimiento",
    "Búsqueda activa ampliada con mayor escala operativa"
  ),
  costo_programatico_anual_clp = c(
    0,
    costo_busqueda_baja,
    costo_busqueda_territorial,
    costo_busqueda_intensiva
  ),
  costo_programatico_anual_usd =
    costo_programatico_anual_clp / tipo_cambio_clp_por_usd,
  incluir_en_modelo_base = c(TRUE, FALSE, TRUE, FALSE)
)

# ------------------------------------------------------------
# 15. Parámetros de cascada programática
# ------------------------------------------------------------

parametros_cascada_programatica <- tibble(
  parametro = c(
    "positividad_busqueda_focalizada",
    "confirmacion_positivos",
    "vinculacion_atencion",
    "inicio_tratamiento_o_seguimiento",
    "reduccion_progresion_clinica",
    "reduccion_hospitalizacion"
  ),
  valor_bajo = c(
    0.01,
    0.70,
    0.60,
    0.40,
    0.05,
    0.05
  ),
  valor_base = c(
    0.03,
    0.85,
    0.75,
    0.60,
    0.15,
    0.10
  ),
  valor_alto = c(
    0.05,
    0.95,
    0.90,
    0.75,
    0.25,
    0.20
  ),
  interpretacion = c(
    "Proporción de tamizados focalizados con resultado positivo",
    "Proporción de positivos que completan confirmación diagnóstica",
    "Proporción de confirmados que ingresan a evaluación clínica",
    "Proporción de vinculados que inicia tratamiento etiológico o seguimiento regular",
    "Reducción relativa de progresión a formas sintomáticas/severas en intervención",
    "Reducción relativa de hospitalización en personas vinculadas a seguimiento"
  ),
  estado_fuente = c(
    "Supuesto inicial; requiere literatura/validación",
    "Supuesto inicial; puede calibrarse con datos de cascada si existen",
    "Supuesto inicial; puede calibrarse con servicios",
    "Supuesto inicial; requiere revisión",
    "Supuesto de efecto de intervención",
    "Supuesto de efecto de intervención"
  )
)

# ------------------------------------------------------------
# 16. Construir matriz de transición preliminar
# ------------------------------------------------------------

obtener_param <- function(nombre) {
  parametros_transicion_markov %>%
    filter(parametro == nombre) %>%
    pull(valor_base)
}

estados_ids <- estados_markov$estado_id

matriz_transicion_base <- matrix(
  0,
  nrow = length(estados_ids),
  ncol = length(estados_ids),
  dimnames = list(desde = estados_ids, hacia = estados_ids)
)

# S1: Crónica indeterminada/asintomática
matriz_transicion_base["S1", "S2"] <- obtener_param("p_S1_S2")
matriz_transicion_base["S1", "S4"] <- obtener_param("p_S1_S4")
matriz_transicion_base["S1", "D1"] <- obtener_param("p_S1_D1")
matriz_transicion_base["S1", "D2"] <- obtener_param("p_S1_D2")

# S2: Cardíaca no severa
matriz_transicion_base["S2", "S3"] <- obtener_param("p_S2_S3")
matriz_transicion_base["S2", "D1"] <- obtener_param("p_S2_D1")
matriz_transicion_base["S2", "D2"] <- obtener_param("p_S2_D2")

# S3: Crónica severa/complicada u hospitalizada
matriz_transicion_base["S3", "D1"] <- obtener_param("p_S3_D1")
matriz_transicion_base["S3", "D2"] <- obtener_param("p_S3_D2")

# S4: Digestiva
matriz_transicion_base["S4", "S5"] <- obtener_param("p_S4_S5")
matriz_transicion_base["S4", "D1"] <- obtener_param("p_S4_D1")
matriz_transicion_base["S4", "D2"] <- obtener_param("p_S4_D2")

# S5: Mixta/otros órganos
matriz_transicion_base["S5", "S3"] <- obtener_param("p_S5_S3")
matriz_transicion_base["S5", "D1"] <- obtener_param("p_S5_D1")
matriz_transicion_base["S5", "D2"] <- obtener_param("p_S5_D2")

# Estados absorbentes
matriz_transicion_base["D1", "D1"] <- 1
matriz_transicion_base["D2", "D2"] <- 1

# Permanencia en el mismo estado
for (s in c("S1", "S2", "S3", "S4", "S5")) {
  matriz_transicion_base[s, s] <- 1 - sum(matriz_transicion_base[s, ], na.rm = TRUE)
}

# ------------------------------------------------------------
# 17. Validaciones de matriz
# ------------------------------------------------------------

validacion_matriz_transicion <- tibble(
  estado_id = rownames(matriz_transicion_base),
  suma_fila = rowSums(matriz_transicion_base),
  prob_minima = apply(matriz_transicion_base, 1, min),
  prob_maxima = apply(matriz_transicion_base, 1, max),
  valida_suma = abs(suma_fila - 1) < 1e-10,
  valida_probabilidades = prob_minima >= 0 & prob_maxima <= 1,
  valida = valida_suma & valida_probabilidades
)

if (any(!validacion_matriz_transicion$valida)) {
  warning("La matriz de transición tiene filas inválidas. Revisar probabilidades.")
}

matriz_transicion_base_df <- matriz_transicion_base %>%
  as.data.frame(check.names = FALSE) %>%
  tibble::rownames_to_column("desde") %>%
  tibble::as_tibble()

# ------------------------------------------------------------
# 18. Parámetros generales del modelo
# ------------------------------------------------------------

parametros_generales_markov <- tibble(
  parametro = c(
    "tipo_modelo",
    "ciclo",
    "horizonte_base",
    "perspectiva_base",
    "perspectiva_secundaria",
    "desenlace_principal",
    "comparador",
    "intervencion_base",
    "moneda_primaria",
    "tipo_cambio_provisional",
    "descuento_costos",
    "descuento_dalys",
    "estado_D1",
    "estado_D2"
  ),
  valor = c(
    "Modelo híbrido: árbol programático + Markov de progresión clínica con riesgos competitivos simplificados",
    "1 año",
    "10 años inicial; lifetime como sensibilidad",
    "Sistema de salud",
    "Social",
    "DALYs evitados",
    "Atención habitual",
    "Búsqueda activa territorial",
    "CLP",
    as.character(tipo_cambio_clp_por_usd),
    "0% inicial; 3% en sensibilidad",
    "0% inicial; 3% en sensibilidad",
    "Muerte asociada a Chagas",
    "Muerte por otras causas"
  )
)

# ------------------------------------------------------------
# 19. Imprimir resultados principales
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("VALIDACIÓN MORTALIDAD BASE\n")
cat("============================================================\n")
print(validacion_mortalidad_base, width = Inf)

cat("\n============================================================\n")
cat("ESTADOS MARKOV\n")
cat("============================================================\n")
print(estados_markov, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("COSTOS POR ESTADO MARKOV\n")
cat("============================================================\n")
print(costos_estado_markov, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("DISTRIBUCIÓN INICIAL OBSERVADA\n")
cat("============================================================\n")
print(distribucion_inicial_markov, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("PERFILES EXCLUIDOS DEL MODELO BASE\n")
cat("============================================================\n")
print(perfiles_excluidos_modelo_base, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("MORTALIDAD CHAGAS OBSERVADA POR ESTADO\n")
cat("============================================================\n")
print(mortalidad_chagas_estado, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("MORTALIDAD OTRAS CAUSAS OBSERVADA POR ESTADO\n")
cat("============================================================\n")
print(mortalidad_otras_estado, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("PARÁMETROS DE TRANSICIÓN BASE\n")
cat("============================================================\n")
print(parametros_transicion_markov, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("MATRIZ DE TRANSICIÓN BASE\n")
cat("============================================================\n")
print(matriz_transicion_base_df, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("VALIDACIÓN MATRIZ DE TRANSICIÓN\n")
cat("============================================================\n")
print(validacion_matriz_transicion, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("ESTRATEGIAS MARKOV\n")
cat("============================================================\n")
print(estrategias_markov, n = Inf, width = Inf)

# ------------------------------------------------------------
# 20. Guardar resultados
# ------------------------------------------------------------

saveRDS(validacion_mortalidad_base, file.path(ruta_markov, "validacion_mortalidad_base.rds"))
saveRDS(estados_markov, file.path(ruta_markov, "estados_markov.rds"))
saveRDS(costos_estado_markov, file.path(ruta_markov, "costos_estado_markov.rds"))
saveRDS(costos_eventos_markov, file.path(ruta_markov, "costos_eventos_markov.rds"))
saveRDS(distribucion_inicial_markov, file.path(ruta_markov, "distribucion_inicial_markov.rds"))
saveRDS(perfiles_excluidos_modelo_base, file.path(ruta_markov, "perfiles_excluidos_modelo_base.rds"))
saveRDS(mortalidad_chagas_estado, file.path(ruta_markov, "mortalidad_chagas_estado.rds"))
saveRDS(mortalidad_otras_estado, file.path(ruta_markov, "mortalidad_otras_estado.rds"))
saveRDS(parametros_transicion_markov, file.path(ruta_markov, "parametros_transicion_markov.rds"))
saveRDS(estrategias_markov, file.path(ruta_markov, "estrategias_markov.rds"))
saveRDS(parametros_cascada_programatica, file.path(ruta_markov, "parametros_cascada_programatica.rds"))
saveRDS(matriz_transicion_base, file.path(ruta_markov, "matriz_transicion_base.rds"))
saveRDS(validacion_matriz_transicion, file.path(ruta_markov, "validacion_matriz_transicion.rds"))
saveRDS(parametros_generales_markov, file.path(ruta_markov, "parametros_generales_markov.rds"))

write_xlsx(
  list(
    "Parametros_generales" = parametros_generales_markov,
    "Validacion_mortalidad" = validacion_mortalidad_base,
    "Estados" = estados_markov,
    "Costos_estado" = costos_estado_markov,
    "Costos_eventos" = costos_eventos_markov,
    "Distribucion_inicial" = distribucion_inicial_markov,
    "Perfiles_excluidos" = perfiles_excluidos_modelo_base,
    "Mortalidad_Chagas" = mortalidad_chagas_estado,
    "Mortalidad_otras" = mortalidad_otras_estado,
    "Transiciones" = parametros_transicion_markov,
    "Matriz_base" = matriz_transicion_base_df,
    "Validacion_matriz" = validacion_matriz_transicion,
    "Estrategias" = estrategias_markov,
    "Cascada_programatica" = parametros_cascada_programatica
  ),
  file.path(ruta_markov, "estructura_parametros_markov_chagas.xlsx")
)

cat("\n============================================================\n")
cat("SCRIPT 15 FINALIZADO: ESTRUCTURA MARKOV MODIFICADA CREADA\n")
cat("Carpeta:", ruta_markov, "\n")
cat("============================================================\n")

print(validacion_mortalidad_base, width = Inf)
print(mortalidad_chagas_estado, n = Inf, width = Inf)
print(mortalidad_otras_estado, n = Inf, width = Inf)
print(parametros_transicion_markov, n = Inf, width = Inf)
print(validacion_matriz_transicion, n = Inf, width = Inf)

# ============================================================
# 16_markov_deterministico_base_chagas.R
# Capítulo 3
# Modelo Markov determinístico base
# Atención habitual vs búsqueda activa territorial
# ============================================================

library(dplyr)
library(tibble)
library(tidyr)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

# ------------------------------------------------------------
# 2. Cargar insumos del script 15
# ------------------------------------------------------------

estados_markov <- readRDS(file.path(ruta_markov, "estados_markov.rds"))
costos_estado_markov <- readRDS(file.path(ruta_markov, "costos_estado_markov.rds"))
costos_eventos_markov <- readRDS(file.path(ruta_markov, "costos_eventos_markov.rds"))
distribucion_inicial_markov <- readRDS(file.path(ruta_markov, "distribucion_inicial_markov.rds"))
matriz_transicion_base <- readRDS(file.path(ruta_markov, "matriz_transicion_base.rds"))
parametros_cascada_programatica <- readRDS(file.path(ruta_markov, "parametros_cascada_programatica.rds"))
estrategias_markov <- readRDS(file.path(ruta_markov, "estrategias_markov.rds"))
validacion_mortalidad_base <- readRDS(file.path(ruta_markov, "validacion_mortalidad_base.rds"))

# YLD/DALY anual del burden, guardado desde objetivo 2
yld_anual_exacta <- readRDS(file.path(ruta_salida, "yld_anual_exacta_burden.rds"))

# ------------------------------------------------------------
# 3. Parámetros generales del modelo
# ------------------------------------------------------------

horizonte <- 10
tipo_cambio_clp_por_usd <- 950

# Para modelo prospectivo usamos 3% como caso base.
# Luego haremos sensibilidad 0% y 5%.
descuento_costos <- 0.03
descuento_salud <- 0.03

estados_ids <- estados_markov$estado_id
estados_vivos <- estados_markov %>%
  filter(tipo_estado == "Vivo") %>%
  pull(estado_id)

# ------------------------------------------------------------
# 4. Distribución inicial de cohorte
# ------------------------------------------------------------
# El modelo base usa cohorte adulta crónica.
# Agudos y congénitos quedaron fuera del modelo base y serán submódulo.

cohorte_inicial <- setNames(rep(0, length(estados_ids)), estados_ids)

for (i in seq_len(nrow(distribucion_inicial_markov))) {
  cohorte_inicial[distribucion_inicial_markov$estado_id[i]] <-
    distribucion_inicial_markov$n[i]
}

n_cohorte_modelo <- sum(cohorte_inicial)

cat("\nCohorte inicial del modelo adulto crónico:", n_cohorte_modelo, "\n")

# ------------------------------------------------------------
# 5. Parámetros de intervención
# ------------------------------------------------------------

obtener_param_cascada <- function(nombre) {
  parametros_cascada_programatica %>%
    filter(parametro == nombre) %>%
    pull(valor_base)
}

reduccion_progresion <- obtener_param_cascada("reduccion_progresion_clinica")
reduccion_hospitalizacion <- obtener_param_cascada("reduccion_hospitalizacion")

costo_programatico_territorial <- estrategias_markov %>%
  filter(estrategia == "Búsqueda activa territorial") %>%
  pull(costo_programatico_anual_clp)

if (length(costo_programatico_territorial) == 0 || is.na(costo_programatico_territorial)) {
  costo_programatico_territorial <- 31576548
}

# ------------------------------------------------------------
# 6. Construir matriz de intervención
# ------------------------------------------------------------
# La intervención reduce:
# - progresión S1 -> S2 y S1 -> S4
# - progresión S4 -> S5
# - transición a estado severo/hospitalizado S2 -> S3 y S5 -> S3
#
# No modificamos inicialmente mortalidad directa por Chagas.
# La mortalidad se reduce indirectamente si menos personas progresan a severidad.

crear_matriz_intervencion <- function(matriz_base,
                                      reduccion_progresion,
                                      reduccion_hospitalizacion) {
  
  matriz_int <- matriz_base
  
  # Progresión clínica desde indeterminado y digestivo
  matriz_int["S1", "S2"] <- matriz_base["S1", "S2"] * (1 - reduccion_progresion)
  matriz_int["S1", "S4"] <- matriz_base["S1", "S4"] * (1 - reduccion_progresion)
  matriz_int["S4", "S5"] <- matriz_base["S4", "S5"] * (1 - reduccion_progresion)
  
  # Progresión a severidad/hospitalización
  matriz_int["S2", "S3"] <- matriz_base["S2", "S3"] * (1 - reduccion_hospitalizacion)
  matriz_int["S5", "S3"] <- matriz_base["S5", "S3"] * (1 - reduccion_hospitalizacion)
  
  # Recalcular permanencia en estados vivos
  for (s in c("S1", "S2", "S3", "S4", "S5")) {
    matriz_int[s, s] <- 0
    matriz_int[s, s] <- 1 - sum(matriz_int[s, ], na.rm = TRUE)
  }
  
  return(matriz_int)
}

matriz_intervencion <- crear_matriz_intervencion(
  matriz_base = matriz_transicion_base,
  reduccion_progresion = reduccion_progresion,
  reduccion_hospitalizacion = reduccion_hospitalizacion
)

validacion_matrices <- tibble(
  matriz = c("Atención habitual", "Intervención territorial"),
  suma_min = c(
    min(rowSums(matriz_transicion_base)),
    min(rowSums(matriz_intervencion))
  ),
  suma_max = c(
    max(rowSums(matriz_transicion_base)),
    max(rowSums(matriz_intervencion))
  ),
  prob_min = c(
    min(matriz_transicion_base),
    min(matriz_intervencion)
  ),
  prob_max = c(
    max(matriz_transicion_base),
    max(matriz_intervencion)
  ),
  valida = abs(suma_min - 1) < 1e-10 &
    abs(suma_max - 1) < 1e-10 &
    prob_min >= 0 &
    prob_max <= 1
)

# ------------------------------------------------------------
# 7. Parámetros de carga sanitaria
# ------------------------------------------------------------
# DALY = YLD + YLL.
# YLD se obtiene por estado usando disability weights.
# YLL por muerte Chagas se aproxima desde burden:
# YLL total = DALY total - YLD total.
# No se asigna YLL a muerte por otras causas, porque el desenlace
# principal es carga atribuible a Chagas.

yld_total_burden <- sum(yld_anual_exacta$yld_anual, na.rm = TRUE)
daly_total_burden <- sum(yld_anual_exacta$daly_anual_referencia, na.rm = TRUE)
yll_total_burden <- daly_total_burden - yld_total_burden

muertes_chagas_observadas <- validacion_mortalidad_base %>%
  pull(muertes_chagas)

yll_promedio_por_muerte_chagas <- yll_total_burden / muertes_chagas_observadas

tabla_parametros_carga_markov <- tibble(
  parametro = c(
    "YLD total burden",
    "DALY total burden",
    "YLL total derivado",
    "Muertes Chagas observadas",
    "YLL promedio por muerte Chagas"
  ),
  valor = c(
    yld_total_burden,
    daly_total_burden,
    yll_total_burden,
    muertes_chagas_observadas,
    yll_promedio_por_muerte_chagas
  )
)

# ------------------------------------------------------------
# 8. Preparar costos y DW por estado
# ------------------------------------------------------------

costos_vector_directo <- costos_estado_markov %>%
  select(estado_id, costo_directo_anual_clp) %>%
  deframe()

costos_vector_social <- costos_estado_markov %>%
  select(estado_id, costo_social_anual_clp) %>%
  deframe()

dw_vector <- costos_estado_markov %>%
  select(estado_id, disability_weight) %>%
  deframe()

costo_muerte_chagas_promedio <- costos_eventos_markov %>%
  filter(evento == "Muerte prematura promedio por Chagas") %>%
  pull(costo_clp)

if (length(costo_muerte_chagas_promedio) == 0 || is.na(costo_muerte_chagas_promedio)) {
  costo_muerte_chagas_promedio <- 7508834
}

# ------------------------------------------------------------
# 9. Función de simulación Markov
# ------------------------------------------------------------

simular_markov <- function(nombre_estrategia,
                           matriz_transicion,
                           costo_programatico_anual_clp = 0,
                           horizonte = 10,
                           descuento_costos = 0.03,
                           descuento_salud = 0.03) {
  
  estado_inicio <- cohorte_inicial
  
  trayectoria <- list()
  
  for (ciclo in 1:horizonte) {
    
    # Flujos de transición desde cada estado hacia cada estado
    flujos <- sweep(matriz_transicion, 1, estado_inicio, "*")
    
    estado_fin <- colSums(flujos)
    
    # Half-cycle correction para costos/YLD en estados vivos
    estado_promedio <- (estado_inicio + estado_fin) / 2
    
    factor_desc_costos <- 1 / ((1 + descuento_costos) ^ (ciclo - 1))
    factor_desc_salud <- 1 / ((1 + descuento_salud) ^ (ciclo - 1))
    
    # Costos directos sistema
    costo_directo_estados <- sum(
      estado_promedio[estados_vivos] *
        costos_vector_directo[estados_vivos],
      na.rm = TRUE
    )
    
    costo_directo_total <- costo_directo_estados + costo_programatico_anual_clp
    
    # Costos sociales
    # Incluye costo social anual de estados + costo por muerte Chagas como productividad perdida.
    muertes_chagas_ciclo <- sum(flujos[estados_vivos, "D1"], na.rm = TRUE)
    muertes_otras_ciclo <- sum(flujos[estados_vivos, "D2"], na.rm = TRUE)
    
    costo_social_estados <- sum(
      estado_promedio[estados_vivos] *
        costos_vector_social[estados_vivos],
      na.rm = TRUE
    )
    
    costo_social_mortalidad <- muertes_chagas_ciclo * costo_muerte_chagas_promedio
    
    costo_social_total <- costo_social_estados +
      costo_social_mortalidad +
      costo_programatico_anual_clp
    
    # YLD del ciclo
    yld_ciclo <- sum(
      estado_promedio[estados_vivos] *
        dw_vector[estados_vivos],
      na.rm = TRUE
    )
    
    # YLL por muertes Chagas
    yll_ciclo <- muertes_chagas_ciclo * yll_promedio_por_muerte_chagas
    
    daly_ciclo <- yld_ciclo + yll_ciclo
    
    trayectoria[[ciclo]] <- tibble(
      estrategia = nombre_estrategia,
      ciclo = ciclo,
      n_inicio = sum(estado_inicio),
      n_fin = sum(estado_fin),
      
      S1 = estado_fin["S1"],
      S2 = estado_fin["S2"],
      S3 = estado_fin["S3"],
      S4 = estado_fin["S4"],
      S5 = estado_fin["S5"],
      D1 = estado_fin["D1"],
      D2 = estado_fin["D2"],
      
      nuevos_D1 = muertes_chagas_ciclo,
      nuevos_D2 = muertes_otras_ciclo,
      
      costo_directo_sistema_clp = costo_directo_total,
      costo_directo_sistema_desc_clp = costo_directo_total * factor_desc_costos,
      
      costo_social_clp = costo_social_total,
      costo_social_desc_clp = costo_social_total * factor_desc_costos,
      
      yld = yld_ciclo,
      yld_desc = yld_ciclo * factor_desc_salud,
      yll = yll_ciclo,
      yll_desc = yll_ciclo * factor_desc_salud,
      daly = daly_ciclo,
      daly_desc = daly_ciclo * factor_desc_salud
    )
    
    estado_inicio <- estado_fin
  }
  
  bind_rows(trayectoria)
}

# ------------------------------------------------------------
# 10. Correr estrategias
# ------------------------------------------------------------

trayectoria_atencion_habitual <- simular_markov(
  nombre_estrategia = "Atención habitual",
  matriz_transicion = matriz_transicion_base,
  costo_programatico_anual_clp = 0,
  horizonte = horizonte,
  descuento_costos = descuento_costos,
  descuento_salud = descuento_salud
)

trayectoria_intervencion <- simular_markov(
  nombre_estrategia = "Búsqueda activa territorial",
  matriz_transicion = matriz_intervencion,
  costo_programatico_anual_clp = costo_programatico_territorial,
  horizonte = horizonte,
  descuento_costos = descuento_costos,
  descuento_salud = descuento_salud
)

trayectorias_markov <- bind_rows(
  trayectoria_atencion_habitual,
  trayectoria_intervencion
)

# ------------------------------------------------------------
# 11. Resumen acumulado por estrategia
# ------------------------------------------------------------

resumen_markov_estrategias <- trayectorias_markov %>%
  group_by(estrategia) %>%
  summarise(
    horizonte_anios = max(ciclo),
    costo_directo_sistema_total_clp = sum(costo_directo_sistema_clp, na.rm = TRUE),
    costo_directo_sistema_total_desc_clp = sum(costo_directo_sistema_desc_clp, na.rm = TRUE),
    
    costo_social_total_clp = sum(costo_social_clp, na.rm = TRUE),
    costo_social_total_desc_clp = sum(costo_social_desc_clp, na.rm = TRUE),
    
    yld_total = sum(yld, na.rm = TRUE),
    yld_total_desc = sum(yld_desc, na.rm = TRUE),
    
    yll_total = sum(yll, na.rm = TRUE),
    yll_total_desc = sum(yll_desc, na.rm = TRUE),
    
    daly_total = sum(daly, na.rm = TRUE),
    daly_total_desc = sum(daly_desc, na.rm = TRUE),
    
    muertes_chagas_acumuladas = sum(nuevos_D1, na.rm = TRUE),
    muertes_otras_acumuladas = sum(nuevos_D2, na.rm = TRUE),
    
    personas_final_S3 = last(S3),
    personas_final_D1 = last(D1),
    personas_final_D2 = last(D2),
    
    .groups = "drop"
  ) %>%
  mutate(
    costo_directo_sistema_total_usd =
      costo_directo_sistema_total_clp / tipo_cambio_clp_por_usd,
    costo_directo_sistema_total_desc_usd =
      costo_directo_sistema_total_desc_clp / tipo_cambio_clp_por_usd,
    
    costo_social_total_usd =
      costo_social_total_clp / tipo_cambio_clp_por_usd,
    costo_social_total_desc_usd =
      costo_social_total_desc_clp / tipo_cambio_clp_por_usd
  )

# ------------------------------------------------------------
# 12. Comparación incremental e ICER
# ------------------------------------------------------------

base <- resumen_markov_estrategias %>%
  filter(estrategia == "Atención habitual")

interv <- resumen_markov_estrategias %>%
  filter(estrategia == "Búsqueda activa territorial")

comparacion_incremental <- tibble(
  comparacion = "Búsqueda activa territorial vs atención habitual",
  horizonte_anios = horizonte,
  descuento_costos = descuento_costos,
  descuento_salud = descuento_salud,
  
  costo_directo_sistema_base_clp = base$costo_directo_sistema_total_desc_clp,
  costo_directo_sistema_intervencion_clp = interv$costo_directo_sistema_total_desc_clp,
  costo_incremental_sistema_clp =
    interv$costo_directo_sistema_total_desc_clp -
    base$costo_directo_sistema_total_desc_clp,
  
  costo_social_base_clp = base$costo_social_total_desc_clp,
  costo_social_intervencion_clp = interv$costo_social_total_desc_clp,
  costo_incremental_social_clp =
    interv$costo_social_total_desc_clp -
    base$costo_social_total_desc_clp,
  
  daly_base = base$daly_total_desc,
  daly_intervencion = interv$daly_total_desc,
  dalys_evitados =
    base$daly_total_desc - interv$daly_total_desc,
  
  yld_base = base$yld_total_desc,
  yld_intervencion = interv$yld_total_desc,
  yld_evitados =
    base$yld_total_desc - interv$yld_total_desc,
  
  yll_base = base$yll_total_desc,
  yll_intervencion = interv$yll_total_desc,
  yll_evitados =
    base$yll_total_desc - interv$yll_total_desc,
  
  muertes_chagas_base = base$muertes_chagas_acumuladas,
  muertes_chagas_intervencion = interv$muertes_chagas_acumuladas,
  muertes_chagas_evitadas =
    base$muertes_chagas_acumuladas -
    interv$muertes_chagas_acumuladas,
  
  muertes_otras_base = base$muertes_otras_acumuladas,
  muertes_otras_intervencion = interv$muertes_otras_acumuladas,
  
  icer_sistema_clp_por_daly_evitado =
    costo_incremental_sistema_clp / dalys_evitados,
  
  icer_social_clp_por_daly_evitado =
    costo_incremental_social_clp / dalys_evitados,
  
  icer_sistema_usd_por_daly_evitado =
    icer_sistema_clp_por_daly_evitado / tipo_cambio_clp_por_usd,
  
  icer_social_usd_por_daly_evitado =
    icer_social_clp_por_daly_evitado / tipo_cambio_clp_por_usd,
  
  interpretacion = case_when(
    costo_incremental_sistema_clp < 0 & dalys_evitados > 0 ~
      "Dominante desde sistema: menor costo y mayor efecto",
    costo_incremental_sistema_clp > 0 & dalys_evitados > 0 ~
      "Más efectiva y más costosa: interpretar ICER",
    costo_incremental_sistema_clp > 0 & dalys_evitados <= 0 ~
      "Dominada o no efectiva",
    TRUE ~ "Requiere revisión"
  )
)

# ------------------------------------------------------------
# 13. Validaciones finales
# ------------------------------------------------------------

validacion_trayectorias <- trayectorias_markov %>%
  group_by(estrategia) %>%
  summarise(
    n_inicial = first(n_inicio),
    n_final = last(n_fin),
    diferencia_n = n_final - n_inicial,
    min_estado = min(c(S1, S2, S3, S4, S5, D1, D2), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    valida_conservacion_cohorte = abs(diferencia_n) < 1e-6,
    valida_no_negativos = min_estado >= -1e-8
  )

# ------------------------------------------------------------
# 14. Imprimir resultados
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("VALIDACIÓN MATRICES\n")
cat("============================================================\n")
print(validacion_matrices, width = Inf)

cat("\n============================================================\n")
cat("PARÁMETROS DE CARGA MARKOV\n")
cat("============================================================\n")
print(tabla_parametros_carga_markov, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("RESUMEN MARKOV POR ESTRATEGIA\n")
cat("============================================================\n")
print(resumen_markov_estrategias, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("COMPARACIÓN INCREMENTAL E ICER\n")
cat("============================================================\n")
print(comparacion_incremental, width = Inf)

cat("\n============================================================\n")
cat("VALIDACIÓN TRAYECTORIAS\n")
cat("============================================================\n")
print(validacion_trayectorias, width = Inf)

# ------------------------------------------------------------
# 15. Guardar resultados
# ------------------------------------------------------------

saveRDS(matriz_intervencion, file.path(ruta_markov, "matriz_intervencion_territorial.rds"))
saveRDS(validacion_matrices, file.path(ruta_markov, "validacion_matrices_markov.rds"))
saveRDS(tabla_parametros_carga_markov, file.path(ruta_markov, "tabla_parametros_carga_markov.rds"))
saveRDS(trayectorias_markov, file.path(ruta_markov, "trayectorias_markov_base.rds"))
saveRDS(resumen_markov_estrategias, file.path(ruta_markov, "resumen_markov_estrategias.rds"))
saveRDS(comparacion_incremental, file.path(ruta_markov, "comparacion_incremental_icer.rds"))
saveRDS(validacion_trayectorias, file.path(ruta_markov, "validacion_trayectorias_markov.rds"))

write_xlsx(
  list(
    "Validacion_matrices" = validacion_matrices,
    "Parametros_carga" = tabla_parametros_carga_markov,
    "Trayectorias" = trayectorias_markov,
    "Resumen_estrategias" = resumen_markov_estrategias,
    "Comparacion_incremental" = comparacion_incremental,
    "Validacion_trayectorias" = validacion_trayectorias
  ),
  file.path(ruta_markov, "resultados_markov_deterministico_base.xlsx")
)

cat("\n============================================================\n")
cat("SCRIPT 16 FINALIZADO: MARKOV DETERMINÍSTICO BASE\n")
cat("Carpeta:", ruta_markov, "\n")
cat("============================================================\n")

print(validacion_matrices, width = Inf)
print(tabla_parametros_carga_markov, n = Inf, width = Inf)
print(resumen_markov_estrategias, n = Inf, width = Inf)
print(comparacion_incremental, width = Inf)
print(validacion_trayectorias, width = Inf)

# ============================================================
# 17_sensibilidad_deterministica_markov_chagas.R
# Capítulo 3
# Sensibilidad determinística del modelo Markov
# ============================================================

library(dplyr)
library(tibble)
library(tidyr)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

# ------------------------------------------------------------
# 2. Cargar insumos
# ------------------------------------------------------------

estados_markov <- readRDS(file.path(ruta_markov, "estados_markov.rds"))
costos_estado_markov <- readRDS(file.path(ruta_markov, "costos_estado_markov.rds"))
costos_eventos_markov <- readRDS(file.path(ruta_markov, "costos_eventos_markov.rds"))
distribucion_inicial_markov <- readRDS(file.path(ruta_markov, "distribucion_inicial_markov.rds"))
matriz_transicion_base <- readRDS(file.path(ruta_markov, "matriz_transicion_base.rds"))
parametros_cascada_programatica <- readRDS(file.path(ruta_markov, "parametros_cascada_programatica.rds"))
estrategias_markov <- readRDS(file.path(ruta_markov, "estrategias_markov.rds"))
validacion_mortalidad_base <- readRDS(file.path(ruta_markov, "validacion_mortalidad_base.rds"))

yld_anual_exacta <- readRDS(file.path(ruta_salida, "yld_anual_exacta_burden.rds"))

# ------------------------------------------------------------
# 3. Parámetros generales
# ------------------------------------------------------------

tipo_cambio_clp_por_usd <- 950
productividad_anual_clp <- 6641529

estados_ids <- estados_markov$estado_id

estados_vivos <- estados_markov %>%
  filter(tipo_estado == "Vivo") %>%
  pull(estado_id)

# ------------------------------------------------------------
# 4. Cohorte inicial
# ------------------------------------------------------------

cohorte_inicial <- setNames(rep(0, length(estados_ids)), estados_ids)

for (i in seq_len(nrow(distribucion_inicial_markov))) {
  cohorte_inicial[distribucion_inicial_markov$estado_id[i]] <-
    distribucion_inicial_markov$n[i]
}

n_cohorte_modelo <- sum(cohorte_inicial)

# ------------------------------------------------------------
# 5. Parámetros base de carga sanitaria
# ------------------------------------------------------------

yld_total_burden <- sum(yld_anual_exacta$yld_anual, na.rm = TRUE)
daly_total_burden <- sum(yld_anual_exacta$daly_anual_referencia, na.rm = TRUE)
yll_total_burden <- daly_total_burden - yld_total_burden

muertes_chagas_observadas <- validacion_mortalidad_base %>%
  pull(muertes_chagas)

yll_promedio_por_muerte_chagas <- yll_total_burden / muertes_chagas_observadas

# ------------------------------------------------------------
# 6. Parámetros de costos y DW base
# ------------------------------------------------------------

costo_directo_base <- costos_estado_markov %>%
  select(estado_id, costo_directo_anual_clp) %>%
  tibble::deframe()

dw_base <- costos_estado_markov %>%
  select(estado_id, disability_weight) %>%
  tibble::deframe()

costo_muerte_chagas_promedio <- costos_eventos_markov %>%
  filter(evento == "Muerte prematura promedio por Chagas") %>%
  pull(costo_clp)

if (length(costo_muerte_chagas_promedio) == 0 || is.na(costo_muerte_chagas_promedio)) {
  costo_muerte_chagas_promedio <- 7508834
}

# ------------------------------------------------------------
# 7. Funciones auxiliares
# ------------------------------------------------------------

obtener_param_cascada <- function(nombre, columna = "valor_base") {
  parametros_cascada_programatica %>%
    filter(parametro == nombre) %>%
    pull(.data[[columna]])
}

obtener_costo_programatico <- function(nombre_estrategia, valor_respaldo) {
  valor <- estrategias_markov %>%
    filter(estrategia == nombre_estrategia) %>%
    pull(costo_programatico_anual_clp)
  
  if (length(valor) == 0 || is.na(valor)) {
    return(valor_respaldo)
  } else {
    return(valor)
  }
}

crear_matriz_intervencion <- function(matriz_base,
                                      reduccion_progresion,
                                      reduccion_hospitalizacion) {
  
  matriz_int <- matriz_base
  
  matriz_int["S1", "S2"] <- matriz_base["S1", "S2"] * (1 - reduccion_progresion)
  matriz_int["S1", "S4"] <- matriz_base["S1", "S4"] * (1 - reduccion_progresion)
  matriz_int["S4", "S5"] <- matriz_base["S4", "S5"] * (1 - reduccion_progresion)
  
  matriz_int["S2", "S3"] <- matriz_base["S2", "S3"] * (1 - reduccion_hospitalizacion)
  matriz_int["S5", "S3"] <- matriz_base["S5", "S3"] * (1 - reduccion_hospitalizacion)
  
  for (s in c("S1", "S2", "S3", "S4", "S5")) {
    matriz_int[s, s] <- 0
    matriz_int[s, s] <- 1 - sum(matriz_int[s, ], na.rm = TRUE)
  }
  
  matriz_int
}

construir_costos <- function(multiplicador_costos_directos = 1,
                             multiplicador_dw = 1) {
  
  costo_directo <- costo_directo_base * multiplicador_costos_directos
  dw <- dw_base * multiplicador_dw
  
  costo_social <- costo_directo + (dw * productividad_anual_clp)
  
  list(
    costo_directo = costo_directo,
    dw = dw,
    costo_social = costo_social
  )
}

simular_markov <- function(nombre_estrategia,
                           matriz_transicion,
                           costos_directos_vector,
                           costos_social_vector,
                           dw_vector,
                           costo_programatico_anual_clp = 0,
                           horizonte = 10,
                           descuento_costos = 0.03,
                           descuento_salud = 0.03) {
  
  estado_inicio <- cohorte_inicial
  trayectoria <- list()
  
  for (ciclo in 1:horizonte) {
    
    flujos <- sweep(matriz_transicion, 1, estado_inicio, "*")
    estado_fin <- colSums(flujos)
    estado_promedio <- (estado_inicio + estado_fin) / 2
    
    factor_desc_costos <- 1 / ((1 + descuento_costos) ^ (ciclo - 1))
    factor_desc_salud <- 1 / ((1 + descuento_salud) ^ (ciclo - 1))
    
    costo_directo_estados <- sum(
      estado_promedio[estados_vivos] *
        costos_directos_vector[estados_vivos],
      na.rm = TRUE
    )
    
    costo_directo_total <- costo_directo_estados + costo_programatico_anual_clp
    
    muertes_chagas_ciclo <- sum(flujos[estados_vivos, "D1"], na.rm = TRUE)
    muertes_otras_ciclo <- sum(flujos[estados_vivos, "D2"], na.rm = TRUE)
    
    costo_social_estados <- sum(
      estado_promedio[estados_vivos] *
        costos_social_vector[estados_vivos],
      na.rm = TRUE
    )
    
    costo_social_mortalidad <- muertes_chagas_ciclo * costo_muerte_chagas_promedio
    
    costo_social_total <- costo_social_estados +
      costo_social_mortalidad +
      costo_programatico_anual_clp
    
    yld_ciclo <- sum(
      estado_promedio[estados_vivos] *
        dw_vector[estados_vivos],
      na.rm = TRUE
    )
    
    yll_ciclo <- muertes_chagas_ciclo * yll_promedio_por_muerte_chagas
    daly_ciclo <- yld_ciclo + yll_ciclo
    
    trayectoria[[ciclo]] <- tibble(
      estrategia = nombre_estrategia,
      ciclo = ciclo,
      n_inicio = sum(estado_inicio),
      n_fin = sum(estado_fin),
      
      S1 = estado_fin["S1"],
      S2 = estado_fin["S2"],
      S3 = estado_fin["S3"],
      S4 = estado_fin["S4"],
      S5 = estado_fin["S5"],
      D1 = estado_fin["D1"],
      D2 = estado_fin["D2"],
      
      nuevos_D1 = muertes_chagas_ciclo,
      nuevos_D2 = muertes_otras_ciclo,
      
      costo_directo_sistema_clp = costo_directo_total,
      costo_directo_sistema_desc_clp = costo_directo_total * factor_desc_costos,
      
      costo_social_clp = costo_social_total,
      costo_social_desc_clp = costo_social_total * factor_desc_costos,
      
      yld = yld_ciclo,
      yld_desc = yld_ciclo * factor_desc_salud,
      yll = yll_ciclo,
      yll_desc = yll_ciclo * factor_desc_salud,
      daly = daly_ciclo,
      daly_desc = daly_ciclo * factor_desc_salud
    )
    
    estado_inicio <- estado_fin
  }
  
  bind_rows(trayectoria)
}

evaluar_escenario <- function(nombre_escenario,
                              tipo_escenario,
                              horizonte = 10,
                              descuento_costos = 0.03,
                              descuento_salud = 0.03,
                              multiplicador_costos_directos = 1,
                              multiplicador_dw = 1,
                              reduccion_progresion = 0.15,
                              reduccion_hospitalizacion = 0.10,
                              costo_programatico_anual_clp = 31576548) {
  
  costos <- construir_costos(
    multiplicador_costos_directos = multiplicador_costos_directos,
    multiplicador_dw = multiplicador_dw
  )
  
  matriz_intervencion <- crear_matriz_intervencion(
    matriz_base = matriz_transicion_base,
    reduccion_progresion = reduccion_progresion,
    reduccion_hospitalizacion = reduccion_hospitalizacion
  )
  
  trayectoria_base <- simular_markov(
    nombre_estrategia = "Atención habitual",
    matriz_transicion = matriz_transicion_base,
    costos_directos_vector = costos$costo_directo,
    costos_social_vector = costos$costo_social,
    dw_vector = costos$dw,
    costo_programatico_anual_clp = 0,
    horizonte = horizonte,
    descuento_costos = descuento_costos,
    descuento_salud = descuento_salud
  )
  
  trayectoria_interv <- simular_markov(
    nombre_estrategia = "Intervención",
    matriz_transicion = matriz_intervencion,
    costos_directos_vector = costos$costo_directo,
    costos_social_vector = costos$costo_social,
    dw_vector = costos$dw,
    costo_programatico_anual_clp = costo_programatico_anual_clp,
    horizonte = horizonte,
    descuento_costos = descuento_costos,
    descuento_salud = descuento_salud
  )
  
  resumen <- bind_rows(trayectoria_base, trayectoria_interv) %>%
    group_by(estrategia) %>%
    summarise(
      costo_sistema_desc_clp = sum(costo_directo_sistema_desc_clp, na.rm = TRUE),
      costo_social_desc_clp = sum(costo_social_desc_clp, na.rm = TRUE),
      yld_desc = sum(yld_desc, na.rm = TRUE),
      yll_desc = sum(yll_desc, na.rm = TRUE),
      daly_desc = sum(daly_desc, na.rm = TRUE),
      muertes_chagas = sum(nuevos_D1, na.rm = TRUE),
      muertes_otras = sum(nuevos_D2, na.rm = TRUE),
      personas_final_S3 = last(S3),
      .groups = "drop"
    )
  
  base <- resumen %>% filter(estrategia == "Atención habitual")
  interv <- resumen %>% filter(estrategia == "Intervención")
  
  comparacion <- tibble(
    escenario = nombre_escenario,
    tipo_escenario = tipo_escenario,
    horizonte = horizonte,
    descuento_costos = descuento_costos,
    descuento_salud = descuento_salud,
    multiplicador_costos_directos = multiplicador_costos_directos,
    multiplicador_dw = multiplicador_dw,
    reduccion_progresion = reduccion_progresion,
    reduccion_hospitalizacion = reduccion_hospitalizacion,
    costo_programatico_anual_clp = costo_programatico_anual_clp,
    
    costo_sistema_base_clp = base$costo_sistema_desc_clp,
    costo_sistema_intervencion_clp = interv$costo_sistema_desc_clp,
    costo_incremental_sistema_clp =
      interv$costo_sistema_desc_clp - base$costo_sistema_desc_clp,
    
    costo_social_base_clp = base$costo_social_desc_clp,
    costo_social_intervencion_clp = interv$costo_social_desc_clp,
    costo_incremental_social_clp =
      interv$costo_social_desc_clp - base$costo_social_desc_clp,
    
    daly_base = base$daly_desc,
    daly_intervencion = interv$daly_desc,
    dalys_evitados = base$daly_desc - interv$daly_desc,
    
    yld_evitados = base$yld_desc - interv$yld_desc,
    yll_evitados = base$yll_desc - interv$yll_desc,
    
    muertes_chagas_evitadas = base$muertes_chagas - interv$muertes_chagas,
    muertes_otras_diferencia = base$muertes_otras - interv$muertes_otras,
    diferencia_final_S3 = base$personas_final_S3 - interv$personas_final_S3,
    
    icer_sistema_clp_por_daly =
      if_else(dalys_evitados > 0,
              costo_incremental_sistema_clp / dalys_evitados,
              NA_real_),
    
    icer_social_clp_por_daly =
      if_else(dalys_evitados > 0,
              costo_incremental_social_clp / dalys_evitados,
              NA_real_),
    
    icer_sistema_usd_por_daly =
      icer_sistema_clp_por_daly / tipo_cambio_clp_por_usd,
    
    icer_social_usd_por_daly =
      icer_social_clp_por_daly / tipo_cambio_clp_por_usd,
    
    interpretacion_sistema = case_when(
      costo_incremental_sistema_clp < 0 & dalys_evitados > 0 ~
        "Dominante desde sistema",
      costo_incremental_sistema_clp > 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_sistema_clp > 0 & dalys_evitados <= 0 ~
        "Dominada/no efectiva",
      TRUE ~ "Revisar"
    ),
    
    interpretacion_social = case_when(
      costo_incremental_social_clp < 0 & dalys_evitados > 0 ~
        "Dominante desde perspectiva social",
      costo_incremental_social_clp > 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_social_clp > 0 & dalys_evitados <= 0 ~
        "Dominada/no efectiva",
      TRUE ~ "Revisar"
    )
  )
  
  comparacion
}

# ------------------------------------------------------------
# 8. Definir escenarios determinísticos
# ------------------------------------------------------------

costo_prog_bajo <- obtener_costo_programatico(
  "Búsqueda activa focalizada baja",
  7789516
)

costo_prog_territorial <- obtener_costo_programatico(
  "Búsqueda activa territorial",
  31576548
)

costo_prog_intensivo <- obtener_costo_programatico(
  "Búsqueda activa intensiva",
  61597096
)

red_prog_bajo <- obtener_param_cascada("reduccion_progresion_clinica", "valor_bajo")
red_prog_base <- obtener_param_cascada("reduccion_progresion_clinica", "valor_base")
red_prog_alto <- obtener_param_cascada("reduccion_progresion_clinica", "valor_alto")

red_hosp_bajo <- obtener_param_cascada("reduccion_hospitalizacion", "valor_bajo")
red_hosp_base <- obtener_param_cascada("reduccion_hospitalizacion", "valor_base")
red_hosp_alto <- obtener_param_cascada("reduccion_hospitalizacion", "valor_alto")

escenarios_sensibilidad <- tibble(
  escenario = c(
    "Caso base",
    "Descuento 0%",
    "Descuento 5%",
    "DW -10%",
    "DW +10%",
    "Costos directos -20%",
    "Costos directos +20%",
    "Costo programático bajo",
    "Costo programático intensivo",
    "Efecto intervención bajo",
    "Efecto intervención alto",
    "Horizonte 20 años",
    "Conservador combinado",
    "Optimista combinado"
  ),
  tipo_escenario = c(
    "Base",
    "Descuento",
    "Descuento",
    "Disability weights",
    "Disability weights",
    "Costos",
    "Costos",
    "Costo programático",
    "Costo programático",
    "Efecto intervención",
    "Efecto intervención",
    "Horizonte",
    "Combinado",
    "Combinado"
  ),
  horizonte = c(
    10, 10, 10, 10, 10, 10, 10,
    10, 10, 10, 10, 20, 10, 10
  ),
  descuento_costos = c(
    0.03, 0.00, 0.05, 0.03, 0.03, 0.03, 0.03,
    0.03, 0.03, 0.03, 0.03, 0.03, 0.05, 0.00
  ),
  descuento_salud = c(
    0.03, 0.00, 0.05, 0.03, 0.03, 0.03, 0.03,
    0.03, 0.03, 0.03, 0.03, 0.03, 0.05, 0.00
  ),
  multiplicador_costos_directos = c(
    1, 1, 1, 1, 1, 0.8, 1.2,
    1, 1, 1, 1, 1, 1.2, 0.8
  ),
  multiplicador_dw = c(
    1, 1, 1, 0.9, 1.1, 1, 1,
    1, 1, 1, 1, 1, 0.9, 1.1
  ),
  reduccion_progresion = c(
    red_prog_base, red_prog_base, red_prog_base,
    red_prog_base, red_prog_base, red_prog_base, red_prog_base,
    red_prog_base, red_prog_base, red_prog_bajo, red_prog_alto,
    red_prog_base, red_prog_bajo, red_prog_alto
  ),
  reduccion_hospitalizacion = c(
    red_hosp_base, red_hosp_base, red_hosp_base,
    red_hosp_base, red_hosp_base, red_hosp_base, red_hosp_base,
    red_hosp_base, red_hosp_base, red_hosp_bajo, red_hosp_alto,
    red_hosp_base, red_hosp_bajo, red_hosp_alto
  ),
  costo_programatico_anual_clp = c(
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_bajo,
    costo_prog_intensivo,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_territorial,
    costo_prog_intensivo,
    costo_prog_bajo
  )
)

# ------------------------------------------------------------
# 9. Ejecutar sensibilidad determinística
# ------------------------------------------------------------

resultados_sensibilidad <- bind_rows(
  lapply(seq_len(nrow(escenarios_sensibilidad)), function(i) {
    
    evaluar_escenario(
      nombre_escenario = escenarios_sensibilidad$escenario[i],
      tipo_escenario = escenarios_sensibilidad$tipo_escenario[i],
      horizonte = escenarios_sensibilidad$horizonte[i],
      descuento_costos = escenarios_sensibilidad$descuento_costos[i],
      descuento_salud = escenarios_sensibilidad$descuento_salud[i],
      multiplicador_costos_directos = escenarios_sensibilidad$multiplicador_costos_directos[i],
      multiplicador_dw = escenarios_sensibilidad$multiplicador_dw[i],
      reduccion_progresion = escenarios_sensibilidad$reduccion_progresion[i],
      reduccion_hospitalizacion = escenarios_sensibilidad$reduccion_hospitalizacion[i],
      costo_programatico_anual_clp = escenarios_sensibilidad$costo_programatico_anual_clp[i]
    )
  })
)

# ------------------------------------------------------------
# 10. Tornado simple para ICER sistema
# ------------------------------------------------------------

icer_base_sistema <- resultados_sensibilidad %>%
  filter(escenario == "Caso base") %>%
  pull(icer_sistema_clp_por_daly)

tabla_tornado_sistema <- resultados_sensibilidad %>%
  filter(escenario != "Caso base") %>%
  mutate(
    diferencia_icer_sistema_clp =
      icer_sistema_clp_por_daly - icer_base_sistema,
    diferencia_icer_sistema_usd =
      diferencia_icer_sistema_clp / tipo_cambio_clp_por_usd,
    abs_diferencia = abs(diferencia_icer_sistema_clp)
  ) %>%
  arrange(desc(abs_diferencia)) %>%
  select(
    escenario,
    tipo_escenario,
    icer_sistema_clp_por_daly,
    icer_sistema_usd_por_daly,
    diferencia_icer_sistema_clp,
    diferencia_icer_sistema_usd,
    dalys_evitados,
    costo_incremental_sistema_clp,
    interpretacion_sistema
  )

# ------------------------------------------------------------
# 11. Validación de sensibilidad
# ------------------------------------------------------------

validacion_sensibilidad <- resultados_sensibilidad %>%
  summarise(
    n_escenarios = n(),
    escenarios_con_dalys_evitados_positivos =
      sum(dalys_evitados > 0, na.rm = TRUE),
    escenarios_dominantes_sistema =
      sum(costo_incremental_sistema_clp < 0 & dalys_evitados > 0, na.rm = TRUE),
    escenarios_dominantes_social =
      sum(costo_incremental_social_clp < 0 & dalys_evitados > 0, na.rm = TRUE),
    icer_sistema_min_clp = min(icer_sistema_clp_por_daly, na.rm = TRUE),
    icer_sistema_max_clp = max(icer_sistema_clp_por_daly, na.rm = TRUE),
    dalys_evitados_min = min(dalys_evitados, na.rm = TRUE),
    dalys_evitados_max = max(dalys_evitados, na.rm = TRUE)
  )

# ------------------------------------------------------------
# 12. Imprimir resultados
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("RESULTADOS SENSIBILIDAD DETERMINÍSTICA\n")
cat("============================================================\n")
print(resultados_sensibilidad, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("TORNADO SISTEMA - ICER\n")
cat("============================================================\n")
print(tabla_tornado_sistema, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("VALIDACIÓN SENSIBILIDAD\n")
cat("============================================================\n")
print(validacion_sensibilidad, width = Inf)

# ------------------------------------------------------------
# 13. Guardar resultados
# ------------------------------------------------------------

saveRDS(
  escenarios_sensibilidad,
  file.path(ruta_markov, "escenarios_sensibilidad_deterministica.rds")
)

saveRDS(
  resultados_sensibilidad,
  file.path(ruta_markov, "resultados_sensibilidad_deterministica.rds")
)

saveRDS(
  tabla_tornado_sistema,
  file.path(ruta_markov, "tabla_tornado_sistema_icer.rds")
)

saveRDS(
  validacion_sensibilidad,
  file.path(ruta_markov, "validacion_sensibilidad_deterministica.rds")
)

write_xlsx(
  list(
    "Escenarios" = escenarios_sensibilidad,
    "Resultados_sensibilidad" = resultados_sensibilidad,
    "Tornado_sistema" = tabla_tornado_sistema,
    "Validacion" = validacion_sensibilidad
  ),
  file.path(ruta_markov, "sensibilidad_deterministica_markov_chagas.xlsx")
)

cat("\n============================================================\n")
cat("SCRIPT 17 FINALIZADO: SENSIBILIDAD DETERMINÍSTICA\n")
cat("Carpeta:", ruta_markov, "\n")
cat("============================================================\n")

print(resultados_sensibilidad, n = Inf, width = Inf)
print(tabla_tornado_sistema, n = Inf, width = Inf)
print(validacion_sensibilidad, width = Inf)

# ============================================================
# 18_monte_carlo_psa_markov_chagas.R
# Capítulo 3
# Monte Carlo / Probabilistic Sensitivity Analysis
# Modelo Markov Chagas Chile
# ============================================================

library(dplyr)
library(tibble)
library(tidyr)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

# ------------------------------------------------------------
# 2. Cargar insumos
# ------------------------------------------------------------

estados_markov <- readRDS(file.path(ruta_markov, "estados_markov.rds"))
costos_estado_markov <- readRDS(file.path(ruta_markov, "costos_estado_markov.rds"))
costos_eventos_markov <- readRDS(file.path(ruta_markov, "costos_eventos_markov.rds"))
distribucion_inicial_markov <- readRDS(file.path(ruta_markov, "distribucion_inicial_markov.rds"))
parametros_transicion_markov <- readRDS(file.path(ruta_markov, "parametros_transicion_markov.rds"))
parametros_cascada_programatica <- readRDS(file.path(ruta_markov, "parametros_cascada_programatica.rds"))
estrategias_markov <- readRDS(file.path(ruta_markov, "estrategias_markov.rds"))
validacion_mortalidad_base <- readRDS(file.path(ruta_markov, "validacion_mortalidad_base.rds"))
mortalidad_chagas_estado <- readRDS(file.path(ruta_markov, "mortalidad_chagas_estado.rds"))
mortalidad_otras_estado <- readRDS(file.path(ruta_markov, "mortalidad_otras_estado.rds"))

yld_anual_exacta <- readRDS(file.path(ruta_salida, "yld_anual_exacta_burden.rds"))

# ------------------------------------------------------------
# 3. Parámetros generales PSA
# ------------------------------------------------------------

set.seed(1234)

n_sim <- 2000   # primera corrida. Luego se puede subir a 5000 o 10000.

horizonte <- 10
tipo_cambio_clp_por_usd <- 950

descuento_costos <- 0.03
descuento_salud <- 0.03

productividad_anual_media <- 6641529

cv_costos <- 0.20
cv_productividad <- 0.15

estados_ids <- estados_markov$estado_id

estados_vivos <- estados_markov %>%
  filter(tipo_estado == "Vivo") %>%
  pull(estado_id)

# ------------------------------------------------------------
# 4. Cohorte inicial
# ------------------------------------------------------------

cohorte_inicial <- setNames(rep(0, length(estados_ids)), estados_ids)

for (i in seq_len(nrow(distribucion_inicial_markov))) {
  cohorte_inicial[distribucion_inicial_markov$estado_id[i]] <-
    distribucion_inicial_markov$n[i]
}

n_cohorte_modelo <- sum(cohorte_inicial)

# ------------------------------------------------------------
# 5. Funciones auxiliares
# ------------------------------------------------------------

rtriang <- function(n, min, mode, max) {
  u <- runif(n)
  c <- (mode - min) / (max - min)
  
  ifelse(
    u < c,
    min + sqrt(u * (max - min) * (mode - min)),
    max - sqrt((1 - u) * (max - min) * (max - mode))
  )
}

rgamma_media_cv <- function(n, media, cv = 0.20) {
  if (is.na(media) || media <= 0) {
    return(rep(0, n))
  }
  
  shape <- 1 / (cv^2)
  scale <- media / shape
  
  rgamma(n, shape = shape, scale = scale)
}

limitar_prob <- function(x, min_val = 0, max_val = 0.95) {
  pmin(pmax(x, min_val), max_val)
}

obtener_transicion <- function(parametro) {
  parametros_transicion_markov %>%
    filter(parametro == !!parametro) %>%
    slice(1)
}

obtener_cascada <- function(parametro) {
  parametros_cascada_programatica %>%
    filter(parametro == !!parametro) %>%
    slice(1)
}

obtener_costo_programatico <- function(nombre_estrategia, respaldo) {
  valor <- estrategias_markov %>%
    filter(estrategia == nombre_estrategia) %>%
    pull(costo_programatico_anual_clp)
  
  if (length(valor) == 0 || is.na(valor)) {
    respaldo
  } else {
    valor
  }
}

sample_triangular_param <- function(parametro) {
  fila <- obtener_transicion(parametro)
  
  if (nrow(fila) == 0) {
    stop(paste("No existe el parámetro:", parametro))
  }
  
  if (is.na(fila$valor_bajo) || is.na(fila$valor_alto)) {
    return(fila$valor_base)
  }
  
  rtriang(
    n = 1,
    min = fila$valor_bajo,
    mode = fila$valor_base,
    max = fila$valor_alto
  )
}

sample_cascada_param <- function(parametro) {
  fila <- obtener_cascada(parametro)
  
  if (nrow(fila) == 0) {
    stop(paste("No existe el parámetro de cascada:", parametro))
  }
  
  rtriang(
    n = 1,
    min = fila$valor_bajo,
    mode = fila$valor_base,
    max = fila$valor_alto
  )
}

sample_beta_eventos <- function(eventos, persona_anios) {
  if (is.na(eventos) || is.na(persona_anios) || persona_anios <= 0) {
    return(0)
  }
  
  trials <- max(round(persona_anios), eventos + 1)
  
  p <- rbeta(
    n = 1,
    shape1 = eventos + 1,
    shape2 = trials - eventos + 1
  )
  
  limitar_prob(p, 0, 0.95)
}

obtener_eventos_persona_anios <- function(tabla, estado_id, col_eventos) {
  fila <- tabla %>%
    filter(estado_id == !!estado_id) %>%
    slice(1)
  
  if (nrow(fila) == 0) {
    return(list(eventos = 0, persona_anios = 0))
  }
  
  list(
    eventos = fila[[col_eventos]],
    persona_anios = fila$persona_anios
  )
}

# ------------------------------------------------------------
# 6. Parámetros base de carga
# ------------------------------------------------------------

yld_total_burden <- sum(yld_anual_exacta$yld_anual, na.rm = TRUE)
daly_total_burden <- sum(yld_anual_exacta$daly_anual_referencia, na.rm = TRUE)
yll_total_burden <- daly_total_burden - yld_total_burden

muertes_chagas_observadas <- validacion_mortalidad_base %>%
  pull(muertes_chagas)

yll_promedio_base <- yll_total_burden / muertes_chagas_observadas

# ------------------------------------------------------------
# 7. Vectores base de costos y DW
# ------------------------------------------------------------

costo_directo_base <- costos_estado_markov %>%
  select(estado_id, costo_directo_anual_clp) %>%
  tibble::deframe()

dw_base <- costos_estado_markov %>%
  select(estado_id, disability_weight) %>%
  tibble::deframe()

costo_muerte_chagas_base <- costos_eventos_markov %>%
  filter(evento == "Muerte prematura promedio por Chagas") %>%
  pull(costo_clp)

if (length(costo_muerte_chagas_base) == 0 || is.na(costo_muerte_chagas_base)) {
  costo_muerte_chagas_base <- 7508834
}

costo_programatico_bajo <- obtener_costo_programatico(
  "Búsqueda activa focalizada baja",
  7789516
)

costo_programatico_base <- obtener_costo_programatico(
  "Búsqueda activa territorial",
  31576548
)

costo_programatico_alto <- obtener_costo_programatico(
  "Búsqueda activa intensiva",
  61597096
)

# ------------------------------------------------------------
# 8. Crear matriz base probabilística
# ------------------------------------------------------------

crear_matriz_base_psa <- function(params) {
  
  matriz <- matrix(
    0,
    nrow = length(estados_ids),
    ncol = length(estados_ids),
    dimnames = list(desde = estados_ids, hacia = estados_ids)
  )
  
  # Progresión clínica
  matriz["S1", "S2"] <- params$p_S1_S2
  matriz["S1", "S4"] <- params$p_S1_S4
  
  matriz["S2", "S3"] <- params$p_S2_S3
  
  matriz["S3", "D1"] <- params$p_S3_D1
  
  matriz["S4", "S5"] <- params$p_S4_S5
  
  matriz["S5", "S3"] <- params$p_S5_S3
  
  # Muerte por Chagas
  matriz["S1", "D1"] <- params$p_S1_D1
  matriz["S2", "D1"] <- params$p_S2_D1
  matriz["S4", "D1"] <- params$p_S4_D1
  matriz["S5", "D1"] <- params$p_S5_D1
  
  # Muerte por otras causas
  matriz["S1", "D2"] <- params$p_S1_D2
  matriz["S2", "D2"] <- params$p_S2_D2
  matriz["S3", "D2"] <- params$p_S3_D2
  matriz["S4", "D2"] <- params$p_S4_D2
  matriz["S5", "D2"] <- params$p_S5_D2
  
  # Absorbentes
  matriz["D1", "D1"] <- 1
  matriz["D2", "D2"] <- 1
  
  # Permanencia
  for (s in c("S1", "S2", "S3", "S4", "S5")) {
    suma_salida <- sum(matriz[s, ], na.rm = TRUE)
    
    if (suma_salida >= 1) {
      matriz[s, ] <- matriz[s, ] / (suma_salida + 0.001)
      matriz[s, s] <- 0
      suma_salida <- sum(matriz[s, ], na.rm = TRUE)
    }
    
    matriz[s, s] <- 1 - suma_salida
  }
  
  matriz
}

crear_matriz_intervencion_psa <- function(matriz_base,
                                          reduccion_progresion,
                                          reduccion_hospitalizacion) {
  
  matriz_int <- matriz_base
  
  matriz_int["S1", "S2"] <- matriz_base["S1", "S2"] * (1 - reduccion_progresion)
  matriz_int["S1", "S4"] <- matriz_base["S1", "S4"] * (1 - reduccion_progresion)
  matriz_int["S4", "S5"] <- matriz_base["S4", "S5"] * (1 - reduccion_progresion)
  
  matriz_int["S2", "S3"] <- matriz_base["S2", "S3"] * (1 - reduccion_hospitalizacion)
  matriz_int["S5", "S3"] <- matriz_base["S5", "S3"] * (1 - reduccion_hospitalizacion)
  
  for (s in c("S1", "S2", "S3", "S4", "S5")) {
    matriz_int[s, s] <- 0
    matriz_int[s, s] <- 1 - sum(matriz_int[s, ], na.rm = TRUE)
  }
  
  matriz_int
}

# ------------------------------------------------------------
# 9. Simulación Markov
# ------------------------------------------------------------

simular_markov_psa <- function(matriz_transicion,
                               costos_directos_vector,
                               costos_social_vector,
                               dw_vector,
                               costo_muerte_chagas,
                               yll_promedio_por_muerte,
                               costo_programatico_anual_clp = 0,
                               horizonte = 10,
                               descuento_costos = 0.03,
                               descuento_salud = 0.03) {
  
  estado_inicio <- cohorte_inicial
  
  acumulado <- tibble(
    costo_sistema_desc_clp = 0,
    costo_social_desc_clp = 0,
    yld_desc = 0,
    yll_desc = 0,
    daly_desc = 0,
    muertes_chagas = 0,
    muertes_otras = 0,
    final_S3 = 0
  )
  
  for (ciclo in 1:horizonte) {
    
    flujos <- sweep(matriz_transicion, 1, estado_inicio, "*")
    estado_fin <- colSums(flujos)
    estado_promedio <- (estado_inicio + estado_fin) / 2
    
    factor_desc_costos <- 1 / ((1 + descuento_costos) ^ (ciclo - 1))
    factor_desc_salud <- 1 / ((1 + descuento_salud) ^ (ciclo - 1))
    
    muertes_chagas_ciclo <- sum(flujos[estados_vivos, "D1"], na.rm = TRUE)
    muertes_otras_ciclo <- sum(flujos[estados_vivos, "D2"], na.rm = TRUE)
    
    costo_sistema_ciclo <- sum(
      estado_promedio[estados_vivos] *
        costos_directos_vector[estados_vivos],
      na.rm = TRUE
    ) + costo_programatico_anual_clp
    
    costo_social_estados <- sum(
      estado_promedio[estados_vivos] *
        costos_social_vector[estados_vivos],
      na.rm = TRUE
    )
    
    costo_social_mortalidad <- muertes_chagas_ciclo * costo_muerte_chagas
    
    costo_social_ciclo <- costo_social_estados +
      costo_social_mortalidad +
      costo_programatico_anual_clp
    
    yld_ciclo <- sum(
      estado_promedio[estados_vivos] *
        dw_vector[estados_vivos],
      na.rm = TRUE
    )
    
    yll_ciclo <- muertes_chagas_ciclo * yll_promedio_por_muerte
    
    daly_ciclo <- yld_ciclo + yll_ciclo
    
    acumulado$costo_sistema_desc_clp <-
      acumulado$costo_sistema_desc_clp + costo_sistema_ciclo * factor_desc_costos
    
    acumulado$costo_social_desc_clp <-
      acumulado$costo_social_desc_clp + costo_social_ciclo * factor_desc_costos
    
    acumulado$yld_desc <-
      acumulado$yld_desc + yld_ciclo * factor_desc_salud
    
    acumulado$yll_desc <-
      acumulado$yll_desc + yll_ciclo * factor_desc_salud
    
    acumulado$daly_desc <-
      acumulado$daly_desc + daly_ciclo * factor_desc_salud
    
    acumulado$muertes_chagas <-
      acumulado$muertes_chagas + muertes_chagas_ciclo
    
    acumulado$muertes_otras <-
      acumulado$muertes_otras + muertes_otras_ciclo
    
    acumulado$final_S3 <- estado_fin["S3"]
    
    estado_inicio <- estado_fin
  }
  
  acumulado
}

# ------------------------------------------------------------
# 10. Una iteración PSA
# ------------------------------------------------------------

simular_iteracion_psa <- function(iteracion) {
  
  # Progresión clínica
  p_S1_S2 <- sample_triangular_param("p_S1_S2")
  p_S1_S4 <- sample_triangular_param("p_S1_S4")
  p_S2_S3 <- sample_triangular_param("p_S2_S3")
  p_S3_D1 <- sample_triangular_param("p_S3_D1")
  p_S4_S5 <- sample_triangular_param("p_S4_S5")
  p_S5_S3 <- sample_triangular_param("p_S5_S3")
  
  # Mortalidad Chagas por estado desde eventos/persona-años
  ev_S1_D1 <- obtener_eventos_persona_anios(mortalidad_chagas_estado, "S1", "muertes_chagas")
  ev_S2_D1 <- obtener_eventos_persona_anios(mortalidad_chagas_estado, "S2", "muertes_chagas")
  ev_S4_D1 <- obtener_eventos_persona_anios(mortalidad_chagas_estado, "S4", "muertes_chagas")
  ev_S5_D1 <- obtener_eventos_persona_anios(mortalidad_chagas_estado, "S5", "muertes_chagas")
  
  p_S1_D1 <- sample_beta_eventos(ev_S1_D1$eventos, ev_S1_D1$persona_anios)
  p_S2_D1 <- sample_beta_eventos(ev_S2_D1$eventos, ev_S2_D1$persona_anios)
  p_S4_D1 <- sample_beta_eventos(ev_S4_D1$eventos, ev_S4_D1$persona_anios)
  p_S5_D1 <- sample_beta_eventos(ev_S5_D1$eventos, ev_S5_D1$persona_anios)
  
  # Mortalidad otras causas por estado
  ev_S1_D2 <- obtener_eventos_persona_anios(mortalidad_otras_estado, "S1", "muertes_otras")
  ev_S2_D2 <- obtener_eventos_persona_anios(mortalidad_otras_estado, "S2", "muertes_otras")
  ev_S4_D2 <- obtener_eventos_persona_anios(mortalidad_otras_estado, "S4", "muertes_otras")
  ev_S5_D2 <- obtener_eventos_persona_anios(mortalidad_otras_estado, "S5", "muertes_otras")
  
  p_S1_D2 <- sample_beta_eventos(ev_S1_D2$eventos, ev_S1_D2$persona_anios)
  p_S2_D2 <- sample_beta_eventos(ev_S2_D2$eventos, ev_S2_D2$persona_anios)
  p_S3_D2 <- p_S2_D2
  p_S4_D2 <- sample_beta_eventos(ev_S4_D2$eventos, ev_S4_D2$persona_anios)
  p_S5_D2 <- sample_beta_eventos(ev_S5_D2$eventos, ev_S5_D2$persona_anios)
  
  params <- list(
    p_S1_S2 = limitar_prob(p_S1_S2),
    p_S1_S4 = limitar_prob(p_S1_S4),
    p_S2_S3 = limitar_prob(p_S2_S3),
    p_S3_D1 = limitar_prob(p_S3_D1),
    p_S4_S5 = limitar_prob(p_S4_S5),
    p_S5_S3 = limitar_prob(p_S5_S3),
    p_S1_D1 = limitar_prob(p_S1_D1),
    p_S2_D1 = limitar_prob(p_S2_D1),
    p_S4_D1 = limitar_prob(p_S4_D1),
    p_S5_D1 = limitar_prob(p_S5_D1),
    p_S1_D2 = limitar_prob(p_S1_D2),
    p_S2_D2 = limitar_prob(p_S2_D2),
    p_S3_D2 = limitar_prob(p_S3_D2),
    p_S4_D2 = limitar_prob(p_S4_D2),
    p_S5_D2 = limitar_prob(p_S5_D2)
  )
  
  matriz_base <- crear_matriz_base_psa(params)
  
  # Efectos de intervención
  reduccion_progresion <- sample_cascada_param("reduccion_progresion_clinica")
  reduccion_hospitalizacion <- sample_cascada_param("reduccion_hospitalizacion")
  
  matriz_intervencion <- crear_matriz_intervencion_psa(
    matriz_base = matriz_base,
    reduccion_progresion = reduccion_progresion,
    reduccion_hospitalizacion = reduccion_hospitalizacion
  )
  
  # Costos y DW
  productividad_anual <- rgamma_media_cv(
    n = 1,
    media = productividad_anual_media,
    cv = cv_productividad
  )
  
  costos_directos_vector <- sapply(
    costo_directo_base,
    function(x) rgamma_media_cv(1, x, cv_costos)
  )
  
  names(costos_directos_vector) <- names(costo_directo_base)
  
  dw_vector <- sapply(
    dw_base,
    function(x) {
      if (is.na(x) || x <= 0) {
        0
      } else {
        limitar_prob(
          rtriang(1, min = x * 0.90, mode = x, max = x * 1.10),
          0,
          1
        )
      }
    }
  )
  
  names(dw_vector) <- names(dw_base)
  
  costos_social_vector <- costos_directos_vector + (dw_vector * productividad_anual)
  
  costo_muerte_chagas <- rgamma_media_cv(
    n = 1,
    media = costo_muerte_chagas_base,
    cv = cv_costos
  )
  
  yll_promedio_por_muerte <- rtriang(
    n = 1,
    min = yll_promedio_base * 0.90,
    mode = yll_promedio_base,
    max = yll_promedio_base * 1.10
  )
  
  costo_programatico <- rtriang(
    n = 1,
    min = costo_programatico_bajo,
    mode = costo_programatico_base,
    max = costo_programatico_alto
  )
  
  # Simular estrategias
  base <- simular_markov_psa(
    matriz_transicion = matriz_base,
    costos_directos_vector = costos_directos_vector,
    costos_social_vector = costos_social_vector,
    dw_vector = dw_vector,
    costo_muerte_chagas = costo_muerte_chagas,
    yll_promedio_por_muerte = yll_promedio_por_muerte,
    costo_programatico_anual_clp = 0,
    horizonte = horizonte,
    descuento_costos = descuento_costos,
    descuento_salud = descuento_salud
  )
  
  interv <- simular_markov_psa(
    matriz_transicion = matriz_intervencion,
    costos_directos_vector = costos_directos_vector,
    costos_social_vector = costos_social_vector,
    dw_vector = dw_vector,
    costo_muerte_chagas = costo_muerte_chagas,
    yll_promedio_por_muerte = yll_promedio_por_muerte,
    costo_programatico_anual_clp = costo_programatico,
    horizonte = horizonte,
    descuento_costos = descuento_costos,
    descuento_salud = descuento_salud
  )
  
  costo_incremental_sistema <- interv$costo_sistema_desc_clp - base$costo_sistema_desc_clp
  costo_incremental_social <- interv$costo_social_desc_clp - base$costo_social_desc_clp
  
  dalys_evitados <- base$daly_desc - interv$daly_desc
  yld_evitados <- base$yld_desc - interv$yld_desc
  yll_evitados <- base$yll_desc - interv$yll_desc
  
  tibble(
    iteracion = iteracion,
    
    costo_sistema_base_clp = base$costo_sistema_desc_clp,
    costo_sistema_intervencion_clp = interv$costo_sistema_desc_clp,
    costo_incremental_sistema_clp = costo_incremental_sistema,
    
    costo_social_base_clp = base$costo_social_desc_clp,
    costo_social_intervencion_clp = interv$costo_social_desc_clp,
    costo_incremental_social_clp = costo_incremental_social,
    
    daly_base = base$daly_desc,
    daly_intervencion = interv$daly_desc,
    dalys_evitados = dalys_evitados,
    
    yld_evitados = yld_evitados,
    yll_evitados = yll_evitados,
    
    muertes_chagas_base = base$muertes_chagas,
    muertes_chagas_intervencion = interv$muertes_chagas,
    muertes_chagas_evitadas = base$muertes_chagas - interv$muertes_chagas,
    
    muertes_otras_base = base$muertes_otras,
    muertes_otras_intervencion = interv$muertes_otras,
    muertes_otras_diferencia = base$muertes_otras - interv$muertes_otras,
    
    diferencia_final_S3 = base$final_S3 - interv$final_S3,
    
    icer_sistema_clp_por_daly =
      ifelse(dalys_evitados > 0,
             costo_incremental_sistema / dalys_evitados,
             NA_real_),
    
    icer_social_clp_por_daly =
      ifelse(dalys_evitados > 0,
             costo_incremental_social / dalys_evitados,
             NA_real_),
    
    icer_sistema_usd_por_daly =
      icer_sistema_clp_por_daly / tipo_cambio_clp_por_usd,
    
    icer_social_usd_por_daly =
      icer_social_clp_por_daly / tipo_cambio_clp_por_usd,
    
    dominante_sistema =
      costo_incremental_sistema < 0 & dalys_evitados > 0,
    
    dominante_social =
      costo_incremental_social < 0 & dalys_evitados > 0,
    
    mas_efectiva =
      dalys_evitados > 0,
    
    reduccion_progresion = reduccion_progresion,
    reduccion_hospitalizacion = reduccion_hospitalizacion,
    costo_programatico_anual_clp = costo_programatico,
    productividad_anual_clp = productividad_anual
  )
}

# ------------------------------------------------------------
# 11. Ejecutar PSA
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("INICIANDO MONTE CARLO / PSA\n")
cat("Número de simulaciones:", n_sim, "\n")
cat("============================================================\n")

resultados_psa_markov <- bind_rows(
  lapply(seq_len(n_sim), simular_iteracion_psa)
)

# ------------------------------------------------------------
# 12. Resumen PSA
# ------------------------------------------------------------

q025 <- function(x) quantile(x, 0.025, na.rm = TRUE)
q500 <- function(x) quantile(x, 0.500, na.rm = TRUE)
q975 <- function(x) quantile(x, 0.975, na.rm = TRUE)

resumen_psa_markov <- resultados_psa_markov %>%
  summarise(
    n_sim = n(),
    
    prob_mas_efectiva = mean(mas_efectiva, na.rm = TRUE),
    prob_dominante_sistema = mean(dominante_sistema, na.rm = TRUE),
    prob_dominante_social = mean(dominante_social, na.rm = TRUE),
    
    costo_incremental_sistema_media = mean(costo_incremental_sistema_clp, na.rm = TRUE),
    costo_incremental_sistema_p2_5 = q025(costo_incremental_sistema_clp),
    costo_incremental_sistema_mediana = q500(costo_incremental_sistema_clp),
    costo_incremental_sistema_p97_5 = q975(costo_incremental_sistema_clp),
    
    costo_incremental_social_media = mean(costo_incremental_social_clp, na.rm = TRUE),
    costo_incremental_social_p2_5 = q025(costo_incremental_social_clp),
    costo_incremental_social_mediana = q500(costo_incremental_social_clp),
    costo_incremental_social_p97_5 = q975(costo_incremental_social_clp),
    
    dalys_evitados_media = mean(dalys_evitados, na.rm = TRUE),
    dalys_evitados_p2_5 = q025(dalys_evitados),
    dalys_evitados_mediana = q500(dalys_evitados),
    dalys_evitados_p97_5 = q975(dalys_evitados),
    
    icer_sistema_mediana_clp = q500(icer_sistema_clp_por_daly),
    icer_sistema_p2_5_clp = q025(icer_sistema_clp_por_daly),
    icer_sistema_p97_5_clp = q975(icer_sistema_clp_por_daly),
    
    icer_social_mediana_clp = q500(icer_social_clp_por_daly),
    icer_social_p2_5_clp = q025(icer_social_clp_por_daly),
    icer_social_p97_5_clp = q975(icer_social_clp_por_daly),
    
    icer_sistema_mediana_usd = icer_sistema_mediana_clp / tipo_cambio_clp_por_usd,
    icer_social_mediana_usd = icer_social_mediana_clp / tipo_cambio_clp_por_usd
  )

# ------------------------------------------------------------
# 13. CEAC: Cost-effectiveness acceptability curve
# ------------------------------------------------------------

umbrales_clp <- seq(0, 30000000, by = 500000)

ceac_markov <- expand_grid(
  umbral_clp_por_daly = umbrales_clp,
  perspectiva = c("Sistema de salud", "Social")
) %>%
  rowwise() %>%
  mutate(
    prob_costo_efectiva = case_when(
      perspectiva == "Sistema de salud" ~
        mean(
          umbral_clp_por_daly * resultados_psa_markov$dalys_evitados -
            resultados_psa_markov$costo_incremental_sistema_clp > 0,
          na.rm = TRUE
        ),
      perspectiva == "Social" ~
        mean(
          umbral_clp_por_daly * resultados_psa_markov$dalys_evitados -
            resultados_psa_markov$costo_incremental_social_clp > 0,
          na.rm = TRUE
        )
    ),
    umbral_usd_por_daly = umbral_clp_por_daly / tipo_cambio_clp_por_usd
  ) %>%
  ungroup()

probabilidad_costo_efectividad <- ceac_markov %>%
  filter(
    umbral_clp_por_daly %in% c(
      0,
      1000000,
      5000000,
      10000000,
      20000000,
      30000000
    )
  )

# ------------------------------------------------------------
# 14. Clasificación de cuadrantes
# ------------------------------------------------------------

cuadrantes_psa <- resultados_psa_markov %>%
  mutate(
    cuadrante_sistema = case_when(
      costo_incremental_sistema_clp < 0 & dalys_evitados > 0 ~
        "Dominante",
      costo_incremental_sistema_clp >= 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_sistema_clp < 0 & dalys_evitados <= 0 ~
        "Menor costo y menor efecto",
      TRUE ~ "Dominada/no efectiva"
    ),
    cuadrante_social = case_when(
      costo_incremental_social_clp < 0 & dalys_evitados > 0 ~
        "Dominante",
      costo_incremental_social_clp >= 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_social_clp < 0 & dalys_evitados <= 0 ~
        "Menor costo y menor efecto",
      TRUE ~ "Dominada/no efectiva"
    )
  ) %>%
  count(cuadrante_sistema, cuadrante_social, name = "n") %>%
  mutate(
    porcentaje = n / sum(n) * 100
  )

# ------------------------------------------------------------
# 15. Imprimir resultados
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("RESUMEN PSA MARKOV\n")
cat("============================================================\n")
print(resumen_psa_markov, width = Inf)

cat("\n============================================================\n")
cat("PROBABILIDAD DE COSTO-EFECTIVIDAD\n")
cat("============================================================\n")
print(probabilidad_costo_efectividad, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("CUADRANTES PSA\n")
cat("============================================================\n")
print(cuadrantes_psa, n = Inf, width = Inf)

# ------------------------------------------------------------
# 16. Guardar resultados
# ------------------------------------------------------------

saveRDS(
  resultados_psa_markov,
  file.path(ruta_markov, "resultados_psa_markov.rds")
)

saveRDS(
  resumen_psa_markov,
  file.path(ruta_markov, "resumen_psa_markov.rds")
)

saveRDS(
  ceac_markov,
  file.path(ruta_markov, "ceac_markov.rds")
)

saveRDS(
  probabilidad_costo_efectividad,
  file.path(ruta_markov, "probabilidad_costo_efectividad.rds")
)

saveRDS(
  cuadrantes_psa,
  file.path(ruta_markov, "cuadrantes_psa.rds")
)

write_xlsx(
  list(
    "Resumen_PSA" = resumen_psa_markov,
    "Resultados_PSA" = resultados_psa_markov,
    "CEAC" = ceac_markov,
    "Probabilidad_CE" = probabilidad_costo_efectividad,
    "Cuadrantes" = cuadrantes_psa
  ),
  file.path(ruta_markov, "monte_carlo_psa_markov_chagas.xlsx")
)

cat("\n============================================================\n")
cat("SCRIPT 18 FINALIZADO: MONTE CARLO / PSA\n")
cat("Simulaciones:", n_sim, "\n")
cat("Carpeta:", ruta_markov, "\n")
cat("============================================================\n")

print(resumen_psa_markov, width = Inf)
print(probabilidad_costo_efectividad, n = Inf, width = Inf)
print(cuadrantes_psa, n = Inf, width = Inf)


# ------------------------------------------------------------
# 11. Ejecutar PSA final con 10.000 simulaciones
# ------------------------------------------------------------

set.seed(1234)

n_sim <- 10000

cat("\n============================================================\n")
cat("INICIANDO MONTE CARLO / PSA FINAL\n")
cat("Número de simulaciones:", n_sim, "\n")
cat("============================================================\n")

resultados_psa_markov <- bind_rows(
  lapply(seq_len(n_sim), simular_iteracion_psa)
)

# ------------------------------------------------------------
# 12. Resumen PSA
# ------------------------------------------------------------

q025 <- function(x) quantile(x, 0.025, na.rm = TRUE)
q500 <- function(x) quantile(x, 0.500, na.rm = TRUE)
q975 <- function(x) quantile(x, 0.975, na.rm = TRUE)

resumen_psa_markov <- resultados_psa_markov %>%
  summarise(
    n_sim = n(),
    
    prob_mas_efectiva = mean(mas_efectiva, na.rm = TRUE),
    prob_dominante_sistema = mean(dominante_sistema, na.rm = TRUE),
    prob_dominante_social = mean(dominante_social, na.rm = TRUE),
    
    costo_incremental_sistema_media = mean(costo_incremental_sistema_clp, na.rm = TRUE),
    costo_incremental_sistema_p2_5 = q025(costo_incremental_sistema_clp),
    costo_incremental_sistema_mediana = q500(costo_incremental_sistema_clp),
    costo_incremental_sistema_p97_5 = q975(costo_incremental_sistema_clp),
    
    costo_incremental_social_media = mean(costo_incremental_social_clp, na.rm = TRUE),
    costo_incremental_social_p2_5 = q025(costo_incremental_social_clp),
    costo_incremental_social_mediana = q500(costo_incremental_social_clp),
    costo_incremental_social_p97_5 = q975(costo_incremental_social_clp),
    
    dalys_evitados_media = mean(dalys_evitados, na.rm = TRUE),
    dalys_evitados_p2_5 = q025(dalys_evitados),
    dalys_evitados_mediana = q500(dalys_evitados),
    dalys_evitados_p97_5 = q975(dalys_evitados),
    
    icer_sistema_mediana_clp = q500(icer_sistema_clp_por_daly),
    icer_sistema_p2_5_clp = q025(icer_sistema_clp_por_daly),
    icer_sistema_p97_5_clp = q975(icer_sistema_clp_por_daly),
    
    icer_social_mediana_clp = q500(icer_social_clp_por_daly),
    icer_social_p2_5_clp = q025(icer_social_clp_por_daly),
    icer_social_p97_5_clp = q975(icer_social_clp_por_daly),
    
    icer_sistema_mediana_usd = icer_sistema_mediana_clp / tipo_cambio_clp_por_usd,
    icer_social_mediana_usd = icer_social_mediana_clp / tipo_cambio_clp_por_usd
  )

# ------------------------------------------------------------
# 13. CEAC: Cost-effectiveness acceptability curve
# ------------------------------------------------------------

umbrales_clp <- seq(0, 30000000, by = 500000)

ceac_markov <- expand_grid(
  umbral_clp_por_daly = umbrales_clp,
  perspectiva = c("Sistema de salud", "Social")
) %>%
  rowwise() %>%
  mutate(
    prob_costo_efectiva = case_when(
      perspectiva == "Sistema de salud" ~
        mean(
          umbral_clp_por_daly * resultados_psa_markov$dalys_evitados -
            resultados_psa_markov$costo_incremental_sistema_clp > 0,
          na.rm = TRUE
        ),
      perspectiva == "Social" ~
        mean(
          umbral_clp_por_daly * resultados_psa_markov$dalys_evitados -
            resultados_psa_markov$costo_incremental_social_clp > 0,
          na.rm = TRUE
        )
    ),
    umbral_usd_por_daly = umbral_clp_por_daly / tipo_cambio_clp_por_usd
  ) %>%
  ungroup()

probabilidad_costo_efectividad <- ceac_markov %>%
  filter(
    umbral_clp_por_daly %in% c(
      0,
      1000000,
      5000000,
      10000000,
      20000000,
      30000000
    )
  )

# ------------------------------------------------------------
# 14. Clasificación de cuadrantes
# ------------------------------------------------------------

cuadrantes_psa <- resultados_psa_markov %>%
  mutate(
    cuadrante_sistema = case_when(
      costo_incremental_sistema_clp < 0 & dalys_evitados > 0 ~
        "Dominante",
      costo_incremental_sistema_clp >= 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_sistema_clp < 0 & dalys_evitados <= 0 ~
        "Menor costo y menor efecto",
      TRUE ~ "Dominada/no efectiva"
    ),
    cuadrante_social = case_when(
      costo_incremental_social_clp < 0 & dalys_evitados > 0 ~
        "Dominante",
      costo_incremental_social_clp >= 0 & dalys_evitados > 0 ~
        "Más efectiva y más costosa",
      costo_incremental_social_clp < 0 & dalys_evitados <= 0 ~
        "Menor costo y menor efecto",
      TRUE ~ "Dominada/no efectiva"
    )
  ) %>%
  count(cuadrante_sistema, cuadrante_social, name = "n") %>%
  mutate(
    porcentaje = n / sum(n) * 100
  )

# ------------------------------------------------------------
# 15. Imprimir resultados
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("RESUMEN PSA MARKOV FINAL\n")
cat("============================================================\n")
print(resumen_psa_markov, width = Inf)

cat("\n============================================================\n")
cat("PROBABILIDAD DE COSTO-EFECTIVIDAD\n")
cat("============================================================\n")
print(probabilidad_costo_efectividad, n = Inf, width = Inf)

cat("\n============================================================\n")
cat("CUADRANTES PSA\n")
cat("============================================================\n")
print(cuadrantes_psa, n = Inf, width = Inf)

# ------------------------------------------------------------
# 16. Guardar resultados actualizados
# ------------------------------------------------------------

saveRDS(
  resultados_psa_markov,
  file.path(ruta_markov, "resultados_psa_markov.rds")
)

saveRDS(
  resumen_psa_markov,
  file.path(ruta_markov, "resumen_psa_markov.rds")
)

saveRDS(
  ceac_markov,
  file.path(ruta_markov, "ceac_markov.rds")
)

saveRDS(
  probabilidad_costo_efectividad,
  file.path(ruta_markov, "probabilidad_costo_efectividad.rds")
)

saveRDS(
  cuadrantes_psa,
  file.path(ruta_markov, "cuadrantes_psa.rds")
)

write_xlsx(
  list(
    "Resumen_PSA" = resumen_psa_markov,
    "Resultados_PSA" = resultados_psa_markov,
    "CEAC" = ceac_markov,
    "Probabilidad_CE" = probabilidad_costo_efectividad,
    "Cuadrantes" = cuadrantes_psa
  ),
  file.path(ruta_markov, "monte_carlo_psa_markov_chagas.xlsx")
)

cat("\n============================================================\n")
cat("PSA FINALIZADO CON 10.000 SIMULACIONES\n")
cat("Carpeta:", ruta_markov, "\n")
cat("============================================================\n")

print(resumen_psa_markov, width = Inf)
print(probabilidad_costo_efectividad, n = Inf, width = Inf)
print(cuadrantes_psa, n = Inf, width = Inf)



while (!is.null(dev.list())) dev.off()
install.packages("ragg")
library(ragg)

# ============================================================
# 19_figuras_markov_chagas_lancet_style.R
# Capítulo 3
# Figuras del modelo Markov + PSA
# Estilo editorial sobrio tipo Lancet: pastel, bordes, alta resolución
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(scales)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")
ruta_figuras <- file.path(ruta_markov, "figuras_lancet_style")

if (!dir.exists(ruta_figuras)) {
  dir.create(ruta_figuras, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Cargar resultados del modelo
# ------------------------------------------------------------

trayectorias_markov <- readRDS(file.path(ruta_markov, "trayectorias_markov_base.rds"))
resumen_markov_estrategias <- readRDS(file.path(ruta_markov, "resumen_markov_estrategias.rds"))
comparacion_incremental <- readRDS(file.path(ruta_markov, "comparacion_incremental_icer.rds"))

resultados_sensibilidad <- readRDS(file.path(ruta_markov, "resultados_sensibilidad_deterministica.rds"))
tabla_tornado_sistema <- readRDS(file.path(ruta_markov, "tabla_tornado_sistema_icer.rds"))

resultados_psa_markov <- readRDS(file.path(ruta_markov, "resultados_psa_markov.rds"))
resumen_psa_markov <- readRDS(file.path(ruta_markov, "resumen_psa_markov.rds"))
ceac_markov <- readRDS(file.path(ruta_markov, "ceac_markov.rds"))
cuadrantes_psa <- readRDS(file.path(ruta_markov, "cuadrantes_psa.rds"))

# ------------------------------------------------------------
# 3. Parámetros gráficos generales
# ------------------------------------------------------------

tipo_cambio_clp_por_usd <- 950

pal_estrategias <- c(
  "Usual care" = "#9BB7D4",
  "Active case-finding" = "#F4A582"
)

pal_perspectiva <- c(
  "Health system" = "#8DD3C7",
  "Societal" = "#BEBADA"
)

pal_estados <- c(
  "Indeterminate/asymptomatic" = "#A6CEE3",
  "Non-severe cardiac" = "#B2DF8A",
  "Severe/complicated or hospitalised" = "#FDBF6F",
  "Digestive" = "#CAB2D6",
  "Mixed/other organs" = "#FFFF99",
  "Chagas-related death" = "#FB9A99",
  "Other-cause death" = "#BDBDBD"
)

pal_tornado <- c(
  "Lower ICER" = "#8DD3C7",
  "Higher ICER" = "#F4A582"
)

theme_chagas_lancet <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title = element_text(
        face = "bold",
        size = base_size + 2,
        colour = "#1A1A1A",
        margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        size = base_size - 1,
        colour = "#4D4D4D",
        margin = margin(b = 8)
      ),
      plot.caption = element_text(
        size = base_size - 3,
        colour = "#666666",
        hjust = 0
      ),
      axis.title = element_text(
        face = "bold",
        colour = "#1A1A1A"
      ),
      axis.text = element_text(
        colour = "#1A1A1A"
      ),
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1),
      panel.grid.major = element_line(
        colour = "#E6E6E6",
        linewidth = 0.25
      ),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(
        colour = "#2B2B2B",
        fill = NA,
        linewidth = 0.45
      ),
      axis.line = element_line(
        colour = "#2B2B2B",
        linewidth = 0.25
      ),
      strip.background = element_rect(
        fill = "#F7F7F7",
        colour = "#2B2B2B",
        linewidth = 0.35
      ),
      strip.text = element_text(
        face = "bold",
        colour = "#1A1A1A"
      ),
      plot.background = element_rect(
        fill = "white",
        colour = NA
      ),
      panel.background = element_rect(
        fill = "white",
        colour = NA
      )
    )
}

guardar_figura <- function(plot, nombre, width = 7.5, height = 5.2) {
  
  archivo_png <- file.path(ruta_figuras, paste0(nombre, ".png"))
  archivo_tiff <- file.path(ruta_figuras, paste0(nombre, ".tiff"))
  archivo_pdf <- file.path(ruta_figuras, paste0(nombre, ".pdf"))
  
  # PNG
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(
      filename = archivo_png,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      device = ragg::agg_png,
      bg = "white"
    )
  } else {
    ggsave(
      filename = archivo_png,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      bg = "white"
    )
  }
  
  # TIFF
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(
      filename = archivo_tiff,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      device = ragg::agg_tiff,
      bg = "white"
    )
  } else {
    ggsave(
      filename = archivo_tiff,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      compression = "lzw",
      bg = "white"
    )
  }
  
  # PDF
  if (capabilities("cairo")) {
    ggsave(
      filename = archivo_pdf,
      plot = plot,
      width = width,
      height = height,
      device = cairo_pdf,
      bg = "white"
    )
  } else {
    ggsave(
      filename = archivo_pdf,
      plot = plot,
      width = width,
      height = height,
      device = "pdf",
      bg = "white"
    )
  }
}
# ------------------------------------------------------------
# 4. Preparar datos comunes
# ------------------------------------------------------------

psa_plot <- resultados_psa_markov %>%
  mutate(
    costo_incremental_sistema_mill_clp = costo_incremental_sistema_clp / 1e6,
    costo_incremental_social_mill_clp = costo_incremental_social_clp / 1e6,
    icer_sistema_usd_por_daly = icer_sistema_clp_por_daly / tipo_cambio_clp_por_usd,
    icer_social_usd_por_daly = icer_social_clp_por_daly / tipo_cambio_clp_por_usd
  )

trayectorias_plot <- trayectorias_markov %>%
  mutate(
    strategy = case_when(
      estrategia == "Atención habitual" ~ "Usual care",
      estrategia == "Búsqueda activa territorial" ~ "Active case-finding",
      TRUE ~ estrategia
    )
  )

# ------------------------------------------------------------
# 5. Figura 1: Cost-effectiveness plane - sistema de salud
# ------------------------------------------------------------

umbral_lineas <- tibble(
  threshold_clp = c(1000000, 5000000, 10000000),
  threshold_label = c("1M CLP/DALY", "5M CLP/DALY", "10M CLP/DALY"),
  slope_mill = threshold_clp / 1e6
)

fig1_ce_plane_system <- ggplot(
  psa_plot,
  aes(x = dalys_evitados, y = costo_incremental_sistema_mill_clp)
) +
  geom_hline(yintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_abline(
    data = umbral_lineas,
    aes(intercept = 0, slope = slope_mill, linetype = threshold_label),
    colour = "#666666",
    linewidth = 0.45,
    inherit.aes = FALSE
  ) +
  geom_point(
    colour = "#8DD3C7",
    fill = "#8DD3C7",
    alpha = 0.35,
    size = 1.4,
    shape = 21,
    stroke = 0.1
  ) +
  labs(
    title = "Cost-effectiveness plane",
    subtitle = "Health system perspective, probabilistic sensitivity analysis",
    x = "DALYs averted",
    y = "Incremental cost (million CLP)",
    linetype = "Threshold"
  ) +
  scale_y_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet()

guardar_figura(fig1_ce_plane_system, "01_cost_effectiveness_plane_health_system", 7.5, 5.4)

# ------------------------------------------------------------
# 6. Figura 2: Cost-effectiveness plane - perspectiva social
# ------------------------------------------------------------

fig2_ce_plane_social <- ggplot(
  psa_plot,
  aes(x = dalys_evitados, y = costo_incremental_social_mill_clp)
) +
  geom_hline(yintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_point(
    colour = "#BEBADA",
    fill = "#BEBADA",
    alpha = 0.35,
    size = 1.4,
    shape = 21,
    stroke = 0.1
  ) +
  labs(
    title = "Cost-effectiveness plane",
    subtitle = "Societal perspective, probabilistic sensitivity analysis",
    x = "DALYs averted",
    y = "Incremental cost (million CLP)"
  ) +
  scale_y_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet()

guardar_figura(fig2_ce_plane_social, "02_cost_effectiveness_plane_societal", 7.5, 5.4)

# ------------------------------------------------------------
# 7. Figura 3: Cost-effectiveness acceptability curve
# ------------------------------------------------------------

ceac_plot <- ceac_markov %>%
  mutate(
    perspective = case_when(
      perspectiva == "Sistema de salud" ~ "Health system",
      perspectiva == "Social" ~ "Societal",
      TRUE ~ perspectiva
    ),
    threshold_million_clp = umbral_clp_por_daly / 1e6
  )

fig3_ceac <- ggplot(
  ceac_plot,
  aes(x = threshold_million_clp, y = prob_costo_efectiva, colour = perspective)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = pal_perspectiva) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1.02)) +
  scale_x_continuous(labels = label_number(accuracy = 1)) +
  labs(
    title = "Cost-effectiveness acceptability curve",
    subtitle = "Probability that active case-finding is cost-effective",
    x = "Willingness-to-pay threshold (million CLP per DALY averted)",
    y = "Probability of cost-effectiveness"
  ) +
  theme_chagas_lancet()

guardar_figura(fig3_ceac, "03_cost_effectiveness_acceptability_curve", 7.5, 5.2)

# ------------------------------------------------------------
# 8. Figura 4: CEAC zoom 0–5 millones CLP/DALY
# ------------------------------------------------------------

fig4_ceac_zoom <- ceac_plot %>%
  filter(threshold_million_clp <= 5) %>%
  ggplot(aes(x = threshold_million_clp, y = prob_costo_efectiva, colour = perspective)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = pal_perspectiva) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1.02)) +
  scale_x_continuous(labels = label_number(accuracy = 0.5)) +
  labs(
    title = "Cost-effectiveness acceptability curve",
    subtitle = "Zoomed view: low willingness-to-pay thresholds",
    x = "Willingness-to-pay threshold (million CLP per DALY averted)",
    y = "Probability of cost-effectiveness"
  ) +
  theme_chagas_lancet()

guardar_figura(fig4_ceac_zoom, "04_ceac_zoom_low_thresholds", 7.5, 5.2)

# ------------------------------------------------------------
# 9. Figura 5: Distribución de DALYs evitados
# ------------------------------------------------------------

dalys_q <- quantile(psa_plot$dalys_evitados, probs = c(0.025, 0.5, 0.975), na.rm = TRUE)

fig5_dalys <- ggplot(psa_plot, aes(x = dalys_evitados)) +
  geom_histogram(
    bins = 45,
    fill = "#A6CEE3",
    colour = "white",
    linewidth = 0.2,
    alpha = 0.95
  ) +
  geom_vline(xintercept = dalys_q[2], colour = "#1A1A1A", linewidth = 0.8) +
  geom_vline(xintercept = dalys_q[c(1, 3)], colour = "#666666", linewidth = 0.6, linetype = "dashed") +
  annotate(
    "text",
    x = dalys_q[2],
    y = Inf,
    label = paste0("Median = ", round(dalys_q[2], 0)),
    vjust = 1.6,
    hjust = -0.05,
    size = 3.6
  ) +
  labs(
    title = "Distribution of DALYs averted",
    subtitle = "Probabilistic sensitivity analysis, 10,000 simulations",
    x = "DALYs averted",
    y = "Number of simulations"
  ) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  scale_y_continuous(labels = label_number(big.mark = ",")) +
  theme_chagas_lancet()

guardar_figura(fig5_dalys, "05_distribution_dalys_averted", 7.5, 5.2)

# ------------------------------------------------------------
# 10. Figura 6: Distribución del ICER sistema
# ------------------------------------------------------------

icer_system_plot <- psa_plot %>%
  filter(is.finite(icer_sistema_usd_por_daly)) %>%
  mutate(
    icer_system_usd = icer_sistema_usd_por_daly
  )

icer_limits <- quantile(
  icer_system_plot$icer_system_usd,
  probs = c(0.005, 0.995),
  na.rm = TRUE
)

icer_q <- quantile(
  icer_system_plot$icer_system_usd,
  probs = c(0.025, 0.5, 0.975),
  na.rm = TRUE
)

fig6_icer_system <- ggplot(
  icer_system_plot,
  aes(x = icer_system_usd)
) +
  geom_histogram(
    bins = 50,
    fill = "#8DD3C7",
    colour = "white",
    linewidth = 0.2,
    alpha = 0.95
  ) +
  geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_vline(xintercept = icer_q[2], colour = "#1A1A1A", linewidth = 0.8) +
  geom_vline(xintercept = icer_q[c(1, 3)], colour = "#666666", linewidth = 0.6, linetype = "dashed") +
  coord_cartesian(xlim = icer_limits) +
  annotate(
    "text",
    x = icer_q[2],
    y = Inf,
    label = paste0("Median = ", round(icer_q[2], 0), " USD/DALY"),
    vjust = 1.6,
    hjust = -0.05,
    size = 3.6
  ) +
  labs(
    title = "Distribution of the ICER",
    subtitle = "Health system perspective",
    x = "ICER (USD per DALY averted)",
    y = "Number of simulations"
  ) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  scale_y_continuous(labels = label_number(big.mark = ",")) +
  theme_chagas_lancet()

guardar_figura(fig6_icer_system, "06_distribution_icer_health_system_usd", 7.5, 5.2)

# ------------------------------------------------------------
# 11. Figura 7: Tornado plot del ICER sistema
# ------------------------------------------------------------

traducir_escenario <- function(x) {
  case_when(
    x == "Descuento 0%" ~ "Discount rate 0%",
    x == "Descuento 5%" ~ "Discount rate 5%",
    x == "DW -10%" ~ "Disability weights -10%",
    x == "DW +10%" ~ "Disability weights +10%",
    x == "Costos directos -20%" ~ "Direct costs -20%",
    x == "Costos directos +20%" ~ "Direct costs +20%",
    x == "Costo programático bajo" ~ "Low programme cost",
    x == "Costo programático intensivo" ~ "Intensive programme cost",
    x == "Efecto intervención bajo" ~ "Low intervention effect",
    x == "Efecto intervención alto" ~ "High intervention effect",
    x == "Horizonte 20 años" ~ "20-year horizon",
    x == "Conservador combinado" ~ "Combined conservative scenario",
    x == "Optimista combinado" ~ "Combined optimistic scenario",
    TRUE ~ x
  )
}

tornado_plot_data <- tabla_tornado_sistema %>%
  mutate(
    scenario = traducir_escenario(escenario),
    difference_usd = diferencia_icer_sistema_usd,
    direction = if_else(difference_usd >= 0, "Higher ICER", "Lower ICER")
  ) %>%
  arrange(abs(difference_usd)) %>%
  slice_tail(n = 10) %>%
  mutate(
    scenario = factor(scenario, levels = scenario)
  )

fig7_tornado <- ggplot(
  tornado_plot_data,
  aes(x = difference_usd, y = scenario, fill = direction)
) +
  geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_col(width = 0.65, colour = "#2B2B2B", linewidth = 0.25) +
  scale_fill_manual(values = pal_tornado) +
  labs(
    title = "Deterministic sensitivity analysis",
    subtitle = "Largest changes in the health-system ICER",
    x = "Change in ICER versus base case (USD per DALY averted)",
    y = NULL
  ) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet()

guardar_figura(fig7_tornado, "07_tornado_icer_health_system", 7.5, 5.5)

# ------------------------------------------------------------
# 12. Figura 8: Trayectorias de estados vivos
# ------------------------------------------------------------

state_labels <- c(
  "S1" = "Indeterminate/asymptomatic",
  "S2" = "Non-severe cardiac",
  "S3" = "Severe/complicated or hospitalised",
  "S4" = "Digestive",
  "S5" = "Mixed/other organs",
  "D1" = "Chagas-related death",
  "D2" = "Other-cause death"
)

traj_living <- trayectorias_plot %>%
  select(strategy, ciclo, S1, S2, S3, S4, S5) %>%
  pivot_longer(
    cols = c(S1, S2, S3, S4, S5),
    names_to = "state_id",
    values_to = "people"
  ) %>%
  mutate(
    state = recode(state_id, !!!state_labels),
    people_thousands = people / 1000
  )

fig8_trajectories_living <- ggplot(
  traj_living,
  aes(x = ciclo, y = people_thousands, colour = strategy)
) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 1.7) +
  facet_wrap(~ state, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = pal_estrategias) +
  labs(
    title = "Projected clinical-state trajectories",
    subtitle = "Living states over a 10-year horizon",
    x = "Model cycle (year)",
    y = "People in state (thousands)"
  ) +
  scale_x_continuous(breaks = seq(1, 10, by = 1)) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  theme_chagas_lancet(base_size = 11)

guardar_figura(fig8_trajectories_living, "08_markov_living_state_trajectories", 8.2, 6.8)

# ------------------------------------------------------------
# 13. Figura 9: Muertes acumuladas por Chagas y otras causas
# ------------------------------------------------------------

traj_deaths <- trayectorias_plot %>%
  select(strategy, ciclo, D1, D2) %>%
  pivot_longer(
    cols = c(D1, D2),
    names_to = "state_id",
    values_to = "people"
  ) %>%
  mutate(
    state = recode(state_id, !!!state_labels)
  )

fig9_deaths <- ggplot(
  traj_deaths,
  aes(x = ciclo, y = people, colour = strategy)
) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 1.7) +
  facet_wrap(~ state, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = pal_estrategias) +
  labs(
    title = "Projected cumulative deaths",
    subtitle = "Chagas-related and other-cause deaths over 10 years",
    x = "Model cycle (year)",
    y = "Cumulative number of deaths"
  ) +
  scale_x_continuous(breaks = seq(1, 10, by = 1)) +
  scale_y_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet(base_size = 11)

guardar_figura(fig9_deaths, "09_projected_cumulative_deaths", 7.5, 6.0)

# ------------------------------------------------------------
# 14. Figura 10: Beneficios acumulados de la intervención
# ------------------------------------------------------------

benefits_plot <- trayectorias_plot %>%
  mutate(strategy_id = case_when(
    strategy == "Usual care" ~ "usual",
    strategy == "Active case-finding" ~ "active",
    TRUE ~ strategy
  )) %>%
  select(strategy_id, ciclo, S3, D1, daly_desc) %>%
  pivot_wider(
    names_from = strategy_id,
    values_from = c(S3, D1, daly_desc)
  ) %>%
  mutate(
    severe_or_hospitalised_cases_prevented = S3_usual - S3_active,
    chagas_deaths_averted = D1_usual - D1_active,
    dalys_averted_cumulative = cumsum(daly_desc_usual - daly_desc_active)
  ) %>%
  select(
    ciclo,
    severe_or_hospitalised_cases_prevented,
    chagas_deaths_averted,
    dalys_averted_cumulative
  ) %>%
  pivot_longer(
    cols = -ciclo,
    names_to = "outcome",
    values_to = "value"
  ) %>%
  mutate(
    outcome = case_when(
      outcome == "severe_or_hospitalised_cases_prevented" ~ "Fewer people in severe/complicated state",
      outcome == "chagas_deaths_averted" ~ "Chagas-related deaths averted",
      outcome == "dalys_averted_cumulative" ~ "Cumulative DALYs averted",
      TRUE ~ outcome
    )
  )

fig10_benefits <- ggplot(
  benefits_plot,
  aes(x = ciclo, y = value)
) +
  geom_line(colour = "#80B1D3", linewidth = 1.1) +
  geom_point(fill = "#80B1D3", colour = "#2B2B2B", shape = 21, size = 2.0, stroke = 0.25) +
  facet_wrap(~ outcome, scales = "free_y", ncol = 1) +
  labs(
    title = "Accumulated benefits of active case-finding",
    subtitle = "Differences versus usual care over 10 years",
    x = "Model cycle (year)",
    y = "Accumulated difference"
  ) +
  scale_x_continuous(breaks = seq(1, 10, by = 1)) +
  scale_y_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet(base_size = 11)

guardar_figura(fig10_benefits, "10_accumulated_intervention_benefits", 7.5, 6.5)

# ------------------------------------------------------------
# 15. Figura 11: Resumen determinístico base
# ------------------------------------------------------------

summary_costs <- resumen_markov_estrategias %>%
  mutate(
    strategy = case_when(
      estrategia == "Atención habitual" ~ "Usual care",
      estrategia == "Búsqueda activa territorial" ~ "Active case-finding",
      TRUE ~ estrategia
    ),
    health_system_cost_million_clp = costo_directo_sistema_total_desc_clp / 1e6,
    societal_cost_million_clp = costo_social_total_desc_clp / 1e6
  ) %>%
  select(strategy, health_system_cost_million_clp, societal_cost_million_clp) %>%
  pivot_longer(
    cols = -strategy,
    names_to = "cost_type",
    values_to = "cost_million_clp"
  ) %>%
  mutate(
    cost_type = case_when(
      cost_type == "health_system_cost_million_clp" ~ "Health system cost",
      cost_type == "societal_cost_million_clp" ~ "Societal cost",
      TRUE ~ cost_type
    )
  )

fig11_summary_costs <- ggplot(
  summary_costs,
  aes(x = cost_type, y = cost_million_clp, fill = strategy)
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.65,
    colour = "#2B2B2B",
    linewidth = 0.25
  ) +
  scale_fill_manual(values = pal_estrategias) +
  labs(
    title = "Discounted cumulative costs",
    subtitle = "Base-case deterministic Markov model, 10-year horizon",
    x = NULL,
    y = "Cost (million CLP)"
  ) +
  scale_y_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  theme_chagas_lancet()

guardar_figura(fig11_summary_costs, "11_base_case_discounted_costs", 7.2, 5.2)

# ------------------------------------------------------------
# 16. Figura 12: Distribución de costo incremental sistema
# ------------------------------------------------------------

cost_inc_q <- quantile(
  psa_plot$costo_incremental_sistema_mill_clp,
  probs = c(0.025, 0.5, 0.975),
  na.rm = TRUE
)

fig12_cost_increment <- ggplot(
  psa_plot,
  aes(x = costo_incremental_sistema_mill_clp)
) +
  geom_histogram(
    bins = 50,
    fill = "#FDBF6F",
    colour = "white",
    linewidth = 0.2,
    alpha = 0.95
  ) +
  geom_vline(xintercept = 0, colour = "#333333", linewidth = 0.35) +
  geom_vline(xintercept = cost_inc_q[2], colour = "#1A1A1A", linewidth = 0.8) +
  geom_vline(xintercept = cost_inc_q[c(1, 3)], colour = "#666666", linewidth = 0.6, linetype = "dashed") +
  labs(
    title = "Distribution of incremental costs",
    subtitle = "Health system perspective, probabilistic sensitivity analysis",
    x = "Incremental cost (million CLP)",
    y = "Number of simulations"
  ) +
  scale_x_continuous(labels = label_number(big.mark = ",", accuracy = 1)) +
  scale_y_continuous(labels = label_number(big.mark = ",")) +
  theme_chagas_lancet()

guardar_figura(fig12_cost_increment, "12_distribution_incremental_cost_health_system", 7.5, 5.2)

# ------------------------------------------------------------
# 17. Exportar datos usados en las figuras
# ------------------------------------------------------------

write_xlsx(
  list(
    "PSA_plot_data" = psa_plot,
    "CEAC_plot_data" = ceac_plot,
    "DALYs_quantiles" = tibble(
      statistic = c("p2.5", "median", "p97.5"),
      value = as.numeric(dalys_q)
    ),
    "ICER_system_quantiles_USD" = tibble(
      statistic = c("p2.5", "median", "p97.5"),
      value = as.numeric(icer_q)
    ),
    "Tornado_plot_data" = tornado_plot_data,
    "Trajectories_living" = traj_living,
    "Trajectories_deaths" = traj_deaths,
    "Benefits_plot_data" = benefits_plot,
    "Summary_costs" = summary_costs,
    "Cost_increment_quantiles" = tibble(
      statistic = c("p2.5", "median", "p97.5"),
      value_million_clp = as.numeric(cost_inc_q)
    )
  ),
  file.path(ruta_figuras, "datos_figuras_markov_chagas.xlsx")
)

cat("\n============================================================\n")
cat("SCRIPT 19 FINALIZADO: FIGURAS EXPORTADAS\n")
cat("Carpeta de figuras:", ruta_figuras, "\n")
cat("Formatos: PNG, TIFF y PDF\n")
cat("============================================================\n")

# ============================================================
# 20_tablas_finales_markov_chagas.R
# Capítulo 3
# Tablas finales ordenadas del modelo Markov
# Atención habitual vs búsqueda activa territorial
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(stringr)
library(writexl)
library(scales)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")
ruta_tablas <- file.path(ruta_markov, "tablas_finales")

if (!dir.exists(ruta_tablas)) {
  dir.create(ruta_tablas, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Función segura para cargar RDS
# ------------------------------------------------------------

leer_rds_markov <- function(nombre_archivo) {
  ruta <- file.path(ruta_markov, nombre_archivo)
  
  if (!file.exists(ruta)) {
    stop(paste("No se encontró el archivo:", nombre_archivo))
  }
  
  readRDS(ruta)
}

leer_rds_salida <- function(nombre_archivo) {
  ruta <- file.path(ruta_salida, nombre_archivo)
  
  if (!file.exists(ruta)) {
    stop(paste("No se encontró el archivo:", nombre_archivo))
  }
  
  readRDS(ruta)
}

# ------------------------------------------------------------
# 3. Cargar insumos principales
# ------------------------------------------------------------

estados_markov <- leer_rds_markov("estados_markov.rds")
costos_estado_markov <- leer_rds_markov("costos_estado_markov.rds")
costos_eventos_markov <- leer_rds_markov("costos_eventos_markov.rds")
distribucion_inicial_markov <- leer_rds_markov("distribucion_inicial_markov.rds")
perfiles_excluidos_modelo_base <- leer_rds_markov("perfiles_excluidos_modelo_base.rds")
mortalidad_chagas_estado <- leer_rds_markov("mortalidad_chagas_estado.rds")
mortalidad_otras_estado <- leer_rds_markov("mortalidad_otras_estado.rds")
parametros_transicion_markov <- leer_rds_markov("parametros_transicion_markov.rds")
estrategias_markov <- leer_rds_markov("estrategias_markov.rds")
parametros_cascada_programatica <- leer_rds_markov("parametros_cascada_programatica.rds")
matriz_transicion_base <- leer_rds_markov("matriz_transicion_base.rds")
validacion_matriz_transicion <- leer_rds_markov("validacion_matriz_transicion.rds")
validacion_mortalidad_base <- leer_rds_markov("validacion_mortalidad_base.rds")

trayectorias_markov <- leer_rds_markov("trayectorias_markov_base.rds")
resumen_markov_estrategias <- leer_rds_markov("resumen_markov_estrategias.rds")
comparacion_incremental <- leer_rds_markov("comparacion_incremental_icer.rds")
validacion_trayectorias <- leer_rds_markov("validacion_trayectorias_markov.rds")

resultados_sensibilidad <- leer_rds_markov("resultados_sensibilidad_deterministica.rds")
tabla_tornado_sistema <- leer_rds_markov("tabla_tornado_sistema_icer.rds")
validacion_sensibilidad <- leer_rds_markov("validacion_sensibilidad_deterministica.rds")

resultados_psa_markov <- leer_rds_markov("resultados_psa_markov.rds")
resumen_psa_markov <- leer_rds_markov("resumen_psa_markov.rds")
ceac_markov <- leer_rds_markov("ceac_markov.rds")
probabilidad_costo_efectividad <- leer_rds_markov("probabilidad_costo_efectividad.rds")
cuadrantes_psa <- leer_rds_markov("cuadrantes_psa.rds")

# ------------------------------------------------------------
# 4. Parámetros generales
# ------------------------------------------------------------

tipo_cambio_clp_por_usd <- 950

# ------------------------------------------------------------
# 5. Funciones auxiliares de traducción
# ------------------------------------------------------------

traducir_estrategia <- function(x) {
  case_when(
    x == "Atención habitual" ~ "Usual care",
    x == "Búsqueda activa territorial" ~ "Active territorial case-finding",
    x == "Intervención" ~ "Intervention",
    TRUE ~ x
  )
}

traducir_estado <- function(x) {
  case_when(
    x == "Crónica indeterminada/asintomática" ~ "Indeterminate/asymptomatic chronic infection",
    x == "Cardíaca no severa" ~ "Non-severe cardiac disease",
    x == "Crónica severa/complicada u hospitalizada" ~ "Severe/complicated or hospitalised chronic disease",
    x == "Digestiva" ~ "Digestive disease",
    x == "Mixta/otros órganos" ~ "Mixed/other organ involvement",
    x == "Muerte asociada a Chagas" ~ "Chagas-related death",
    x == "Muerte por otras causas" ~ "Other-cause death",
    TRUE ~ x
  )
}

traducir_escenario <- function(x) {
  case_when(
    x == "Caso base" ~ "Base case",
    x == "Descuento 0%" ~ "Discount rate 0%",
    x == "Descuento 5%" ~ "Discount rate 5%",
    x == "DW -10%" ~ "Disability weights -10%",
    x == "DW +10%" ~ "Disability weights +10%",
    x == "Costos directos -20%" ~ "Direct costs -20%",
    x == "Costos directos +20%" ~ "Direct costs +20%",
    x == "Costo programático bajo" ~ "Low programme cost",
    x == "Costo programático intensivo" ~ "Intensive programme cost",
    x == "Efecto intervención bajo" ~ "Low intervention effect",
    x == "Efecto intervención alto" ~ "High intervention effect",
    x == "Horizonte 20 años" ~ "20-year horizon",
    x == "Conservador combinado" ~ "Combined conservative scenario",
    x == "Optimista combinado" ~ "Combined optimistic scenario",
    TRUE ~ x
  )
}

# ------------------------------------------------------------
# 6. Tabla 0: resumen metodológico del modelo
# ------------------------------------------------------------

tabla_00_resumen_modelo <- tibble(
  item = c(
    "Model type",
    "Population",
    "Initial cohort size",
    "Cycle length",
    "Base-case horizon",
    "Comparator",
    "Intervention",
    "Main outcome",
    "Economic perspectives",
    "Discounting",
    "Currency",
    "Exchange rate",
    "Main uncertainty analyses"
  ),
  value = c(
    "State-transition Markov model with simplified competing risks",
    "Adult chronic Chagas disease cohort",
    as.character(sum(distribucion_inicial_markov$n, na.rm = TRUE)),
    "1 year",
    "10 years",
    "Usual care",
    "Active territorial case-finding, linkage and follow-up",
    "DALYs averted",
    "Health system and societal",
    "3% for costs and health outcomes in the base case",
    "CLP and USD",
    paste0(tipo_cambio_clp_por_usd, " CLP per USD"),
    "Deterministic sensitivity analysis and probabilistic sensitivity analysis with 10,000 simulations"
  )
)

# ------------------------------------------------------------
# 7. Tabla 1: estados y costos anuales
# ------------------------------------------------------------

tabla_01_estados_costos <- estados_markov %>%
  left_join(costos_estado_markov, by = c("estado_id", "estado")) %>%
  transmute(
    state_id = estado_id,
    state = traducir_estado(estado),
    state_type = case_when(
      tipo_estado == "Vivo" ~ "Living",
      tipo_estado == "Absorbente" ~ "Absorbing",
      TRUE ~ tipo_estado
    ),
    operational_definition = descripcion_operacional,
    annual_direct_cost_clp = costo_directo_anual_clp,
    annual_direct_cost_usd = costo_directo_anual_usd,
    disability_weight = disability_weight,
    annual_disability_cost_clp = costo_discapacidad_anual_clp,
    annual_social_cost_clp = costo_social_anual_clp,
    annual_social_cost_usd = costo_social_anual_usd
  )

# ------------------------------------------------------------
# 8. Tabla 2: distribución inicial y perfiles excluidos
# ------------------------------------------------------------

tabla_02_distribucion_inicial <- distribucion_inicial_markov %>%
  transmute(
    state_id = estado_id,
    state = traducir_estado(estado),
    n = n,
    person_years_observed = persona_anios,
    chagas_deaths_observed = muertes_chagas,
    initial_proportion = proporcion_inicial
  )

tabla_02b_perfiles_excluidos <- perfiles_excluidos_modelo_base %>%
  transmute(
    excluded_profile = estrato,
    n = n,
    person_years_observed = persona_anios,
    reason = razon
  )

# ------------------------------------------------------------
# 9. Tabla 3: mortalidad por estado
# ------------------------------------------------------------

tabla_03_mortalidad_estado <- mortalidad_chagas_estado %>%
  select(
    estado_id,
    estado,
    muertes_chagas,
    persona_anios,
    tasa_muerte_chagas_anual,
    p_muerte_chagas_anual
  ) %>%
  full_join(
    mortalidad_otras_estado %>%
      select(
        estado_id,
        muertes_otras,
        tasa_muerte_otras_anual,
        p_muerte_otras_anual
      ),
    by = "estado_id"
  ) %>%
  mutate(
    state = traducir_estado(estado)
  ) %>%
  transmute(
    state_id = estado_id,
    state = state,
    observed_person_years = persona_anios,
    chagas_deaths = muertes_chagas,
    annual_chagas_mortality_rate = tasa_muerte_chagas_anual,
    annual_chagas_death_probability = p_muerte_chagas_anual,
    other_cause_deaths = muertes_otras,
    annual_other_cause_mortality_rate = tasa_muerte_otras_anual,
    annual_other_cause_death_probability = p_muerte_otras_anual
  ) %>%
  arrange(state_id)

# ------------------------------------------------------------
# 10. Tabla 4: probabilidades de transición
# ------------------------------------------------------------

tabla_04_transiciones <- parametros_transicion_markov %>%
  mutate(
    from_state = traducir_estado(estados_markov$estado[match(desde, estados_markov$estado_id)]),
    to_state = traducir_estado(estados_markov$estado[match(hacia, estados_markov$estado_id)])
  ) %>%
  transmute(
    parameter = parametro,
    from_state_id = desde,
    from_state = from_state,
    to_state_id = hacia,
    to_state = to_state,
    base_value = valor_base,
    low_value = valor_bajo,
    high_value = valor_alto,
    source_or_assumption = fuente_estado,
    requires_literature_review = requiere_revision_literatura
  )

# Matriz base en formato ancho
tabla_04b_matriz_transicion <- matriz_transicion_base %>%
  as.data.frame(check.names = FALSE) %>%
  tibble::rownames_to_column("from_state_id") %>%
  as_tibble()

# ------------------------------------------------------------
# 11. Tabla 5: estrategias y parámetros de intervención
# ------------------------------------------------------------

tabla_05_estrategias <- estrategias_markov %>%
  transmute(
    strategy_id = estrategia_id,
    strategy = traducir_estrategia(estrategia),
    description = descripcion,
    annual_programme_cost_clp = costo_programatico_anual_clp,
    annual_programme_cost_usd = costo_programatico_anual_usd,
    included_in_base_analysis = incluir_en_modelo_base
  )

tabla_05b_parametros_cascada <- parametros_cascada_programatica %>%
  transmute(
    parameter = parametro,
    low_value = valor_bajo,
    base_value = valor_base,
    high_value = valor_alto,
    interpretation = interpretacion,
    source_status = estado_fuente
  )

# ------------------------------------------------------------
# 12. Tabla 6: caso base determinístico por estrategia
# ------------------------------------------------------------

tabla_06_caso_base_estrategias <- resumen_markov_estrategias %>%
  mutate(
    strategy = traducir_estrategia(estrategia)
  ) %>%
  transmute(
    strategy = strategy,
    time_horizon_years = horizonte_anios,
    
    total_health_system_cost_clp = costo_directo_sistema_total_desc_clp,
    total_health_system_cost_usd = costo_directo_sistema_total_desc_usd,
    
    total_societal_cost_clp = costo_social_total_desc_clp,
    total_societal_cost_usd = costo_social_total_desc_usd,
    
    total_yld = yld_total_desc,
    total_yll = yll_total_desc,
    total_daly = daly_total_desc,
    
    accumulated_chagas_deaths = muertes_chagas_acumuladas,
    accumulated_other_cause_deaths = muertes_otras_acumuladas,
    
    final_people_in_severe_state = personas_final_S3,
    final_chagas_related_deaths = personas_final_D1,
    final_other_cause_deaths = personas_final_D2
  )

# ------------------------------------------------------------
# 13. Tabla 7: comparación incremental e ICER determinístico
# ------------------------------------------------------------

tabla_07_incremental_deterministico <- comparacion_incremental %>%
  transmute(
    comparison = comparacion,
    time_horizon_years = horizonte_anios,
    cost_discount_rate = descuento_costos,
    health_discount_rate = descuento_salud,
    
    incremental_health_system_cost_clp = costo_incremental_sistema_clp,
    incremental_health_system_cost_usd = costo_incremental_sistema_clp / tipo_cambio_clp_por_usd,
    
    incremental_societal_cost_clp = costo_incremental_social_clp,
    incremental_societal_cost_usd = costo_incremental_social_clp / tipo_cambio_clp_por_usd,
    
    dalys_averted = dalys_evitados,
    yld_averted = yld_evitados,
    yll_averted = yll_evitados,
    
    chagas_deaths_averted = muertes_chagas_evitadas,
    other_cause_deaths_difference = muertes_otras_base - muertes_otras_intervencion,
    
    health_system_icer_clp_per_daly = icer_sistema_clp_por_daly_evitado,
    health_system_icer_usd_per_daly = icer_sistema_usd_por_daly_evitado,
    
    societal_icer_clp_per_daly = icer_social_clp_por_daly_evitado,
    societal_icer_usd_per_daly = icer_social_usd_por_daly_evitado,
    
    interpretation = interpretacion
  )

# ------------------------------------------------------------
# 14. Tabla 8: sensibilidad determinística
# ------------------------------------------------------------

tabla_08_sensibilidad_deterministica <- resultados_sensibilidad %>%
  mutate(
    scenario = traducir_escenario(escenario),
    health_system_icer_usd_per_daly = icer_sistema_usd_por_daly,
    societal_icer_usd_per_daly = icer_social_usd_por_daly
  ) %>%
  transmute(
    scenario = scenario,
    scenario_type = tipo_escenario,
    time_horizon_years = horizonte,
    cost_discount_rate = descuento_costos,
    health_discount_rate = descuento_salud,
    direct_cost_multiplier = multiplicador_costos_directos,
    disability_weight_multiplier = multiplicador_dw,
    progression_reduction = reduccion_progresion,
    hospitalisation_reduction = reduccion_hospitalizacion,
    annual_programme_cost_clp = costo_programatico_anual_clp,
    
    incremental_health_system_cost_clp = costo_incremental_sistema_clp,
    incremental_societal_cost_clp = costo_incremental_social_clp,
    dalys_averted = dalys_evitados,
    yld_averted = yld_evitados,
    yll_averted = yll_evitados,
    chagas_deaths_averted = muertes_chagas_evitadas,
    final_severe_state_difference = diferencia_final_S3,
    
    health_system_icer_clp_per_daly = icer_sistema_clp_por_daly,
    health_system_icer_usd_per_daly = health_system_icer_usd_per_daly,
    societal_icer_clp_per_daly = icer_social_clp_por_daly,
    societal_icer_usd_per_daly = societal_icer_usd_per_daly,
    
    health_system_interpretation = interpretacion_sistema,
    societal_interpretation = interpretacion_social
  )

# ------------------------------------------------------------
# 15. Tabla 9: tornado / principales factores
# ------------------------------------------------------------

tabla_09_tornado <- tabla_tornado_sistema %>%
  mutate(
    scenario = traducir_escenario(escenario)
  ) %>%
  transmute(
    scenario = scenario,
    scenario_type = tipo_escenario,
    health_system_icer_clp_per_daly = icer_sistema_clp_por_daly,
    health_system_icer_usd_per_daly = icer_sistema_usd_por_daly,
    difference_vs_base_clp = diferencia_icer_sistema_clp,
    difference_vs_base_usd = diferencia_icer_sistema_usd,
    dalys_averted = dalys_evitados,
    incremental_health_system_cost_clp = costo_incremental_sistema_clp,
    interpretation = interpretacion_sistema
  )

# ------------------------------------------------------------
# 16. Tabla 10: PSA resumen final
# ------------------------------------------------------------

tabla_10_psa_resumen <- resumen_psa_markov %>%
  transmute(
    simulations = n_sim,
    
    probability_more_effective = prob_mas_efectiva,
    probability_dominant_health_system = prob_dominante_sistema,
    probability_dominant_societal = prob_dominante_social,
    
    incremental_health_system_cost_mean_clp = costo_incremental_sistema_media,
    incremental_health_system_cost_p2_5_clp = costo_incremental_sistema_p2_5,
    incremental_health_system_cost_median_clp = costo_incremental_sistema_mediana,
    incremental_health_system_cost_p97_5_clp = costo_incremental_sistema_p97_5,
    
    incremental_societal_cost_mean_clp = costo_incremental_social_media,
    incremental_societal_cost_p2_5_clp = costo_incremental_social_p2_5,
    incremental_societal_cost_median_clp = costo_incremental_social_mediana,
    incremental_societal_cost_p97_5_clp = costo_incremental_social_p97_5,
    
    dalys_averted_mean = dalys_evitados_media,
    dalys_averted_p2_5 = dalys_evitados_p2_5,
    dalys_averted_median = dalys_evitados_mediana,
    dalys_averted_p97_5 = dalys_evitados_p97_5,
    
    health_system_icer_median_clp = icer_sistema_mediana_clp,
    health_system_icer_p2_5_clp = icer_sistema_p2_5_clp,
    health_system_icer_p97_5_clp = icer_sistema_p97_5_clp,
    health_system_icer_median_usd = icer_sistema_mediana_usd,
    
    societal_icer_median_clp = icer_social_mediana_clp,
    societal_icer_p2_5_clp = icer_social_p2_5_clp,
    societal_icer_p97_5_clp = icer_social_p97_5_clp,
    societal_icer_median_usd = icer_social_mediana_usd
  )

# ------------------------------------------------------------
# 17. Tabla 11: CEAC seleccionada
# ------------------------------------------------------------

tabla_11_ceac_seleccionada <- probabilidad_costo_efectividad %>%
  mutate(
    perspective = case_when(
      perspectiva == "Sistema de salud" ~ "Health system",
      perspectiva == "Social" ~ "Societal",
      TRUE ~ perspectiva
    )
  ) %>%
  transmute(
    threshold_clp_per_daly = umbral_clp_por_daly,
    threshold_usd_per_daly = umbral_usd_por_daly,
    perspective = perspective,
    probability_cost_effective = prob_costo_efectiva
  )

# ------------------------------------------------------------
# 18. Tabla 12: cuadrantes PSA
# ------------------------------------------------------------

tabla_12_cuadrantes_psa <- cuadrantes_psa %>%
  transmute(
    health_system_quadrant = cuadrante_sistema,
    societal_quadrant = cuadrante_social,
    simulations = n,
    percentage = porcentaje
  )

# ------------------------------------------------------------
# 19. Tabla 13: validaciones
# ------------------------------------------------------------

tabla_13_validaciones <- bind_rows(
  tibble(
    validation_block = "Mortality classification",
    metric = names(validacion_mortalidad_base),
    value = as.character(as.numeric(validacion_mortalidad_base[1, ]))
  ),
  validacion_matriz_transicion %>%
    transmute(
      validation_block = "Base transition matrix",
      metric = paste0("State ", estado_id, " valid"),
      value = as.character(valida)
    ),
  validacion_trayectorias %>%
    transmute(
      validation_block = "Markov trajectories",
      metric = paste0(estrategia, " cohort conservation"),
      value = as.character(valida_conservacion_cohorte)
    ),
  validacion_sensibilidad %>%
    pivot_longer(
      cols = everything(),
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(
      validation_block = "Deterministic sensitivity",
      value = as.character(value)
    ) %>%
    select(validation_block, metric, value)
)

# ------------------------------------------------------------
# 20. Tabla 14: inventario de figuras
# ------------------------------------------------------------

ruta_figuras <- file.path(ruta_markov, "figuras_lancet_style")

tabla_14_inventario_figuras <- tibble(
  figure_number = c(
    "Figure 1",
    "Figure 2",
    "Figure 3",
    "Figure 4",
    "Figure 5",
    "Supplementary Figure S1",
    "Supplementary Figure S2",
    "Supplementary Figure S3",
    "Supplementary Figure S4",
    "Supplementary Figure S5",
    "Supplementary Figure S6",
    "Supplementary Figure S7"
  ),
  suggested_use = c(
    "Main text",
    "Main text",
    "Main text",
    "Main text",
    "Main text",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement"
  ),
  file_stem = c(
    "08_markov_living_state_trajectories",
    "09_projected_cumulative_deaths",
    "01_cost_effectiveness_plane_health_system",
    "03_cost_effectiveness_acceptability_curve",
    "07_tornado_icer_health_system",
    "02_cost_effectiveness_plane_societal",
    "04_ceac_zoom_low_thresholds",
    "05_distribution_dalys_averted",
    "06_distribution_icer_health_system_usd",
    "10_accumulated_intervention_benefits",
    "11_base_case_discounted_costs",
    "12_distribution_incremental_cost_health_system"
  ),
  title = c(
    "Projected clinical-state trajectories",
    "Projected cumulative deaths",
    "Cost-effectiveness plane, health system perspective",
    "Cost-effectiveness acceptability curve",
    "Deterministic sensitivity analysis / tornado plot",
    "Cost-effectiveness plane, societal perspective",
    "CEAC zoom at low thresholds",
    "Distribution of DALYs averted",
    "Distribution of health-system ICER",
    "Accumulated benefits of active case-finding",
    "Discounted cumulative costs",
    "Distribution of incremental health-system costs"
  )
) %>%
  mutate(
    png_file = file.path(ruta_figuras, paste0(file_stem, ".png")),
    tiff_file = file.path(ruta_figuras, paste0(file_stem, ".tiff")),
    pdf_file = file.path(ruta_figuras, paste0(file_stem, ".pdf")),
    png_exists = file.exists(png_file),
    tiff_exists = file.exists(tiff_file),
    pdf_exists = file.exists(pdf_file)
  )

# ------------------------------------------------------------
# 21. Tabla 15: tablas recomendadas para manuscrito y suplemento
# ------------------------------------------------------------

tabla_15_inventario_tablas <- tibble(
  table_number = c(
    "Table 1",
    "Table 2",
    "Table 3",
    "Table 4",
    "Supplementary Table S1",
    "Supplementary Table S2",
    "Supplementary Table S3",
    "Supplementary Table S4",
    "Supplementary Table S5",
    "Supplementary Table S6"
  ),
  suggested_use = c(
    "Main text",
    "Main text",
    "Main text",
    "Main text",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement",
    "Supplement"
  ),
  source_sheet = c(
    "Table1_Model_states_costs",
    "Table2_Base_case",
    "Table3_Deterministic_sens",
    "Table4_PSA_summary",
    "S1_Initial_distribution",
    "S2_Mortality_by_state",
    "S3_Transitions",
    "S4_Strategies",
    "S5_CEAC",
    "S6_Validations"
  ),
  description = c(
    "Model states, annual costs and disability weights",
    "Base-case deterministic Markov results",
    "Deterministic sensitivity analysis",
    "Probabilistic sensitivity analysis summary",
    "Initial distribution and excluded profiles",
    "Observed Chagas and other-cause mortality by state",
    "Transition probabilities and sources",
    "Programme strategies and cascade parameters",
    "Cost-effectiveness acceptability at selected thresholds",
    "Internal model validations"
  )
)

# ------------------------------------------------------------
# 22. Exportar Excel final
# ------------------------------------------------------------

archivo_excel_final <- file.path(
  ruta_tablas,
  "tablas_finales_capitulo3_markov_chagas.xlsx"
)

write_xlsx(
  list(
    "00_Model_summary" = tabla_00_resumen_modelo,
    "Table1_Model_states_costs" = tabla_01_estados_costos,
    "S1_Initial_distribution" = tabla_02_distribucion_inicial,
    "S1b_Excluded_profiles" = tabla_02b_perfiles_excluidos,
    "S2_Mortality_by_state" = tabla_03_mortalidad_estado,
    "S3_Transitions" = tabla_04_transiciones,
    "S3b_Transition_matrix" = tabla_04b_matriz_transicion,
    "S4_Strategies" = tabla_05_estrategias,
    "S4b_Cascade_parameters" = tabla_05b_parametros_cascada,
    "Table2_Base_case" = tabla_06_caso_base_estrategias,
    "Table2b_Incremental_ICER" = tabla_07_incremental_deterministico,
    "Table3_Deterministic_sens" = tabla_08_sensibilidad_deterministica,
    "Table3b_Tornado" = tabla_09_tornado,
    "Table4_PSA_summary" = tabla_10_psa_resumen,
    "S5_CEAC" = tabla_11_ceac_seleccionada,
    "S5b_PSA_quadrants" = tabla_12_cuadrantes_psa,
    "S6_Validations" = tabla_13_validaciones,
    "S7_Figure_inventory" = tabla_14_inventario_figuras,
    "S8_Table_inventory" = tabla_15_inventario_tablas
  ),
  archivo_excel_final
)

# ------------------------------------------------------------
# 23. Guardar RDS individuales
# ------------------------------------------------------------

saveRDS(tabla_00_resumen_modelo, file.path(ruta_tablas, "tabla_00_resumen_modelo.rds"))
saveRDS(tabla_01_estados_costos, file.path(ruta_tablas, "tabla_01_estados_costos.rds"))
saveRDS(tabla_06_caso_base_estrategias, file.path(ruta_tablas, "tabla_06_caso_base_estrategias.rds"))
saveRDS(tabla_07_incremental_deterministico, file.path(ruta_tablas, "tabla_07_incremental_deterministico.rds"))
saveRDS(tabla_08_sensibilidad_deterministica, file.path(ruta_tablas, "tabla_08_sensibilidad_deterministica.rds"))
saveRDS(tabla_10_psa_resumen, file.path(ruta_tablas, "tabla_10_psa_resumen.rds"))
saveRDS(tabla_11_ceac_seleccionada, file.path(ruta_tablas, "tabla_11_ceac_seleccionada.rds"))
saveRDS(tabla_14_inventario_figuras, file.path(ruta_tablas, "tabla_14_inventario_figuras.rds"))

# ------------------------------------------------------------
# 24. Imprimir resumen para revisión rápida
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("SCRIPT 20 FINALIZADO: TABLAS FINALES CAPÍTULO 3\n")
cat("============================================================\n")
cat("Archivo Excel final:\n")
cat(archivo_excel_final, "\n\n")

cat("Tablas principales sugeridas:\n")
cat("1. Table1_Model_states_costs\n")
cat("2. Table2_Base_case\n")
cat("3. Table3_Deterministic_sens\n")
cat("4. Table4_PSA_summary\n\n")

cat("Tablas suplementarias sugeridas:\n")
cat("S1_Initial_distribution\n")
cat("S2_Mortality_by_state\n")
cat("S3_Transitions\n")
cat("S4_Strategies\n")
cat("S5_CEAC\n")
cat("S6_Validations\n\n")

cat("Resumen PSA final:\n")
print(tabla_10_psa_resumen, width = Inf)

cat("\nComparación incremental determinística:\n")
print(tabla_07_incremental_deterministico, width = Inf)

cat("\nInventario de figuras:\n")
print(tabla_14_inventario_figuras, n = Inf, width = Inf)

cat("\n============================================================\n")

# ============================================================
# 21_figura_conceptual_y_supuestos_markov_chagas.R
# Capítulo 3
# Figura conceptual del modelo + tabla de supuestos
# ============================================================

library(dplyr)
library(tibble)
library(ggplot2)
library(writexl)
library(grid)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

ruta_modelo_conceptual <- file.path(ruta_markov, "modelo_conceptual_y_supuestos")

if (!dir.exists(ruta_modelo_conceptual)) {
  dir.create(ruta_modelo_conceptual, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Cargar insumos del Markov
# ------------------------------------------------------------

estados_markov <- readRDS(file.path(ruta_markov, "estados_markov.rds"))
costos_estado_markov <- readRDS(file.path(ruta_markov, "costos_estado_markov.rds"))
parametros_transicion_markov <- readRDS(file.path(ruta_markov, "parametros_transicion_markov.rds"))
estrategias_markov <- readRDS(file.path(ruta_markov, "estrategias_markov.rds"))
parametros_cascada_programatica <- readRDS(file.path(ruta_markov, "parametros_cascada_programatica.rds"))
mortalidad_chagas_estado <- readRDS(file.path(ruta_markov, "mortalidad_chagas_estado.rds"))
mortalidad_otras_estado <- readRDS(file.path(ruta_markov, "mortalidad_otras_estado.rds"))
distribucion_inicial_markov <- readRDS(file.path(ruta_markov, "distribucion_inicial_markov.rds"))
resumen_psa_markov <- readRDS(file.path(ruta_markov, "resumen_psa_markov.rds"))

# ------------------------------------------------------------
# 3. Parámetros generales
# ------------------------------------------------------------

tipo_cambio_clp_por_usd <- 950

# ------------------------------------------------------------
# 4. Tema gráfico sobrio
# ------------------------------------------------------------

theme_chagas <- function(base_size = 12) {
  theme_void(base_size = base_size, base_family = "sans") +
    theme(
      plot.title = element_text(
        face = "bold",
        size = base_size + 3,
        colour = "#1A1A1A",
        hjust = 0.5,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = base_size,
        colour = "#4D4D4D",
        hjust = 0.5,
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        size = base_size - 3,
        colour = "#666666",
        hjust = 0
      ),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
}

guardar_figura <- function(plot, nombre, width = 10, height = 6.5) {
  
  archivo_png <- file.path(ruta_modelo_conceptual, paste0(nombre, ".png"))
  archivo_tiff <- file.path(ruta_modelo_conceptual, paste0(nombre, ".tiff"))
  archivo_pdf <- file.path(ruta_modelo_conceptual, paste0(nombre, ".pdf"))
  
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(
      filename = archivo_png,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      device = ragg::agg_png,
      bg = "white"
    )
    
    ggsave(
      filename = archivo_tiff,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      device = ragg::agg_tiff,
      bg = "white"
    )
  } else {
    ggsave(
      filename = archivo_png,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      bg = "white"
    )
    
    ggsave(
      filename = archivo_tiff,
      plot = plot,
      width = width,
      height = height,
      dpi = 600,
      compression = "lzw",
      bg = "white"
    )
  }
  
  if (capabilities("cairo")) {
    ggsave(
      filename = archivo_pdf,
      plot = plot,
      width = width,
      height = height,
      device = cairo_pdf,
      bg = "white"
    )
  } else {
    ggsave(
      filename = archivo_pdf,
      plot = plot,
      width = width,
      height = height,
      device = "pdf",
      bg = "white"
    )
  }
}

# ------------------------------------------------------------
# 5. Figura conceptual del modelo
# ------------------------------------------------------------

nodos <- tibble(
  id = c(
    "usual", "active",
    "S1", "S2", "S4", "S5", "S3", "D1", "D2",
    "outcomes"
  ),
  label = c(
    "Usual care\nCurrent detection and care pathway\nincluding mandatory screening",
    "Active territorial case-finding\nAdditional linkage and follow-up strategy",
    "S1\nIndeterminate /\nasymptomatic",
    "S2\nNon-severe\ncardiac",
    "S4\nDigestive",
    "S5\nMixed /\nother organs",
    "S3\nSevere, complicated\nor hospitalised",
    "D1\nChagas-related\ndeath",
    "D2\nOther-cause\ndeath",
    "Outcomes\nCosts, DALYs,\nYLD, YLL, deaths,\nICER"
  ),
  x = c(1.5, 1.5, 3.6, 5.4, 5.4, 7.2, 8.9, 10.8, 10.8, 12.6),
  y = c(4.8, 2.8, 3.8, 4.6, 3.0, 3.0, 4.1, 4.8, 3.2, 4.0),
  w = c(2.4, 2.4, 1.8, 1.6, 1.6, 1.6, 2.1, 1.7, 1.7, 2.0),
  h = c(1.0, 1.0, 0.95, 0.85, 0.85, 0.85, 0.95, 0.85, 0.85, 1.0),
  fill = c(
    "#E6EEF7", "#FDE9DD",
    "#D9ECF2", "#E3F2D7", "#E8DDF2", "#FFF2B8", "#FDD9A0",
    "#F6C1BE", "#D9D9D9", "#E8E8E8"
  )
)

flechas <- tibble(
  x = c(
    2.7, 2.7,
    4.5, 4.5,
    6.2, 6.2,
    8.25, 9.95, 9.95,
    11.65, 11.65
  ),
  y = c(
    4.8, 2.8,
    3.95, 3.65,
    4.55, 3.05,
    3.25, 4.2, 3.9,
    4.8, 3.2
  ),
  xend = c(
    2.75, 2.75,
    4.6, 4.6,
    8.0, 6.4,
    8.0, 10.0, 10.0,
    11.55, 11.55
  ),
  yend = c(
    4.0, 3.6,
    4.55, 3.05,
    4.15, 3.05,
    4.05, 4.75, 3.25,
    4.25, 3.85
  ),
  tipo = c(
    "scenario", "scenario",
    "progression", "progression",
    "progression", "progression",
    "progression", "death", "death",
    "outcome", "outcome"
  )
)

figura_conceptual <- ggplot() +
  geom_segment(
    data = flechas,
    aes(x = x, y = y, xend = xend, yend = yend),
    arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
    linewidth = 0.55,
    colour = "#3A3A3A",
    lineend = "round"
  ) +
  geom_rect(
    data = nodos,
    aes(
      xmin = x - w / 2,
      xmax = x + w / 2,
      ymin = y - h / 2,
      ymax = y + h / 2,
      fill = fill
    ),
    colour = "#2B2B2B",
    linewidth = 0.45,
    radius = unit(0.04, "snpc")
  ) +
  geom_text(
    data = nodos,
    aes(x = x, y = y, label = label),
    size = 3.2,
    lineheight = 0.92,
    colour = "#1A1A1A"
  ) +
  annotate(
    "text",
    x = 6.2,
    y = 5.55,
    label = "Clinical progression",
    size = 3.5,
    fontface = "bold",
    colour = "#333333"
  ) +
  annotate(
    "text",
    x = 10.2,
    y = 5.55,
    label = "Competing mortality",
    size = 3.5,
    fontface = "bold",
    colour = "#333333"
  ) +
  annotate(
    "text",
    x = 1.5,
    y = 1.85,
    label = "The intervention does not replace mandatory screening;\nit adds active territorial linkage and follow-up.",
    size = 3.0,
    colour = "#555555",
    lineheight = 0.92
  ) +
  scale_fill_identity() +
  coord_cartesian(xlim = c(0.1, 13.8), ylim = c(1.3, 6.0), expand = FALSE) +
  labs(
    title = "Conceptual structure of the Markov model",
    subtitle = "Usual care versus active territorial case-finding, linkage and follow-up",
    caption = "D1: Chagas-related death; D2: other-cause death. DALY: disability-adjusted life year; ICER: incremental cost-effectiveness ratio."
  ) +
  theme_chagas(base_size = 12)

guardar_figura(
  figura_conceptual,
  "00_conceptual_markov_model_chagas",
  width = 10.5,
  height = 6.2
)

# ------------------------------------------------------------
# 6. Tabla de supuestos principales del modelo
# ------------------------------------------------------------

costo_programatico_territorial <- estrategias_markov %>%
  filter(estrategia == "Búsqueda activa territorial") %>%
  pull(costo_programatico_anual_clp)

reduccion_progresion_base <- parametros_cascada_programatica %>%
  filter(parametro == "reduccion_progresion_clinica") %>%
  pull(valor_base)

reduccion_hospitalizacion_base <- parametros_cascada_programatica %>%
  filter(parametro == "reduccion_hospitalizacion") %>%
  pull(valor_base)

n_cohorte_modelo <- sum(distribucion_inicial_markov$n, na.rm = TRUE)

tabla_supuestos_principales <- tibble(
  domain = c(
    "Model structure",
    "Model population",
    "Comparator",
    "Intervention",
    "Programme cost",
    "Mandatory screening",
    "Transition cycle",
    "Time horizon",
    "Mortality",
    "Health outcomes",
    "Economic perspective",
    "Discounting",
    "Intervention effect",
    "Uncertainty"
  ),
  assumption = c(
    "State-transition Markov model with five living states and two absorbing mortality states.",
    "Adult chronic Chagas disease cohort; acute and congenital/neonatal profiles were excluded from the base Markov model.",
    "Usual care represents current detection and care pathways in Chile.",
    "Active territorial case-finding represents an additional strategy to improve linkage, follow-up and secondary prevention.",
    "The programme cost was modelled as an incremental annual cost added only to the intervention arm.",
    "Mandatory screening in pregnant women and blood donors was considered part of usual care, not modelled as a separate branch.",
    "One-year cycle length.",
    "Ten-year horizon in the base case; 20-year horizon explored in deterministic sensitivity analysis.",
    "Chagas-related death and other-cause death were modelled as separate absorbing states.",
    "Effects were expressed as DALYs, YLD, YLL and Chagas-related deaths.",
    "Health-system perspective was primary; societal perspective was secondary.",
    "Base-case discounting used 3% for costs and health outcomes.",
    "The intervention reduced progression to symptomatic/severe states and hospitalisation/severity, but did not directly reduce other-cause mortality.",
    "Parameter uncertainty was assessed through deterministic sensitivity analysis and PSA with 10,000 simulations."
  ),
  base_value = c(
    "S1, S2, S3, S4, S5, D1, D2",
    as.character(n_cohorte_modelo),
    "Programme incremental cost = 0 CLP",
    "Active territorial case-finding, linkage and follow-up",
    paste0(format(round(costo_programatico_territorial, 0), big.mark = ","), " CLP/year"),
    "Implicitly included in usual care",
    "1 year",
    "10 years",
    "D1 and D2",
    "DALYs averted",
    "Health system and societal",
    "3%",
    paste0(
      "Progression reduction = ", reduccion_progresion_base * 100,
      "%; hospitalisation/severity reduction = ", reduccion_hospitalizacion_base * 100, "%"
    ),
    "10,000 PSA simulations"
  ),
  rationale = c(
    "Captures chronic clinical progression and competing mortality.",
    "The analysis focuses on adult chronic progression and prevention of downstream complications.",
    "Usual care is the appropriate comparator for incremental cost-effectiveness.",
    "The proposed strategy addresses gaps beyond mandatory screening routes.",
    "The analysis estimates the incremental cost of implementing the new strategy, not the total cost of the national programme.",
    "The model does not estimate total national screening costs; it evaluates the incremental value of additional active case-finding.",
    "Annual cycles match the chronic nature of disease progression and cost accumulation.",
    "A 10-year horizon captures medium-term progression and mortality while limiting extrapolation.",
    "Separating D1 and D2 avoids attributing all deaths to Chagas and aligns with competing-risk logic.",
    "DALYs allow comparison of mortality and disability effects in one metric.",
    "The health-system perspective reflects public-sector decision-making; the societal perspective captures productivity-related consequences.",
    "The 3% rate is commonly used in economic evaluation; 0% and 5% were tested in sensitivity analysis.",
    "No direct Chilean estimate exists; effects were treated as assumptions and stress-tested.",
    "PSA captures joint uncertainty in transitions, costs, disability weights, productivity and intervention effects."
  ),
  interpretation_or_limitation = c(
    "The model is not a full transmission model.",
    "Prenatal, congenital and acute pathways require a separate submodule.",
    "A zero programme cost in usual care means zero incremental programme cost, not zero health-care cost.",
    "The intervention is better interpreted as active case-finding plus linkage/follow-up, not only screening.",
    "Programme cost estimates are scenario-based and should be interpreted as implementation costs.",
    "The model cannot estimate the independent cost-effectiveness of prenatal or donor screening.",
    "Shorter-term events within a year are averaged through the Markov cycle.",
    "Lifetime results would require stronger extrapolation assumptions.",
    "Other-cause mortality is included but not affected by the intervention.",
    "DALYs depend on disability-weight and YLL assumptions.",
    "The societal perspective depends strongly on productivity valuation assumptions.",
    "Discounting affects projected future costs and effects.",
    "The effect size is exploratory and requires programme validation.",
    "Results should be interpreted as model-based projections, not observed intervention effects."
  )
)

# ------------------------------------------------------------
# 7. Tabla comparativa: escenario basal versus intervención
# ------------------------------------------------------------

tabla_basal_vs_intervencion <- tibble(
  dimension = c(
    "Definition",
    "Screening context",
    "Additional programme cost",
    "Clinical progression",
    "Hospitalisation/severity",
    "Chagas-related mortality",
    "Other-cause mortality",
    "Costs included",
    "Main role in the ICER"
  ),
  usual_care = c(
    "Current care pathway in Chile.",
    "Mandatory screening in pregnant women and blood donors is implicitly part of the current system.",
    "0 CLP incremental cost.",
    "Natural progression according to the base transition matrix.",
    "Base transition to severe/complicated or hospitalised state.",
    "Observed Chagas-related mortality by clinical state.",
    "Observed other-cause mortality by clinical state.",
    "Clinical state costs, hospitalisation-related costs, disability and mortality costs.",
    "Comparator."
  ),
  active_territorial_case_finding = c(
    "Usual care plus active territorial case-finding, linkage and follow-up.",
    "Complements mandatory routes by targeting adults not adequately captured or followed.",
    paste0(format(round(costo_programatico_territorial, 0), big.mark = ","), " CLP/year."),
    paste0("Reduced by ", reduccion_progresion_base * 100, "% in the base case."),
    paste0("Reduced by ", reduccion_hospitalizacion_base * 100, "% in the base case."),
    "Reduced indirectly through lower progression to severe states.",
    "Not modified by the intervention.",
    "Same clinical costs structure plus incremental programme cost.",
    "Intervention arm."
  )
)

# ------------------------------------------------------------
# 8. Tabla de supuestos de transición
# ------------------------------------------------------------

tabla_supuestos_transiciones <- parametros_transicion_markov %>%
  transmute(
    parameter = parametro,
    from_state = desde,
    to_state = hacia,
    base_value = valor_base,
    low_value = valor_bajo,
    high_value = valor_alto,
    source_or_assumption = fuente_estado,
    requires_literature_review = requiere_revision_literatura
  )

# ------------------------------------------------------------
# 9. Tabla de costos y disability weights por estado
# ------------------------------------------------------------

tabla_supuestos_costos_dw <- costos_estado_markov %>%
  transmute(
    state_id = estado_id,
    state = estado,
    annual_direct_cost_clp = costo_directo_anual_clp,
    annual_direct_cost_usd = costo_directo_anual_usd,
    disability_weight = disability_weight,
    annual_disability_cost_clp = costo_discapacidad_anual_clp,
    annual_social_cost_clp = costo_social_anual_clp,
    annual_social_cost_usd = costo_social_anual_usd,
    assumption_note = case_when(
      estado_id == "S1" ~ "Low-cost chronic indeterminate/asymptomatic follow-up.",
      estado_id == "S2" ~ "Cardiac follow-up cost based on clinical monitoring package.",
      estado_id == "S3" ~ "Severe/complicated state approximated using cardiac follow-up plus hospitalisation-related cost.",
      estado_id == "S4" ~ "Digestive follow-up cost based on diagnostic and monitoring package.",
      estado_id == "S5" ~ "Mixed/other organ involvement approximated by combined cardiac and digestive costs.",
      estado_id %in% c("D1", "D2") ~ "Absorbing states without annual state cost.",
      TRUE ~ NA_character_
    )
  )

# ------------------------------------------------------------
# 10. Tabla de mortalidad observada usada en el modelo
# ------------------------------------------------------------

tabla_supuestos_mortalidad <- mortalidad_chagas_estado %>%
  select(
    estado_id,
    estado,
    muertes_chagas,
    persona_anios,
    tasa_muerte_chagas_anual,
    p_muerte_chagas_anual
  ) %>%
  full_join(
    mortalidad_otras_estado %>%
      select(
        estado_id,
        muertes_otras,
        tasa_muerte_otras_anual,
        p_muerte_otras_anual
      ),
    by = "estado_id"
  ) %>%
  transmute(
    state_id = estado_id,
    state = estado,
    observed_person_years = persona_anios,
    chagas_deaths = muertes_chagas,
    annual_chagas_death_probability = p_muerte_chagas_anual,
    other_cause_deaths = muertes_otras,
    annual_other_cause_death_probability = p_muerte_otras_anual,
    assumption_note = "Mortality probabilities were empirically derived from the linked cohort and modelled as competing absorbing events."
  )

# ------------------------------------------------------------
# 11. Tabla de alcance y limitaciones del modelo
# ------------------------------------------------------------

tabla_alcance_limitaciones <- tibble(
  item = c(
    "What the model estimates",
    "What the model does not estimate",
    "Interpretation of usual care",
    "Interpretation of the intervention",
    "Interpretation of programme cost",
    "Main methodological caution",
    "Main strength"
  ),
  description = c(
    "The incremental cost-effectiveness of adding active territorial case-finding, linkage and follow-up to usual care among adults with chronic Chagas disease.",
    "The total budget of the national Chagas programme, transmission dynamics, or the independent cost-effectiveness of prenatal or blood-donor screening.",
    "Usual care includes current mandatory screening routes and routine/passive care pathways.",
    "The intervention represents an additional programme to improve identification, linkage, clinical follow-up and prevention of complications.",
    "Programme costs are incremental implementation costs added to the intervention arm.",
    "Intervention effects are modelled assumptions, not directly observed effects from a trial or implementation study.",
    "The model is anchored in a national linked cohort and includes Chagas-related and other-cause mortality as competing outcomes."
  )
)

# ------------------------------------------------------------
# 12. Exportar tablas
# ------------------------------------------------------------

archivo_supuestos <- file.path(
  ruta_modelo_conceptual,
  "modelo_conceptual_y_tabla_supuestos_markov_chagas.xlsx"
)

write_xlsx(
  list(
    "Main_assumptions" = tabla_supuestos_principales,
    "Usual_care_vs_intervention" = tabla_basal_vs_intervencion,
    "Transition_assumptions" = tabla_supuestos_transiciones,
    "Costs_and_DW" = tabla_supuestos_costos_dw,
    "Mortality_assumptions" = tabla_supuestos_mortalidad,
    "Scope_and_limitations" = tabla_alcance_limitaciones
  ),
  archivo_supuestos
)

saveRDS(tabla_supuestos_principales, file.path(ruta_modelo_conceptual, "tabla_supuestos_principales.rds"))
saveRDS(tabla_basal_vs_intervencion, file.path(ruta_modelo_conceptual, "tabla_basal_vs_intervencion.rds"))
saveRDS(tabla_alcance_limitaciones, file.path(ruta_modelo_conceptual, "tabla_alcance_limitaciones.rds"))

# ------------------------------------------------------------
# 13. Imprimir validación rápida
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("SCRIPT 21 FINALIZADO\n")
cat("Figura conceptual y tabla de supuestos creadas\n")
cat("============================================================\n\n")

cat("Carpeta:\n")
cat(ruta_modelo_conceptual, "\n\n")

cat("Figura conceptual:\n")
cat(file.path(ruta_modelo_conceptual, "00_conceptual_markov_model_chagas.png"), "\n")
cat(file.path(ruta_modelo_conceptual, "00_conceptual_markov_model_chagas.tiff"), "\n")
cat(file.path(ruta_modelo_conceptual, "00_conceptual_markov_model_chagas.pdf"), "\n\n")

cat("Tabla de supuestos:\n")
cat(archivo_supuestos, "\n\n")

cat("Resumen de supuestos principales:\n")
print(tabla_supuestos_principales, n = Inf, width = Inf)

cat("\nComparación basal versus intervención:\n")
print(tabla_basal_vs_intervencion, n = Inf, width = Inf)

cat("\n============================================================\n")

# ============================================================
# 22_cierre_control_calidad_capitulo3_markov.R
# Capítulo 3
# Control final de archivos, resultados y trazabilidad
# ============================================================

library(dplyr)
library(tibble)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

ruta_figuras <- file.path(ruta_markov, "figuras_lancet_style")
ruta_tablas <- file.path(ruta_markov, "tablas_finales")
ruta_conceptual <- file.path(ruta_markov, "modelo_conceptual_y_supuestos")

ruta_cierre <- file.path(ruta_markov, "cierre_capitulo3")

if (!dir.exists(ruta_cierre)) {
  dir.create(ruta_cierre, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Archivos esperados principales
# ------------------------------------------------------------

archivos_esperados <- tibble(
  bloque = c(
    "Script 15",
    "Script 15",
    "Script 16",
    "Script 16",
    "Script 17",
    "Script 17",
    "Script 18",
    "Script 18",
    "Script 19",
    "Script 20",
    "Script 21",
    "Script 21"
  ),
  descripcion = c(
    "Estados Markov",
    "Matriz de transición base",
    "Trayectorias Markov base",
    "Comparación incremental ICER",
    "Sensibilidad determinística",
    "Tornado ICER sistema",
    "Resultados PSA Monte Carlo",
    "Resumen PSA Monte Carlo",
    "Carpeta de figuras Lancet style",
    "Excel de tablas finales",
    "Figura conceptual del modelo",
    "Excel de supuestos del modelo"
  ),
  ruta = c(
    file.path(ruta_markov, "estados_markov.rds"),
    file.path(ruta_markov, "matriz_transicion_base.rds"),
    file.path(ruta_markov, "trayectorias_markov_base.rds"),
    file.path(ruta_markov, "comparacion_incremental_icer.rds"),
    file.path(ruta_markov, "resultados_sensibilidad_deterministica.rds"),
    file.path(ruta_markov, "tabla_tornado_sistema_icer.rds"),
    file.path(ruta_markov, "resultados_psa_markov.rds"),
    file.path(ruta_markov, "resumen_psa_markov.rds"),
    ruta_figuras,
    file.path(ruta_tablas, "tablas_finales_capitulo3_markov_chagas.xlsx"),
    file.path(ruta_conceptual, "00_conceptual_markov_model_chagas.png"),
    file.path(ruta_conceptual, "modelo_conceptual_y_tabla_supuestos_markov_chagas.xlsx")
  )
) %>%
  mutate(
    existe = file.exists(ruta)
  )

# ------------------------------------------------------------
# 3. Cargar resultados clave
# ------------------------------------------------------------

resumen_markov_estrategias <- readRDS(file.path(ruta_markov, "resumen_markov_estrategias.rds"))
comparacion_incremental <- readRDS(file.path(ruta_markov, "comparacion_incremental_icer.rds"))
validacion_sensibilidad <- readRDS(file.path(ruta_markov, "validacion_sensibilidad_deterministica.rds"))
resumen_psa_markov <- readRDS(file.path(ruta_markov, "resumen_psa_markov.rds"))
cuadrantes_psa <- readRDS(file.path(ruta_markov, "cuadrantes_psa.rds"))

# ------------------------------------------------------------
# 4. Resumen ejecutivo de resultados finales
# ------------------------------------------------------------

tabla_resultados_clave_cap3 <- tibble(
  indicador = c(
    "Horizonte caso base",
    "Comparación principal",
    "DALYs evitados determinístico",
    "Muertes Chagas evitadas determinístico",
    "ICER sistema determinístico CLP/DALY",
    "ICER sistema determinístico USD/DALY",
    "Costo incremental social determinístico CLP",
    "Simulaciones PSA",
    "Probabilidad de ser más efectiva",
    "Probabilidad de dominancia sistema",
    "Probabilidad de dominancia social",
    "DALYs evitados mediana PSA",
    "DALYs evitados 95% UI PSA",
    "ICER sistema mediana PSA CLP/DALY",
    "ICER sistema mediana PSA USD/DALY",
    "ICER sistema 95% UI PSA CLP/DALY"
  ),
  valor = c(
    as.character(comparacion_incremental$horizonte_anios),
    comparacion_incremental$comparacion,
    as.character(round(comparacion_incremental$dalys_evitados, 2)),
    as.character(round(comparacion_incremental$muertes_chagas_evitadas, 2)),
    as.character(round(comparacion_incremental$icer_sistema_clp_por_daly_evitado, 0)),
    as.character(round(comparacion_incremental$icer_sistema_usd_por_daly_evitado, 0)),
    as.character(round(comparacion_incremental$costo_incremental_social_clp, 0)),
    as.character(resumen_psa_markov$n_sim),
    as.character(round(resumen_psa_markov$prob_mas_efectiva, 4)),
    as.character(round(resumen_psa_markov$prob_dominante_sistema, 4)),
    as.character(round(resumen_psa_markov$prob_dominante_social, 4)),
    as.character(round(resumen_psa_markov$dalys_evitados_mediana, 0)),
    paste0(
      round(resumen_psa_markov$dalys_evitados_p2_5, 0),
      " to ",
      round(resumen_psa_markov$dalys_evitados_p97_5, 0)
    ),
    as.character(round(resumen_psa_markov$icer_sistema_mediana_clp, 0)),
    as.character(round(resumen_psa_markov$icer_sistema_mediana_usd, 0)),
    paste0(
      round(resumen_psa_markov$icer_sistema_p2_5_clp, 0),
      " to ",
      round(resumen_psa_markov$icer_sistema_p97_5_clp, 0)
    )
  )
)

# ------------------------------------------------------------
# 5. Nota metodológica de cierre
# ------------------------------------------------------------

tabla_decisiones_finales_cap3 <- tibble(
  decision = c(
    "Tipo de modelo",
    "Escenario basal",
    "Costo programático basal",
    "Escenario propuesto",
    "Tamizaje obligatorio",
    "S2",
    "S3",
    "Transición S2 to S3",
    "Mortalidad",
    "Interpretación principal"
  ),
  definicion_final = c(
    "Modelo Markov de progresión clínica con riesgos competitivos simplificados.",
    "Atención habitual del sistema chileno.",
    "Se mantiene en 0 CLP porque representa costo programático incremental adicional, no ausencia de gasto sanitario.",
    "Búsqueda activa territorial con vinculación y seguimiento.",
    "Se considera parte del escenario de atención habitual; no se modela como rama independiente.",
    "Debe interpretarse como compromiso cardíaco crónico basal, no como cardiopatía leve individualmente confirmada.",
    "Enfermedad crónica severa, complicada u hospitalizada.",
    "Supuesto estructural de progresión avanzada, con rango amplio y evaluado en sensibilidad/PSA.",
    "Se separan D1 muerte asociada a Chagas y D2 muerte por otras causas.",
    "Evaluación económica incremental de una estrategia adicional de prevención secundaria y continuidad de atención."
  )
)

# ------------------------------------------------------------
# 6. Inventario de figuras
# ------------------------------------------------------------

inventario_figuras <- tibble(
  archivo = list.files(ruta_figuras, full.names = FALSE),
  ruta = list.files(ruta_figuras, full.names = TRUE)
) %>%
  mutate(
    extension = tools::file_ext(archivo),
    existe = file.exists(ruta)
  )

inventario_conceptual <- tibble(
  archivo = list.files(ruta_conceptual, full.names = FALSE),
  ruta = list.files(ruta_conceptual, full.names = TRUE)
) %>%
  mutate(
    extension = tools::file_ext(archivo),
    existe = file.exists(ruta)
  )

# ------------------------------------------------------------
# 7. Exportar cierre
# ------------------------------------------------------------

archivo_cierre <- file.path(
  ruta_cierre,
  "control_cierre_capitulo3_markov_chagas.xlsx"
)

write_xlsx(
  list(
    "Archivos_esperados" = archivos_esperados,
    "Resultados_clave" = tabla_resultados_clave_cap3,
    "Decisiones_finales" = tabla_decisiones_finales_cap3,
    "Validacion_sensibilidad" = validacion_sensibilidad,
    "Resumen_PSA" = resumen_psa_markov,
    "Cuadrantes_PSA" = cuadrantes_psa,
    "Inventario_figuras" = inventario_figuras,
    "Inventario_conceptual" = inventario_conceptual
  ),
  archivo_cierre
)

saveRDS(tabla_resultados_clave_cap3, file.path(ruta_cierre, "tabla_resultados_clave_cap3.rds"))
saveRDS(tabla_decisiones_finales_cap3, file.path(ruta_cierre, "tabla_decisiones_finales_cap3.rds"))
saveRDS(archivos_esperados, file.path(ruta_cierre, "archivos_esperados_cap3.rds"))

# ------------------------------------------------------------
# 8. Imprimir resumen
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("CIERRE TÉCNICO CAPÍTULO 3 COMPLETADO\n")
cat("============================================================\n\n")

cat("Archivo de control:\n")
cat(archivo_cierre, "\n\n")

cat("Archivos esperados:\n")
print(archivos_esperados, n = Inf, width = Inf)

cat("\nResultados clave capítulo 3:\n")
print(tabla_resultados_clave_cap3, n = Inf, width = Inf)

cat("\nDecisiones metodológicas finales:\n")
print(tabla_decisiones_finales_cap3, n = Inf, width = Inf)

cat("\n============================================================\n")

# ============================================================
# 23_sensibilidad_productividad_ingresos_capitulo2.R
# Capítulo 2
# Sensibilidad de productividad e ingresos
# Evaluación económica Chagas Chile
# ============================================================

library(dplyr)
library(tibble)
library(writexl)

options(scipen = 999)

# ------------------------------------------------------------
# 1. Rutas
# ------------------------------------------------------------

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"

ruta_sensibilidad_productividad <- file.path(
  ruta_salida,
  "sensibilidad_productividad_capitulo2"
)

if (!dir.exists(ruta_sensibilidad_productividad)) {
  dir.create(ruta_sensibilidad_productividad, recursive = TRUE)
}

# ------------------------------------------------------------
# 2. Cargar insumos del capítulo 2
# ------------------------------------------------------------

tabla_final_agregada <- readRDS(
  file.path(ruta_salida, "tabla_final_agregada_costos_chagas.rds")
)

resumen_mortalidad_general <- readRDS(
  file.path(ruta_salida, "resumen_mortalidad_general.rds")
)

yld_anual_exacta <- readRDS(
  file.path(ruta_salida, "yld_anual_exacta_burden.rds")
)

data_directos <- readRDS(
  file.path(ruta_salida, "data_chagas_costos_directos_imputados.rds")
)

# ------------------------------------------------------------
# 3. Parámetros monetarios editables
# ------------------------------------------------------------
# Estos valores deben quedar documentados en la tabla de supuestos.
# Mantengo el caso base que ya usamos: 6.641.529 CLP/año.

tipo_cambio_clp_por_usd <- 950

productividad_base_clp <- 6641529

# Editables para sensibilidad.
# Si tienes valores oficiales definitivos, reemplázalos aquí.

ingreso_medio_anual_clp <- 6641529

ingreso_mediano_anual_clp <- 5500000   # EDITABLE: reemplazar por valor definitivo si corresponde

sueldo_minimo_mensual_clp <- 529000    # EDITABLE
sueldo_minimo_anual_clp <- sueldo_minimo_mensual_clp * 12

tasa_participacion_laboral <- 0.62     # EDITABLE
tasa_desempleo <- 0.085                # EDITABLE

ingreso_medio_ajustado_participacion_desempleo_clp <-
  ingreso_medio_anual_clp *
  tasa_participacion_laboral *
  (1 - tasa_desempleo)

ingreso_mediano_ajustado_participacion_desempleo_clp <-
  ingreso_mediano_anual_clp *
  tasa_participacion_laboral *
  (1 - tasa_desempleo)

sueldo_minimo_ajustado_participacion_desempleo_clp <-
  sueldo_minimo_anual_clp *
  tasa_participacion_laboral *
  (1 - tasa_desempleo)

# ------------------------------------------------------------
# 4. Extraer costos y carga base
# ------------------------------------------------------------

costo_directo_sanitario_total_clp <- tabla_final_agregada %>%
  filter(indicador == "Costo directo sanitario total") %>%
  pull(costo_clp)

if (length(costo_directo_sanitario_total_clp) == 0) {
  stop("No se encontró 'Costo directo sanitario total' en tabla_final_agregada.")
}

yll_laboral_total_base <- resumen_mortalidad_general %>%
  pull(yll_laboral_total)

if (length(yll_laboral_total_base) == 0) {
  stop("No se encontró yll_laboral_total en resumen_mortalidad_general.")
}

# Detectar nombre de columna YLD de forma flexible
nombres_yld <- names(yld_anual_exacta)

if ("yld_anual" %in% nombres_yld) {
  yld_total_base <- sum(yld_anual_exacta$yld_anual, na.rm = TRUE)
} else if ("YLD" %in% nombres_yld) {
  yld_total_base <- sum(yld_anual_exacta$YLD, na.rm = TRUE)
} else {
  stop("No se encontró columna yld_anual ni YLD en yld_anual_exacta.")
}

# ------------------------------------------------------------
# 5. Recalcular YLL laboral con edad laboral estricta 18-64
# ------------------------------------------------------------
# Esto es una sensibilidad conservadora.
# Usa edad de muerte observada y cuenta años laborales perdidos solo entre 18 y 64 años.

data_directos <- data_directos %>%
  mutate(
    edad_muerte_modelo = case_when(
      "edad_muerte_chagas" %in% names(data_directos) ~ edad_muerte_chagas,
      "edad_muerte_desde_nacimiento" %in% names(data_directos) ~ edad_muerte_desde_nacimiento,
      TRUE ~ NA_real_
    ),
    yll_laboral_estricta_18_64 = case_when(
      muerte_chagas == TRUE &
        !is.na(edad_muerte_modelo) &
        edad_muerte_modelo >= 18 &
        edad_muerte_modelo < 65 ~ 65 - edad_muerte_modelo,
      TRUE ~ 0
    )
  )

yll_laboral_estricta_18_64 <- sum(
  data_directos$yll_laboral_estricta_18_64,
  na.rm = TRUE
)

# ------------------------------------------------------------
# 6. Definir escenarios de productividad
# ------------------------------------------------------------

escenarios_productividad <- tibble(
  escenario = c(
    "Caso base usado en capítulo 2",
    "Productividad base -20%",
    "Productividad base +20%",
    "Ingreso medio anual",
    "Ingreso mediano anual",
    "Sueldo mínimo anual",
    "Ingreso medio ajustado por participación y desempleo",
    "Ingreso mediano ajustado por participación y desempleo",
    "Sueldo mínimo ajustado por participación y desempleo",
    "Edad laboral estricta 18-64 con productividad base",
    "Edad laboral estricta 18-64 con ingreso mediano",
    "Edad laboral estricta 18-64 con sueldo mínimo"
  ),
  tipo_escenario = c(
    "Caso base",
    "Sensibilidad productividad",
    "Sensibilidad productividad",
    "Ingreso",
    "Ingreso",
    "Ingreso",
    "Ingreso ajustado",
    "Ingreso ajustado",
    "Ingreso ajustado",
    "Edad laboral estricta",
    "Edad laboral estricta",
    "Edad laboral estricta"
  ),
  productividad_anual_clp = c(
    productividad_base_clp,
    productividad_base_clp * 0.8,
    productividad_base_clp * 1.2,
    ingreso_medio_anual_clp,
    ingreso_mediano_anual_clp,
    sueldo_minimo_anual_clp,
    ingreso_medio_ajustado_participacion_desempleo_clp,
    ingreso_mediano_ajustado_participacion_desempleo_clp,
    sueldo_minimo_ajustado_participacion_desempleo_clp,
    productividad_base_clp,
    ingreso_mediano_anual_clp,
    sueldo_minimo_anual_clp
  ),
  yll_laboral_usado = c(
    rep(yll_laboral_total_base, 9),
    yll_laboral_estricta_18_64,
    yll_laboral_estricta_18_64,
    yll_laboral_estricta_18_64
  ),
  yld_usado = yld_total_base
)

# ------------------------------------------------------------
# 7. Calcular costos por escenario
# ------------------------------------------------------------

tabla_sensibilidad_productividad <- escenarios_productividad %>%
  mutate(
    costo_mortalidad_clp =
      yll_laboral_usado * productividad_anual_clp,
    
    costo_discapacidad_clp =
      yld_usado * productividad_anual_clp,
    
    costo_indirecto_total_clp =
      costo_mortalidad_clp + costo_discapacidad_clp,
    
    costo_social_total_clp =
      costo_directo_sanitario_total_clp + costo_indirecto_total_clp,
    
    costo_directo_sanitario_clp =
      costo_directo_sanitario_total_clp,
    
    costo_mortalidad_usd =
      costo_mortalidad_clp / tipo_cambio_clp_por_usd,
    
    costo_discapacidad_usd =
      costo_discapacidad_clp / tipo_cambio_clp_por_usd,
    
    costo_indirecto_total_usd =
      costo_indirecto_total_clp / tipo_cambio_clp_por_usd,
    
    costo_social_total_usd =
      costo_social_total_clp / tipo_cambio_clp_por_usd,
    
    productividad_anual_usd =
      productividad_anual_clp / tipo_cambio_clp_por_usd
  )

costo_social_base <- tabla_sensibilidad_productividad %>%
  filter(escenario == "Caso base usado en capítulo 2") %>%
  pull(costo_social_total_clp)

tabla_sensibilidad_productividad <- tabla_sensibilidad_productividad %>%
  mutate(
    diferencia_vs_base_clp =
      costo_social_total_clp - costo_social_base,
    
    diferencia_vs_base_usd =
      diferencia_vs_base_clp / tipo_cambio_clp_por_usd,
    
    variacion_vs_base_pct =
      (costo_social_total_clp / costo_social_base - 1) * 100,
    
    porcentaje_directo =
      costo_directo_sanitario_clp / costo_social_total_clp * 100,
    
    porcentaje_mortalidad =
      costo_mortalidad_clp / costo_social_total_clp * 100,
    
    porcentaje_discapacidad =
      costo_discapacidad_clp / costo_social_total_clp * 100
  )

# ------------------------------------------------------------
# 8. Tabla de supuestos
# ------------------------------------------------------------

tabla_supuestos_productividad <- tibble(
  parametro = c(
    "Productividad anual caso base",
    "Ingreso medio anual",
    "Ingreso mediano anual",
    "Sueldo mínimo mensual",
    "Sueldo mínimo anual",
    "Tasa participación laboral",
    "Tasa desempleo",
    "Tipo de cambio",
    "YLL laboral base",
    "YLL laboral estricta 18-64",
    "YLD total caso base"
  ),
  valor = c(
    productividad_base_clp,
    ingreso_medio_anual_clp,
    ingreso_mediano_anual_clp,
    sueldo_minimo_mensual_clp,
    sueldo_minimo_anual_clp,
    tasa_participacion_laboral,
    tasa_desempleo,
    tipo_cambio_clp_por_usd,
    yll_laboral_total_base,
    yll_laboral_estricta_18_64,
    yld_total_base
  ),
  unidad = c(
    "CLP/año",
    "CLP/año",
    "CLP/año",
    "CLP/mes",
    "CLP/año",
    "proporción",
    "proporción",
    "CLP/USD",
    "años laborales perdidos",
    "años laborales perdidos",
    "YLD"
  ),
  comentario = c(
    "Valor usado en el caso base del capítulo 2.",
    "Editable; reemplazar por fuente definitiva si corresponde.",
    "Editable; reemplazar por fuente definitiva si corresponde.",
    "Editable; reemplazar por valor legal vigente/base monetaria elegida.",
    "Calculado como sueldo mínimo mensual × 12.",
    "Editable; usado para ajuste conservador de productividad esperada.",
    "Editable; usado para ajuste conservador de productividad esperada.",
    "Provisional; reemplazar por promedio anual definitivo si corresponde.",
    "Derivado del análisis de mortalidad prematura usado en capítulo 2.",
    "Sensibilidad restringida a muertes Chagas entre 18 y 64 años.",
    "Derivado del análisis de burden de la cohorte."
  )
)

# ------------------------------------------------------------
# 9. Validación rápida
# ------------------------------------------------------------

validacion_sensibilidad_productividad <- tibble(
  indicador = c(
    "Costo directo sanitario total CLP",
    "YLL laboral base",
    "YLL laboral estricta 18-64",
    "YLD total",
    "Costo social caso base recalculado CLP",
    "Número de escenarios"
  ),
  valor = c(
    costo_directo_sanitario_total_clp,
    yll_laboral_total_base,
    yll_laboral_estricta_18_64,
    yld_total_base,
    costo_social_base,
    nrow(tabla_sensibilidad_productividad)
  )
)

# ------------------------------------------------------------
# 10. Guardar resultados
# ------------------------------------------------------------

saveRDS(
  tabla_sensibilidad_productividad,
  file.path(ruta_sensibilidad_productividad, "tabla_sensibilidad_productividad.rds")
)

saveRDS(
  tabla_supuestos_productividad,
  file.path(ruta_sensibilidad_productividad, "tabla_supuestos_productividad.rds")
)

saveRDS(
  validacion_sensibilidad_productividad,
  file.path(ruta_sensibilidad_productividad, "validacion_sensibilidad_productividad.rds")
)

write_xlsx(
  list(
    "Sensibilidad_productividad" = tabla_sensibilidad_productividad,
    "Supuestos_productividad" = tabla_supuestos_productividad,
    "Validacion" = validacion_sensibilidad_productividad
  ),
  file.path(
    ruta_sensibilidad_productividad,
    "sensibilidad_productividad_ingresos_capitulo2.xlsx"
  )
)

# ------------------------------------------------------------
# 11. Imprimir resultados
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("SENSIBILIDAD PRODUCTIVIDAD / INGRESOS CAPÍTULO 2 FINALIZADA\n")
cat("============================================================\n\n")

cat("Carpeta:\n")
cat(ruta_sensibilidad_productividad, "\n\n")

cat("Validación:\n")
print(validacion_sensibilidad_productividad, n = Inf, width = Inf)

cat("\nResultados sensibilidad productividad:\n")
print(tabla_sensibilidad_productividad, n = Inf, width = Inf)

cat("\nSupuestos:\n")
print(tabla_supuestos_productividad, n = Inf, width = Inf)

cat("\n============================================================\n")

print(validacion_sensibilidad_productividad, n = Inf, width = Inf)
print(tabla_sensibilidad_productividad, n = Inf, width = Inf)
print(tabla_supuestos_productividad, n = Inf, width = Inf)

##### ALGUNAS REVISIONES  
resultados_sensibilidad <- readRDS(
  file.path(
    ruta_markov,
    "resultados_sensibilidad_deterministica.rds"
  )
)

resultados_sensibilidad %>%
  summarise(
    n_escenarios = n(),
    dalys_evitados_min = min(dalys_evitados, na.rm = TRUE),
    dalys_evitados_max = max(dalys_evitados, na.rm = TRUE),
    icer_sistema_min_clp = min(icer_sistema_clp_por_daly, na.rm = TRUE),
    icer_sistema_max_clp = max(icer_sistema_clp_por_daly, na.rm = TRUE),
    icer_sistema_min_usd = min(icer_sistema_usd_por_daly, na.rm = TRUE),
    icer_sistema_max_usd = max(icer_sistema_usd_por_daly, na.rm = TRUE),
    costo_incremental_sistema_min_clp = min(costo_incremental_sistema_clp, na.rm = TRUE),
    costo_incremental_sistema_max_clp = max(costo_incremental_sistema_clp, na.rm = TRUE),
    costo_incremental_social_min_clp = min(costo_incremental_social_clp, na.rm = TRUE),
    costo_incremental_social_max_clp = max(costo_incremental_social_clp, na.rm = TRUE)
  ) %>%
  print(width = Inf)


resultados_sensibilidad %>%
  arrange(desc(abs(icer_sistema_clp_por_daly - 
                     icer_sistema_clp_por_daly[escenario == "Caso base"]))) %>%
  select(
    escenario,
    tipo_escenario,
    dalys_evitados,
    costo_incremental_sistema_clp,
    icer_sistema_clp_por_daly,
    icer_sistema_usd_por_daly,
    costo_incremental_social_clp,
    icer_social_clp_por_daly,
    interpretacion_sistema,
    interpretacion_social
  ) %>%
  print(n = Inf, width = Inf)

# ============================================================
# Número exacto de reducción en S3
# Capítulo 3 / Markov
# ============================================================

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

resumen_markov_estrategias <- readRDS(
  file.path(ruta_markov, "resumen_markov_estrategias.rds")
)

resumen_markov_estrategias %>%
  select(
    estrategia,
    horizonte_anios,
    personas_final_S3
  ) %>%
  print(width = Inf)

reduccion_S3 <- resumen_markov_estrategias %>%
  select(estrategia, personas_final_S3) %>%
  tidyr::pivot_wider(
    names_from = estrategia,
    values_from = personas_final_S3
  ) %>%
  mutate(
    reduccion_personas_S3 =
      `Atención habitual` - `Búsqueda activa territorial`
  )

print(reduccion_S3, width = Inf)

##########
# ============================================================
# Buscar desglose del costo programático en archivos del Markov
# ============================================================

library(dplyr)
library(stringr)
library(readr)
library(readxl)
library(purrr)

ruta_salida <- "G:/Mi unidad/DOCUMENTOS/TESIS/PROYECTO DE TESIS/Evaluacion_economica"
ruta_markov <- file.path(ruta_salida, "markov_capitulo3")

archivos <- list.files(
  ruta_markov,
  recursive = TRUE,
  full.names = TRUE
)

archivos_posibles <- archivos[
  str_detect(
    str_to_lower(basename(archivos)),
    "program|programa|cost|costo|interv|active|busqueda|búsqueda|param|input|sens"
  )
]

print(data.frame(archivo = archivos_posibles), row.names = FALSE)

#####
# ============================================================
# Revisar escenarios de costo programático en sensibilidad
# ============================================================

# Ajusta el nombre si tu archivo se llama distinto
archivos_sens <- archivos[
  str_detect(str_to_lower(basename(archivos)), "sens|tornado|determin")
]

print(data.frame(archivo = archivos_sens), row.names = FALSE)

# Si existe resultados_sensibilidad_deterministica.rds:
archivo_sens <- file.path(ruta_markov, "resultados_sensibilidad_deterministica.rds")

if (file.exists(archivo_sens)) {
  
  resultados_sensibilidad <- readRDS(archivo_sens)
  
  resultados_sensibilidad %>%
    filter(
      str_detect(str_to_lower(escenario), "program") |
        str_detect(str_to_lower(tipo_escenario), "program")
    ) %>%
    print(width = Inf)
  
} else {
  message("No encontré resultados_sensibilidad_deterministica.rds con ese nombre.")
}