# ============================================================
# PROYECTO FINAL - MINERÍA DE DATOS
# DESIGUALDAD MULTIDIMENSIONAL EN BOLIVIA
# Encuesta de Hogares 2025 - EH2025_Persona.sav
#Romina Trisha Bellott Calderón

# ============================================================
# 0. CONFIGURACIÓN GENERAL
# ============================================================

# Cambiar esta ruta según la ubicación real del archivo.
ruta <- "C:/Users/ROMINA BELLOTT/Downloads/BD_EH2025/EH2025_Persona.sav"

carpeta_salida <- "Resultados_EH2025"
set.seed(123)

# Tamaño máximo para el análisis PAM exploratorio.
# PAM requiere almacenar una matriz de disimilitudes O(n^2).
n_muestra <- 3000L

# TRUE: iguala el peso total de las cinco dimensiones.
# FALSE: cada variable tiene el mismo peso.
ponderar_dimensiones <- TRUE

# El análisis principal se hace SIN sexo para evitar que una
# característica demográfica determine la segmentación.
# Se conserva sexo para describir los clústeres después.
excluir_sexo_del_clustering <- TRUE

# Códigos especiales que NO estén declarados como valores perdidos
# en SPSS deben agregarse aquí, después de revisar el diccionario.
# Ejemplo de estructura (NO copiar códigos sin verificarlos):
# codigos_perdidos <- list(cobersalud = c(...), condact = c(...))
codigos_perdidos <- list()

# Orden de categorías ordinales expresado EXACTAMENTE como aparecen
# en haven::as_factor(..., levels = "default").
#
# Completar cada vector según el diccionario oficial. El orden debe
# ir desde menor a mayor dificultad (o el sentido conceptual definido).
# No dejar NULL: el script se detendrá para evitar un orden supuesto.
orden_ordinal <- list(
  s02a_04a = NULL,  # Ver
  s02a_04b = NULL,  # Oír
  s02a_04c = NULL,  # Caminar
  s02a_04d = NULL   # Recordar o concentrarse
)

# Si aestudio tiene códigos especiales de "no aplica" para niños,
# definir aquí el tratamiento de acuerdo con el diccionario.
# Opciones:
#   "detener": no modificar y detener si hay NA en escolaridad de menores.
#   "excluir_menores_6": limitar el universo del clustering a personas
#                       de 6 años o más.
tratamiento_escolaridad_menores <- "detener"

# Límites de control. No eliminan valores automáticamente:
limite_horas_semanales <- 168
umbral_ingreso_extremo <- 20000


# ============================================================
# 1. PAQUETES Y FUNCIONES AUXILIARES
# ============================================================

paquetes <- c(
  "haven", "dplyr", "tidyr", "purrr", "ggplot2",
  "forcats", "scales", "cluster", "tibble"
)

faltantes_paquetes <- paquetes[
  !vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)
]

if (length(faltantes_paquetes) > 0) {
  install.packages(faltantes_paquetes, dependencies = TRUE)
}

invisible(lapply(paquetes, library, character.only = TRUE))

dir.create(carpeta_salida, showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(carpeta_salida, "Fase2"), showWarnings = FALSE)
dir.create(file.path(carpeta_salida, "Fase4"), showWarnings = FALSE)
dir.create(file.path(carpeta_salida, "Graficos_Fase2"),
           showWarnings = FALSE)
dir.create(file.path(carpeta_salida, "Graficos_Fase4"),
           showWarnings = FALSE)

comprobar_variables <- function(datos, variables, etapa = "") {
  no_estan <- setdiff(variables, names(datos))
  if (length(no_estan) > 0) {
    stop(
      "Faltan variables ", etapa, ": ",
      paste(no_estan, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

resumen_perdidos <- function(datos) {
  tibble::tibble(
    variable = names(datos),
    n_perdidos = vapply(datos, function(x) sum(is.na(x)), numeric(1)),
    porcentaje = vapply(datos, function(x) mean(is.na(x)) * 100,
                        numeric(1))
  )
}

moda_no_perdida <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  frecuencias <- table(x)
  names(frecuencias)[which.max(frecuencias)]
}

aplicar_codigos_perdidos <- function(datos, especificacion) {
  if (length(especificacion) == 0) return(datos)

  for (v in names(especificacion)) {
    if (!v %in% names(datos)) {
      stop("La variable de codigos_perdidos no existe: ", v,
           call. = FALSE)
    }
    codigos <- especificacion[[v]]
    datos[[v]] <- haven::zap_missing(datos[[v]])
    x <- as.numeric(datos[[v]])
    x[x %in% codigos] <- NA_real_
    datos[[v]] <- x
  }
  datos
}

convertir_ordinal <- function(x, niveles, variable) {
  x_factor <- haven::as_factor(x, levels = "default")
  etiquetas_observadas <- levels(x_factor)

  if (is.null(niveles) || length(niveles) == 0) {
    stop(
      "Debe completar orden_ordinal$", variable,
      " con las etiquetas en el orden conceptual correcto.\n",
      "Etiquetas detectadas: ",
      paste(etiquetas_observadas, collapse = " | "),
      call. = FALSE
    )
  }

  niveles_no_encontrados <- setdiff(etiquetas_observadas, niveles)
  niveles_sobrantes <- setdiff(niveles, etiquetas_observadas)

  if (length(niveles_no_encontrados) > 0 ||
      length(niveles_sobrantes) > 0) {
    stop(
      "El orden configurado para ", variable,
      " no coincide con las etiquetas observadas.\n",
      "Observadas: ", paste(etiquetas_observadas, collapse = " | "),
      "\nConfiguradas: ", paste(niveles, collapse = " | "),
      call. = FALSE
    )
  }

  ordered(as.character(x_factor), levels = niveles)
}

# Convierte variables etiquetadas a su código numérico subyacente.
# Se usa solo para variables cuantitativas cuya codificación numérica
# represente realmente una cantidad (edad, años de estudio, horas,
# ingreso), previa comprobación del diccionario.
a_numero <- function(x) {
  as.numeric(haven::zap_labels(haven::zap_missing(x)))
}


# ============================================================
# KDD - FASE 1: SELECCIÓN
# ============================================================

if (!file.exists(ruta)) {
  stop("No se encuentra el archivo SPSS en la ruta indicada: ", ruta,
       call. = FALSE)
}

base_original <- haven::read_sav(ruta, user_na = FALSE)

variables_clustering <- c(
  "s01a_03",      # Edad
  "s01a_02",      # Sexo
  "aestudio",     # Años de estudio
  "cobersalud",   # Cobertura de salud
  "s02a_04a",     # Dificultad para ver
  "s02a_04b",     # Dificultad para oír
  "s02a_04c",     # Dificultad para caminar
  "s02a_04d",     # Dificultad para recordar/concentrarse
  "condact",      # Condición de actividad
  "tothrs",       # Horas trabajadas
  "yhogpc"        # Ingreso per cápita del hogar
)

comprobar_variables(base_original, variables_clustering,
                    "en la base SPSS")

base_seleccion <- base_original |>
  dplyr::select(dplyr::all_of(variables_clustering))

saveRDS(
  base_seleccion,
  file.path(carpeta_salida, "EH2025_base_seleccionada.rds")
)

# Exportar una copia de consulta. Los códigos y etiquetas se preservan
# mejor en RDS; el CSV es únicamente una copia tabular.
utils::write.csv(
  haven::as_factor(base_seleccion, levels = "default"),
  file.path(carpeta_salida, "EH2025_base_seleccionada_etiquetas.csv"),
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

cat("\nFASE 1 COMPLETADA\n")
cat("Dimensiones de la base seleccionada: ",
    nrow(base_seleccion), " filas y ",
    ncol(base_seleccion), " columnas.\n", sep = "")


# ============================================================
# DIAGNÓSTICO DE CÓDIGOS, ETIQUETAS Y VALORES PERDIDOS
# ============================================================

# Revisar las etiquetas antes de recodificar.
diccionario_variables <- lapply(base_seleccion, function(x) {
  list(
    clase = class(x),
    etiquetas = attr(x, "labels"),
    valores_perdidos_usuario = attr(x, "na_values"),
    rango_perdido_usuario = attr(x, "na_range")
  )
})

saveRDS(
  diccionario_variables,
  file.path(carpeta_salida, "diccionario_variables_importadas.rds")
)

cat("\n--- Etiquetas y códigos de las variables categóricas ---\n")
for (v in c("s01a_02", "cobersalud", "condact",
            "s02a_04a", "s02a_04b", "s02a_04c", "s02a_04d")) {
  cat("\nVARIABLE:", v, "\n")
  print(attr(base_seleccion[[v]], "labels"))
  print(table(haven::as_factor(base_seleccion[[v]],
                               levels = "default"),
              useNA = "always"))
}

# Diagnóstico de ausencias SPSS y códigos especiales adicionales.
base_seleccion <- aplicar_codigos_perdidos(
  base_seleccion, codigos_perdidos
)

diagnostico_inicial <- resumen_perdidos(base_seleccion)
print(diagnostico_inicial)

utils::write.csv(
  diagnostico_inicial,
  file.path(carpeta_salida, "diagnostico_inicial_perdidos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# ============================================================
# KDD - FASE 2: PREPROCESAMIENTO
# ============================================================

base_pre <- base_seleccion

# Variables cuantitativas: verificar en el diccionario que los códigos
# representen cantidades reales y no categorías numéricas.
variables_numericas <- c("s01a_03", "aestudio", "tothrs", "yhogpc")

for (v in variables_numericas) {
  base_pre[[v]] <- a_numero(base_pre[[v]])
}

# Variables nominales: se conservan como factores, no como números.
variables_nominales <- c("s01a_02", "cobersalud", "condact")

for (v in variables_nominales) {
  base_pre[[v]] <- haven::as_factor(
    base_pre[[v]], levels = "default"
  )
  base_pre[[v]] <- droplevels(base_pre[[v]])
}

# Variables ordinales: el orden se exige explícitamente.
variables_ordinales <- names(orden_ordinal)

for (v in variables_ordinales) {
  base_pre[[v]] <- convertir_ordinal(
    base_seleccion[[v]],
    orden_ordinal[[v]],
    v
  )
}

# Diagnóstico de rangos y anomalías. No se eliminan observaciones
# automáticamente: cada caso debe contrastarse con el cuestionario.
diagnostico_numerico <- purrr::map_dfr(
  variables_numericas,
  function(v) {
    x <- base_pre[[v]]
    tibble::tibble(
      variable = v,
      n_validos = sum(!is.na(x)),
      n_perdidos = sum(is.na(x)),
      minimo = if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE),
      p25 = if (all(is.na(x))) NA_real_ else
        unname(stats::quantile(x, .25, na.rm = TRUE)),
      mediana = if (all(is.na(x))) NA_real_ else
        stats::median(x, na.rm = TRUE),
      media = if (all(is.na(x))) NA_real_ else
        mean(x, na.rm = TRUE),
      p75 = if (all(is.na(x))) NA_real_ else
        unname(stats::quantile(x, .75, na.rm = TRUE)),
      p99 = if (all(is.na(x))) NA_real_ else
        unname(stats::quantile(x, .99, na.rm = TRUE)),
      maximo = if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
    )
  }
)

print(diagnostico_numerico)

utils::write.csv(
  diagnostico_numerico,
  file.path(carpeta_salida, "Fase2", "estadisticas_numericas.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Identificar valores potencialmente anómalos sin borrarlos.
anomalias <- base_pre |>
  dplyr::mutate(
    edad_negativa = !is.na(s01a_03) & s01a_03 < 0,
    edad_mayor_120 = !is.na(s01a_03) & s01a_03 > 120,
    estudio_negativo = !is.na(aestudio) & aestudio < 0,
    horas_negativas = !is.na(tothrs) & tothrs < 0,
    horas_mayores_168 = !is.na(tothrs) &
      tothrs > limite_horas_semanales,
    ingreso_negativo = !is.na(yhogpc) & yhogpc < 0,
    ingreso_mayor_umbral = !is.na(yhogpc) &
      yhogpc > umbral_ingreso_extremo
  )

resumen_anomalias <- anomalias |>
  dplyr::summarise(
    dplyr::across(
      c(edad_negativa, edad_mayor_120, estudio_negativo,
        horas_negativas, horas_mayores_168,
        ingreso_negativo, ingreso_mayor_umbral),
      ~ sum(.x, na.rm = TRUE)
    )
  )

print(resumen_anomalias)

utils::write.csv(
  resumen_anomalias,
  file.path(carpeta_salida, "Fase2", "resumen_anomalias.csv"),
  row.names = FALSE
)

casos_anomalos <- anomalias |>
  dplyr::filter(
    edad_negativa | edad_mayor_120 | estudio_negativo |
      horas_negativas | horas_mayores_168 |
      ingreso_negativo | ingreso_mayor_umbral
  )

utils::write.csv(
  casos_anomalos,
  file.path(carpeta_salida, "Fase2", "casos_a_verificar.csv"),
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

# Escolaridad faltante en menores de 6 años: no se imputa de forma
# automática. El usuario debe definir el universo analítico.
menores_escolaridad_perdida <- !is.na(base_pre$s01a_03) &
  base_pre$s01a_03 < 6 & is.na(base_pre$aestudio)

if (any(menores_escolaridad_perdida)) {
  if (tratamiento_escolaridad_menores == "detener") {
    stop(
      "Hay menores de 6 años con escolaridad ausente. ",
      "Revise el cuestionario y defina el universo/tratamiento antes ",
      "de continuar. No se imputará escolaridad automáticamente.",
      call. = FALSE
    )
  } else if (tratamiento_escolaridad_menores == "excluir_menores_6") {
    cat(
      "\nATENCIÓN: el universo del clustering se limitará a personas ",
      "de 6 años o más por la variable de escolaridad.\n",
      sep = ""
    )
  } else {
    stop("Valor no reconocido en tratamiento_escolaridad_menores.",
         call. = FALSE)
  }
}

# Revisar asociación entre condición de actividad y horas faltantes.
tabla_condact_horas <- table(
  base_pre$condact,
  horas_ausentes = is.na(base_pre$tothrs),
  useNA = "ifany"
)
print(tabla_condact_horas)

# Guardar base preprocesada.
saveRDS(
  base_pre,
  file.path(carpeta_salida, "EH2025_base_preprocesada.rds")
)

diagnostico_pre <- resumen_perdidos(base_pre)
utils::write.csv(
  diagnostico_pre,
  file.path(carpeta_salida, "Fase2", "diagnostico_perdidos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\nFASE 2 COMPLETADA\n")


# ============================================================
# VISUALIZACIONES EXPLORATORIAS - FASE 2
# ============================================================

base_graf <- base_pre |>
  dplyr::mutate(
    grupo_edad = cut(
      s01a_03,
      breaks = c(-Inf, 5, 14, 17, 24, 64, Inf),
      labels = c("0-5", "6-14", "15-17", "18-24", "25-64", "65+"),
      right = TRUE
    ),
    ingreso_log = dplyr::if_else(
      !is.na(yhogpc) & yhogpc >= 0,
      log1p(yhogpc),
      NA_real_
    )
  )

guardar_grafico <- function(grafico, nombre, ancho = 8, alto = 5) {
  ggplot2::ggsave(
    filename = file.path(carpeta_salida, "Graficos_Fase2", nombre),
    plot = grafico,
    width = ancho,
    height = alto,
    dpi = 300
  )
}

p_edad <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(s01a_03)),
  ggplot2::aes(x = s01a_03)
) +
  ggplot2::geom_histogram(bins = 30, color = "white") +
  ggplot2::labs(
    title = "Distribución de la población por edad",
    x = "Edad (años)", y = "Número de personas"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_edad, "01_edad.png")

p_sexo <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(s01a_02)),
  ggplot2::aes(x = s01a_02)
) +
  ggplot2::geom_bar() +
  ggplot2::labs(
    title = "Composición de la población por sexo",
    x = "Sexo", y = "Número de personas"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_sexo, "02_sexo.png")

p_escolaridad <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(aestudio), !is.na(grupo_edad)),
  ggplot2::aes(x = grupo_edad, y = aestudio)
) +
  ggplot2::geom_boxplot() +
  ggplot2::labs(
    title = "Años de estudio según grupo de edad",
    x = "Grupo de edad", y = "Años de estudio"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_escolaridad, "03_escolaridad.png")

salud_larga <- base_graf |>
  dplyr::select(s02a_04a, s02a_04b, s02a_04c, s02a_04d) |>
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "actividad",
    values_to = "dificultad"
  ) |>
  dplyr::mutate(
    actividad = dplyr::recode(
      actividad,
      s02a_04a = "Ver",
      s02a_04b = "Oír",
      s02a_04c = "Caminar",
      s02a_04d = "Recordar o concentrarse"
    )
  )

p_salud <- ggplot2::ggplot(
  salud_larga |> dplyr::filter(!is.na(dificultad)),
  ggplot2::aes(x = dificultad)
) +
  ggplot2::geom_bar() +
  ggplot2::facet_wrap(~ actividad, scales = "free_y") +
  ggplot2::labs(
    title = "Dificultades funcionales",
    x = "Nivel de dificultad", y = "Número de respuestas"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(
    angle = 35, hjust = 1
  ))
guardar_grafico(p_salud, "04_salud.png", 10, 6)

p_actividad <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(condact)),
  ggplot2::aes(x = condact)
) +
  ggplot2::geom_bar() +
  ggplot2::labs(
    title = "Distribución según condición de actividad",
    x = "Condición de actividad", y = "Número de personas"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(
    angle = 35, hjust = 1
  ))
guardar_grafico(p_actividad, "05_condicion_actividad.png", 9, 5)

p_horas <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(tothrs), tothrs >= 0,
                             tothrs <= limite_horas_semanales),
  ggplot2::aes(x = tothrs)
) +
  ggplot2::geom_histogram(bins = 35, color = "white") +
  ggplot2::labs(
    title = "Distribución de horas trabajadas",
    subtitle = "Se muestran valores entre 0 y 168 horas semanales",
    x = "Horas semanales", y = "Número de personas"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_horas, "06_horas.png")

p_ingreso <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(yhogpc), yhogpc >= 0),
  ggplot2::aes(x = yhogpc)
) +
  ggplot2::geom_histogram(bins = 50, color = "white") +
  ggplot2::labs(
    title = "Distribución del ingreso per cápita",
    x = "Ingreso per cápita (Bs/mes)", y = "Número de personas"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_ingreso, "07_ingreso.png")

p_ingreso_log <- ggplot2::ggplot(
  base_graf |> dplyr::filter(!is.na(ingreso_log)),
  ggplot2::aes(x = ingreso_log)
) +
  ggplot2::geom_histogram(bins = 50, color = "white") +
  ggplot2::labs(
    title = "Distribución del ingreso transformado",
    x = "log(1 + ingreso per cápita)", y = "Número de personas"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_ingreso_log, "08_ingreso_log.png")

p_ingreso_escolaridad <- ggplot2::ggplot(
  base_graf |> dplyr::filter(
    !is.na(aestudio), !is.na(yhogpc), yhogpc >= 0
  ),
  ggplot2::aes(x = aestudio, y = yhogpc)
) +
  ggplot2::geom_point(alpha = 0.25) +
  ggplot2::scale_y_continuous(labels = scales::label_number(
    big.mark = ","
  )) +
  ggplot2::labs(
    title = "Ingreso per cápita y años de estudio",
    x = "Años de estudio", y = "Ingreso per cápita (Bs/mes)"
  ) +
  ggplot2::theme_minimal()
guardar_grafico(p_ingreso_escolaridad,
                "09_ingreso_escolaridad.png")

cat("\nVisualizaciones de Fase 2 guardadas.\n")


# ============================================================
# KDD - FASE 3: TRANSFORMACIÓN
# ============================================================

base_transformada <- base_pre |>
  dplyr::mutate(
    yhogpc_log = dplyr::if_else(
      !is.na(yhogpc) & yhogpc >= 0,
      log1p(yhogpc),
      NA_real_
    )
  )

# La variable de horas se conserva para el diagnóstico, pero no entra
# automáticamente en Gower porque suele ser estructuralmente ausente
# para personas fuera de la población ocupada. Su inclusión requiere
# definir primero el universo y el tratamiento de esas ausencias.

variables_gower <- c(
  "s01a_03", "s01a_02", "aestudio", "cobersalud",
  "s02a_04a", "s02a_04b", "s02a_04c", "s02a_04d",
  "condact", "yhogpc_log"
)

comprobar_variables(base_transformada, variables_gower,
                    "para la matriz Gower")

base_gower_completa <- base_transformada |>
  dplyr::select(dplyr::all_of(variables_gower))

# Si se decidió excluir menores de 6 años por escolaridad no aplicable,
# se aplica explícitamente y se registra el cambio de universo.
if (tratamiento_escolaridad_menores == "excluir_menores_6") {
  base_gower_completa <- base_gower_completa |>
    dplyr::filter(!is.na(s01a_03), s01a_03 >= 6)
}

diagnostico_gower <- resumen_perdidos(base_gower_completa)
print(diagnostico_gower)

utils::write.csv(
  diagnostico_gower,
  file.path(carpeta_salida, "Fase2", "diagnostico_variables_gower.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

saveRDS(
  base_transformada,
  file.path(carpeta_salida, "EH2025_base_transformada.rds")
)

saveRDS(
  base_gower_completa,
  file.path(carpeta_salida, "EH2025_base_gower.rds")
)

cat("\nFASE 3 COMPLETADA\n")


# ============================================================
# KDD - FASE 4: MINERÍA DE DATOS
# PAM + DISTANCIA DE GOWER
# ============================================================

# Para evitar que la distancia de cada par use un conjunto diferente
# de variables, el modelo principal utiliza casos completos en las
# variables incluidas en Gower. Esta decisión puede generar sesgo de
# selección; por eso se reporta la pérdida de observaciones.
#
# No se realiza imputación automática: imputar requiere una decisión
# metodológica específica y análisis de sensibilidad.

n_total_gower <- nrow(base_gower_completa)
base_modelo <- base_gower_completa |>
  dplyr::filter(
    dplyr::if_all(dplyr::everything(), ~ !is.na(.x))
  )

n_completos <- nrow(base_modelo)
n_excluidos <- n_total_gower - n_completos
porcentaje_excluido <- if (n_total_gower > 0) {
  n_excluidos / n_total_gower * 100
} else {
  NA_real_
}

cat("\n--- Pérdida por casos incompletos ---\n")
cat("Observaciones elegibles:", n_total_gower, "\n")
cat("Casos completos:", n_completos, "\n")
cat("Casos excluidos:", n_excluidos, "\n")
cat("Porcentaje excluido:", round(porcentaje_excluido, 2), "%\n")

write.csv(
  data.frame(
    elegibles = n_total_gower,
    completos = n_completos,
    excluidos = n_excluidos,
    porcentaje_excluido = porcentaje_excluido
  ),
  file.path(carpeta_salida, "Fase4", "perdida_casos_completos.csv"),
  row.names = FALSE
)

if (n_completos < 2) {
  stop("No hay suficientes casos completos para calcular Gower.",
       call. = FALSE)
}

if (n_completos < n_total_gower * 0.5) {
  warning(
    "Se excluyó más del 50% de los registros elegibles. ",
    "No interprete el clustering como representativo sin estudiar ",
    "el mecanismo de ausencia y el sesgo de selección."
  )
}

# Definir las variables efectivamente usadas en el agrupamiento.
variables_modelo <- variables_gower
if (excluir_sexo_del_clustering) {
  variables_modelo <- setdiff(variables_modelo, "s01a_02")
}

datos_modelo <- base_modelo |>
  dplyr::select(dplyr::all_of(variables_modelo)) |>
  droplevels()

# Selección aleatoria reproducible. Es una muestra exploratoria simple,
# NO una muestra representativa del diseño complejo de la encuesta.
set.seed(123)
n_usar <- min(as.integer(n_muestra), nrow(datos_modelo))

if (n_usar < 3) {
  stop("La muestra disponible es demasiado pequeña para PAM.",
       call. = FALSE)
}

indices_locales <- sample(
  seq_len(nrow(datos_modelo)),
  size = n_usar,
  replace = FALSE
)

muestra <- datos_modelo[indices_locales, , drop = FALSE]

# Guardar índices de filas de la base original analítica para recuperar
# variables descriptivas y asignaciones sin desalinearlas.
filas_base_modelo <- which(stats::complete.cases(
  base_gower_completa
))
indices_base_transformada <- filas_base_modelo[indices_locales]

# Ponderación equilibrada por dimensión:
# Demográfica: edad + sexo (si sexo entra); Educativa: escolaridad;
# Salud: cobertura + cuatro dificultades; Laboral: condición actividad;
# Económica: ingreso.
#
# Si se excluye sexo, la dimensión demográfica queda representada por edad.
if (ponderar_dimensiones) {
  pesos <- rep(1, length(variables_modelo))
  names(pesos) <- variables_modelo

  grupos_dimensiones <- list(
    demografica = intersect(c("s01a_03", "s01a_02"), variables_modelo),
    educativa = intersect("aestudio", variables_modelo),
    salud = intersect(
      c("cobersalud", "s02a_04a", "s02a_04b",
        "s02a_04c", "s02a_04d"),
      variables_modelo
    ),
    laboral = intersect("condact", variables_modelo),
    economica = intersect("yhogpc_log", variables_modelo)
  )

  dimensiones_vacias <- names(grupos_dimensiones)[
    lengths(grupos_dimensiones) == 0
  ]
  if (length(dimensiones_vacias) > 0) {
    stop("Dimensiones sin variables: ",
         paste(dimensiones_vacias, collapse = ", "),
         call. = FALSE)
  }

  peso_dimension <- 1 / length(grupos_dimensiones)

  for (dimension in names(grupos_dimensiones)) {
    vars <- grupos_dimensiones[[dimension]]
    pesos[vars] <- peso_dimension / length(vars)
  }

  pesos <- pesos[names(muestra)]
} else {
  pesos <- rep(1, ncol(muestra))
  names(pesos) <- names(muestra)
}

cat("\nPesos utilizados en Gower:\n")
print(pesos)

# Verificar tipos antes de calcular distancias.
tipos_variables <- data.frame(
  variable = names(muestra),
  clase = vapply(muestra, function(x) paste(class(x), collapse = "/"),
                 character(1))
)
print(tipos_variables)

utils::write.csv(
  tipos_variables,
  file.path(carpeta_salida, "Fase4", "tipos_variables_modelo.csv"),
  row.names = FALSE
)
###
data.frame(
  columna = names(muestra),
  clase = sapply(muestra, function(x) paste(class(x), collapse = ", "))
)
muestra <- muestra |>
  dplyr::mutate(
    dplyr::across(
      c(s02a_04a, s02a_04b, s02a_04c, s02a_04d),
      ~ haven::as_factor(.x, levels = "default")
    )
  )
# Calcular disimilitudes de Gower.
dist_gower <- cluster::daisy(
  muestra,
  metric = "gower",
  weights = pesos
)

matriz_distancias <- as.matrix(dist_gower)

if (any(!is.finite(matriz_distancias))) {
  stop(
    "La matriz Gower contiene distancias no finitas. ",
    "Revise variables constantes, datos no válidos y tipos de variable.",
    call. = FALSE
  )
}

if (any(matriz_distancias < -1e-10) ||
    any(matriz_distancias > 1 + 1e-10)) {
  stop("Se detectaron distancias Gower fuera del intervalo esperado [0,1].",
       call. = FALSE)
}

rm(matriz_distancias)
gc()

# Evaluar varios valores de k.
valores_k <- 2:min(7, nrow(muestra) - 1)

modelos_pam <- lapply(
  valores_k,
  function(k) {
    cluster::pam(
      dist_gower,
      k = k,
      diss = TRUE,
      keep.diss = FALSE,
      keep.data = FALSE
    )
  }
)

names(modelos_pam) <- paste0("k_", valores_k)

resultados_silhouette <- data.frame(
  k = valores_k,
  silhouette_promedio = vapply(
    modelos_pam,
    function(modelo) modelo$silinfo$avg.width,
    numeric(1)
  ),
  tamano_minimo = vapply(
    modelos_pam,
    function(modelo) min(tabulate(modelo$clustering)),
    integer(1)
  ),
  tamano_maximo = vapply(
    modelos_pam,
    function(modelo) max(tabulate(modelo$clustering)),
    integer(1)
  )
)

print(resultados_silhouette)

utils::write.csv(
  resultados_silhouette,
  file.path(carpeta_salida, "Fase4", "comparacion_modelos_pam.csv"),
  row.names = FALSE
)

p_silhouette <- ggplot2::ggplot(
  resultados_silhouette,
  ggplot2::aes(x = k, y = silhouette_promedio)
) +
  ggplot2::geom_line() +
  ggplot2::geom_point(size = 3) +
  ggplot2::scale_x_continuous(breaks = valores_k) +
  ggplot2::labs(
    title = "Selección exploratoria del número de clústeres",
    subtitle = "Silhouette promedio para PAM con distancia Gower",
    x = "Número de clústeres (k)",
    y = "Silhouette promedio"
  ) +
  ggplot2::theme_minimal()

ggplot2::ggsave(
  file.path(carpeta_salida, "Graficos_Fase4",
            "silhouette_pam.png"),
  p_silhouette,
  width = 8, height = 5, dpi = 300
)

# Selección inicial por Silhouette. La decisión final debe considerar
# además tamaños, estabilidad e interpretabilidad sustantiva.
posicion_mejor <- which.max(resultados_silhouette$silhouette_promedio)
mejor_k <- resultados_silhouette$k[posicion_mejor]
mejor_modelo <- modelos_pam[[posicion_mejor]]

cat("\nMejor k según Silhouette:", mejor_k, "\n")
cat("Silhouette promedio:",
    round(resultados_silhouette$silhouette_promedio[posicion_mejor], 4),
    "\n")

# Asignar clústeres respetando el orden de la muestra.
muestra_resultados <- muestra |>
  dplyr::mutate(
    cluster = factor(mejor_modelo$clustering)
  )

tamanos_clusters <- muestra_resultados |>
  dplyr::count(cluster, name = "personas") |>
  dplyr::mutate(porcentaje_muestra = personas / sum(personas) * 100)

print(tamanos_clusters)

# Recuperar variables descriptivas originales para los mismos registros.
base_descriptiva <- base_transformada[
  indices_base_transformada, , drop = FALSE
] |>
  dplyr::mutate(
    cluster = factor(mejor_modelo$clustering)
  )

# Perfil cuantitativo.
perfil_numerico <- base_descriptiva |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    personas = dplyr::n(),
    edad_mediana = stats::median(s01a_03, na.rm = TRUE),
    escolaridad_mediana = stats::median(aestudio, na.rm = TRUE),
    ingreso_mediano_Bs = stats::median(yhogpc, na.rm = TRUE),
    ingreso_promedio_Bs = mean(yhogpc, na.rm = TRUE),
    horas_mediana = stats::median(tothrs, na.rm = TRUE),
    .groups = "drop"
  )

print(perfil_numerico)

# Perfiles categóricos: conservar los NA como categoría visible
# para que los porcentajes tengan denominador transparente.
perfil_categorico <- function(datos, variable) {
  tabla <- table(
    datos$cluster,
    forcats::fct_explicit_na(
      as.factor(datos[[variable]]),
      na_level = "Sin dato"
    )
  )
  prop.table(tabla, margin = 1)
}

perfil_sexo <- perfil_categorico(base_descriptiva, "s01a_02")
perfil_cobertura <- perfil_categorico(base_descriptiva, "cobersalud")
perfil_actividad <- perfil_categorico(base_descriptiva, "condact")

print(round(perfil_sexo, 3))
print(round(perfil_cobertura, 3))
print(round(perfil_actividad, 3))

# Silhouette por clúster.
silhouette_por_cluster <- as.data.frame(
  mejor_modelo$silinfo$widths
) |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    silhouette_promedio = mean(sil_width),
    porcentaje_silueta_negativa = mean(sil_width < 0) * 100,
    .groups = "drop"
  )

print(silhouette_por_cluster)

# Guardar resultados.
saveRDS(
  mejor_modelo,
  file.path(carpeta_salida, "Fase4", "modelo_pam_gower.rds")
)
saveRDS(
  muestra_resultados,
  file.path(carpeta_salida, "Fase4", "muestra_con_clusters.rds")
)
saveRDS(
  base_descriptiva,
  file.path(carpeta_salida, "Fase4", "base_perfilamiento.rds")
)

utils::write.csv(
  tamanos_clusters,
  file.path(carpeta_salida, "Fase4", "tamanos_clusters.csv"),
  row.names = FALSE
)
utils::write.csv(
  perfil_numerico,
  file.path(carpeta_salida, "Fase4", "perfil_numerico.csv"),
  row.names = FALSE
)
utils::write.csv(
  silhouette_por_cluster,
  file.path(carpeta_salida, "Fase4", "silhouette_por_cluster.csv"),
  row.names = FALSE
)

# Exportar tablas categóricas.
utils::write.csv(
  as.data.frame.matrix(perfil_sexo),
  file.path(carpeta_salida, "Fase4", "perfil_sexo.csv")
)
utils::write.csv(
  as.data.frame.matrix(perfil_cobertura),
  file.path(carpeta_salida, "Fase4", "perfil_cobertura.csv")
)
utils::write.csv(
  as.data.frame.matrix(perfil_actividad),
  file.path(carpeta_salida, "Fase4", "perfil_actividad.csv")
)

cat("\nFASE 4 COMPLETADA\n")


# ============================================================
# ANÁLISIS DE SENSIBILIDAD: MODELO CON SEXO / SIN SEXO
# ============================================================


# ------------------------------------------------------------
# 1. DEFINIR VARIABLES DE SALUD ORDINALES
# ------------------------------------------------------------

variables_salud_ordinal <- c(
  "s02a_04a",
  "s02a_04b",
  "s02a_04c",
  "s02a_04d"
)

# Etiquetas EXACTAS de la base EH2025
niveles_salud <- c(
  "1. Ninguna dificultad",
  "2. Si, algo de dificultad",
  "3. Si, mucha dificultad",
  "4. No puede hacerlo"
)


# ------------------------------------------------------------
# 2. FUNCIÓN DE CONVERSIÓN A FACTORES ORDINALES
# ------------------------------------------------------------

convertir_ordinal <- function(x) {
  
  # Convertir variables etiquetadas de SPSS
  if (inherits(x, "haven_labelled")) {
    x <- haven::as_factor(x, levels = "default")
  }
  
  # Identificar etiquetas observadas
  etiquetas <- unique(as.character(x[!is.na(x)]))
  
  # Comprobar que todas las etiquetas estén contempladas
  etiquetas_desconocidas <- setdiff(
    etiquetas,
    niveles_salud
  )
  
  if (length(etiquetas_desconocidas) > 0) {
    stop(
      paste(
        "Etiquetas no contempladas:",
        paste(etiquetas_desconocidas, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  
  # Convertir a factor ordinal
  factor(
    as.character(x),
    levels = niveles_salud,
    ordered = TRUE
  )
}


# ------------------------------------------------------------
# 3. CONSTRUIR LA ESPECIFICACIÓN ALTERNATIVA
# ------------------------------------------------------------

# Si el modelo principal excluyó sexo, el alternativo lo incluye.
# Si el principal incluyó sexo, el alternativo lo excluye.

variables_alternativas <- if (excluir_sexo_del_clustering) {
  
  union(variables_modelo, "s01a_02")
  
} else {
  
  setdiff(variables_modelo, "s01a_02")
  
}


# Seleccionar variables de la base original del modelo
datos_alternativos <- base_modelo |>
  dplyr::select(
    dplyr::all_of(variables_alternativas)
  )


# ------------------------------------------------------------
# 4. CONVERTIR VARIABLES DE SALUD A FACTORES ORDINALES
# ------------------------------------------------------------

variables_salud_presentes <- intersect(
  variables_salud_ordinal,
  names(datos_alternativos)
)

for (v in variables_salud_presentes) {
  
  datos_alternativos[[v]] <- convertir_ordinal(
    datos_alternativos[[v]]
  )
  
}


# Eliminar niveles no utilizados
datos_alternativos <- droplevels(
  datos_alternativos
)


# Verificar que todas las variables de salud sean ordinales
for (v in variables_salud_presentes) {
  
  if (!is.ordered(datos_alternativos[[v]])) {
    
    stop(
      paste("La variable", v, "no es un factor ordinal."),
      call. = FALSE
    )
    
  }
  
}


# Verificar que la conversión no haya generado NA nuevos
for (v in variables_salud_presentes) {
  
  na_originales <- is.na(base_modelo[[v]])
  
  na_convertidos <- is.na(datos_alternativos[[v]])
  
  if (any(na_convertidos & !na_originales)) {
    
    stop(
      paste(
        "La conversión produjo NA nuevos en",
        v
      ),
      call. = FALSE
    )
    
  }
  
}


# Mostrar estructura de los datos
cat("\nESTRUCTURA DE LA BASE ALTERNATIVA\n")

str(datos_alternativos)


# Mostrar frecuencias de las variables ordinales
cat("\nFRECUENCIAS DE LAS VARIABLES DE SALUD\n")

for (v in variables_salud_presentes) {
  
  cat("\nVariable:", v, "\n")
  
  print(
    table(
      datos_alternativos[[v]],
      useNA = "always"
    )
  )
  
}


# ------------------------------------------------------------
# 5. EXTRAER LA MISMA MUESTRA DEL MODELO PRINCIPAL
# ------------------------------------------------------------

if (length(indices_locales) == 0) {
  stop("Los índices de la muestra están vacíos.",
       call. = FALSE)
}

if (max(indices_locales) > nrow(datos_alternativos) ||
    min(indices_locales) < 1) {
  
  stop(
    "Los índices de la muestra están fuera de rango.",
    call. = FALSE
  )
  
}

muestra_alternativa <- datos_alternativos[
  indices_locales,
  ,
  drop = FALSE
]


# Comprobar dimensiones
cat("\nDIMENSIONES DE LA MUESTRA ALTERNATIVA\n")

print(dim(muestra_alternativa))


# ------------------------------------------------------------
# 6. CONSTRUIR PONDERACIONES POR DIMENSIÓN
# ------------------------------------------------------------

if (ponderar_dimensiones) {
  
  pesos_alt <- setNames(
    rep(NA_real_, ncol(muestra_alternativa)),
    names(muestra_alternativa)
  )
  
  
  # Agrupar variables según sus dimensiones
  grupos_alt <- list(
    
    demografica = intersect(
      c("s01a_03", "s01a_02"),
      names(muestra_alternativa)
    ),
    
    educativa = intersect(
      "aestudio",
      names(muestra_alternativa)
    ),
    
    salud = intersect(
      c(
        "cobersalud",
        "s02a_04a",
        "s02a_04b",
        "s02a_04c",
        "s02a_04d"
      ),
      names(muestra_alternativa)
    ),
    
    laboral = intersect(
      "condact",
      names(muestra_alternativa)
    ),
    
    economica = intersect(
      "yhogpc_log",
      names(muestra_alternativa)
    )
    
  )
  
  
  # Considerar únicamente dimensiones presentes
  dimensiones_presentes <- grupos_alt[
    lengths(grupos_alt) > 0
  ]
  
  
  # Peso igual para cada dimensión presente
  peso_dimension <- 1 / length(dimensiones_presentes)
  
  
  # Distribuir el peso de cada dimensión entre sus variables
  for (dimension in names(dimensiones_presentes)) {
    
    vars <- dimensiones_presentes[[dimension]]
    
    pesos_alt[vars] <- peso_dimension / length(vars)
    
  }
  
  
  # Verificar que todas las variables tengan peso
  if (anyNA(pesos_alt)) {
    
    stop(
      "Existen variables sin ponderación asignada.",
      call. = FALSE
    )
    
  }
  
} else {
  
  # Ponderación uniforme sin ajuste por dimensiones
  pesos_alt <- setNames(
    rep(1, ncol(muestra_alternativa)),
    names(muestra_alternativa)
  )
  
}


# Mostrar ponderaciones
cat("\nPONDERACIONES DEL MODELO ALTERNATIVO\n")

print(pesos_alt)


# Comprobar suma de ponderaciones
if (ponderar_dimensiones &&
    abs(sum(pesos_alt) - 1) > 1e-8) {
  
  stop(
    "Las ponderaciones no suman uno.",
    call. = FALSE
  )
  
}


# ------------------------------------------------------------
# 7. CALCULAR DISTANCIA DE GOWER
# ------------------------------------------------------------

dist_alternativa <- cluster::daisy(
  muestra_alternativa,
  metric = "gower",
  weights = pesos_alt
)


# Convertir a matriz para realizar comprobaciones
matriz_dist_alt <- as.matrix(
  dist_alternativa
)


# Verificar distancias finitas
if (any(!is.finite(matriz_dist_alt))) {
  
  stop(
    "La matriz Gower contiene distancias no finitas.",
    call. = FALSE
  )
  
}


# Verificar intervalo de distancias
if (any(matriz_dist_alt < 0 | matriz_dist_alt > 1)) {
  
  stop(
    "Se encontraron distancias fuera del intervalo [0,1].",
    call. = FALSE
  )
  
}


# ------------------------------------------------------------
# 8. ESTIMAR MODELOS PAM PARA DISTINTOS VALORES DE K
# ------------------------------------------------------------

modelos_alt <- lapply(
  
  valores_k,
  
  function(k) {
    
    cluster::pam(
      dist_alternativa,
      k = k,
      diss = TRUE,
      keep.diss = FALSE,
      keep.data = FALSE
    )
    
  }
  
)


# ------------------------------------------------------------
# 9. COMPARAR COEFICIENTES DE SILUETA
# ------------------------------------------------------------

comparacion_alternativa <- data.frame(
  
  k = valores_k,
  
  silhouette = vapply(
    modelos_alt,
    function(x) x$silinfo$avg.width,
    numeric(1)
  ),
  
  cluster_minimo = vapply(
    modelos_alt,
    function(x) min(table(x$clustering)),
    numeric(1)
  ),
  
  cluster_maximo = vapply(
    modelos_alt,
    function(x) max(table(x$clustering)),
    numeric(1)
  )
  
)


# Mostrar resultados
cat("\nCOMPARACIÓN DE MODELOS ALTERNATIVOS\n")

print(
  comparacion_alternativa
)


# ------------------------------------------------------------
# 10. IDENTIFICAR EL MEJOR MODELO ALTERNATIVO
# ------------------------------------------------------------

indice_mejor_alt <- which.max(
  comparacion_alternativa$silhouette
)

mejor_k_alt <- comparacion_alternativa$k[
  indice_mejor_alt
]

mejor_modelo_alt <- modelos_alt[[indice_mejor_alt]]


cat("\nMEJOR MODELO ALTERNATIVO\n")

cat("Número de conglomerados:", mejor_k_alt, "\n")

cat(
  "Silueta promedio:",
  round(
    comparacion_alternativa$silhouette[indice_mejor_alt],
    4
  ),
  "\n"
)


# Tamaño de cada conglomerado
cat("\nTAMAÑO DE LOS CONGLOMERADOS\n")

print(
  table(mejor_modelo_alt$clustering)
)


# ------------------------------------------------------------
# 11. GUARDAR RESULTADOS
# ------------------------------------------------------------

if (!dir.exists(file.path(carpeta_salida, "Fase4"))) {
  
  dir.create(
    file.path(carpeta_salida, "Fase4"),
    recursive = TRUE
  )
  
}


# Guardar comparación de siluetas
utils::write.csv(
  
  comparacion_alternativa,
  
  file.path(
    carpeta_salida,
    "Fase4",
    "sensibilidad_inclusion_sexo.csv"
  ),
  
  row.names = FALSE
  
)


# Guardar modelo alternativo
saveRDS(
  
  mejor_modelo_alt,
  
  file.path(
    carpeta_salida,
    "Fase4",
    "modelo_alternativo_sexo.rds"
  )
  
)


# Guardar asignación de conglomerados
utils::write.csv(
  
  data.frame(
    observacion = indices_locales,
    cluster = mejor_modelo_alt$clustering
  ),
  
  file.path(
    carpeta_salida,
    "Fase4",
    "asignacion_clusters_alternativo.csv"
  ),
  
  row.names = FALSE
  
)


# ------------------------------------------------------------
# 12. CONFIRMAR FINALIZACIÓN
# ------------------------------------------------------------

cat(
  "\nANÁLISIS DE SENSIBILIDAD COMPLETADO CORRECTAMENTE\n"
)
# Identificar objetos relacionados con el modelo y clustering

objetos <- ls(envir = .GlobalEnv)

objetos[grepl(
  "cluster|clust|modelo|metric|peso|perfil|kmeans|pam|silhouette|facto",
  objetos,
  ignore.case = TRUE
)]

# Mostrar las dimensiones de los objetos principales
objetos_importantes <- c(
  "base_pre",
  "estadisticas",
  "diagnostico_na",
  "pesos_alt",
  "tabla_condact_horas"
)

for (x in objetos_importantes) {
  if (exists(x, envir = .GlobalEnv)) {
    cat("\n---", x, "---\n")
    print(class(get(x)))
    print(dim(get(x)))
  }
}

# ============================================================
# FASE 5: PREPARACIÓN Y EXPORTACIÓN PARA POWER BI
# DESIGUALDAD MULTIDIMENSIONAL - EH2025
# ============================================================

library(dplyr)
library(tidyr)

# 1. CREAR CARPETA DE EXPORTACIÓN

carpeta_powerbi <- file.path(
  carpeta_salida,
  "Dashboard_PowerBI"
)

dir.create(
  carpeta_powerbi,
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. BASE PRINCIPAL DE PERSONAS Y CLÚSTERES

# Recuperar los registros utilizados en el modelo PAM.
# Se incluyen variables descriptivas que no necesariamente
# participaron en la construcción de los conglomerados.

personas_powerbi <- base_descriptiva %>%
  mutate(
    id_persona_muestra = row_number(),
    
    grupo_edad = cut(
      s01a_03,
      breaks = c(-Inf, 5, 14, 17, 24, 64, Inf),
      labels = c(
        "0-5 años",
        "6-14 años",
        "15-17 años",
        "18-24 años",
        "25-64 años",
        "65 o más"
      ),
      right = TRUE
    ),
    
    grupo_ingreso = {
      x <- yhogpc
      resultado <- rep(NA_character_, length(x))
      validos <- !is.na(x) & x >= 0
      
      if (sum(validos) >= 5) {
        resultado[validos] <- paste0(
          "Quintil ",
          dplyr::ntile(x[validos], 5)
        )
      }
      
      resultado
    }
  ) %>%
  mutate(
    across(
      where(is.factor),
      as.character
    )
  )

# Exportar base principal
write.csv(
  personas_powerbi,
  file.path(carpeta_powerbi, "01_Personas_Clusters.csv"),
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)


# 3. INDICADORES GENERALES DEL ANÁLISIS

gini_calculo <- function(x) {
  
  x <- x[is.finite(x) & x >= 0]
  
  if (length(x) == 0 || sum(x) == 0) {
    return(NA_real_)
  }
  
  x <- sort(x)
  
  n <- length(x)
  
  gini <- (
    2 * sum(seq_len(n) * x) /
      (n * sum(x))
  ) - (n + 1) / n
  
  return(gini)
}

indicadores_generales <- data.frame(
  indicador = c(
    "Personas analizadas",
    "Número de conglomerados",
    "Ingreso promedio",
    "Ingreso mediano",
    "Escolaridad promedio",
    "Escolaridad mediana",
    "Edad promedio",
    "Índice de Gini"
  ),
  
  valor = c(
    nrow(personas_powerbi),
    dplyr::n_distinct(personas_powerbi$cluster),
    mean(personas_powerbi$yhogpc, na.rm = TRUE),
    median(personas_powerbi$yhogpc, na.rm = TRUE),
    mean(personas_powerbi$aestudio, na.rm = TRUE),
    median(personas_powerbi$aestudio, na.rm = TRUE),
    mean(personas_powerbi$s01a_03, na.rm = TRUE),
    gini_calculo(personas_powerbi$yhogpc)
  )
)

write.csv(
  indicadores_generales,
  file.path(carpeta_powerbi, "02_Indicadores_Generales.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 4. PERFIL SOCIOECONÓMICO POR CONGLOMERADO

perfil_powerbi <- personas_powerbi %>%
  group_by(cluster) %>%
  summarise(
    personas = n(),
    
    porcentaje = n() /
      nrow(personas_powerbi) * 100,
    
    edad_promedio = mean(s01a_03, na.rm = TRUE),
    
    escolaridad_promedio = mean(
      aestudio, na.rm = TRUE
    ),
    
    escolaridad_mediana = median(
      aestudio, na.rm = TRUE
    ),
    
    ingreso_promedio = mean(
      yhogpc, na.rm = TRUE
    ),
    
    ingreso_mediano = median(
      yhogpc, na.rm = TRUE
    ),
    
    horas_promedio = mean(
      tothrs, na.rm = TRUE
    ),
    
    horas_mediana = median(
      tothrs, na.rm = TRUE
    ),
    
    gini_ingreso = gini_calculo(yhogpc),
    
    .groups = "drop"
  )

write.csv(
  perfil_powerbi,
  file.path(carpeta_powerbi, "03_Perfil_Clusters.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 5. DISTRIBUCIÓN DE VARIABLES CATEGÓRICAS

variables_categoricas <- c(
  "s01a_02",
  "cobersalud",
  "condact",
  "s02a_04a",
  "s02a_04b",
  "s02a_04c",
  "s02a_04d"
)

etiquetas_variables <- c(
  s01a_02 = "Sexo",
  cobersalud = "Cobertura de salud",
  condact = "Condición de actividad",
  s02a_04a = "Dificultad para ver",
  s02a_04b = "Dificultad para oír",
  s02a_04c = "Dificultad para caminar",
  s02a_04d = "Dificultad para recordar"
)

distribucion_categorias <- personas_powerbi %>%
  select(cluster, all_of(variables_categoricas)) %>%
  mutate(
    across(
      all_of(variables_categoricas),
      ~ replace(as.character(.x), is.na(.x), "Sin dato")
    )
  ) %>%
  pivot_longer(
    cols = all_of(variables_categoricas),
    names_to = "variable",
    values_to = "categoria"
  ) %>%
  group_by(cluster, variable, categoria) %>%
  summarise(
    personas = n(),
    .groups = "drop"
  ) %>%
  group_by(cluster, variable) %>%
  mutate(
    porcentaje = personas / sum(personas) * 100,
    dimension = unname(etiquetas_variables[variable])
  ) %>%
  ungroup()

write.csv(
  distribucion_categorias,
  file.path(carpeta_powerbi, "04_Distribucion_Categorias.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 6. CURVA DE LORENZ

ingresos <- personas_powerbi$yhogpc

ingresos <- ingresos[
  !is.na(ingresos) &
    is.finite(ingresos) &
    ingresos >= 0
]

ingresos <- sort(ingresos)

if (length(ingresos) > 0 && sum(ingresos) > 0) {
  
  curva_lorenz <- data.frame(
    poblacion_acumulada = seq_along(ingresos) /
      length(ingresos),
    
    ingreso_acumulado = cumsum(ingresos) /
      sum(ingresos)
  )
  
  curva_lorenz <- bind_rows(
    data.frame(
      poblacion_acumulada = 0,
      ingreso_acumulado = 0
    ),
    curva_lorenz
  )
  
  write.csv(
    curva_lorenz,
    file.path(carpeta_powerbi, "05_Curva_Lorenz.csv"),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}


# 7. RESULTADOS DEL MODELO PAM

# Tamaño de los conglomerados
write.csv(
  tamanos_clusters,
  file.path(carpeta_powerbi, "06_Tamanos_Clusters.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Silueta por conglomerado
write.csv(
  silhouette_por_cluster,
  file.path(carpeta_powerbi, "07_Silhouette_Clusters.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Comparación de valores de k
write.csv(
  resultados_silhouette,
  file.path(carpeta_powerbi, "08_Comparacion_Modelos.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Sensibilidad: inclusión o exclusión de sexo
write.csv(
  comparacion_alternativa,
  file.path(carpeta_powerbi, "09_Sensibilidad_Sexo.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 8. CONFIRMACIÓN DE EXPORTACIÓN

cat("\n====================================\n")
cat("EXPORTACIÓN PARA POWER BI COMPLETADA\n")
cat("====================================\n")

cat(
  "Carpeta de resultados:",
  normalizePath(carpeta_powerbi),
  "\n"
)

cat(
  "Archivos generados:",
  length(list.files(carpeta_powerbi, pattern = "\\.csv$")),
  "\n"
)

print(list.files(carpeta_powerbi))




# Ver el directorio de trabajo actual
getwd()

# Ver la ruta completa de la carpeta de resultados
normalizePath(carpeta_salida, mustWork = FALSE)

# Ver qué archivos existen dentro de la carpeta
list.files(
  carpeta_salida,
  recursive = TRUE,
  full.names = TRUE
)
objetos_necesarios <- c(
  "base_descriptiva",
  "resultados_silhouette",
  "comparacion_alternativa",
  "silhouette_por_cluster"
)

data.frame(
  objeto = objetos_necesarios,
  existe = vapply(
    objetos_necesarios,
    exists,
    logical(1),
    envir = .GlobalEnv
  )
)

