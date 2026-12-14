# ================================================================
# EH 2025 | INDICADORES AVANZADOS PARA DASHBOARD DE DESIGUALDAD
# Ejecutar en R/RStudio desde la carpeta donde está el archivo RDS.
# ================================================================

# 1. CONFIGURACIÓN ------------------------------------------------
archivo_base <- "EH2025_base_preprocesada.rds"
carpeta_salida <- "Indicadores_avanzados_EH2025"

# Variables presentes en la base analítica de 11 columnas
VAR_INGRESO <- "yhogpc"
VAR_SEXO    <- "s01a_02"
VAR_EDAD    <- "s01a_03"
VAR_EDUC    <- "aestudio"
VAR_CONDACT <- "condact"

# Completar SOLO si existen en la base completa:
VAR_DEPTO <- NULL   # Ejemplo: "depto"
VAR_AREA  <- NULL   # Ejemplo: "area"
VAR_PESO  <- NULL   # Ejemplo: "factor_expansion"

dir.create(carpeta_salida, showWarnings = FALSE, recursive = TRUE)

# 2. CARGA Y VALIDACIÓN -------------------------------------------
if (!file.exists(archivo_base)) {
  stop("No se encuentra ", archivo_base,
       ". Coloca el RDS en el directorio de trabajo o cambia archivo_base.")
}
base <- readRDS(archivo_base)
base <- as.data.frame(base)

requeridas <- c(VAR_INGRESO, VAR_SEXO, VAR_EDAD, VAR_EDUC, VAR_CONDACT)
faltan <- setdiff(requeridas, names(base))
if (length(faltan)) stop("Faltan variables requeridas: ", paste(faltan, collapse=", "))

# Evita que las etiquetas SPSS interfieran en los cálculos.
num <- function(x) suppressWarnings(as.numeric(x))
for (v in c(VAR_INGRESO, VAR_SEXO, VAR_EDAD, VAR_EDUC, VAR_CONDACT)) {
  base[[v]] <- num(base[[v]])
}

if (!is.null(VAR_PESO) && VAR_PESO %in% names(base)) {
  base$.peso <- num(base[[VAR_PESO]])
} else {
  base$.peso <- 1
  message("AVISO: se calcularán indicadores NO PONDERADOS.")
}

# 3. FUNCIONES DE DESIGUALDAD -------------------------------------
gini_calc <- function(x, w=rep(1, length(x))) {
  ok <- is.finite(x) & is.finite(w) & w > 0 & x >= 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2 || sum(w*x) <= 0) return(NA_real_)
  o <- order(x); x <- x[o]; w <- w[o]
  p <- w / sum(w)
  cw_prev <- c(0, head(cumsum(p), -1))
  mu <- sum(p*x)
  sum(p*x*(2*cw_prev + p - 1)) / mu
}

theil_t <- function(x, w=rep(1, length(x))) {
  ok <- is.finite(x) & is.finite(w) & w > 0 & x >= 0
  x <- x[ok]; w <- w[ok]
  if (!length(x) || sum(w*x) <= 0) return(NA_real_)
  p <- w / sum(w)
  mu <- sum(p*x)
  z <- x / mu
  sum(p[ z > 0 ] * z[ z > 0 ] * log(z[ z > 0 ]))
}

w_quantile <- function(x, w, probs=c(.25,.5,.75,.9,.95,.99)) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(rep(NA_real_, length(probs)))
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  vapply(probs, function(p) x[which(cw >= p)[1]], numeric(1))
}

resumen_ingreso <- function(d, grupo="Total") {
  x <- d[[VAR_INGRESO]]
  w <- d$.peso
  ok <- is.finite(x) & is.finite(w) & w > 0 & x >= 0
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(data.frame(grupo=grupo,n=0,media=NA,mediana=NA,
    p25=NA,p75=NA,p90=NA,p95=NA,p99=NA,gini=NA,theil_T=NA))
  q <- w_quantile(x,w)
  data.frame(
    grupo=grupo, n=length(x), media=sum(x*w)/sum(w),
    mediana=q[2], p25=q[1], p75=q[3], p90=q[4], p95=q[5], p99=q[6],
    gini=gini_calc(x,w), theil_T=theil_t(x,w)
  )
}

# 4. INDICADORES GENERALES ----------------------------------------
global <- resumen_ingreso(base, "Total")
global$tipo_estimacion <- if (all(base$.peso == 1)) "No ponderada" else "Ponderada"
write.csv(global, file.path(carpeta_salida,"indicadores_desigualdad_total.csv"),
          row.names=FALSE, fileEncoding="UTF-8")

# 5. BRECHAS POR SEXO, EDUCACIÓN Y CONDICIÓN LABORAL ---------------
base$sexo_etiqueta <- factor(base[[VAR_SEXO]], levels=c(1,2),
                             labels=c("Hombre","Mujer"))
base$grupo_educacion <- cut(base[[VAR_EDUC]],
  breaks=c(-Inf,0,6,12,16,Inf),
  labels=c("Sin escolaridad","1–6 años","7–12 años","13–16 años","17 o más"),
  right=TRUE)

crear_tabla_grupos <- function(variable, etiqueta) {
  if (is.null(variable) || !variable %in% names(base)) return(NULL)
  z <- split(base, as.character(base[[variable]]), drop=TRUE)
  do.call(rbind, lapply(names(z), function(k) resumen_ingreso(z[[k]], paste0(etiqueta, ": ", k))))
}

por_sexo <- crear_tabla_grupos("sexo_etiqueta", "Sexo")
por_educ <- crear_tabla_grupos("grupo_educacion", "Escolaridad")
por_condact <- crear_tabla_grupos(VAR_CONDACT, "Condición de actividad")

tablas <- Filter(Negate(is.null), list(por_sexo, por_educ, por_condact))
if (length(tablas)) {
  grupos <- do.call(rbind, tablas)
  write.csv(grupos, file.path(carpeta_salida,"brechas_por_grupo.csv"),
            row.names=FALSE, fileEncoding="UTF-8")
}

# 6. DEPARTAMENTO Y ÁREA: SOLO SI ESTÁN EN LA BASE COMPLETA --------
por_depto <- crear_tabla_grupos(VAR_DEPTO, "Departamento")
por_area  <- crear_tabla_grupos(VAR_AREA, "Área")
if (!is.null(por_depto))
  write.csv(por_depto,file.path(carpeta_salida,"desigualdad_departamento.csv"),
            row.names=FALSE,fileEncoding="UTF-8")
if (!is.null(por_area))
  write.csv(por_area,file.path(carpeta_salida,"desigualdad_area.csv"),
            row.names=FALSE,fileEncoding="UTF-8")

# 7. DIAGNÓSTICO DE UNIVERSO Y PESOS -------------------------------
diagnostico <- data.frame(
  registros_total=nrow(base),
  ingresos_validos=sum(is.finite(base[[VAR_INGRESO]]) & base[[VAR_INGRESO]] >= 0, na.rm=TRUE),
  ingresos_faltantes=sum(!is.finite(base[[VAR_INGRESO]])),
  ingreso_cero=sum(base[[VAR_INGRESO]] == 0, na.rm=TRUE),
  ponderador_disponible=(!is.null(VAR_PESO) && VAR_PESO %in% names(base)),
  departamento_disponible=(!is.null(VAR_DEPTO) && VAR_DEPTO %in% names(base)),
  area_disponible=(!is.null(VAR_AREA) && VAR_AREA %in% names(base))
)
write.csv(diagnostico,file.path(carpeta_salida,"diagnostico_dashboard.csv"),
          row.names=FALSE,fileEncoding="UTF-8")

cat("\nProceso terminado. Resultados en: ", normalizePath(carpeta_salida), "\n")
print(global)
cat("\nNOTA: si no se definió VAR_PESO, Gini y Theil son descriptivos no ponderados.\n")
cat("No interpretar como estimaciones oficiales representativas de la población.\n")
