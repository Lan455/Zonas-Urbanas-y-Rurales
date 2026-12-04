# ================================================================
# MODELO DE MINCER AMPLIADO - ENEMDU 2025
# Genera una tabla para Quarto
# Ejecutar desde la carpeta principal del proyecto.
# ================================================================

# 1. Comprobar paquetes necesarios (instalarlos una sola vez si faltan)

  install.packages(c(
    "haven",
    "dplyr",
    "ggplot2",
    "broom",
    "gt",
    "here"
  ))
  

# 2. Importar la base procesada
ruta_base <- file.path("scripts", "enemdu2025_tema_rural_urbano.dta")
if (!file.exists(ruta_base)) {
  stop(
    "No encuentro la base en: ", ruta_base,
    ". Ejecuta el script desde la carpeta principal del repositorio."
  )
}
base <- haven::read_dta(ruta_base)

# 3. Funciones auxiliares para leer variables numéricas y etiquetas
as_num <- function(x) {
  if (inherits(x, "haven_labelled")) x <- haven::zap_labels(x)
  if (is.factor(x)) x <- as.character(x)
  suppressWarnings(as.numeric(x))
}

as_text <- function(x) {
  if (inherits(x, "haven_labelled")) {
    as.character(haven::as_factor(x, levels = "default"))
  } else {
    as.character(x)
  }
}

buscar_variable <- function(datos, opciones, nombre) {
  encontrada <- opciones[opciones %in% names(datos)]
  if (length(encontrada) == 0) {
    stop(
      "No encuentro la variable de ", nombre, ". Busqué: ",
      paste(opciones, collapse = ", "),
      ". Revisa names(base) y ajusta el nombre en el script."
    )
  }
  encontrada[[1]]
}

# Variables que ya utiliza el proyecto y nombres alternativos de ENEMDU
edad_var <- buscar_variable(base, c("Edad", "p03"), "Edad")
sexo_var <- buscar_variable(base, c("Sexo", "p02"), "Sexo")
variables_requeridas <- c("esc", "log_ingreso", "area_rural")
faltantes <- setdiff(variables_requeridas, names(base))
if (length(faltantes) > 0) {
  stop("Faltan variables necesarias: ", paste(faltantes, collapse = ", "))
}

# 4. Construir variables de la ecuación de Mincer
edad_num <- as_num(base[[edad_var]])
esc_num <- as_num(base[["esc"]])
log_ingreso_num <- as_num(base[["log_ingreso"]])

# Área: en la preparación del proyecto 0 = Urbana y 1 = Rural.
area_text <- tolower(trimws(as_text(base[["area_rural"]])))
area_num <- as_num(base[["area_rural"]])
rural <- ifelse(
  grepl("rural", area_text), 1,
  ifelse(grepl("urban", area_text), 0,
         ifelse(!is.na(area_num) & area_num %in% c(0, 1), area_num, NA_real_))
)

# Sexo ENEMDU: 1 = Hombre y 2 = Mujer. También reconoce etiquetas.
sexo_text <- tolower(trimws(as_text(base[[sexo_var]])))
sexo_num <- as_num(base[[sexo_var]])
hombre <- ifelse(
  grepl("homb|mascul|male", sexo_text), 1,
  ifelse(grepl("muj|femen|female", sexo_text), 0,
         ifelse(sexo_num == 1, 1,
                ifelse(sexo_num == 2, 0, NA_real_)))
)

base_mincer <- data.frame(
  log_ingreso = log_ingreso_num,
  esc = esc_num,
  edad = edad_num,
  rural = as.numeric(rural),
  hombre = as.numeric(hombre)
)

# Conservar las variables del diseño muestral alineadas con cada observación.
vars_diseno <- c("upm", "estrato", "fexp")
tiene_diseno <- all(vars_diseno %in% names(base))

usa_diseno <- tiene_diseno &&
  requireNamespace("survey", quietly = TRUE)

if (tiene_diseno && !usa_diseno) {
  warning("No está instalado survey. Se utilizará OLS sin ajuste del diseño muestral.")
}

# Experiencia potencial = edad - escolaridad - 6; no se permiten valores negativos.
base_mincer$experiencia <- pmax(
  base_mincer$edad - base_mincer$esc - 6,
  0
)

# Mantener observaciones válidas para la estimación
base_mincer <- base_mincer |>
  dplyr::filter(
    is.finite(log_ingreso),
    is.finite(esc), esc >= 0,
    is.finite(edad), edad >= 15,
    !is.na(rural), rural %in% c(0, 1),
    !is.na(hombre), hombre %in% c(0, 1),
    is.finite(experiencia)
  )

if (nrow(base_mincer) == 0) {
  stop("No quedaron observaciones válidas. Revisa codificación y valores faltantes.")
}

# 5. Especificación de Mincer ampliada
# El coeficiente de esc:rural mide la diferencia en la pendiente educativa rural.
formula_mincer <- log_ingreso ~ esc * rural + experiencia + I(experiencia^2) + hombre

# 6. Usar el diseño muestral de ENEMDU cuando estén disponibles las tres variables.
if (usa_diseno) {
  base_mincer <- base_mincer |>
    dplyr::filter(
      !is.na(upm), !is.na(estrato),
      is.finite(fexp), fexp > 0
    )
  
  if (nrow(base_mincer) == 0) {
    stop("No hay observaciones con UPM, estrato y factor de expansión válidos.")
  }
  
  # Ajuste para estratos con una sola UPM; debe mencionarse como decisión técnica.
  options(survey.lonely.psu = "adjust")
  diseno_enemdu <- survey::svydesign(
    ids = ~upm,
    strata = ~estrato,
    weights = ~fexp,
    data = base_mincer,
    nest = TRUE
  )
  
  modelo_mincer <- survey::svyglm(
    formula_mincer,
    design = diseno_enemdu,
    family = stats::gaussian()
  )
  metodo_estimacion <- "svyglm: ponderado por fexp, con UPM y estratos"
  nota_diseno <- paste(
    "Se incorporaron el factor de expansión (fexp), la unidad primaria de muestreo (upm)",
    "y el estrato (estrato). Se aplicó el ajuste 'survey.lonely.psu = adjust' para estratos con una sola UPM."
  )
} else {
  warning(
    "No se encontraron juntas upm, estrato y fexp. Se estimará OLS sin diseño muestral.",
    " Esta estimación es exploratoria y no sustituye la estimación con el diseño ENEMDU."
  )
  modelo_mincer <- stats::lm(formula_mincer, data = base_mincer)
  metodo_estimacion <- "Mínimos cuadrados ordinarios (sin ajuste del diseño muestral)"
  nota_diseno <- "No fue posible incorporar el diseño muestral: faltan upm, estrato o fexp."
}

# 7. Construir tabla de coeficientes
matriz_coef <- stats::coef(summary(modelo_mincer))
if (ncol(matriz_coef) < 4) {
  stop("No fue posible obtener la tabla completa de coeficientes del modelo.")
}

p_valores <- as.numeric(matriz_coef[, 4])
coeficientes <- data.frame(
  termino = rownames(matriz_coef),
  estimacion = as.numeric(matriz_coef[, 1]),
  error_estandar = as.numeric(matriz_coef[, 2]),
  estadistico = as.numeric(matriz_coef[, 3]),
  p_valor = p_valores,
  stringsAsFactors = FALSE
)

etiquetas <- c(
  "(Intercept)" = "Constante",
  "esc" = "Escolaridad (años)",
  "rural" = "Residencia rural (1 = rural)",
  "hombre" = "Hombre (1 = sí)",
  "experiencia" = "Experiencia potencial",
  "I(experiencia^2)" = "Experiencia potencial al cuadrado",
  "esc:rural" = "Escolaridad × residencia rural"
)

etiqueta_termino <- unname(etiquetas[coeficientes$termino])
etiqueta_termino[is.na(etiqueta_termino)] <- coeficientes$termino[is.na(etiqueta_termino)]

estrellas <- ifelse(
  is.na(coeficientes$p_valor), "",
  ifelse(coeficientes$p_valor < 0.001, "***",
         ifelse(coeficientes$p_valor < 0.01, "**",
                ifelse(coeficientes$p_valor < 0.05, "*", "")))
)

fmt_num <- function(x, decimales = 3) {
  ifelse(is.na(x), "—", formatC(x, format = "f", digits = decimales))
}
fmt_p <- function(x) {
  ifelse(is.na(x), "—", ifelse(x < 0.001, "< .001", sub("^0", "", sprintf("%.3f", x))))
}

# Objeto que Quarto imprimirá como tabla
# Se mantienen los valores como texto para controlar los decimales y los asteriscos.
tabla_mincer <- data.frame(
  Variable = etiqueta_termino,
  Coeficiente = paste0(fmt_num(coeficientes$estimacion), estrellas),
  `Error estándar` = fmt_num(coeficientes$error_estandar),
  `Estadístico t/z` = fmt_num(coeficientes$estadistico),
  `Valor p` = fmt_p(coeficientes$p_valor),
  check.names = FALSE
)

n_modelo <- nrow(base_mincer)
if (inherits(modelo_mincer, "lm")) {
  ajuste <- paste0(
    "R² = ", fmt_num(summary(modelo_mincer)$r.squared),
    "; R² ajustado = ", fmt_num(summary(modelo_mincer)$adj.r.squared)
  )
} else {
  ajuste <- "R² no reportado para esta especificación de svyglm."
}

nota_tabla <- paste0(
  "N = ", format(n_modelo, big.mark = ","),
  ". Método: ", metodo_estimacion, ". ", ajuste,
  " Nota de diseño: ", nota_diseno,
  " * p < .05. ** p < .01. *** p < .001."
)

# 8. Exportar resultados a la carpeta resultados
carpeta_salida <- "resultados"
dir.create(carpeta_salida, showWarnings = FALSE, recursive = TRUE)

utils::write.csv(
  tabla_mincer,
  file = file.path(carpeta_salida, "tabla_mincer.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
saveRDS(modelo_mincer, file.path(carpeta_salida, "modelo_mincer.rds"))

#PARA Guardar imagen

install.packages("gt")

print(tabla_mincer)
# Guardar tabla como imagen (opcional)
gtsave("tabla_mincer.png")