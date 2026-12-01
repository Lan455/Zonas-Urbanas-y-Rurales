
# ============================================================
# PROYECTO: DESVENTAJAS LABORALES ENTRE ZONAS RURALES Y URBANAS
# Evidencia para Ecuador a partir de la ENEMDU 2025
# ============================================================
install.packages(c(
  "haven",
  "dplyr",
  "ggplot2",
  "broom",
  "gt",
  "here"
))


library(haven)
library(dplyr)
library(ggplot2)
library(broom)
library(gt)
library(here)

# Importar la base de datos
base <- read_dta("scripts/enemdu2025_tema_rural_urbano.dta")

# Preparar las variables
base <- base %>%
  mutate(
    area_rural = factor(
      area_rural,
      levels = c(0, 1),
      labels = c("Urbana", "Rural")
    ),
    educacion_codigo = factor(educacion_codigo)
  ) %>%
  filter(
    !is.na(esc),
    !is.na(log_ingreso),
    !is.na(area_rural),
    !is.na(educacion_codigo)
  )

# Revisar la base
dim(base)
summary(base)


grafico1 <- ggplot(
  base,
  aes(x = esc, y = log_ingreso)
) +
  geom_point(
    color = "#D875A5",
    alpha = 0.25,
    size = 1.5
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#6A3D70"
  ) +
  labs(
    title = "Relación entre educación e ingreso laboral",
    subtitle = "Ecuador, ENEMDU 2025",
    x = "Años de educación",
    y = "Logaritmo del ingreso laboral",
    caption = "Fuente: ENEMDU 2025. Elaboración propia."
  ) +
  theme_minimal()

# Mostrar gráfico
print(grafico1)

# Guardar gráfico
ggsave(
  "dispersion_educacion_ingreso.png",
  plot = grafico1,
  width = 9,
  height = 6,
  dpi = 300
)



grafico2 <- ggplot(
  base,
  aes(x = esc, y = log_ingreso)
) +
  geom_point(
    aes(color = area_rural),
    alpha = 0.30,
    size = 1.5
  ) +
  geom_smooth(
    aes(color = area_rural),
    method = "lm",
    se = FALSE
  ) +
  scale_color_manual(
    values = c(
      "Urbana" = "#D875A5",
      "Rural" = "#5685A5"
    )
  ) +
  labs(
    title = "Educación e ingreso laboral según área de residencia",
    subtitle = "Ecuador, ENEMDU 2025",
    x = "Años de educación",
    y = "Logaritmo del ingreso laboral",
    color = "Área",
    caption = "Fuente: ENEMDU 2025. Elaboración propia."
  ) +
  theme_minimal()

# Mostrar gráfico
print(grafico2)

# Guardar gráfico
ggsave(
  "dispersion_educacion_area.png",
  plot = grafico2,
  width = 9,
  height = 6,
  dpi = 300
)


# TABLA ANOVA

modelo_anova <- aov(log_ingreso ~ educacion_codigo * area_rural, data = base)
summary(modelo_anova)

tabla_anova <- tidy(modelo_anova) %>%
  mutate(
    term = case_when(
      term == "educacion_codigo" ~ "Nivel educativo",
      term == "area_rural" ~ "Área de residencia",
      term == "educacion_codigo:area_rural" ~ "Educación × Área",
      term == "Residuals" ~ "Residuos",
      TRUE ~ term
    )
  ) %>%
  gt() %>%
  tab_header(
    title = "Tabla ANOVA: Logaritmo del ingreso laboral",
    subtitle = "Ecuador, ENEMDU 2025"
  ) %>%
  cols_label(
    term = "Fuente de variación",
    df = "gl",
    sumsq = "Suma de cuadrados",
    meansq = "Cuadrado medio",
    statistic = "Estadístico F",
    p.value = "Valor p"
  ) %>%
  fmt_number(
    columns = c(sumsq, meansq, statistic),
    decimals = 2
  ) %>%
  fmt_number(
    columns = p.value,
    decimals = 4
  ) %>%
  sub_small_vals(
    columns = p.value,
    threshold = 0.0001
  ) %>%
  tab_source_note(
    source_note = "Fuente: ENEMDU 2025. Elaboración propia."
  )

# Mostrar tabla en el visor
print(tabla_anova)
# Guardar tabla como imagen (opcional)
gtsave(tabla_anova, "tabla_anova_ingreso.png")