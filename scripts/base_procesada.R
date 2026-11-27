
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
base <- read_dta("enemdu2025_tema_rural_urbano.dta")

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
