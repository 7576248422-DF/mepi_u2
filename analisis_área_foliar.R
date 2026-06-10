

# ==============================================================================
# GRÁFICO CIENTÍFICO PANIFICADO (FACETS) CON LETRAS DE TUKEY
# ==============================================================================

# 1. CARGA DE LIBRERÍAS
library(tidyverse)
library(lme4)
library(emmeans)
library(multcomp)

# 2. CARGA Y PREPARACIÓN DE DATOS
url_csv <- "https://docs.google.com/spreadsheets/d/15r7ZwcZZHbEgltlF6gSFvCTFA-CFzVBWwg3mFlRyKPs/export?format=csv&gid=172957346"
datos_papa <- read.csv(url_csv, header = TRUE, stringsAsFactors = FALSE) %>%
  mutate(
    riego  = as.factor(riego),
    geno   = as.factor(geno),
    bloque = as.factor(bloque),
    lfa    = as.numeric(lfa)
  )

# 3. MODELO MIXTO Y LETRAS POST-HOC (SPLIT-PLOT)
modelo_split <- lmer(lfa ~ riego * geno + (1|bloque) + (1|bloque:riego), data = datos_papa)
medias_interaccion <- emmeans(modelo_split, ~ riego * geno)
letras_tukey <- cld(medias_interaccion, Letters = letters, adjust = "tukey") %>%
  as.data.frame() %>%
  mutate(.group = trimws(.group))

# Calcular Error Estándar (EE) y Máximos reales para posicionar las barras de error
resumen_datos <- datos_papa %>%
  group_by(riego, geno) %>%
  summarise(
    Media_LFA = mean(lfa, na.rm = TRUE),
    EE = sd(lfa, na.rm = TRUE) / sqrt(n()),
    .groups = 'drop'
  )

# Unir las estadísticas con las letras calculadas por el modelo
datos_grafico <- left_join(resumen_datos, letras_tukey, by = c("riego", "geno"))

# 4. GRÁFICO DE PANELES (FACET GRID)
grafico_paneles <- ggplot(datos_grafico, aes(x = reorder(geno, Media_LFA), y = Media_LFA, fill = riego)) +
  
  # Barras individuales para cada genotipo
  geom_bar(stat = "identity", color = "black", width = 0.7, alpha = 0.85, show.legend = FALSE) +
  
  # Barras de Error Estándar exactas
  geom_errorbar(aes(ymin = Media_LFA - EE, ymax = Media_LFA + EE), width = 0.25, color = "black") +
  
  # Letras de significancia perfectamente ubicadas arriba del límite superior del error
  geom_text(aes(label = .group, y = Media_LFA + EE + 300), 
            vjust = 0, 
            size = 3.2, 
            fontface = "bold", 
            color = "black") +
  
  # DIVISIÓN EN PANELES INDEPENDIENTES POR AMBIENTE
  facet_wrap(~ riego, scales = "free_y") + 
  
  # Colores institucionales
  scale_fill_manual(values = c("irrigado" = "#2980b9", "sequia" = "#d35400")) +
  
  # Títulos y ejes
  labs(
    title = "Evaluación Comparativa del Área Foliar (lfa) en Papa",
    subtitle = "Paneles independientes por régimen hídrico. Letras distintas indican diferencias significativas (Tukey, p < 0.05)",
    x = "Genotipos de Papa",
    y = "Área Foliar Media (lfa)"
  ) +
  
  # Formato de revista científica (Minimal)
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 15),
    plot.subtitle = element_text(hjust = 0.5, color = "gray40", face = "italic", size = 10),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, face = "bold"),
    strip.text = element_text(face = "bold", size = 14, color = "white"), # Título del panel
    strip.background = element_rect(fill = "#2c3e50", color = "black"),   # Fondo del título del panel
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.5, "lines") # Espacio entre paneles
  )

# Mostrar Gráfico
print(grafico_paneles)
