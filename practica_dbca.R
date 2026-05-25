
library(agricolae)

# Tratamientos
sustrato <- c("Gallinaza", "Humus", "Compost", "Fibra")


# Bloques (repeticiones)
bloques <- 5

# Diseño en bloques completamente al azar
diseño <- design.rcbd(trt = sustrato, r = bloques, seed = 123)

diseño$book

#Datos
altura <- c(
  25,30,22,26,  # Bloque 1
  27,32,23,25,  # Bloque 2
  26,31,21,27,  # Bloque 3
  28,29,24,28,  # Bloque 4
  29,33,22,26   # Bloque 5
)

datos <- data.frame(
  bloque = rep(1:5, each = 4),
  sustrato = rep(sustrato, times = 5),
  altura = altura
)


datos

#Diseño anova
modelo <- aov(altura ~ sustrato + factor(bloque), data = datos)
summary(modelo)
#comparacion tukey
tukey <- HSD.test(modelo, "sustrato", group = TRUE)
tukey$groups
#graficos 
bar.group(tukey$groups,
          ylim = c(0,35),
          ylab = "Altura (cm)",
          xlab = "Sustratos",
          col = "lightblue")
