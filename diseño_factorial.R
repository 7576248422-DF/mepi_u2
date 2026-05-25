# =============================================================================
#   DISEÑO FACTORIAL 3x3 EN DCA
#   Factor A: Fertilizante (100, 200, 300 kg/ha)
#   Factor B: Especie (Lupuna, Cedro, Caoba)
#   Repeticiones: 6
# =============================================================================

library(agricolae)

# ── 1. DEFINICIÓN DE FACTORES ─────────────────────────────────────────────────
fertilizante <- c(100, 200, 300)             # Factor A (kg/ha)
especie      <- c("Lupuna", "Cedro", "Caoba") # Factor B
n_rep        <- 6

# ── 2. GENERACIÓN DEL DISEÑO FACTORIAL EN DCA ────────────────────────────────
# trt recibe el NÚMERO de niveles de cada factor (no los valores directos)
set.seed(8421)
diseño_factorial <- design.ab(
  trt    = c(3, 3),   # 3 niveles por cada factor
  r      = n_rep,
  design = "crd",
  serie  = 2
)

# ── 3. LIBRO DE CAMPO CON ETIQUETAS REALES ────────────────────────────────────
book <- diseño_factorial$book
book$A <- factor(book$A, levels = 1:3, labels = as.character(fertilizante))
book$B <- factor(book$B, levels = 1:3, labels = especie)
names(book)[names(book) == "A"] <- "Fertilizante"
names(book)[names(book) == "B"] <- "Especie"
book$Respuesta <- NA   # aquí se ingresan los datos reales de campo

# ── 4. RESUMEN DEL DISEÑO ─────────────────────────────────────────────────────
cat("====================================================\n")
cat("         DISEÑO FACTORIAL 3x3 EN DCA               \n")
cat("====================================================\n")
cat("Factor A - Fertilizante:", paste(fertilizante, "kg/ha", collapse = ", "), "\n")
cat("Factor B - Especie     :", paste(especie, collapse = ", "), "\n")
cat("Repeticiones           :", n_rep, "\n")
cat("Tratamientos           :", 3 * 3, "\n")
cat("Total de U.E.          :", 3 * 3 * n_rep, "\n")
cat("====================================================\n\n")

# Balance: cada combinación debe tener exactamente 6 repeticiones
cat("── Balance del diseño (rep. por combinación) ──\n")
print(table(Fertilizante = book$Fertilizante, Especie = book$Especie))

cat("\n── Libro de campo ──\n")
print(book)

# =============================================================================
#   ANÁLISIS ESTADÍSTICO
#   (Completar la columna Respuesta con los datos reales antes de continuar)
# =============================================================================

# ── 5. DATOS SIMULADOS (reemplazar con datos reales) ─────────────────────────
set.seed(8421)
book$Respuesta <- round(
  with(book, {
    base <- ifelse(Fertilizante == "100", 20,
             ifelse(Fertilizante == "200", 28, 34))
    esp  <- ifelse(Especie == "Lupuna", 2,
             ifelse(Especie == "Cedro",  0, -2))
    base + esp + rnorm(nrow(book), 0, 2)
  }), 2)

cat("\n── Vista previa con datos de respuesta ──\n")
print(head(book, 12))

# ── 6. ANÁLISIS DE VARIANZA (ANOVA) ──────────────────────────────────────────
cat("\n====================================================\n")
cat("               ANÁLISIS DE VARIANZA                \n")
cat("====================================================\n")
modelo <- aov(Respuesta ~ Fertilizante * Especie, data = book)
summary(modelo)

# ── 7. PRUEBA DE TUKEY ────────────────────────────────────────────────────────
cat("\n── Tukey: Factor A (Fertilizante) ──\n")
HSD.test(modelo, "Fertilizante", console = TRUE)

cat("\n── Tukey: Factor B (Especie) ──\n")
HSD.test(modelo, "Especie", console = TRUE)

cat("\n── Tukey: Interacción A x B ──\n")
tukey_interaccion <- HSD.test(modelo, c("Fertilizante", "Especie"), console = TRUE)

# ── 8. GRÁFICO DE INTERACCIÓN ────────────────────────────────────────────────
cat("\n── Gráfico de interacción A x B ──\n")
interaction.plot(
  x.factor     = book$Fertilizante,
  trace.factor  = book$Especie,
  response      = book$Respuesta,
  type          = "b",
  col           = c("forestgreen", "sienna", "steelblue"),
  pch           = c(16, 17, 18),
  lwd           = 2,
  xlab          = "Fertilizante (kg/ha)",
  ylab          = "Respuesta",
  main          = "Gráfico de Interacción: Fertilizante × Especie",
  legend        = TRUE,
  trace.label   = "Especie"
)
