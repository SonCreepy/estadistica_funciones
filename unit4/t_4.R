# ==============================================================================
# FORMULARIO DE FUNCIONES DE PROBABILIDAD EN R
# ==============================================================================

# 1. Probabilidad de la unión de dos sucesos
union <- function(pA, pB, pA_inter_B = 0) {
  pA + pB - pA_inter_B
}

# 2. Probabilidad condicionada P(A | B)
prob_cond <- function(pA_inter_B, pB) {
  if (pB <= 0) stop("P(B) debe ser mayor que 0")
  pA_inter_B / pB
}

# 3. Comprobación de independencia entre A y B
independents <- function(pA, pB, pA_inter_B, tol = 1e-9) {
  indep <- abs(pA_inter_B - (pA * pB)) < tol
  list(
    independientes = indep,
    P_interseccion = pA_inter_B,
    P_A_por_P_B = pA * pB,
    P_A_dado_B = pA_inter_B / pB,
    P_A = pA
  )
}

# 4. Teorema de la Probabilidad Total y Teorema de Bayes (vectorizado)
# priori: vector con P(A_1), ..., P(A_n)
# verosimilitud: vector con P(B | A_1), ..., P(B | A_n)
bayes_total <- function(priori, verosimilitud, nombres = NULL) {
  if (abs(sum(priori) - 1) > 1e-6) {
    warning("Las probabilidades a priori no suman 1")
  }
  conjuntas <- priori * verosimilitud
  p_total_B <- sum(conjuntas)
  posteriori <- conjuntas / p_total_B
  
  if (!is.null(nombres)) {
    names(posteriori) <- nombres
    names(conjuntas) <- nombres
  }
  
  list(
    P_B = p_total_B,
    P_Ai_inter_B = conjuntas,
    P_Ai_dado_B = posteriori
  )
}

# 5. Tests diagnósticos (Sensibilidad, Especificidad, Prevalencia)
test_diagnostico <- function(prevalencia, sensibilidad, especificidad) {
  p_E <- prevalencia
  p_noE <- 1 - prevalencia
  p_pos_dado_E <- sensibilidad
  p_pos_dado_noE <- 1 - especificidad
  
  res_pos <- bayes_total(
    priori = c(p_E, p_noE),
    verosimilitud = c(p_pos_dado_E, p_pos_dado_noE),
    nombres = c("Enfermo", "Sano")
  )
  
  res_neg <- bayes_total(
    priori = c(p_E, p_noE),
    verosimilitud = c(1 - sensibilidad, especificidad),
    nombres = c("Enfermo", "Sano")
  )
  
  list(
    P_positivo = res_pos$P_B,
    VPP_P_Enfermo_dado_Pos = res_pos$P_Ai_dado_B["Enfermo"],
    VPN_P_Sano_dado_Neg = res_neg$P_Ai_dado_B["Sano"]
  )
}

# ==============================================================================
# RESOLUCIÓN DE TODOS LOS EJERCICIOS Y EJEMPLOS DEL PDF
# ==============================================================================

# --- EJERCICIO 1 (Pág. 11): Inspección de componentes eléctricos ---
# 20 componentes en total, 3 defectuosos, 17 buenos. Se eligen 4 sin reemplazo.
# P(exactamente 1 defectuoso) = [C(3,1) * C(17,3)] / C(20,4)
p_ej1 <- (choose(3, 1) * choose(17, 3)) / choose(20, 4)
cat("Ejercicio 1 (1 defectuoso de 4):", round(p_ej1, 4), "\n")
# Nota: Equivalente con distribución hipergeométrica: dhyper(1, m = 3, n = 17, k = 4)


# --- EJERCICIO 2 (Pág. 12): Lanzar dos dados hasta obtener al menos un doble 6 ---
# En un lanzamiento de 2 dados, P(doble 6) = 1/36 -> P(no doble 6) = 35/36.
# Queremos n tal que P(al menos un doble 6) > 0.5  <=>  1 - (35/36)^n > 0.5
n_tiradas <- 1
while (1 - (35 / 36)^n_tiradas <= 0.5) {
  n_tiradas <- n_tiradas + 1
}
cat("Ejercicio 2 (mínimo de lanzamientos para P > 0.5):", n_tiradas, "\n")
# Forma analítica directa: ceiling(log(0.5) / log(35/36)) -> 25


# --- EJEMPLO (Págs. 17 y 19): Tabla de contingencia Aprobados por sexo ---
tabla_notas <- matrix(c(80, 20, 60, 40), nrow = 2, byrow = TRUE,
                      dimnames = list(c("Mujer", "Hombre"), c("Aprobado", "Suspenso")))
n_total <- sum(tabla_notas)
p_aprobado <- sum(tabla_notas[, "Aprobado"]) / n_total
p_mujer <- sum(tabla_notas["Mujer", ]) / n_total
p_aprob_y_mujer <- tabla_notas["Mujer", "Aprobado"] / n_total

cat("Ejemplo tabla (P(Aprobado | Mujer)):", prob_cond(p_aprob_y_mujer, p_mujer), "\n")


# --- EJERCICIO 3 (Pág. 21): Lanzamiento de 3 monedas e independencia ---
# Espacio muestral E de 3 monedas (H = cara, T = cruz)
monedas <- expand.grid(M1 = c("H", "T"), M2 = c("H", "T"), M3 = c("H", "T"))
num_caras <- rowSums(monedas == "H")

# A = "salen caras y cruces" (ni todo caras ni todo cruces -> 1 o 2 caras)
A <- (num_caras >= 1 & num_caras <= 2)
# B = "salen menos de dos caras" (0 o 1 cara)
B <- (num_caras < 2)

pA <- mean(A)           # 6/8 = 0.75
pB <- mean(B)           # 4/8 = 0.50
pA_inter_B <- mean(A & B) # 3/8 = 0.375

cat("Ejercicio 3 (Independencia 3 monedas):\n")
print(son_independientes(pA, pB, pA_inter_B))
# Resultado: P(A ∩ B) = 0.375 == P(A)*P(B) = 0.75 * 0.50 -> SON INDEPENDIENTES


# --- EJEMPLO DIAGNÓSTICO (Págs. 25 y 29): Síntoma B y Enfermedad A ---
res_diag <- bayes_total(
  priori = c(0.2, 0.8),
  verosimilitud = c(0.9, 0.4),
  nombres = c("Enfermo_A", "Sano_noA")
)
cat("Ejemplo Síntoma P(B):", res_diag$P_B, "\n")
cat("Ejemplo Bayes P(A | B) y P(no A | B):\n")
print(res_diag$P_Ai_dado_B)


# --- EJEMPLO TEST GRIPE (Págs. 31-32): Sensibilidad 95%, Especificidad 90%, Prev 10% ---
res_gripe <- test_diagnostico(prevalencia = 0.10, sensibilidad = 0.95, especificidad = 0.90)
cat("Ejemplo Gripe P(Gripe | Test +):", round(res_gripe$VPP_P_Enfermo_dado_Pos, 4), "\n")


# --- EJERCICIO 4 (Pág. 33): Mascarillas FFP2 (Argentina, Bélgica, China) ---
# Proveedores: P(Arg) = 1/6, P(Bel) = 1/2, P(Chi) = 1/3
# Defectuosas: P(D | Arg) = 0.18, P(D | Bel) = 2/25 = 0.08, P(D | Chi) = x (desconocida)
# Dato: En inspección global, P(D) = 0.10

p_prov <- c(1/6, 1/2, 1/3)
# Despejamos P(D | Chi) sabiendo que P(D) = sum(p_prov * p_def) = 0.10:
p_def_china <- (0.10 - (1/6)*0.18 - (1/2)*(2/25)) / (1/3)
p_def <- c(0.18, 2/25, p_def_china)

# Apartado 1: Si es defectuosa, probabilidad de que venga de China -> P(China | D)
res_masc_def <- bayes_total(
  priori = p_prov,
  verosimilitud = p_def,
  nombres = c("Argentina", "Belgica", "China")
)
cat("Ejercicio 4.1 - P(Defectuosa | China):", p_def_china, "\n")
cat("Ejercicio 4.1 - P(China | Defectuosa):", round(res_masc_def$P_Ai_dado_B["China"], 4), "\n")

# Apartado 2: Si está en perfecto estado (no D), ¿de qué fabricante es más probable?
res_masc_ok <- bayes_total(
  priori = p_prov,
  verosimilitud = 1 - p_def,
  nombres = c("Argentina", "Belgica", "China")
)
cat("Ejercicio 4.2 - Posteriori dado Perfecto Estado:\n")
print(round(res_masc_ok$P_Ai_dado_B, 4))
cat("Fabricante más probable:", names(which.max(res_masc_ok$P_Ai_dado_B)), "\n")