#############################################
#
#
#       Cálculo de Probabilidades 1
#
#     Boletín 7 (R) - Tema 7: Distribuciones Discretas
#
#
#############################################


############################################################################################################
### Ejercicio 1 ###
# La probabilidad de que al lanzar una moneda al aire resulte cara es 0,5. Si lanzamos 10 veces la moneda.
# - ¿Cuál es la probabilidad de obtener exactamente 6 caras?
# - ¿Cuál es la probabilidad de obtener como máximo 6 caras?
# - ¿Cuál es la probabilidad de obtener menos de 6 caras?
# - ¿Cuál es la probabilidad de obtener más de 6 caras?
# - ¿Cuál es la probabilidad de obtener como mínimo 6 caras?
# - ¿Cuál es la probabilidad de que el número de caras esté entre 6 y 10 caras (incluidas ambas)?

# DISTRIBUCIÓN ELEGIDA: Distribución Binomial Bin(n = 10, p = 0.5).
# POR QUÉ SE ELIGIÓ: Repetimos un experimento de Bernoulli (lanzar una moneda y observar si sale cara
# o no) un número fijo de veces (n = 10 lanzamientos independientes), con una probabilidad de éxito
# constante (p = 0.5) en cada lanzamiento, y contamos el número total de éxitos (caras) obtenidos.

n <- 10    # Número de lanzamientos
p <- 0.5   # Probabilidad de obtener cara

# 1. Probabilidad de obtener exactamente 6 caras: P(X = 6)
prob_exactamente_6 <- dbinom(6, size = n, prob = p)
prob_exactamente_6

# 2. Probabilidad de obtener como máximo 6 caras (6 o menos): P(X <= 6)
prob_max_6 <- pbinom(6, size = n, prob = p)
prob_max_6

# 3. Probabilidad de obtener menos de 6 caras (5 o menos): P(X < 6) = P(X <= 5)
prob_menos_6 <- pbinom(5, size = n, prob = p)
prob_menos_6

# 4. Probabilidad de obtener más de 6 caras (7 o más): P(X > 6) = 1 - P(X <= 6)
prob_mas_6 <- 1 - pbinom(6, size = n, prob = p)
prob_mas_6

# 5. Probabilidad de obtener como mínimo 6 caras (6 o más): P(X >= 6) = 1 - P(X <= 5)
prob_min_6 <- 1 - pbinom(5, size = n, prob = p)
prob_min_6
# Otra forma equivalente sumando las probabilidades puntuales de 6 a 10:
sum(dbinom(6:10, size = n, prob = p))

# 6. Probabilidad de que el número de caras esté entre 6 y 10 (incluidas ambas): P(6 <= X <= 10)
# Equivale a P(X <= 10) - P(X <= 5) o a sumar dbinom(6:10, ...)
prob_entre_6_y_10 <- pbinom(10, size = n, prob = p) - pbinom(5, size = n, prob = p)
prob_entre_6_y_10
sum(dbinom(6:10, size = n, prob = p))


############################################################################################################
### Ejercicio 2 ###
# Los sábados por la mañana, en una pequeña tienda de un centro comercial, el propietario estima que
# realiza una venta aproximadamente cada 15 minutos. La empresa está interesada en el número de ventas
# realizadas durante 2 horas. Calcular la probabilidad de:
# - Se realicen 3 ventas.
# - Como mucho se realicen 3 ventas.
# - Al menos se realicen 3 ventas.
# - Se realicen entre 4 y 10 ventas (incluidas ambas).

# DISTRIBUCIÓN ELEGIDA: Distribución de Poisson P(lambda = 8).
# POR QUÉ SE ELIGIÓ: Contamos el número de sucesos (ventas) que ocurren en un intervalo de tiempo
# fijo (2 horas = 120 minutos) a una tasa media constante. Como el dato es 1 venta cada 15 minutos
# (4 ventas por hora), reescalamos lambda para el intervalo de 2 horas: (120 / 15) * 1 = 8 ventas.

lambda <- (2 * 60) / 15 * 1  # Promedio de ventas en 2 horas (8 ventas)
lambda

# 1. Probabilidad de que se realicen 3 ventas: P(X = 3)
prob_3_ventas <- dpois(3, lambda = lambda)
prob_3_ventas

# 2. Probabilidad de que como mucho se realicen 3 ventas (3 o menos): P(X <= 3)
prob_como_mucho_3 <- ppois(3, lambda = lambda)
prob_como_mucho_3

# 3. Probabilidad de que al menos se realicen 3 ventas (3 o más): P(X >= 3) = 1 - P(X <= 2)
prob_al_menos_3 <- 1 - ppois(2, lambda = lambda)
prob_al_menos_3

# 4. Probabilidad de que se realicen entre 4 y 10 ventas (incluidas ambas): P(4 <= X <= 10)
# Equivale a P(X <= 10) - P(X <= 3)
prob_entre_4_y_10 <- ppois(10, lambda = lambda) - ppois(3, lambda = lambda)
prob_entre_4_y_10
sum(dpois(4:10, lambda = lambda))


############################################################################################################
### Ejercicio 3 ###
# En una urna hay 15 bolas de las cuales 5 son rojas y 10 son negras. Extraídas 4 bolas calcular:
# - Probabilidad de que se seleccionen exactamente 2 bolas rojas.
# - Probabilidad de que se seleccionen al menos 3 bolas rojas.
# - Probabilidad de que se seleccionen menos de 3 bolas rojas.

# DISTRIBUCIÓN ELEGIDA: Distribución Hipergeométrica HG(N = 15, D = 5, n = 4).
# POR QUÉ SE ELIGIÓ: Extraemos una muestra sin reemplazo de tamaño n = 4 bolas de una población
# finita de tamaño N = 15 compuesta por dos categorías fijas: D = 5 bolas rojas y N - D = 10 bolas
# negras, y nos interesa el número de bolas rojas seleccionadas.
# ¡CUIDADO EN R! En dhyper(x, m, n, k) y phyper(q, m, n, k):
#   - x / q: número de éxitos en la muestra (bolas rojas).
#   - m: número de éxitos en la población (D = 5 bolas rojas).
#   - n: número de fracasos en la población (N - D = 10 bolas negras).
#   - k: tamaño de la muestra extraída (muestra = 4 bolas).

N <- 15       # Total de bolas en la urna
rojas <- 5    # Número de bolas rojas (éxitos en la población)
negras <- 10  # Número de bolas negras (fracasos en la población)
muestra <- 4  # Número de bolas extraídas

# 1. Probabilidad de que se seleccionen exactamente 2 bolas rojas: P(X = 2)
prob_2_rojas <- dhyper(2, m = rojas, n = negras, k = muestra)
prob_2_rojas

# 2. Probabilidad de que se seleccionen al menos 3 bolas rojas (3 o 4): P(X >= 3) = P(X = 3) + P(X = 4)
prob_al_menos_3_rojas <- sum(dhyper(3:4, m = rojas, n = negras, k = muestra))
prob_al_menos_3_rojas
# Otra forma usando la función acumulada: 1 - P(X <= 2)
1 - phyper(2, m = rojas, n = negras, k = muestra)

# 3. Probabilidad de que se seleccionen menos de 3 bolas rojas (2 o menos): P(X < 3) = P(X <= 2)
prob_menos_3_rojas <- phyper(2, m = rojas, n = negras, k = muestra)
prob_menos_3_rojas


############################################################################################################
### Ejercicio 4 ###
# Una persona está jugando a un juego de azar donde tiene una probabilidad 0,4 de ganar en cada intento.
# La persona sigue jugando hasta ganar por primera vez. Calcular:
# - Probabilidad de que gane por primera vez en el 5º intento.
# - Probabilidad de que necesite al menos 3 intentos para ganar por primera vez.
# - Probabilidad de que gane en alguno de los primeros 4 intentos.

# DISTRIBUCIÓN ELEGIDA: Distribución Geométrica con parámetro p = 0.4.
# POR QUÉ SE ELIGIÓ: Se realizan ensayos independientes con probabilidad de éxito constante p = 0.4
# y se continúa hasta lograr el PRIMER éxito (ganar por primera vez).
# ¡CUIDADO EN R! En dgeom(x, prob) y pgeom(q, prob), R parametriza X como el NÚMERO DE FRACASOS
# previos al primer éxito (soporte x = 0, 1, 2, ...), mientras que en el enunciado y en las
# diapositivas se habla del número de intentos hasta el primer éxito (intento k = x + 1).
# Por tanto:
#   - Ganar en el intento k equivale a tener x = k - 1 fracasos antes del éxito.
#   - Necesitar al menos 3 intentos (intento >= 3) equivale a tener al menos x = 2 fracasos previos
#     (es decir, no ganar en los 2 primeros intentos: P(X >= 2) = 1 - P(X <= 1)).
#   - Ganar en alguno de los primeros 4 intentos (intento <= 4) equivale a tener como máximo
#     x = 3 fracasos previos: P(X <= 3).

p <- 0.4  # Probabilidad de ganar en cada intento

# 1. Probabilidad de que gane por primera vez en el 5º intento (4 fracasos previos, x = 4):
prob_5_intento <- dgeom(4, prob = p)
prob_5_intento
# Comprobación directa con la fórmula de las diapositivas: (1 - p)^(5 - 1) * p
(1 - p)^(5 - 1) * p

# 2. Probabilidad de que necesite al menos 3 intentos (al menos 2 fracasos previos, X >= 2):
# P(X >= 2) = 1 - P(X <= 1) = 1 - pgeom(1, prob = p)
prob_al_menos_3_intentos <- 1 - pgeom(1, prob = p)
prob_al_menos_3_intentos
# Comprobación directa: no ganar en los 2 primeros intentos es (1 - p)^2
(1 - p)^2

# 3. Probabilidad de que gane en alguno de los primeros 4 intentos (hasta 3 fracasos previos, X <= 3):
prob_primeros_4_intentos <- pgeom(3, prob = p)
prob_primeros_4_intentos
# Comprobación directa sumando las probabilidades de ganar en el intento 1, 2, 3 o 4:
sum(dgeom(0:3, prob = p))


############################################################################################################
### Ejercicio 5 ###
# Un vendedor de teléfonos tiene una probabilidad de 0,2 de hacer una venta en cada intento.
# Supongamos que el vendedor sigue intentando hasta realizar 4 ventas. Calcular:
# - Probabilidad de que el vendedor haga su 4ª venta en el 10º intento.
# - Probabilidad de que el vendedor haga su 4ª venta en algún intento después del 8º.
# - Probabilidad de que haga exactamente 4 ventas en 8 intentos.

# DISTRIBUCIÓN ELEGIDA: Distribución Binomial Negativa con r = 4 éxitos y p = 0.2.
# POR QUÉ SE ELIGIÓ: Se realizan ensayos independientes con probabilidad de éxito constante p = 0.2
# hasta acumular un número fijo de éxitos (r = 4 ventas). En el tercer apartado se analiza el
# número de éxitos en un número fijo de ensayos (8 intentos), lo cual se relaciona con la Binomial.
# ¡CUIDADO EN R! En dnbinom(x, size, prob) y pnbinom(q, size, prob), R parametriza X como el
# NÚMERO DE FRACASOS antes de obtener 'size' éxitos (x = 0, 1, 2, ...).
#   - Si la 4ª venta ocurre en el intento k, hubo k - 4 fracasos (intentos sin venta) y 4 ventas.
#   - Hacer la 4ª venta en algún intento después del 8º (intento >= 9) significa que se necesitan
#     al menos 9 intentos para lograr la 4ª venta, lo que equivale a tener al menos x = 9 - 4 = 5
#     fracasos antes de la 4ª venta: P(X >= 5) = 1 - P(X <= 4).

p <- 0.2       # Probabilidad de hacer una venta en cada intento
exitos <- 4    # Número de ventas objetivo (r = 4)

# 1. Probabilidad de hacer la 4ª venta en el 10º intento (10 - 4 = 6 fracasos previos, x = 6):
prob_4a_en_10 <- dnbinom(6, size = exitos, prob = p)
prob_4a_en_10

# 2. Probabilidad de hacer la 4ª venta en algún intento después del 8º (intento >= 9, es decir,
#    x >= 9 - 4 = 5 fracasos previos): P(X >= 5) = 1 - P(X <= 4)
prob_4a_despues_8 <- 1 - pnbinom(4, size = exitos, prob = p)
prob_4a_despues_8

# 3. Probabilidad de que haga exactamente 4 ventas en 8 intentos:
# Al fijar un número exacto de ensayos (n = 8) y contar los éxitos (4 ventas), aplicamos
# una distribución Binomial Bin(n = 8, p = 0.2): P(Y = 4).
prob_4_ventas_en_8_intentos <- dbinom(4, size = 8, prob = p)
prob_4_ventas_en_8_intentos


############################################################################################################
### Ejercicio 6 ###
# Un experimento aleatorio consiste en lanzar dos dados. El primer dado consta de dos caras A, dos caras B
# y dos caras C. El segundo dado consta de tres caras A, una cara B y dos caras C. Sea la variable
# aleatoria: Sumar los puntos obtenidos al lanzar los dados donde A vale 1 punto, B 3 puntos, C 2 puntos.
# Calcular:
# - Espacio muestral del experimento.
# - Función de probabilidad.
# - Esperanza y Varianza.

# DISTRIBUCIÓN ELEGIDA: Distribución discreta empírica / construida a partir del espacio muestral
# equiprobable de dos dados no idénticos (siguiendo el procedimiento del Ejemplo 1 de Uniforme
# Discreta / construcción de variable aleatoria discreta en R).
# POR QUÉ SE ELIGIÓ: Cada dado tiene 6 caras equiprobables (probabilidad 1/6 cada cara), por lo que
# los 6 * 6 = 36 pares del espacio muestral son equiprobables (probabilidad 1/36 cada uno), pero la
# variable aleatoria X = puntos_dado1 + puntos_dado2 NO es uniforme discreta porque distintos pares
# suman la misma puntuación (por ejemplo, 1 + 3 = 4 y 2 + 2 = 4). Se resuelve enumerando el
# espacio muestral con expand.grid() y calculando frecuencias y momentos como en el Ejemplo 1.

# Valores (puntos) de cada cara en los dados: A = 1, B = 3, C = 2
# Dado 1: dos caras A (1), dos caras B (3), dos caras C (2)
dado1 <- c(1, 1, 3, 3, 2, 2)

# Dado 2: tres caras A (1), una cara B (3), dos caras C (2)
dado2 <- c(1, 1, 1, 3, 2, 2)

# Apartado 1: Espacio muestral del experimento (todas las combinaciones de ambos dados)
espacio_muestral <- expand.grid(
  dado1 = dado1,
  dado2 = dado2
)

# Definimos la variable aleatoria X: suma de los puntos obtenidos
espacio_muestral$X <- espacio_muestral$dado1 + espacio_muestral$dado2

# Mostramos el espacio muestral y la tabla de frecuencias de combinaciones
espacio_muestral
table(espacio_muestral$dado1, espacio_muestral$dado2)

# Apartado 2: Función de probabilidad de X
frecuencia_X <- table(espacio_muestral$X)
frecuencia_X

tabla_prob <- as.data.frame(frecuencia_X / nrow(espacio_muestral))
names(tabla_prob) <- c("X", "Probabilidad")
tabla_prob

# Apartado 3: Esperanza y Varianza de X
valores_X <- as.numeric(as.character(tabla_prob$X))
probs_X <- tabla_prob$Probabilidad

esperanza_X <- sum(valores_X * probs_X)
esperanza_X

varianza_X <- sum(((valores_X - esperanza_X)^2) * probs_X)
varianza_X
