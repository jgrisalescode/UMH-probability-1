#############################################
#
#
#       Cálculo de Probabilidades 1
#
#     Boletín 8 (R) - Tema 8: Distribuciones Continuas
#
#
#############################################


############################################################################################################
### Ejercicio 1 ###
# Supongamos que una máquina de producción tiene un tiempo de reparación que sigue una
# distribución uniforme entre 10 y 30 minutos. Calcular:
# - La probabilidad de que el tiempo de reparación sea menor o igual a 20 minutos.
# - La probabilidad de que el tiempo de reparación sea mayor de 25 minutos.
# - La probabilidad de que el tiempo de reparación esté entre 15 y 25 minutos.

# DISTRIBUCIÓN ELEGIDA: Distribución Uniforme Continua U[10, 30].
# POR QUÉ SE ELIGIÓ: El enunciado indica explícitamente que el tiempo de reparación (variable
# continua) sigue una distribución uniforme en el intervalo [10, 30] minutos, donde cualquier
# subintervalo de igual longitud dentro de [10, 30] tiene la misma probabilidad.

min_val <- 10  # Límite inferior del intervalo (a = 10)
max_val <- 30  # Límite superior del intervalo (b = 30)

# punif función de distribución acumulada F(x) = P(X <= x) para la distribución uniforme

# 1. Probabilidad de que el tiempo de reparación sea menor o igual a 20 minutos: P(X <= 20)
prob_menor_igual_20 <- punif(20, min = min_val, max = max_val)
prob_menor_igual_20

# 2. Probabilidad de que el tiempo de reparación sea mayor de 25 minutos: P(X > 25) = 1 - P(X <= 25)
prob_mayor_25 <- 1 - punif(25, min = min_val, max = max_val)
prob_mayor_25

# 3. Probabilidad de que el tiempo de reparación esté entre 15 y 25 minutos: P(15 <= X <= 25)
# Equivale a F(25) - F(15) = P(X <= 25) - P(X <= 15)
prob_entre_15_y_25 <- punif(25, min = min_val, max = max_val) - punif(15, min = min_val, max = max_val)
prob_entre_15_y_25


############################################################################################################
### Ejercicio 2 ###
# Una fábrica produce bombones con un peso que sigue una distribución normal con una
# media de 150 gramos y una desviación estándar de 10 gramos. Calcular:
# - La probabilidad de que un bombón pese menos de 140 gramos.
# - La probabilidad de que un bombón pese más de 160 gramos.
# - La probabilidad de que un bombón pese entre 145 y 155 gramos.
# - Si una caja tiene 20 bombones, ¿cuál es la probabilidad de que pesen más de 3200
#   gramos? ¿cuál es la probabilidad de que el peso medio supere los 165 gramos?

# DISTRIBUCIÓN ELEGIDA: Distribución Normal N(mu = 150, sigma = 10) para un bombón individual;
# distribución Normal de la suma S_20 ~ N(20*150, sqrt(20)*10) para el peso total de 20 bombones;
# y distribución Normal de la media muestral X_bar_20 ~ N(150, 10/sqrt(20)) para el peso medio.
# POR QUÉ SE ELIGIÓ: El enunciado especifica que el peso de cada bombón sigue una distribución
# normal con media mu = 150 y desviación estándar sigma = 10. Por el teorema de estabilidad de
# la distribución normal (ver diapositivas del Tema 8), la suma y la media de n = 20 bombones
# independientes también siguen distribuciones normales con sus respectivos parámetros reescalados.

mu <- 150     # Media del peso de un bombón (en gramos)
sigma <- 10   # Desviación estándar del peso de un bombón (en gramos)

# pnorm función de distribución acumulada F(x) = P(X <= x) para la distribución normal

# 1. Probabilidad de que un bombón pese menos de 140 gramos: P(X < 140) = P(X <= 140)
prob_menos_140 <- pnorm(140, mean = mu, sd = sigma)
prob_menos_140

# 2. Probabilidad de que un bombón pese más de 160 gramos: P(X > 160) = 1 - P(X <= 160)
prob_mas_160 <- 1 - pnorm(160, mean = mu, sd = sigma)
prob_mas_160

# 3. Probabilidad de que un bombón pese entre 145 y 155 gramos: P(145 <= X <= 155)
prob_entre_145_y_155 <- pnorm(155, mean = mu, sd = sigma) - pnorm(145, mean = mu, sd = sigma)
prob_entre_145_y_155

# 4a. Caja de 20 bombones: probabilidad de que pesen más de 3200 gramos: P(S_20 > 3200)
n <- 20
mu_suma <- n * mu
sigma_suma <- sqrt(n) * sigma

prob_suma_mas_3200 <- 1 - pnorm(3200, mean = mu_suma, sd = sigma_suma)
prob_suma_mas_3200

# 4b. Caja de 20 bombones: probabilidad de que el peso medio supere los 165 gramos: P(X_bar_20 > 165)
mu_media <- mu
sigma_media <- sigma / sqrt(n)

prob_media_mas_165 <- 1 - pnorm(165, mean = mu_media, sd = sigma_media)
prob_media_mas_165


############################################################################################################
### Ejercicio 3 ###
# Una centralita tarda en recibir una llamada de media 5 minutos. Calcular:
# - La probabilidad de que la primera llamada tarde más de 8 minutos en llegar.
# - La primera llamada sea en los primeros tres minutos.

# DISTRIBUCIÓN ELEGIDA: Distribución Exponencial con tasa lambda = 1/5 = 0.2 llamadas por minuto.
# POR QUÉ SE ELIGIÓ: Se modela el tiempo de espera hasta que ocurre un suceso (la llegada de la
# primera llamada) a un ritmo promedio constante. El enunciado indica que tarda de media
# E(X) = 5 minutos; como en la distribución exponencial E(X) = 1 / lambda, la tasa de llegada
# por minuto es lambda = 1 / 5 = 0.2.

media_espera <- 5             # Tiempo medio de espera: E(X) = 1 / lambda = 5 minutos
lambda <- 1 / media_espera    # Tasa de llegada por minuto: lambda = 0.2

# pexp función de distribución acumulada F(x) = P(X <= x) para la distribución exponencial

# 1. Probabilidad de que la primera llamada tarde más de 8 minutos en llegar: P(X > 8) = 1 - P(X <= 8)
prob_mas_8_min <- 1 - pexp(8, rate = lambda)
prob_mas_8_min

# 2. Probabilidad de que la primera llamada sea en los primeros tres minutos: P(X <= 3)
prob_primeros_3_min <- pexp(3, rate = lambda)
prob_primeros_3_min
