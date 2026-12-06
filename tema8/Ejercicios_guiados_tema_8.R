#############################################
#
#
#       Cálculo de Probabilidades 1
#
#     Tema 8. Distribuciones Continuas
#
#
#############################################

### Distribucion Uniforme ###
### Ejemplo 1 ###
# Supongamos que tenemos una variable aleatoria X que sigue una distribucion uniforme continua entre 0 y 10. 
# Calcular
# Probabilidad de que sea menor o igual a 3.
# Probabilidad de que tome cualquier valor entre 3 y 7.

# Parámetros de la distribución uniforme
min_val <- 0
max_val <- 10

# Probabilidad de que P(X <= 3)

prob_3 <- punif(3, min = min_val, max = max_val)
prob_3 

# Probabilidad de que P(3 <= X <= 7)=P( X <= 7)- P(X <= 3)
prob_3_7 <- punif(7, min = min_val, max = max_val) - punif(3, min = min_val, max = max_val)



### Distribucion Normal ###
### Ejemplo 2 ###
# Un analista financiero señala que el precio de los bonos del gobierno a largo plazo tendra al cabo de 
# un año una distribucion normal con valor esperado de 980 euros y desviacion estandar de 40. 
# Se desea conocer:
# Probabilidad de que el valor al cabo de un año sea superior a 1000 euros.
# Probabilidad de que el valor al cabo de un año sea igual o inferior a 940 euros.
# Probabilidad de que el valor al cabo de un año se encuentre entre 960 y 1060 euros

# Parámetros de la distribución normal
mu <- 980     # media (valor esperado)
sigma <- 40   # desviación estándar

# 1. Probabilidad de que el valor sea superior a 1000 euros P(X>1000)=1-P(X<=1000)
prob_1000 <- 1 - pnorm(1000, mean = mu, sd = sigma)
prob_1000 

# 2. Probabilidad de que el valor sea igual o inferior a 940 euros
prob_940 <- pnorm(940, mean = mu, sd = sigma)
prob_940

# 3. Probabilidad de que el valor esté entre 960 y 1060 euros
prob_960_1060 <- pnorm(1060, mean = mu, sd = sigma) - pnorm(960, mean = mu, sd = sigma)
prob_960_1060


### Ejemplo 3 ###
# Una companıa aerea sabe que el equipaje de sus pasajeros tiene como media 25 kg con 
# una desviacion tıpica de 6 kg Si uno de sus aviones transporta a 50 pasajeros, 
# ¿cual es la probabilidad de que la media del peso por pasajero sea superior a 26 kg?

# Parámetros de la distribución
mu <- 25          # media del peso por pasajero
sigma <- 6        # desviación estándar del peso por pasajero
n <- 50           # número de pasajeros

# Desviación estándar de la media muestral
sigma_media <- sigma / sqrt(n)

# Probabilidad de que la media del peso sea superior a 26 kg P(X>26)=1-P(X<=26)
probabilidad <- 1 - pnorm(26, mean = mu, sd = sigma_media)
probabilidad


### Ejemplo 4 ###
# La renta media de las familias de un paıs se distribuye con media 30.000 euros y 
# desviacion tıpica 10.000 euros. 
# Calcular la probabilidad de que al seleccionar al azar a 50 familias, 
# la suma de sus rentas superen los dos millones de euros.

# Parámetros de la distribución
mu <- 30000         # media de la renta por familia
sigma <- 10000      # desviación estándar de la renta por familia
n <- 50             # número de familias

# Media y desviación estándar de la suma de las rentas
mu_suma <- n * mu
sigma_suma <- sqrt(n) * sigma

# Probabilidad de que la suma de las rentas sea superior a 2,000,000 euros
probabilidad <- 1 - pnorm(2000000, mean = mu_suma, sd = sigma_suma)
probabilidad


### Distribucion Exponencial ###
### Ejemplo 5 ###
# Supongamos que el tiempo de espera entre la llegada de dos clientes a una tienda sigue una 
# distribucion exponencial con una tasa de llegada de λ = 0.2 clientes por minuto. 
# Calcular:
# Probabilidad que un cliente llegue antes de dos minutos. 
# Probabilidad de que pase mas de 5 minutos antes de que llegue el primer cliente.

# Parámetros de la distribución exponencial
lambda <- 0.2  # tasa de llegada de clientes (por minuto)

# 1. Probabilidad de que un cliente llegue antes de dos minutos
prob_2_min <- pexp(2, rate = lambda)
prob_2_min

# 2. Probabilidad de que pase más de 5 minutos antes de que llegue el primer cliente
prob_mas_5_min <- 1 - pexp(5, rate = lambda)
prob_mas_5_min 

