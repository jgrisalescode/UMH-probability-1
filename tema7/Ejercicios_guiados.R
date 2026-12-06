#############################################
#
#
#       Cálculo de Probabilidades 1
#
#     Tema 7. Distribuciones Discretas
#
#
#############################################



### Ejemplo 1 Uniforme Discreta ###
# Un experimento aleatorio consiste en lanzar un dado y dos monedas. 
# Sea la variable aleatoria: Sumar los puntos obtenidos en el dado y el numero de caras conseguidas. 
# Calcular

# a) Espacio muestral del experimento.
# b) Funcion de probabilidad.
# c) Esperanza y Varianza.

# Apartado a)

dado <- 1:6

# Representamos cada moneda por separado
moneda1 <- 0:1

moneda2 <- 0:1

# Todas las combinaciones posibles
resultados <- expand.grid(
  dado = dado,
  moneda1 = moneda1,
  moneda2 = moneda2
)

# Definimos la variable aleatoria X
resultados$X <- resultados$dado +
  resultados$moneda1 +
  resultados$moneda2

resultados


# Apartado b)

# Frecuencia de cada valor de X
table(resultados$X)

# Probabilidad de cada valor
tabla_prob <- as.data.frame(
  table(resultados$X) / nrow(resultados)
)

tabla_prob


# Apartado c)

# Esperanza
esperanza <- sum(
  as.numeric(as.character(tabla_prob[,1])) *
    tabla_prob[,2]
)
esperanza

# Varianza
varianza <- sum(
  (as.numeric(as.character(tabla_prob[,1])) - esperanza)^2 *
    tabla_prob[,2]
)
varianza


############################################################################################################

### Distribucion Binomial ###
### Ejemplo 2 ###
# Al termino de un programa de capacitacion, cada uno de los 20 empleados que han seguido el programa se 
# califican como aceptables o no aceptables. Sabemos que historicamente el 70% de los empleados que han 
# asistido al curso de capacitacion han sido calificados como aptos. Calcular

# a) Probabilidad de que dos empleados sean calificados como aceptables. 
# b) Probabilidad de que la mitad de los empleados sea calificado como aceptables. 
# c) Probabilidad de que al menos la mitad de los empleados sea calificado como aceptables. 
# d) Numero esperado de empleados calificados como aceptables.

# Parámetros de la distribución binomial

n <- 20    # Número de empleados
p <- 0.7   # Probabilidad de ser calificado como aceptable

#dbinom función de masa de probabilidad   P(X=x)
#pbinom función de distribución de probabilidad P(X<=x)

# Apartado a) Probabilidad de que dos empleados sean calificados como aceptable
prob_2 <- dbinom(2, size = n, prob = p)
prob_2

# Apartado b) Probabilidad de que la mitad de los empleados (10) sea calificado como aceptable
prob_mitad <- dbinom(10, size = n, prob = p)
prob_mitad

# Apartado c) Probabilidad de que al menos la mitad de los empleados (10 o más) sea calificado como aceptable
prob_al_menos_mitad <- sum(dbinom(10:n, size = n, prob = p))
prob_al_menos_mitad

#Apartado c) Otra forma
prob_al_menos_mitad <-1- sum(dbinom(0:9, size = n, prob = p))
prob_al_menos_mitad

#Apartado c) Otra forma
prob_al_menos_mitad <-1-pbinom(9, size = n, prob = p)
prob_al_menos_mitad


# Apartado d) Número esperado de empleados calificados como aceptables
esperanza <- n * p
esperanza


############################################################################################################

### Distribucion Poisson ###
### Ejemplo 3 ###
# En promedio, llegan tres clientes por minuto a una tienda de informatica durante la hora del almuerzo. 
# Calcular 
# a) Probabilidad de que en un minuto dado, lleguen exactamente dos clientes. 
# b) Probabilidad de que lleguen mas de dos clientes en un minuto dado.

# Parámetro de la distribución de Poisson
lambda <- 3  # promedio de llegadas por minuto. 

#NOTA: Si el ejercicio te da un parámetro en un tiempo pero pregunta en otras unidades debes reescalar el parámetro.
#       Por ejemplo: 3 llegadas por minuto pero pregunta probabilidad de que llegue un cliente en 10 minutos.
#                    Entonces lambda<-3*10.

#dpois función de masa de probabilidad   P(X=x)
#ppois función de distribución de probabilidad P(X<=x)


# Apartado a) Probabilidad de que lleguen exactamente dos clientes en un minuto
prob_exactamente_dos <- dpois(2, lambda = lambda)
prob_exactamente_dos

# Apartado b) Probabilidad de que lleguen más de dos clientes en un minuto
# Esto es 1 - P(X <= 2)
prob_mas_de_dos <- 1 - ppois(2, lambda = lambda)
prob_mas_de_dos


############################################################################################################

### Distribucion Hipergeometrica ###
### Ejemplo 4 ###
# Una persona ha de tomar tres pastillas de un terminado medicamento. 
# Se sabe que de las doce que contiene el envase, cuatro estan en malas condiciones. 
# Calcular 
# a) Probabilidad de que tome solo una buena. 
# b) Probabilidad de que al menos una este en malas condiciones.

# Parámetros de la distribución hipergeométrica
total_pastillas <- 12       # N: total de pastillas
defectuosas <- 4            # D: pastillas en mal estado
buenas <- 8                 # N-D: pastillas en buen estado
muestra <- 3                # n: número de pastillas que toma

#dhyper función de masa de probabilidad   P(X=x) ¡Cuidado! en R se calcula la probabilidad de buenas.
#phyper función de distribución de probabilidad P(X<=x)

# Apartado a) Probabilidad de que tome sólo una buena (esto implica que toma 2 malas)
# P(X = 1 buena)
prob_solo_una_buena <- dhyper(1, buenas,defectuosas, muestra)
prob_solo_una_buena

# Apartado a) Probabilidad de que al menos una esté en malas condiciones
# Esto es 1 - P(todas sean buenas) = 1 - P(X = 3 buenas)
prob_al_menos_una_mala <- 1 - dhyper(3, buenas, defectuosas, muestra)
prob_al_menos_una_mala

#Otra forma P(X=0 buenas)+P(X=1 buenas)+P(X= 2 buenas)
prob_al_menos_una_mala <- dhyper(0, buenas, defectuosas, muestra)+dhyper(1, buenas, defectuosas, muestra)+dhyper(2, buenas, defectuosas, muestra)
prob_al_menos_una_mala

#Otra forma P(X<=2 buenas)
prob_al_menos_una_mala <- phyper(2, buenas, defectuosas, muestra)
prob_al_menos_una_mala

############################################################################################################

### Distribucion Geometrica ###
### Ejemplo 5 ###

# Para obtener el carnet de conducir se realiza un test con 20 preguntas. 
# Se sabe que una persona tiene una probabilidad de 0.8 de contestar bien cada pregunta. 
# Calcular
# a) Probabilidad de que la primera pregunta que conteste bien sea la tercera que hace. 
# b) Probabilidad de que la primera pregunta que conteste bien sea la novena que hace.

# Parámetro de probabilidad de éxito
p <- 0.8

#dgeom función de masa de probabilidad   P(X=x) 
#pgeom función de distribución de probabilidad P(X<=x)

# Apartado a) Probabilidad de que la primera pregunta bien contestada sea la tercera
# (esto significa que las dos primeras son incorrectas y la tercera es correcta)
prob_primera_correcta_tercera <- dgeom(2, prob = p)
prob_primera_correcta_tercera

#  Apartado c) Probabilidad de que la primera pregunta bien contestada sea la novena
# (esto significa que las primeras ocho son incorrectas y la novena es correcta)
prob_primera_correcta_novena <- dgeom(8, prob = p)
prob_primera_correcta_novena


############################################################################################################

### Distribucion Binomial Negativa ###
### Ejemplo 6 ###

# Para obtener el carnet de conducir se realiza un test con 20 preguntas. 
# Se sabe que una persona tiene una probabilidad de 0.8 de contestar bien cada pregunta. 
# Calcular
# a) Probabilidad de contestar 2 mal antes de 10 bien.
# b) Probabilidad de contestar 5 mal antes de 10 bien.

# Parámetros
p <- 0.8          # Probabilidad de contestar bien
exitos <- 10      # Número de éxitos necesarios (10 preguntas bien contestadas)

#dnbinom función de masa de probabilidad   P(X=x) 
#pnbinom función de distribución de probabilidad P(X<=x)

# Apartado a) Probabilidad de contestar 2 mal antes de alcanzar 10 bien
prob_2_mal_antes_10_bien <- dnbinom(2, size = exitos, prob = p)
prob_2_mal_antes_10_bien

# Apartado b) Probabilidad de contestar 5 mal antes de alcanzar 10 bien
prob_5_mal_antes_10_bien <- dnbinom(5, size = exitos, prob = p)
prob_5_mal_antes_10_bien

