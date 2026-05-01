# Segundo Ejercicio

#SE PERMITE INVESITGAR POR FUERA DE LOS MATERIALES DE SER NECESARIO
#AL FINALIZAR LA CLASE ENVIEN UNA COPIA POR GRUPO A emilio.leon@bue.edu.ar

# Los ejercicios avanzados tomense el tiempo para hacerlos e investigarlos, pero mas importante, trabajen JUNTOS o Colaborativamente, esto no significa al mismo tiempo. 

#Notas

#En esta guía vamos a ver ciclos de control.
# IF e IF ELSE
#IF permite evaluar una condición, y retornar una acción:
varx <- 2
if (varx > 1) print("El numero es mayor a 1")

#if else permite evaluar una condición y retornar una acción por el verdadero y otra por el falso
varx1 <- 1
if (varx1 > 1) print("El numero es mayor a 1") else print ("El numero no es mayor a 1")
if (varx1 > 1) print("El numero es mayor a 1") else print ("El numero no es mayor a 1")


#Un ejemolo de uso de ifelse:

x <- 1:10
ifelse(x %% 5 == 0, "XXX", as.character(x))
ifelse(x %% 2 == 0, "Par", "Inpar")


#Recordar si quiero evaluar mas de una condición debo usar operadores logicos, por ejemplo 
# && - Equivalente al operador logico "Y" (Ambas condiciones deben ser verdaderas)
# ||	- Al menos una condición debe ser vedadera para que retorne "True"
# !	Negación lógica, retorna verdadero si la condición es falsa y viceversa. 
  

#Uso de Switch, para evaluar varias condiciones

cantRuedas <- function(x) {
  switch(x,
         Automotor = 4,
         Camion = 6,
         Monociclo = 1,
         Moto = 2,
         stop("Vehiculo no identificado")
  )
}
cantRuedas ("Automotor")
cantRuedas ("Camion")

#Ciclo FOR, me permite que mientras una condición sea verdadera, una acción se ejecute.

for (i in 1:3) {
  print(i)
}

##Uso de Next o Break. Permite saltar al siguiente o romper el ciclo:

for (i in 1:10) {
  if (i < 3) 
    next
  
  print(i)
  
  if (i >= 5)
    break
}

#Ciclo While: el ciclo corre una accion mientras una condicion es verdadera

z <- 1
while(z > 0.1){
  z <- runif(1)
  print(z)
}

#Otro ejemplo:
x = 1
while(x <= 5){
  print(x)
  x = x + 1
}

##Como leer datos de un csv en un dataframe:
archivoleido = read.csv('/ruta/archivo.csv')

##donde la ruta es la ruta del archivo en el sistema local

##si necesito especificar el separador:
archivoleido = read.csv('/ruta/archivo.csv',sep=',')

##Usando el dataset titanic provisto, y donde lo tengo yo localmente
icebergOuch = read.csv('/Users/ealej/OneDrive/Escritorio/R for IFTS/titanic.csv')
print(icebergOuch)

# EJERCICIOS iniciales 

#Ejercicio 1: Crear un programa que guarde 10 números al azar del uno al 50, los sume, y verifique que: Si la suma es menor a 50, Si la suma es mayor a 50 pero menor a 350, y si la suma es mayor a 350.

numeros <- sample(1:50, 10, replace=TRUE)
suma <- sum(numeros)
print(suma)
if (suma < 50) {
  print("La suma es menor a 50")
} else if (suma >= 50 & suma < 350) {
  print("La suma es mayor a 50 pero menor a 350")
} else {
  print("La suma es mayor a 350")
}

#Ejercicio 2: Usando mtcars indicar cuantos vehículos de 6 cilindros hay en el listado.

cilindros6 <- sum(mtcars$cyl == 6)
print(cilindros6)

#Ejercicio 3: Crear un programa que identifique la cantidad de pétalos de una flor ingresando la cantidad de pétalos en el programa. (A modo de prueba, usar 6, margarita, 10 girasol, 7 petunia)

switch(petalos,
         Margarita = 6,
         Girasol = 10,
         Petunia = 7,
         stop("Flor no identificada")
  )

print(petalos)

#Ejercicio 4: Usando mtcars, indicar cuantos vehículos tienen cilindrada impar en el listado. 

sum_cilindros_impar <- sum(mtcars$cyl %% 2 != 0)
print(sum_cilindros_impar)

#Ejercicio 5: que esta haciendo el siguiente código?
xs <- c(1, 2, 3)
for (x in xs) {
  xs <- c(xs, x * 2)
}
xs

# Respuesta: El código crea un vector inicial xs = c(1,2,3). Luego crea un loop de tipo "for, que usa al vector como la secuenciador y añade x*2 al vector xs en cada iteracion. Como xs se "agranda" con cada iteracion, el vector crece, y el loop continua indefinidamente. Es un ejemplo que muestra dos cosas:
#1- como el loop modifica la estructura sobre la que itera
#2- Como un loop puede ser infinito si no se controla adecuadamente la condición de terminación.


#Ejercicio 6: escribir un programa que genere numeros del 1 al 7 usando for, e indicar el cuadrado de cada numero. 

for (i in 1:7) {
  print(i^2)
}

##Ejercicio 7: Escribir un programa que simule el lanzamiento de una moneta 10 veces, indicando en cada lanzamiento si es cara o seca en un vector generado previamente.

lances <- sample(c("cara", "seca"), 10, replace=TRUE)
print(lances)


# Ejercicios avanzados: 

#Instalar

install.packages("tidyverse")
install.packages("knitr")

#Si quieren ver detalles de tidyverse: https://www.tidyverse.org/packages/
#detalles de knitr: https://www.r-project.org/nosvn/pandoc/knitr.html (deberia estar por defecto)

# Usar
library(tidyverse)
library(knitr)

##Ejercicio 1: Usar dataset titanic provisto. Se estima que el titanic tenia 2224 pasajeros y tripulación a bordo. Usando el CSV provisto, indicar, de cuantas personas tenemos información, cuantos sobrevivieron, y cuantos no. Cual es la tasa de supervivencia de acuerdo a este dataset?

titanic <- read.csv("Titanic.csv")
total_personas <- nrow(titanic)
sobrevivieron <- sum(titanic$Survived == 1)
no_sobrevivieron <- sum(titanic$Survived == 0)
tasa_supervivencia <- sobrevivieron / total_personas
print(total_personas)
print(sobrevivieron)
print(no_sobrevivieron)
print(tasa_supervivencia)

##Ejercicio 2: Usar el dataset Titanic integrado (dataset::Titanic), verificar cuantas personas tenemos en esta versión, cuantas sobrevivieron y cuantos no. Y cual es la tasa de supervivencia.

data(Titanic)
total_titanic <- sum(Titanic)
sobrevivieron_titanic <- sum(Titanic[, , , "Yes"])
no_sobrevivieron_titanic <- sum(Titanic[, , , "No"])
tasa_titanic <- sobrevivieron_titanic / total_titanic
print(total_titanic)
print(sobrevivieron_titanic)
print(no_sobrevivieron_titanic)
print(tasa_titanic)

##Ejercicio 3: Calcular la diferencia entre cada punto de ambos datasets.

diferencia_total <- total_personas - total_titanic
diferencia_sobrevivieron <- sobrevivieron - sobrevivieron_titanic
diferencia_no_sobrevivieron <- no_sobrevivieron - no_sobrevivieron_titanic
diferencia_tasa <- tasa_supervivencia - tasa_titanic
print(diferencia_total)
print(diferencia_sobrevivieron)
print(diferencia_no_sobrevivieron)
print(diferencia_tasa)


