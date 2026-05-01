# Tercer Ejercicio

#SE PERMITE INVESITGAR POR FUERA DE LOS MATERIALES DE SER NECESARIO
#AL FINALIZAR LA CLASE ENVIEN UNA COPIA POR GRUPO A emilio.leon@bue.edu.ar
# Si no han terminado la guía anterior seguir haciéndola.
#Sepan entender si faltan acentos en algunas palabras, tengo que cambiar el teclado entre dos idiomas para comentar y programar XD

##--------------

#Notas  - Preparación de datos y limpieza

install.packages("tidyverse") #facilita manejar datos
install.packages("jmv") #maneja frequencias y descripciones

#Extracción de variables
iris[, c("Species", "Petal.Width")] #permite visualizar solo la columna species y ancho de petalos
mtcars[, c("mpg", "cyl")] #permite visualizar solo la columna de millas y cilindrada

#para ver parcialmente lo que tengo
datacars <-mtcars[, c("mpg", "cyl")]
head(datacars)

#alternativamente con tidyverse
library(tidyverse)
select(iris, Species, Petal.Width) #por variable
select(iris, 5, 4) #por numero de columna

#o alternativamente para mtcars
library(tidyverse)
select(mtcars, mpg, cyl)

#Construir variables nuevas de las existentes
iris$Petal.Ratio <- iris$Petal.Length/iris$Petal.Width #divide las variables entre longitud y ancho y las guarda en Ratio
iris$Sepal.Ratio <- iris$Sepal.Length/iris$Sepal.Width #divide las variables entre longitud y ancho y las guarda en Ratio
iris #veo las nuevas variables en el dataset de R (si limpio variables del ambiente no las veo más)

#Visualizar estructura de datos primeras cinco variables. Tambien permite visualizar el tipo de dato. Esta limitado a la 5 columna o variable en los ejemplos.
str(mtcars[1:5])
str(iris[1:5])
str(AirPassengers[1:5])

#o visualizar una sola variable
str(mtcars$cyl)
#devuelve num [1:32] 6 6 4 6 8 6 8 4 4 6 ..., que implica, es una categoria numerica, con 32 observaciones.

#o para ver solo el tipo de variable
class(mtcars$cyl) #numérico
str(iris$Species) #factor de tres niveles

#nombres de variables
names(mtcars)

#las variables se pueden renombrar, requiere tidyverse

#renombrando variables
mtcars_esp <- mtcars %>% 
  rename('cilindrada' = 'cyl', 'caballoFuerza' = 'hp')
#verificamos
names(mtcars_esp)

#tambien con tidyverse puedo reducir un dataset, quitando variables:
library(tidyverse)
airquality_reducido <- airquality %>% select (-Month,-Day)
print(airquality_reducido)

#renombrando variables
mtcars_esp <- mtcars %>% 
  rename('cilindrada' = 'cyl', 'caballoFuerza' = 'hp')
#verificamos
names(mtcars_esp)

#puedo relacionar dos variables dentro de un dataset de esta manera
table(mtcars$cyl,mtcars$hp) #en este caso me indica la cantidad de vehiculos de determinada cilindrada que generan cierta cantidad de fuerza.

#si quisiera trabajar con las observaciones 5 y 7 de mtcars unicamente (con tidyverse)
mtcars_reducido <- mtcars %>% slice (57)
print(mtcars_reducido) 

#esto lo puedo manipular asi:
# rangos (5:7)
# remover (-2,-7)
#remover rango (-5:-7)

#cambiar datos individuales, aca cambio el valor de mtcars, columna 1, fila 3 (noten que el nombre de la observacion no lo toma para calcular donde cambia, esto tambien se puede hacer con los nombres)
mtcars_reducido[1,3] <- 1
mtcars_reducido

#Exploración de datasets. Si bien los ejemplos de esta sección estan sobre datasets integrados, es posible hacerlos sobre datasets en CSV.

#Para visualizar los datasets, dependiendo de que queremos ver, tenemos las siguientes opciones:

datasets::mtcars
print(mtcars)
mtcars

#Para ver resúmenes
?mtcars
summary(mtcars)

#Para explorar las dimensiones del dataset
# use dim() to get dimension of dataset
dim(mtcars) #datos planos
str(mtcars)

#Si lo quiero presentar mejor uso cat() para indicar que es, guardarlo como texto, 
cat("Dimension:",dim(mtcars))


#Para ver especificamente la cantidad de registros (filas):
nrow(mtcars)

#Para ver especificamente la cantidad de registros (columnas):
ncol(mtcars)

#para ver los nombres de variables (headers de columnas)
names(mtcars)

#Podemos ver, sin usar un vector, los detalles de una variable del dataset
print(mtcars$cyl)
#ó
mtcars$cyl

#adicionalmente podemos ordenar variables con sort()
sort(mtcars$cyl) #como esta en el dataset
sort(mtcars$cyl, decreasing=FALSE) #específicamente incremental
sort(mtcars$cyl, decreasing=TRUE) #ordenado decreciente

#Como recordatorio de guías anteriores - Como leer datos de un csv en un dataframe:
archivoleido = read.csv('/ruta/archivo.csv')

#IMPORTANTE: Puedo aplicar cualquier función estadística y matemática a los datos que traiga del csv o dataframe con el que trabaje. Ver funciones en guías previas.

#Puedo limitar las variables que leo desde un dataset (o csv), con subset():
autosV8 <- subset(mtcars, cyl == 8) # me trae todos los autos con 8 cilindros
print(autosV8)

#Esto es bastante útil para acceder a un grupo particular de datos.


#ahora para escribir la información en un nuevo CSV:

# Creando un dataframe
Mosqueteros <- data.frame (
  Nombre = c("Athos", "Porthos", "Aramis"),
  Edad = c(32, 34, 37),
  Ocupacion = c("Mosquetero", "Mosquetero", "Mosquetero"))

# generando el archivo desde el dataframe
write.csv(Mosqueteros, "mosqueteros.csv")

#alternativamente, generando un archivo desde el resumen de un dataset existente
datosautosV8 <- subset(mtcars, cyl == 8)
write.csv(datosautosV8, "AutosV8.csv")

#ó, en forma directa:
write.csv (subset(mtcars, cyl == 8),"AutosV8v2.csv")

#Esto es útil por dos motivos, permite generar reportes y salidas para usar en otros sistemas, y ademas permite generar un CSV para usar en otro proceso o proyecto. 

#Tambien se puede leer y escribir en formato excel, pero requerimos otra libreria. No se va a usar en esta guia pero si quieren verlo:
install.packages("xlsx")
library("xlsx")
#Leer, donde el sheet es la planilla de excel dentro del archivo
datasetnombre <- read.xlsx('/ruta/archivo.csv', sheetIndex = 1)
#Y para escribir: 
write.xlsx(datasetnombre, "archivo.xlsx")
#hay mas cosas que se pueden hacer, pero de momento dejemos excel por aca.

#para ver los nombres de filas
autos<- c(row.names(mtcars))
print(autos)
#alternativamente, si quisiera solo los que tienen 6 cilindros
autosV6<-row.names(mtcars[mtcars$cyl == 6,])
print(autosV6)

#Ejercicios - Limpieza y Conversion

#Ejercicio 1: Tomar el dataset airquality y traducir todas las variables al español desde R, volcar el nuevo dataset en un CSV.

data(airquality)
names(airquality)

airquality_esp <- airquality %>%
  rename(
    'ozono' = 'Ozone',
    'radiacionSolar' = 'Solar.R',
    'viento' = 'Wind',
    'temperatura' = 'Temp',
    'mes' = 'Month',
    'dia' = 'Day'
    )

names(airquality_esp)
write.csv(airquality_esp, "airquality_es.csv", row.names = FALSE)

#Ejercicio 2: Tomar el dataset de mtcars, crear un nuevo dataset que incluya al menos 4 relaciones nuevas. Traducir todos las variables al español y volcar en un csv.

mtcars_nuevo <- mtcars %>%
  rename(
    'consumo_millas_galon' = 'mpg',
    'cilindros' = 'cyl',
    'desplazamiento' = 'disp',
    'caballos_fuerza' = 'hp',
    'relacion_eje' = 'drat',
    'peso' = 'wt',
    'cuarto_milla' = 'qsec',
    'motor_tipo' = 'vs',
    'transmision' = 'am',
    'marchas' = 'gear',
    'carburadores' = 'carb'
  )

mtcars_nuevo$relacion_cf_cil <- mtcars_nuevo$caballos_fuerza / mtcars_nuevo$cilindros
mtcars_nuevo$relacion_cf_peso <- mtcars_nuevo$caballos_fuerza / mtcars_nuevo$peso
mtcars_nuevo$consumo_por_peso <- mtcars_nuevo$consumo_millas_galon / mtcars_nuevo$peso
mtcars_nuevo$potencia_por_desplazamiento <- mtcars_nuevo$caballos_fuerza / mtcars_nuevo$desplazamiento

write.csv(mtcars_nuevo, "mtcars_relaciones_es.csv", row.names = FALSE)

#Ejercicio 3: Tomando el dataset attenu indicar cual es la correlacion entre la distancia de la estación (dist) y la magnitud. guardar la nueva tabla como dataset. Hacer lo mismo para la aceleración (accel) y la magnitud y guardar la tabla.

data(attenu)
attenu_cor <- attenu

attenu_cor$relacion_dist_mag <- attenu$dist/attenu$mag
write.csv(attenu_cor, "attenu_cor.csv", row.names = FALSE)

attenu_cor$relacion_accel_mag <- attenu$accel / attenu$mag
write.csv(attenu_cor, "attenu_cor.csv", row.names = FALSE)

#Ejercicio 4: generar un nuevo dataset usando de base attenu, que contenga dentro del mismo dataset las relaciones del anterior, renombrar las variables para que sea mas facil de entender, y guardar en un CSV. 

attenu_rel <- attenu %>%
  rename(
    distancia_estacion = dist,
    aceleracion = accel,
    magnitud = mag
  )

attenu_rel$relacion_dist_mag <- attenu_rel$distancia_estacion/attenu_rel$magnitud
attenu_rel$relacion_accel_mag <- attenu_rel$aceleracion / attenu_rel$magnitud

write.csv(attenu_rel, "attenu_relaciones.csv", row.names = FALSE)

#Ejercicio 5:Generar un programa que explore el dataset attenu, que me indique min, max y promedio de cada uno de los valores numericos. Ademas para cada variable, que indique el tipo de variable que es.

#Solo nos salio con sapply.

attenu_num <- Filter(is.numeric, attenu)

attenu_summary_num <- data.frame(
  variable = names(attenu_num),
  tipo = sapply(attenu_num, class),
  minimo = sapply(attenu_num, min),
  maximo = sapply(attenu_num, max),
  promedio = sapply(attenu_num, mean)
)
print(attenu_summary_num)

#Ejercicio 6: Usando el dataset mtcars, reemplazar las columnas de mpg y wt, por sus equivalentes en medidas metricas y remover las versiones en medidas imperiales. Crear un nuevo dataset y guardarlo en un CSV.

mtcars_metric <- mtcars
mtcars_metric$km_por_litro <- mtcars_metric$mpg * 1.60934 / 3.78541
mtcars_metric$peso_kg <- mtcars_metric$wt * 453.59237
mtcars_metric <- mtcars_metric[, !names(mtcars_metric) %in% c("mpg", "wt")]
write.csv(mtcars_metric, "mtcars_metricas.csv", row.names = FALSE)

#Ejercicio 7: Descubrimos que el set mtcars tiene mal los datos de la cilindrada del valiant (deberian ser 8) y el consumo de la duster 360, (deberian ser 20). Corregirlo.

mtcars_corregido <- mtcars
mtcars_corregido["valiant", "cyl"] <- 8
mtcars_corregido["duster 360", "mpg"] <- 20

#Ejercicio 8 *(Investigar): en el set de MTCARS, nos invorman que todos los vehiculos v8 son en realidad v10, debemos corregir este error y guardar en un nuevo dataset en CSV.

mtcars_corregido_v10 <- mtcars
mtcars_corregido_v10$cyl[mtcars_corregido_v10$cyl == 8] <- 10
write.csv(mtcars_corregido_v10, "mtcars_v10.csv", row.names = FALSE)

#Ejercicios - Exploracion de Datasets
#

#Ejercicio 1: Crear una versión resumida de un dataset de MTCARS donde, el nuevo dataset incluya, el nombre de los vehiculos, la cilindrada, los caballos de fuerza y el peso, y si el motor es en V o lineal.

mtcars_resumido <- data.frame(
  vehiculo = row.names(mtcars),
  cilindrada = mtcars$disp,
  caballo_fuerza = mtcars$hp,
  peso = mtcars$wt,
  motor_tipo = ifelse(mtcars$vs == 0, "V", "Lineal")
)

#Ejercicio 2: volcar el dataset de MTCARS resumido en un nuevo archivo CSV.Tomar el archivo CSV y calcular para todos los vehiculos la relacion entre cilindrada y caballo de fuerza (HP/Cyl) y caballo de fuerza y peso (Wt/hp). Integrar esos datos con los anteriores y generar un nuevo CSV.

write.csv(mtcars_resumido, "mtcars_resumido.csv", row.names = FALSE)

mtcars_resumido <- read.csv("mtcars_resumido.csv")
mtcars_resumido$hp_por_cilindrada <- mtcars_resumido$caballo_fuerza / mtcars_resumido$cilindrada
mtcars_resumido$hp_por_peso <- mtcars_resumido$caballo_fuerza / mtcars_resumido$peso

write.csv(mtcars_resumido, "mtcars_resumido_con_relaciones.csv", row.names = FALSE)

#Ejercicio 3: Usando el nuevo dataset, cuantos y qué vehiculos tienen una relacion de fuerza (hp) y cilindrada (cyl) superior a 23 (o lo que es lo mismo, cuantos tienen cada cilindro produciendo mas de 23 hp). Volcar esos nuevos datos en un nuevo CSV.

#El ejecicio no devuelve nada ya que no hay ningun vehiculo con una relacion de fuerza y cilindrada superior a 23. Validamos a mano el mtcars_resumido_con_relaciones.csv por las dudas.

mtcars_resumido_con_relaciones <- read.csv("mtcars_resumido_con_relaciones.csv")
autos_hp_X_cil_23 <- mtcars_resumido_con_relaciones[mtcars_resumido_con_relaciones$hp_por_cilindrada > 23, ]
write.csv(autos_hp_X_cil_23, "mtcars_hp_X_cil_23.csv", row.names = FALSE)
print(nrow(autos_hp_X_cil_23))
print(autos_hp_X_cil_23$vehiculo)

#Ejercicio 4: Buscar en google los 10 partidos despues de que se uniera messi del Inter Miami. Registrar los oponentes, goles a favor, goles en contra, si se definio en penales, penales a favor, penales en contra. Crear un dataset con esa información. Volcarlo en un archivo CSV.

intermiami_despues10_messi <- data.frame(
  oponente = c(
    "Cruz Azul", "New York Red Bulls", "Orlando City", "Atlanta United",
    "Charlotte FC", "FC Dallas", "St. Louis City", "Columbus Crew",
    "D.C. United", "Nashville SC"
  ),
  goles_favor = c(2, 5, 3, 3, 6, 6, 4, 3, 2, 3),
  goles_contra = c(1, 0, 1, 0, 2, 0, 0, 2, 1, 1),
  penales_definicion = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
  penales_favor = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
  penales_contra = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
)
write.csv(intermiami_despues10_messi, "intermiami_despues10_messi.csv", row.names = FALSE)

#Ejercicio 5: Buscar en google los 10 partidos antes de que se una Messi del Inter Miami. Registrar los oponentes, goles a favor, goles en contra, si se definio en penales, penales a favor, penales en contra. Crear un dataset con esa información. Volcarlo en un archivo CSV (hacer el CSV primero y leerlo del programa, si bien resuelve esto, no se considera valido para este ejercicio, pero pueden usarlo como control si lo creen necesario).

intermiami_antes10_messi <- data.frame(
  oponente = c(
    "New York City", "FC Cincinnati", "Columbus Crew", "Atlanta United",
    "Charlotte FC", "Nashville SC", "D.C. United", "Toronto FC",
    "Orlando City", "St. Louis City"
  ),
  goles_favor = c(1, 1, 0, 1, 0, 1, 1, 2, 1, 0),
  goles_contra = c(1, 2, 2, 3, 1, 2, 2, 1, 1, 1),
  penales_definicion = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
  penales_favor = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0),
  penales_contra = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
)
write.csv(intermiami_antes10_messi, "intermiami_antes10_messi.csv", row.names = FALSE)

#Ejercicio 6: Usando los datos del ejercicio 4 y 5, comparar, la cantidad de partidos ganados antes de messi y después. calcular el total de goles a favor de cada set y compararlos. Comparar también los mínimos y los máximos. En cada comparación indicar el porcentaje en que el dato cambio.

intermiami_antes10_messi <- read.csv("intermiami_antes10_messi.csv")
intermiami_despues10_messi <- read.csv("intermiami_despues10_messi.csv")

intermiami_despues10_messi$ganado <- (
  intermiami_despues10_messi$goles_favor > intermiami_despues10_messi$goles_contra
) | (
  intermiami_despues10_messi$goles_favor == intermiami_despues10_messi$goles_contra &
  intermiami_despues10_messi$penales_definicion &
  intermiami_despues10_messi$penales_favor > intermiami_despues10_messi$penales_contra
)

intermiami_antes10_messi$ganado <- (
  intermiami_antes10_messi$goles_favor > intermiami_antes10_messi$goles_contra
) | (
  intermiami_antes10_messi$goles_favor == intermiami_antes10_messi$goles_contra &
  intermiami_antes10_messi$penales_definicion &
  intermiami_antes10_messi$penales_favor > intermiami_antes10_messi$penales_contra
)

ganados_despues <- sum(intermiami_despues10_messi$ganado)
ganados_antes <- sum(intermiami_antes10_messi$ganado)

goles_favor_despues <- sum(intermiami_despues10_messi$goles_favor)
goles_favor_antes <- sum(intermiami_antes10_messi$goles_favor)

goles_contra_despues <- sum(intermiami_despues10_messi$goles_contra)
goles_contra_antes <- sum(intermiami_antes10_messi$goles_contra)

min_goles_favor_despues <- min(intermiami_despues10_messi$goles_favor)
max_goles_favor_despues <- max(intermiami_despues10_messi$goles_favor)
min_goles_favor_antes <- min(intermiami_antes10_messi$goles_favor)
max_goles_favor_antes <- max(intermiami_antes10_messi$goles_favor)

porcentaje_cambio_ganados <- ifelse(ganados_antes == 0, 0, (ganados_despues - ganados_antes) / ganados_antes)
porcentaje_cambio_goles_favor <- ifelse(goles_favor_antes == 0, NA, (goles_favor_despues - goles_favor_antes) / goles_favor_antes)

#Esto el ejercicio no lo pide pero lo agregamos para facilitar la comparacion y el guardado de los resultados.
comparacion_intermiami <- data.frame(
  categoria = c(
    "partidos_ganados_antes", "partidos_ganados_despues",
    "goles_favor_antes", "goles_favor_despues",
    "min_goles_favor_antes", "max_goles_favor_antes",
    "min_goles_favor_despues", "max_goles_favor_despues",
    "porcentaje_cambio_ganados", "porcentaje_cambio_goles_favor"
  ),
  valor = c(
    ganados_antes, ganados_despues,
    goles_favor_antes, goles_favor_despues,
    min_goles_favor_antes, max_goles_favor_antes,
    min_goles_favor_despues, max_goles_favor_despues,
    porcentaje_cambio_ganados, porcentaje_cambio_goles_favor
  )
)
print(comparacion_intermiami)
write.csv(comparacion_intermiami, "intermiami_comparacion.csv", row.names = FALSE)

#Ejercicio 7: Si Messi se uniera a LA Galaxy, en que porcentaje hubiera impactado los ultimos cinco partidos. Indicar los oponentes, resultado real, goles a favor esperados y goles en contra esperados si messi hubiera jugado en ese equipo (esto se puede hacer matemáticamente de varias maneras, pero la mas directa es usando la variación porcentual que ya tenemos del inter miami y aplicarla en este caso, a nivel de programar, pensar bien cada paso, y que información necesito).

intermiami_comparacion <- read.csv("intermiami_comparacion.csv")

ultimos_cinco_galaxy <- data.frame(
  oponente = c("Los Angeles FC", "Seattle Sounders", "Portland Timbers", "Vancouver Whitecaps", "Houston Dynamo"),
  goles_favor = c(1, 2, 1, 0, 2),
  goles_contra = c(2, 1, 1, 2, 1)
)

#No se pide pero para guardar los datos como en el resto de ejercicios
write.csv(ultimos_cinco_galaxy, "galaxy_ultimos_cinco.csv", row.names = FALSE)

#Resultado real
ultimos_cinco_galaxy_ganados <- sum(
  ultimos_cinco_galaxy$goles_favor > ultimos_cinco_galaxy$goles_contra
)

#Ojo que el % esta colocado como factor de 0 a 1.
ultimos_cinco_galaxy_ganados_esperados <- ultimos_cinco_galaxy_ganados * (1 + intermiami_comparacion$valor[intermiami_comparacion$categoria == "porcentaje_cambio_ganados"])
ultimos_cinco_galaxy_goles_favor <- sum(ultimos_cinco_galaxy$goles_favor)
ultimos_cinco_galaxy_goles_contra <- sum(ultimos_cinco_galaxy$goles_contra)
ultimos_cinco_galaxy_goles_favor_esperados <- ultimos_cinco_galaxy_goles_favor * (1 + intermiami_comparacion$valor[intermiami_comparacion$categoria == "porcentaje_cambio_goles_favor"])


#Esto porque el % de cambio de goles en contra no fue calculado antes porque el ejercicio no lo pedia.
intermiami_antes <- read.csv("intermiami_antes10_messi.csv")
intermiami_despues <- read.csv("intermiami_despues10_messi.csv")

intermiami_antes_goles_contra <- sum(intermiami_antes$goles_contra)
intermiami_despues_goles_contra <- sum(intermiami_despues$goles_contra)


intermiami_porcentaje_cambio_goles_contra <- ifelse(intermiami_antes_goles_contra == 0, 0, (intermiami_despues_goles_contra - intermiami_antes_goles_contra) / intermiami_antes_goles_contra)

#Gaurdo el nuevo porcentaje de cambio------------------------
intermiami_comparacion <- rbind(
  intermiami_comparacion,
  data.frame(
    categoria = "porcentaje_cambio_goles_contra",
    valor = intermiami_porcentaje_cambio_goles_contra
  )
)

write.csv(intermiami_comparacion, "intermiami_comparacion_ampliada.csv", row.names = FALSE)
#----------------------------------------------------------

ultimos_cinco_galaxy_goles_contra_esperados <- ultimos_cinco_galaxy_goles_contra * (1 + intermiami_porcentaje_cambio_goles_contra)


#Pocentacjes da cambio del La Galaxy esperado
porcentaje_cambio_ganados <- ifelse(ultimos_cinco_galaxy_ganados == 0, 0, (ultimos_cinco_galaxy_ganados_esperados - ultimos_cinco_galaxy_ganados) / ultimos_cinco_galaxy_ganados)
porcentaje_cambio_goles_favor <- ifelse(ultimos_cinco_galaxy_goles_favor == 0, 0, (ultimos_cinco_galaxy_goles_favor_esperados - ultimos_cinco_galaxy_goles_favor) / ultimos_cinco_galaxy_goles_favor)
porcentaje_cambio_goles_contra <- ifelse(ultimos_cinco_galaxy_goles_contra == 0, 0, (ultimos_cinco_galaxy_goles_contra_esperados - ultimos_cinco_galaxy_goles_contra) / ultimos_cinco_galaxy_goles_contra)

galaxy_messi_impacto <- data.frame(
  categoria = c(
    "partidos_ganados_actuales",
    "partidos_ganados_esperados",
    "goles_favor_actuales",
    "goles_favor_esperados",
    "goles_contra_actuales",
    "goles_contra_esperados",
    "porcentaje_cambio_ganados",
    "porcentaje_cambio_goles_favor",
    "porcentaje_cambio_goles_contra"
  ),
  valor = c(
    ultimos_cinco_galaxy_ganados,
    ultimos_cinco_galaxy_ganados_esperados,
    ultimos_cinco_galaxy_goles_favor,
    ultimos_cinco_galaxy_goles_favor_esperados,
    ultimos_cinco_galaxy_goles_contra,
    ultimos_cinco_galaxy_goles_contra_esperados,
    porcentaje_cambio_ganados,
    porcentaje_cambio_goles_favor,
    porcentaje_cambio_goles_contra
  )
)

print(galaxy_messi_impacto)
write.csv(galaxy_messi_impacto, "galaxy_ultimos_cinco_messi_impacto_resumen.csv", row.names = FALSE)

#Ejercicio 8: Si messi jugara en el LA Galaxy, de los ultimos 5, cual hubiera tenido mayor cantidad de goles? y cual menor cantidad? <- UN MOMENTO, ES ESTO UNA PREDICCION BÁSICA??? XD

ultimos_cinco_galaxy <- read.csv("galaxy_ultimos_cinco.csv")
intermiami_comparacion_ampliada <- read.csv("intermiami_comparacion_ampliada.csv")

ultimos_cinco_galaxy_goles_favor_esperados <- ultimos_cinco_galaxy$goles_favor * (1 + intermiami_comparacion_ampliada$valor[intermiami_comparacion_ampliada$categoria == "porcentaje_cambio_goles_favor"])

which.max(ultimos_cinco_galaxy_goles_favor_esperados)
which.min(ultimos_cinco_galaxy_goles_favor_esperados)