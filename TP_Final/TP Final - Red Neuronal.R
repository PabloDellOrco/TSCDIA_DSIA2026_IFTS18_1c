###############################################################################
## TP FINAL - RED NEURONAL - AUSENTISMO LABORAL
## Materia: Desarrollo de Sistemas de IA - TSCDIA - IFTS18 - 2026 1C
## Alumno: Pablo Dell'Orco
##
## PROBLEMA REAL A RESOLVER:
## Cuando un empleado avisa que va a faltar, RRHH necesita decidir si
## buscara un reemplazo para cubrir el puesto. Este TP entrena una red
## neuronal que predice si la ausencia va a durar una jornada completa
## o mas (>= 8 hs) usando el perfil del empleado: edad, hijos,
## distancia al trabajo, carga laboral, habitos, etc.
##
###############################################################################

#Librerias
#install.packages("dplyr")
#install.packages("caTools")
#install.packages("neuralnet")
#install.packages("rpart")
#install.packages("rpart.plot")
#install.packages("caret")

library(dplyr)
library(caTools)
library(neuralnet)
library(rpart)
library(rpart.plot)
library(caret)

####################################
## 1. LECTURA Y EXPLORACION
####################################

ausencias <- read.csv("TP_Final/Absenteeism_at_work.csv", sep = ";")

head(ausencias)
str(ausencias)
summary(ausencias)


#Cuantos registros hay y cuantos empleados hay
count(ausencias)
print(paste("Empleados distintos:", length(unique(ausencias$ID))))

#Como se distribuyen las horas de ausencia
summary(ausencias$Absenteeism.time.in.hours)
table(ausencias$Absenteeism.time.in.hours)
hist(ausencias$Absenteeism.time.in.hours,
     main = "Distribucion de las horas de ausencia",
     xlab = "Horas de ausencia",
     ylab = "Cantidad de registros",
     col = "lightblue")

#################################################
## 2. DATA WRANGLING
#################################################

#Renombramos las columnas al espaniol para una lectura mas sencilla
ausencias_limpio <- ausencias %>%
  rename(id = ID,
         razon_ausencia = Reason.for.absence,
         mes = Month.of.absence,
         dia_semana = Day.of.the.week,
         estacion = Seasons,
         gasto_transporte = Transportation.expense,
         distancia_al_trabajo = Distance.from.Residence.to.Work,
         antiguedad = Service.time,
         edad = Age,
         carga_diaria = Work.load.Average.day,
         cumplimiento_metas = Hit.target,
         falta_disciplinaria = Disciplinary.failure,
         educacion = Education,
         hijos = Son,
         bebedor_social = Social.drinker,
         fumador_social = Social.smoker,
         mascotas = Pet,
         peso = Weight,
         altura = Height,
         imc = Body.mass.index,
         horas_ausencia = Absenteeism.time.in.hours)

str(ausencias_limpio)

#El dataset no tiene filas incompletas
count(ausencias_limpio)
count(ausencias_limpio %>% filter(complete.cases(.)))

#Inspeccionando el dataset veo que hay registros con 0 horas de ausencia
count(ausencias_limpio %>% filter(horas_ausencia == 0))

#Un examen más a fondo se determino que no son ausencias reales. Son faltas disciplinarias!
#Por lo menos la mayoria. De las 4 fatas restantes puedo suponer que son dias "solicitados especiales" u errores de carga.
count(ausencias_limpio, falta_disciplinaria, horas_ausencia == 0)


#Por eso filtramos los datos para quitar todos  estos valores.
ausencias_limpio <- ausencias_limpio %>%
  filter(horas_ausencia > 0)

count(ausencias_limpio)

#Creo la variable objetivo "falta_jornada":
#SI, la ausencia dura la jornada laboral completa o mas (8 horas o mas),
#hay que convocar un reemplazo, si NO, es una demora de unas horas.
ausencias_limpio <- ausencias_limpio %>%
  mutate(falta_jornada = ifelse(horas_ausencia >= 8, "Si", "No"))

ausencias_limpio$falta_jornada <- factor(ausencias_limpio$falta_jornada)

str(ausencias_limpio$falta_jornada)

#################################################
## 3. ANALISIS EXPLORATORIO
#################################################

#Balance de la clase objetivo: 39% de las ausencias son de
#jornada completa. La clase esta mucho mas balanceada que en el TP de
#arboles (85/15).
count(ausencias_limpio, falta_jornada)
prop.table(table(ausencias_limpio$falta_jornada))

tabla_falta <- table(ausencias_limpio$falta_jornada)
porcentajes <- round(100 * tabla_falta / sum(tabla_falta), 1)
etiquetas_torta <- paste0(names(tabla_falta), " (", porcentajes, "%)")
pie(tabla_falta,
    labels = etiquetas_torta,
    main = "Ausencias de jornada completa (8 hs o mas)",
    col = c("lightgreen", "salmon"))

#¿Qué día de la semana concentra más ausencias?
dias <- c("lunes", "martes", "miercoles", "jueves", "viernes")
dias_ausencias <- factor(dias[ausencias_limpio$dia_semana - 1], levels = dias)
barplot(table(dias_ausencias),
        main = "Ausencias por dia de la semana",
        xlab = "Dia",
        ylab = "Cantidad de ausencias",
        col = "lightblue")
#El lunes es el dia con mas ausencias (154), el jueves el que menos (118).

#¿Cuales son las 5 razones de ausencia mas frecuentes?
ausencias_limpio %>%
  count(razon_ausencia) %>%
  slice_max(n, n = 5)
#Las 5 razones mas frecuentes:
#1 - consulta medica (23),
#2 - consulta odontologica (28)
#3 - fisioterapia (27),
#4 - enfermedades musculoesqueleticas (13 ICD)
#5 - lesiones (19 ICD).

#Diferencias de perfil entre ausencias cortas y de jornada completa
ausencias_limpio %>%
  group_by(falta_jornada) %>%
  summarize(promedio_edad = mean(edad),
            promedio_hijos = mean(hijos),
            promedio_distancia = mean(distancia_al_trabajo),
            promedio_antiguedad = mean(antiguedad),
            promedio_carga = mean(carga_diaria))

#Proporcion de jornada completa segun si el empleado es bebedor social
ausencias_limpio %>%
  count(bebedor_social, falta_jornada)

#Los 5 registros con mas horas de ausencia
ausencias_limpio %>%
  slice_max(horas_ausencia, n = 5) %>%
  select(id, razon_ausencia, edad, hijos, distancia_al_trabajo, horas_ausencia)

#Graficos comparativos
boxplot(distancia_al_trabajo ~ falta_jornada,
        data = ausencias_limpio,
        main = "Distancia al trabajo segun tipo de ausencia",
        xlab = "Falta la jornada completa",
        ylab = "Distancia (km)",
        col = c("lightgreen", "salmon"))

boxplot(edad ~ falta_jornada,
        data = ausencias_limpio,
        main = "Edad segun tipo de ausencia",
        xlab = "Falta la jornada completa",
        ylab = "Edad",
        col = c("lightgreen", "salmon"))

#################################################
## 4. PREPARACION DE LOS DATOS PARA LA RED
#################################################

#La red neuronal le cuesta converger si las variables estan en escalas
#muy distintas (leccion de music.csv en P06, que mezclaba tempo ~120
#con mfcc ~0.1 y no lograba una prediccion consistente).
#
#DECISION DE ESCALADO: Probe dividir solo las tres variables
#mas grandes (gasto_transporte, carga_diaria y cumplimiento_metas), pero
#la red no convergia dentro del limite de pasos de neuralnet. Así que lleve
#TODAS las variables continuas a una escala chica (entre 0 y 6 aprox.)
#
#Las variables que ya son chicas (hijos, mascotas, educacion, bebedor y
#fumador) quedan como estan.
ausencias_modelo <- ausencias_limpio %>%
  mutate(edad_decadas = edad / 10,
         distancia_decenas = distancia_al_trabajo / 10,
         antiguedad_decadas = antiguedad / 10,
         imc_decenas = imc / 10,
         gasto_transporte_cientos = gasto_transporte / 100,
         carga_diaria_cientos = carga_diaria / 100,
         cumplimiento_prop = cumplimiento_metas / 100)

#PODAR COLUMNAS:Quito las columnas del modelo que no aportan:
#- horas_ausencia: es el objetivo que fue transformado a falta_jornada
#- id: identifica al empleado, no es un atributo
#- razon_ausencia, mes, dia_semana, estacion: son codigos sin orden
#  (nominales); tratarlos como numeros "enganiaria" a la red
#- falta_disciplinaria: tras el filtro quedo constante en 0, no aporta
#- peso y altura: ya estan resumidos en el imc
ausencias_modelo <- ausencias_modelo %>%
  select(falta_jornada, edad_decadas, hijos, mascotas, educacion,
         distancia_decenas, antiguedad_decadas, gasto_transporte_cientos,
         carga_diaria_cientos, cumplimiento_prop, imc_decenas,
         bebedor_social, fumador_social)

str(ausencias_modelo)
summary(ausencias_modelo)

##########################################
## 5. PARTICION ENTRENAMIENTO / PRUEBA
##########################################

#Fijamos la semilla.
set.seed(42)

#Creo las particiones de entrenamiento y prueba (75% / 25%).
ausencias_particion <- sample.split(Y = ausencias_modelo$falta_jornada, SplitRatio = 0.75)
ausencias_entrenamiento <- subset(x = ausencias_modelo, ausencias_particion == TRUE)
ausencias_prueba <- subset(x = ausencias_modelo, ausencias_particion == FALSE)

count(ausencias_entrenamiento)
count(ausencias_prueba)

#####################
##"EL MODELO TONTO"##
#####################
#El set de prueba tiene 174 ausencias: 106 cortas y 68 de jornada
#completa. Un modelo que diga siempre "No" (la clase mayoritaria)
#acierta el 60,9%. Esa es la vara minima que cualquier modelo tiene
#que superar, y ademas no detectaria ninguna jornada completa.
prop.table(table(ausencias_prueba$falta_jornada))

#########################################
## 6. RED NEURONAL COMPLETA
#########################################


#NOTA: con hidden = c(3, 2) logre qe convergiera.
set.seed(42)
red.neuronal.completa <- neuralnet(as.numeric(falta_jornada) ~ edad_decadas +
                          hijos + mascotas + educacion + distancia_decenas +
                          antiguedad_decadas + gasto_transporte_cientos +
                          carga_diaria_cientos + cumplimiento_prop +
                          imc_decenas + bebedor_social + fumador_social,
                          ausencias_entrenamiento, hidden = c(3, 2))


plot(red.neuronal.completa, rep = "best")

#Viendo el impacto de cada variable en la red:
par(mfrow = c(2, 2))
gwplot(red.neuronal.completa, selected.covariate = "edad_decadas")
gwplot(red.neuronal.completa, selected.covariate = "distancia_decenas")
gwplot(red.neuronal.completa, selected.covariate = "hijos")
gwplot(red.neuronal.completa, selected.covariate = "carga_diaria_cientos")
par(mfrow = c(1, 1))

#########################################
## 7. EVALUACION DE LA RED COMPLETA
#########################################

completa_output <- neuralnet::compute(red.neuronal.completa,
                   ausencias_prueba[ , c("edad_decadas", "hijos", "mascotas",
                   "educacion", "distancia_decenas", "antiguedad_decadas",
                   "gasto_transporte_cientos", "carga_diaria_cientos",
                   "cumplimiento_prop", "imc_decenas", "bebedor_social",
                   "fumador_social")])

#Comparacion entre lo real y lo que predijo la red.
completa_resultado <- data.frame(
  Real = ausencias_prueba$falta_jornada,
  Prediccion = levels(ausencias_modelo$falta_jornada)[round(completa_output$net.result)])

head(completa_resultado)

completa_tabla <- table(completa_resultado$Real, completa_resultado$Prediccion)
print(completa_tabla)

#Precision de la red: aciertos sobre total (conteo por condicion, P02)
completa_precision <- sum(completa_resultado$Real == completa_resultado$Prediccion) / nrow(completa_resultado)

print(paste("Precision de la red completa:", round(100 * completa_precision, 1), "%"))

#RESULTADO: precision 66,1% (supera al modelo tonto de 60,9%) y detecta
#39 de las 68 jornadas completas del set de prueba (el tonto detecta 0),
#a costa de 30 falsas alarmas.

#################################
## 8. AJUSTE DE HIPERPARAMETROS
#################################

#Probe configuraciones mas chica y mas grandes,
# evaluando siempre sobre la misma particion para que la
#comparacion sea justa.
#
#(c(5, 3), c(4, 2) y c(8, 4))
#
#No logre convergencia dentro del limite de pasos.
#Probando con una sola capa oculta, logre convergencia con c(3) y c(5).
#Por eso la comparacion queda entre c(3) chica, c(3, 2) base y c(5) grande.
#

#Configuracion C: red chica, una sola capa oculta de 3 neuronas.
set.seed(42)
red.neuronal.chica <- neuralnet(as.numeric(falta_jornada) ~ edad_decadas +
                       hijos + mascotas + educacion + distancia_decenas +
                       antiguedad_decadas + gasto_transporte_cientos +
                       carga_diaria_cientos + cumplimiento_prop +
                       imc_decenas + bebedor_social + fumador_social,
                       ausencias_entrenamiento, hidden = c(3))

plot(red.neuronal.chica, rep = "best")

chica_output <- neuralnet::compute(red.neuronal.chica,
                ausencias_prueba[ , c("edad_decadas", "hijos", "mascotas",
                "educacion", "distancia_decenas", "antiguedad_decadas",
                "gasto_transporte_cientos", "carga_diaria_cientos",
                "cumplimiento_prop", "imc_decenas", "bebedor_social",
                "fumador_social")])

chica_resultado <- data.frame(
  Real = ausencias_prueba$falta_jornada,
  Prediccion = levels(ausencias_modelo$falta_jornada)[round(chica_output$net.result)])

chica_tabla <- table(chica_resultado$Real, chica_resultado$Prediccion)
print(chica_tabla)

chica_precision <- sum(chica_resultado$Real == chica_resultado$Prediccion) / nrow(chica_resultado)
print(paste("Precision de la red chica:", round(100 * chica_precision, 1), "%"))

#RESULTADO config C: precision 64,4%, detecta solo 21 de 68 jornadas.
#Al ser tan simple, la red tiende a predecir "No" demasiado seguido.

#Configuracion G: red grande, una capa oculta de 5 neuronas.
set.seed(42)
red.neuronal.grande <- neuralnet(as.numeric(falta_jornada) ~ edad_decadas +
                        hijos + mascotas + educacion + distancia_decenas +
                        antiguedad_decadas + gasto_transporte_cientos +
                        carga_diaria_cientos + cumplimiento_prop +
                        imc_decenas + bebedor_social + fumador_social,
                        ausencias_entrenamiento, hidden = c(5))

plot(red.neuronal.grande, rep = "best")

grande_output <- neuralnet::compute(red.neuronal.grande,
                 ausencias_prueba[ , c("edad_decadas", "hijos", "mascotas",
                 "educacion", "distancia_decenas", "antiguedad_decadas",
                 "gasto_transporte_cientos", "carga_diaria_cientos",
                 "cumplimiento_prop", "imc_decenas", "bebedor_social",
                 "fumador_social")])

grande_resultado <- data.frame(
  Real = ausencias_prueba$falta_jornada,
  Prediccion = levels(ausencias_modelo$falta_jornada)[round(grande_output$net.result)])

grande_tabla <- table(grande_resultado$Real, grande_resultado$Prediccion)
print(grande_tabla)

grande_precision <- sum(grande_resultado$Real == grande_resultado$Prediccion) / nrow(grande_resultado)
print(paste("Precision de la red grande:", round(100 * grande_precision, 1), "%"))

#RESULTADO config G: precision 69,0%, la mejor del TP, con 30 de 68
#jornadas detectadas y solo 16 falsas alarmas. Mas neuronas en una sola
#capa aprendieron mejor que las dos capas de la red base.



#####################################
## 11. COMPARATIVA Y REFLEXION FINAL
#####################################

#Set de prueba: 174 ausencias (106 cortas y 68 de jornada completa).
#
# Modelo                       | Precision | Jornadas detectadas (de 68) | Falsas alarmas
# -----------------------------|-----------|-----------------------------|---------------
# Modelo tonto (siempre No)    |  60,9%    |   0                         |   0
# Red completa c(3,2)          |  66,1%    |  39                         |  30
# Red chica c(3)               |  64,4%    |  21                         |  15
# Red grande c(5)              |  69,0%    |  30                         |  16

#
#REFLEXION FINAL:
#
#1. TODAS las redes superan al modelo tonto (60,9%): el perfil del
#   empleado aporta informacion real para anticipar la duracion de la
#   ausencia, aun sin conocer el motivo.
#
#2. QUE RED ELEGIR depende del costo de cada error para RRHH:
#   - La red grande c(5) tiene la mejor precision del TP (69,0%) con
#     pocas falsas alarmas (16).
#   - La red completa c(3,2) detecta mas jornadas completas (39 de 68)
#     pero con 30 falsas alarmas.
#   Si el costo de un puesto sin cubrir es mayor que el de convocar un
#   reemplazo de mas, conviene la red completa; si no, la grande.
#
#6. APRENDIZAJE CENTRAL SOBRE REDES: la convergencia es fragil. Lo que
#   hizo funcionar la red no fue agrandarla sino preparar los datos:
#   llevar todas las variables continuas a la misma escala chica y usar
#   pocas neuronas. Con las variables sin escalar (o con redes grandes
#   tipo c(5,3)) neuralnet no converge, igual que le paso al grupo en
#   P06 con music.csv.
#
#7. LIMITACIONES:
#   - Los 696 registros provienen de solo 36 empleados: Como los registros de una
#     misma persona caen en el entrenamiento, por mas que se alla quitado el ID,
#     la red "aprende" es a reconocer empleados, no patrones generales.
#     
#   - Los datos son de una sola empresa de courier de Brasil (2007 a
#     2010): no se pueden generalizar a otros contextos.
#
#   - El umbral de 8 horas es razonable (una jornada laboral) pero
#     arbitrario; con otro umbral los resultados cambian.
#
#   - Con precisiones del 66-69%, el modelo sirve como alerta temprana
#     para RRHH, no para reemplazar el criterio humano.
