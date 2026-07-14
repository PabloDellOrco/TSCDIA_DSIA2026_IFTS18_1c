########################################################################
## TP FINAL - ARBOL DE CLASIFICACION - RENDIMIENTO ESTUDIANTIL
## Materia: Desarrollo de Sistemas de IA - TSCDIA - IFTS18 - 2026 1C
## Alumno: Pablo Dell'Orco
##
## PROBLEMA REAL A RESOLVER:
## Predecir si un alumno va a aprobar la materia (nota final G3 >= 10)
## usando solo sus habitos, contexto familiar, asistencia y vida social.
##
## NOTA:
## NO se utilizanlas notas parciales (G1, G2)
##
## DATASET (real, no integrado a R):
## Student Performance - UCI Machine Learning Repository
## 649 alumnos reales del curso de Portugues de 2 escuelas secundarias
## de Portugal (anio lectivo 2005-2006), recolectados con encuestas y
## registros escolares.
## Cita: Cortez, P. (2008). Student Performance. UCI ML Repository.
## Paper: P. Cortez y A. Silva, "Using Data Mining to Predict Secondary
## School Student Performance", 2008.
## Archivo: student-por.csv (separado por punto y coma)
###############################################################################

#Librerias
#install.packages("dplyr")
#install.packages("caTools")
#install.packages("rpart")
#install.packages("rpart.plot")
#install.packages("caret")

library(dplyr)
library(caTools)
library(rpart)
library(rpart.plot)
library(caret)

####################################
## 1. LECTURA Y EXPLORACION
####################################

estudiantes <- read.csv("TP_Final/student-por.csv", sep = ";")

head(estudiantes)
str(estudiantes)
summary(estudiantes)

#Cuantos alumnos hay por escuela y por sexo
count(estudiantes, school)
count(estudiantes, sex)

#Como se distribuye la nota final G3 (va de 0 a 20)
summary(estudiantes$G3)
hist(estudiantes$G3,
  main = "Distribucion de la nota final (G3)",
  xlab = "Nota final (0 a 20)",
  ylab = "Cantidad de alumnos",
  col = "lightblue"
)

#################################################
## 2. DATA WRANGLING Y ANALISIS EXPLORATORIO
#################################################

#Buscamos valores vacios ("") o faltantes antes de modelar.
estudiantes_limpio <- estudiantes %>%
  filter(school != "", sex != "", address != "", higher != "")

#Comparo la cantidad de filas antes y despues del filtro:
#si dan igual es porque este dataset no tiene valores vacios.
count(estudiantes)
count(estudiantes_limpio)


#Creo la variable objetivo "aprobado".
#En Portugal se aprueba con nota final G3 >= 10 (escala de 0 a 20).
#Despues sacamos G1, G2 y G3 con -select: si las dejamos,
#el arbol "haria trampa" prediciendo la nota con la propia nota, y el
#modelo no serviria para detectar alumnos en riesgo de forma temprana.
estudiantes_limpio <- estudiantes_limpio %>%
  mutate(aprobado = ifelse(G3 >= 10, "Si", "No")) %>%
  select(-G1, -G2, -G3)

#Convierto a factor todas las variables no numericas.
estudiantes_limpio$aprobado <- factor(estudiantes_limpio$aprobado)
estudiantes_limpio$school <- factor(estudiantes_limpio$school)
estudiantes_limpio$sex <- factor(estudiantes_limpio$sex)
estudiantes_limpio$address <- factor(estudiantes_limpio$address)
estudiantes_limpio$famsize <- factor(estudiantes_limpio$famsize)
estudiantes_limpio$Pstatus <- factor(estudiantes_limpio$Pstatus)
estudiantes_limpio$Mjob <- factor(estudiantes_limpio$Mjob)
estudiantes_limpio$Fjob <- factor(estudiantes_limpio$Fjob)
estudiantes_limpio$reason <- factor(estudiantes_limpio$reason)
estudiantes_limpio$guardian <- factor(estudiantes_limpio$guardian)
estudiantes_limpio$schoolsup <- factor(estudiantes_limpio$schoolsup)
estudiantes_limpio$famsup <- factor(estudiantes_limpio$famsup)
estudiantes_limpio$paid <- factor(estudiantes_limpio$paid)
estudiantes_limpio$activities <- factor(estudiantes_limpio$activities)
estudiantes_limpio$nursery <- factor(estudiantes_limpio$nursery)
estudiantes_limpio$higher <- factor(estudiantes_limpio$higher)
estudiantes_limpio$internet <- factor(estudiantes_limpio$internet)
estudiantes_limpio$romantic <- factor(estudiantes_limpio$romantic)

str(estudiantes_limpio)

#Como quedo repartida la clase objetivo
count(estudiantes_limpio, aprobado)
prop.table(table(estudiantes_limpio$aprobado))
tabla_aprobado <- table(estudiantes_limpio$aprobado)
porcentajes <- round(100 * tabla_aprobado / sum(tabla_aprobado), 1)
etiquetas <- paste0(names(tabla_aprobado), " (", porcentajes, "%)")
pie(tabla_aprobado,
    labels = etiquetas,
    main = "Alumnos aprobados y desaprobados",
    col = c("salmon", "lightgreen"))

#Diferencias entre aprobados y desaprobados
estudiantes_limpio %>%
  group_by(aprobado) %>%
  summarize(promedio_ausencias = mean(absences),
            promedio_horas_estudio = mean(studytime),
            promedio_materias_desaprobadas = mean(failures),
            promedio_salidas = mean(goout))

#Tasa de aprobacion segun si quiere seguir estudios superiores
estudiantes_limpio %>%
  count(higher, aprobado)

#Los 5 alumnos con mas ausencias
estudiantes_limpio %>%
  slice_max(absences, n = 5) %>%
  select(school, sex, age, studytime, failures, absences, aprobado)

#Graficos comparativos
boxplot(absences ~ aprobado,
        data = estudiantes_limpio,
        main = "Ausencias segun aprobacion",
        xlab = "Aprobado",
        ylab = "Cantidad de ausencias",
        col = c("salmon", "lightgreen"))

boxplot(studytime ~ aprobado,
        data = estudiantes_limpio,
        main = "Horas de estudio semanales segun aprobacion",
        xlab = "Aprobado",
        ylab = "Horas de estudio (escala 1 a 4)",
        col = c("salmon", "lightgreen"))

##########################################
## 3. PARTICION ENTRENAMIENTO / PRUEBA
############################################

#Fijamos la semilla para que la particion sea reproducible.
set.seed(42)

#75% para entrenar y 25% para probar.
estudiantes_particion <- sample.split(Y = estudiantes_limpio$aprobado, SplitRatio = 0.75)
estudiantes_entrenamiento <- subset(x = estudiantes_limpio, estudiantes_particion == TRUE)
estudiantes_prueba <- subset(x = estudiantes_limpio, estudiantes_particion == FALSE)

count(estudiantes_entrenamiento)
count(estudiantes_prueba)

#########################################
## 4. ARBOL DE CLASIFICACION COMPLETO
##########################################

#Arbol con todas las variables disponibles
estudiantes_arbol <- rpart(aprobado ~ ., data = estudiantes_entrenamiento, method = "class")

rpart.plot(estudiantes_arbol)

#Importancia de las variables segun el arbol
varImp(estudiantes_arbol) %>%
  arrange(desc(Overall))

#########################################
## 5. EVALUACION DEL ARBOL COMPLETO
#########################################

estudiantes_prediccion <- predict(estudiantes_arbol, newdata = estudiantes_prueba, type = "class")

#####################
##"EL MODELO TONTO"##
#####################
#El dataset tiene un desbalance en la proporcion de aprobados (84,6% aprueba y 15,4% desaprueba).
#Por eso un modelo "tonto"que diga siempre "Si" ya acierta ese porcentaje.
prop.table(table(estudiantes_prueba$aprobado))
confusionMatrix(estudiantes_prueba$aprobado, estudiantes_prediccion)


#Para saber si el arbol aporta valor de verdad, no hay que ver el Accuracy,
#si no comaprar el numero de cuantos desaprobados reales logro detectar.
#
#Este arbol detecto 5 de los 25 desaprobados reales del set de prueba.
# (el modelo tonto detecta 0).

#################################
## 6. AJUSTE DE HIPERPARAMETROS
###################################

#Configuracion S: arbol mas simple (podado), para evitar overfitting.
# y con un maxdepth bajo, es decir, con menos niveles de profundidad.
estudiantes_arbol_simple <- rpart(aprobado ~ .,
                                  data = estudiantes_entrenamiento,
                                  method = "class",
                                  control = rpart.control(minsplit = 20, #menos ramas
                                                          minbucket = 7, #hojas grandes
                                                          maxdepth = 3))

rpart.plot(estudiantes_arbol_simple)

estudiantes_prediccion_simple <- predict(estudiantes_arbol_simple,
                                         newdata = estudiantes_prueba,
                                         type = "class")

confusionMatrix(estudiantes_prueba$aprobado, estudiantes_prediccion_simple)

#RESULTADO config S: El accuracy baja un poco (82,7%), pero detecta 9 de los 25 desaprobados.
#Al ser mas simple, el arbol tiende a predecir "No" mas seguido.


#Configuracion F: arbol mas profundo y con menos restricciones (mas "frondoso"),
#para ver si aprende mejor pero con mas riesgo de overfitting.
estudiantes_arbol_frondoso <- rpart(aprobado ~ .,
                                    data = estudiantes_entrenamiento,
                                    method = "class",
                                    control = rpart.control(minsplit = 5,
                                                            minbucket = 2,
                                                            maxdepth = 10))

rpart.plot(estudiantes_arbol_frondoso)

estudiantes_prediccion_frondoso <- predict(estudiantes_arbol_frondoso,
                                           newdata = estudiantes_prueba,
                                           type = "class")

confusionMatrix(estudiantes_prueba$aprobado, estudiantes_prediccion_frondoso)

#RESULTADO config F: accuracy 85,8%, el unico modelo que supera al
#modelo tonto (84,6%). Detecta 9 de los 25 desaprobados al igual que el modelo simple,
# pero solo equivocandose con 7 aprobados (contra 12 del modelo S). Es el mejor arbol del TP!


##################################################
## 7. ARBOLES INDEPENDIENTES POR EJE TEMATICO
####################################################

#Igual que en P05 ejercicio 4 (titanic_persona, titanic_familia,
#titanic_viaje), armamo varios arboles independientes que comparten
#la misma variable de salida (aprobado). Cada arbol usa solo las
#variables de un eje tematico, para poder comparar que aspecto de la
#vida del alumno predice mejor la aprobacion.
#
#NOTA 1: Utilizo la configuración F no porque sea la que ofreció mejores resultados,
# sino porque el desbalance de aprobados hace que los arboles no generen ramas
# y se queden solo en la raíz prediciendo "Si".
# Por eso la configuración F, al ser menos restrictiva,
# "obliga" al árbol a genera ramas y hojas (mas chicas).
#
#NOTA 2: Se mantiene el set de pruebas y la configuración para todos los árboles
# para hacer justa las comparaciones.

control_tematico <- rpart.control(minsplit = 5, minbucket = 2, maxdepth = 10)

######################################
## 7.1 - HABITOS DE ESTUDIO
######################################

habitos_entrenamiento <- estudiantes_entrenamiento %>%
  select(aprobado, studytime, failures, schoolsup, paid, higher, activities)

habitos_prueba <- estudiantes_prueba %>%
  select(aprobado, studytime, failures, schoolsup, paid, higher, activities)

habitos_arbol <- rpart(aprobado ~ ., data = habitos_entrenamiento,
                       method = "class", control = control_tematico)

rpart.plot(habitos_arbol)

varImp(habitos_arbol) %>%
  arrange(desc(Overall))

habitos_prediccion <- predict(habitos_arbol, newdata = habitos_prueba, type = "class")
confusionMatrix(habitos_prueba$aprobado, habitos_prediccion)

################################
## 7.2 - CONTEXTO FAMILIAR
#################################

familia_entrenamiento <- estudiantes_entrenamiento %>%
  select(aprobado, famsize, Pstatus, Medu, Fedu, Mjob, Fjob, guardian, famrel, famsup)

familia_prueba <- estudiantes_prueba %>%
  select(aprobado, famsize, Pstatus, Medu, Fedu, Mjob, Fjob, guardian, famrel, famsup)

familia_arbol <- rpart(aprobado ~ ., data = familia_entrenamiento,
                       method = "class", control = control_tematico)

rpart.plot(familia_arbol)

varImp(familia_arbol) %>%
  arrange(desc(Overall))

familia_prediccion <- predict(familia_arbol, newdata = familia_prueba, type = "class")
confusionMatrix(familia_prueba$aprobado, familia_prediccion)

################################
## 7.3 - ASISTENCIA Y SALUD
################################

asistencia_entrenamiento <- estudiantes_entrenamiento %>%
  select(aprobado, absences, traveltime, health)

asistencia_prueba <- estudiantes_prueba %>%
  select(aprobado, absences, traveltime, health)

asistencia_arbol <- rpart(aprobado ~ ., data = asistencia_entrenamiento,
                          method = "class", control = control_tematico)

rpart.plot(asistencia_arbol)

varImp(asistencia_arbol) %>%
  arrange(desc(Overall))

asistencia_prediccion <- predict(asistencia_arbol, newdata = asistencia_prueba, type = "class")
confusionMatrix(asistencia_prueba$aprobado, asistencia_prediccion)

################################
## 7.4 - VIDA SOCIAL
################################

social_entrenamiento <- estudiantes_entrenamiento %>%
  select(aprobado, goout, freetime, Dalc, Walc, romantic, internet)

social_prueba <- estudiantes_prueba %>%
  select(aprobado, goout, freetime, Dalc, Walc, romantic, internet)

social_arbol <- rpart(aprobado ~ ., data = social_entrenamiento,
                      method = "class", control = control_tematico)

rpart.plot(social_arbol)

varImp(social_arbol) %>%
  arrange(desc(Overall))

social_prediccion <- predict(social_arbol, newdata = social_prueba, type = "class")
confusionMatrix(social_prueba$aprobado, social_prediccion)

#####################################
## 8. COMPARATIVA Y REFLEXION FINAL
#####################################


# Arbol                      | Accuracy | Desaprobados detectados (de 25)
# ---------------------------|----------|--------------------------------
# Modelo tonto (siempre Si)  |  84,6%   |  0
# Completo (por defecto)     |  84,6%   |  5
# Completo simple (S)        |  82,7%   |  9
# Completo frondoso (F)      |  85,8%   |  9
# Habitos de estudio (7.1)   |  83,3%   |  5
# Contexto familiar (7.2)    |  84,0%   |  2
# Asistencia y salud (7.3)   |  84,6%   |  1
# Vida social (7.4)          |  82,7%   |  2
#
#REFLEXION FINAL - cuales son los factores mas importantes:
#
#1. En el ARBOL COMPLETO las variables mas importantes son school (24,1),
#   failures (22,9) y higher (22,2). Que la escuela apareciera primera fue
#   una sorpresa porque no se tubo en cuenta como eje tematico. Viendo el dataset descubri que
#   una escuela concentra mas desaprobados que la otra, lo que indica que
#   el contexto institucional pesa tanto como la historia academica del alumno.
#
#
#2. HABITOS DE ESTUDIO es el arbol con mas poder predictivo de los tematicos.
#   Detecta mas desaprobados (5) que los otros.
#   Dentro de este, las variables que mandan son failures (materias
#   desaprobadas antes, importancia 25,1), higher (querer seguir
#   estudios superiores, 16,2) y studytime (horas de estudio, 6,8).
#   El analisis exploratorio ya lo anticipaba: entre los que no quieren
#   seguir estudiando desaprueba casi la mitad (33 de 69), contra el
#   11,6% de los que si quieren.
#
#3. CONTEXTO FAMILIAR aporta poco por si solo: detecta apenas 2 de 25
#   desaprobados y sus importancias son bajas (famrel 4,6; Fedu 3,8;
#   Medu 3,8). La educacion de los padres influye, pero mucho menos de
#   lo que se esperaba.
#
#4. ASISTENCIA Y SALUD es el arbol mas flojo: detecta 1 solo desaprobado.
#   Las ausencias solas no alcanzan para predecir la aprobacion en este
#   dataset (los promedios de ausencias de aprobados y desaprobados son
#   parecidos: 3,5 contra 4,6).
#
#5. VIDA SOCIAL es debil como arbol (detecta 2 de 25), pero adentro el
#   consumo de alcohol es lo que mas pesa (Walc 9,7 y Dalc 8,3, por
#   encima de salidas y noviazgo).
#
#6. CONCLUSION GENERAL: ningun arbol tematico por separado le gana al
#   arbol completo. El mejor modelo del TP es el arbol completo frondoso
#   (config F): 85,8% de accuracy, unico que supera al modelo tonto
#   (84,6%), detectando 9 de 25 alumnos en riesgo. Para un sistema real
#   de alerta temprana, los factores a mirar primero son: la historia
#   academica (failures), la motivacion (higher), las horas de estudio
#   (studytime) y la escuela (school).
#
#7. LIMITACIONES: el dataset esta muy desbalanceado (85% aprueba)
#   y por eso el accuracy es enganioso.
#   Incluso el mejor arbol se pierde 16 de los 25 desaprobados.
#   Ademas los datos son de 2 escuelas de Portugal del
#   anio 2005-2006, asi que las conclusiones no se pueden generalizar
#   directamente a otros contextos.
