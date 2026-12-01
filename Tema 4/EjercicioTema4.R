load(file = "df_sinteticoTema4.RData")

head(df_sintetico)
#################################################################################3
# DICCIONARIO DE VARIABLES: df_sintetico (Cartera de Seguros de Vida)
#################################################################################3#
# 1. VARIABLE RESPUESTA Y EXPOSICIÓN AL RIESGO
#   - Fallecimiento : Variable binaria (0 = No fallece, 1 = Fallece durante el
#                     periodo de observación).
#   - Exposicion    : Tiempo efectivo de exposición al riesgo medido en años
#                     (valores entre 0.05 y 1.00).
#
# 2. ANTIGÜEDAD Y CANAL DE CONTRATACIÓN DE LA PÓLIZA
#   - antiguedad    : Años completos de vigencia de la póliza (0 a 10 años).
#   - ant0          : Dummy de nueva producción (1 = Póliza con 0 años, 0 = Resto).
#   - ant1          : Dummy de primer año de renovación (1 = 1 año, 0 = Resto).
#   - ant2omas      : Dummy de cartera consolidada (1 = 2 o más años, 0 = Resto).
#   - canal_venta   : Canal de distribución ("Agente", "Banca", "Online").
#
# 3. VARIABLES DEMOGRÁFICAS Y GEOGRÁFICAS
#   - Age           : Edad actuarial del asegurado en años.
#   - SEXO          : Sexo del asegurado ("H" = Hombre, "M" = Mujer).
#   - tamano_mun    : Tamaño del municipio de residencia (escala ordinal 1 a 5,
#                     de menor a mayor población).
#
# 4. VARIABLES SOCIOECONÓMICAS
#   - ingreso       : Indicador binario de nivel de renta (0 = Ingreso mensual
#                     inferior a 1.850 €, 1 = Ingreso igual o superior a 1.850 €).
#   - ingreso_euros : Ingreso mensual estimado del asegurado en euros (€).
#
# 5. VARIABLES DE SALUD Y SUSCRIPCIÓN MÉDICA
#   - fumasi        : Indicador de hábito tabáquico (0 = No fumador, 1 = Fumador).
#   - imc           : Índice de Masa Corporal del asegurado (kg/m^2).
#################################################################################3

#################################################################################3
#APARTADOS del EJERCICIO (1)
#################################################################################3
#1. Divide la base de datos de forma estratificada 
#(esto hace que dejemos los mismos fallecimientos fuera y dentro)
set.seed(2026)
idx_train <- createDataPartition(df_sintetico$Fallecimiento, p = 0.80, list = FALSE)
train <- df_sintetico[idx_train, ]
test  <- df_sintetico[-idx_train, ]

#2. Cree si es necesarios las diferentes variables adicionales dummies y elimine
#las que considere para evitar colinealidad de las variables.

#3. Ajusta a `train` tres modelos GLM con las mismas covariables (Age, SEXO, ingreso_euros, offset(Exposicion))
#cambiando la función de enlace: 
#Modelo 1: binomial(link = "logit")
#Modelo 2: binomial(link = "probit")
#Modelo 3: binomial(link = "cloglog") 

#4. Compara los tres modelos dentro y fuera de muestra mediante:
#AIC, BIC y Deviance 


#5. Ahora a partir de los datos de la PASEM. 
pasem <- read.table("Tablas_DGS2020.txt", header = TRUE, sep = "")
head(pasem)

#Representa en un gráfico $\log(q_x)$ frente a la edad comparando:
#Las tasas brutas observadas en la cartera.
#Las tasas suavizadas obtenidas con nuestros GLM(s) 
#Las tasas oficiales de las tablas PASEM.

#Recuerde que qx = Dx/Ex (número individuos) o qx = Dx/sum(Ex) (tiempo expuesto de los individuos)
#Si se usa la opción 2 --- las qx de la PASEM habrá que ajustarlas por la Exposición