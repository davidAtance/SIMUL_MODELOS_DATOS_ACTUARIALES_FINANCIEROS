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
n <- nrow(df_sintetico)
train_idx <- sample(1:n, size = round(0.80 * n), replace = FALSE)

train <- df_sintetico[train_idx, ]
test  <- df_sintetico[-train_idx, ]

#2. Cree si es necesarios las diferentes variables adicionales dummies y elimine
#las que considere para evitar colinealidad de las variables.
names(train)

hist(train$Fallecimiento)
sum(train$Fallecimiento)/sum(train$Exposicion)
sum(train$Fallecimiento)/length(train$Exposicion)

hist(train$Exposicion)

sum(train$Exposicion > 1)

hist(train$antiguedad)
unique(train$antiguedad)
sum(is.na(train$antiguedad))

train$antiguedad[is.na(train$antiguedad)] <- 0
test$antiguedad[is.na(test$antiguedad)] <- 0  # Descomentar si también tienes test

# 2. Crear las 3 variables dicotómicas (1, 2, y 3 o más)
#    La categoría 0 actúa como grupo de referencia (baseline) cuando todas valen 0
train$antiguedad_1     <- ifelse(train$antiguedad == 1, 1, 0)
train$antiguedad_2     <- ifelse(train$antiguedad == 2, 1, 0)
train$antiguedad_3_mas <- ifelse(train$antiguedad >= 3, 1, 0)

# Comprobación de frecuencias y ausencia de NAs
sum(is.na(train$antiguedad))
table(train$antiguedad, train$antiguedad_3_mas)

train$antiguedad <- NULL

unique(train$canal_venta)
table(train$canal_venta)

train$canal_Agente     <- ifelse(train$canal_venta == "Agente", 1, 0)
train$canal_banca <- ifelse(train$canal_venta >= "Banca", 1, 0)

train$canal_venta <- NULL


#################3
hist(train$Age)

#################3
table(train$SEXO)
unique(train$SEXO)

train$SEXO_mujeres     <- ifelse(train$SEXO == "M", 1, 0)

train$SEXO <- NULL

#################3
unique(train$tamano_mun)
table(train$tamano_mun)

train$tamano_mun1 <- ifelse(train$tamano_mun == 1, 1, 0)
train$tamano_mun2 <- ifelse(train$tamano_mun == 2, 1, 0)
train$tamano_mun3 <- ifelse(train$tamano_mun == 3, 1, 0)
train$tamano_mun4 <- ifelse(train$tamano_mun == 4, 1, 0)

train$tamano_mun <- NULL

###############################333
hist(train$ingreso)
train$ingreso_si <- ifelse(train$ingreso == 4, 1, 0)

train$tamano <- NULL

###############################333
hist(train$ingreso_euros)

###############################333
hist(train$fumasi)
table(train$fumasi)

hist(train$imc)

names(train)

#3. Ajusta a `train` tres modelos GLM con las mismas covariables (Age, SEXO, ingreso_euros, offset(Exposicion))
#cambiando la función de enlace: 
#Modelo 1: binomial(link = "logit")
#Modelo 2: binomial(link = "probit")
#Modelo 3: binomial(link = "cloglog")
mod_perf <- glm(Fallecimiento ~ 1 + Age + SEXO_mujeres + 
                  tamano_mun1 + offset(Exposicion),
            family = binomial(link = "logit"), 
            data = train)
summary(mod_perf)

mod1 <- glm(Fallecimiento ~ 1 + Age + SEXO_mujeres + ingreso_euros + offset(Exposicion),
            family = binomial(link = "logit"), 
            data = train)
mod2 <- glm(Fallecimiento ~ 1 + Age + SEXO_mujeres + ingreso_euros + offset(Exposicion),
            family = binomial(link = "probit"), 
            data = train)
mod3 <- glm(Fallecimiento ~ 1 + Age + SEXO_mujeres + ingreso_euros + offset(Exposicion),
            family = binomial(link = "cloglog"), 
            data = train)
summary(mod1)
summary(mod2)


#4. Compara los tres modelos dentro y fuera de muestra mediante:
#AIC, BIC y Deviance 
c(logLik(mod1), logLik(mod2), logLik(mod3), logLik(mod_perf))

AIC(mod1)
AIC(mod2)
AIC(mod3)
AIC(mod_perf)

BIC(mod1)
BIC(mod2)
BIC(mod3)
BIC(mod_perf)

deviance(mod1)
deviance(mod2)
deviance(mod3)
deviance(mod_perf)

test$SEXO_mujeres     <- ifelse(test$SEXO == "M", 1, 0)
test$tamano_mun1 <- ifelse(test$tamano_mun == "1", 1, 0)

mod1_out <- predict(mod1, newdata = test, type = "response")
mod2_out <- predict(mod2, newdata = test, type = "response")
mod3_out <- predict(mod3, newdata = test, type = "response")

#Fuera de muestra no podemos utilizar ninguna de esas. 
#Recomendable hacer la curva ROC. 
library(pROC)

roc_train_mod1  <- roc(response = train$Fallecimiento, predictor = fitted.values(mod1), 
                       quiet = TRUE)
roc_train_mod2  <- roc(response = train$Fallecimiento, predictor = fitted.values(mod2), 
                       quiet = TRUE)
roc_train_mod3  <- roc(response = train$Fallecimiento, predictor = fitted.values(mod3), 
                                                           quiet = TRUE)
roc_train_modperf  <- roc(response = train$Fallecimiento, predictor = fitted.values(mod_perf), 
                       quiet = TRUE)

roc_test_for1  <- roc(response = test$Fallecimiento, 
                      predictor = predict(mod1, newdata = test, type = "response"), 
                      quiet = TRUE)
roc_test_for2  <- roc(response = test$Fallecimiento, 
                      predictor = predict(mod2, newdata = test, type = "response"),
                       quiet = TRUE)
roc_test_for3  <- roc(response = test$Fallecimiento, 
                      predictor = predict(mod1, newdata = test, type = "response"), 
                      quiet = TRUE)
roc_test_forperf  <- roc(response = test$Fallecimiento, 
                      predictor = predict(mod_perf, newdata = test, type = "response"), 
                      quiet = TRUE)

# Área Bajo la Curva (AUC)
cat("AUC Modelo 1 In-sample:", round(auc(roc_train_mod1), 4), "\n")
cat("AUC Modelo 2 In-sample:", round(auc(roc_train_mod2), 4), "\n")
cat("AUC Modelo 3 In-sample:", round(auc(roc_train_mod3), 4), "\n")
cat("AUC Modelo 4 In-sample:", round(auc(roc_train_modperf), 4), "\n")

cat("AUC Modelo 1 Out-of-sample:", round(auc(roc_test_for1), 4), "\n")
cat("AUC Modelo 2 Out-of-sample:", round(auc(roc_test_for2), 4), "\n")
cat("AUC Modelo 3 Out-of-sample:", round(auc(roc_test_for3), 4), "\n")
cat("AUC Modelo 4 Out-of-sample:", round(auc(roc_test_forperf), 4), "\n")


#Gráfico dentro de muestra 
plot(roc_train_mod1, col = "#800032", lwd = 2,
     main = "Curva ROC in-sample mod1")
plot(roc_train_mod2, col = "steelblue", lwd = 2, lty = 2, add = TRUE)
plot(roc_train_mod3, col = "red", lwd = 2, lty = 3, add = TRUE)
abline(a = 0, b = 1, col = "gray50", lty = 3)
legend("bottomright",
       legend = c(paste0("Mod 1 (AUC = ", round(auc(roc_train_mod1), 3), ")"),
                  paste0("Mod 2 (AUC = ", round(auc(roc_train_mod2), 3), ")"),
                  paste0("Mod 3 (AUC = ", round(auc(roc_train_mod3), 3), ")")),
       col = c("#800032", "steelblue", "red"), lwd = 2, lty = c(1, 2, 3), bty = "n")

#Gráfico fuera de muestra 
plot(roc_test_for1, col = "#800032", lwd = 2,
     main = "Curva ROC out-of-sample mod1")
plot(roc_test_for2, col = "steelblue", lwd = 2, lty = 2, add = TRUE)
plot(roc_test_for3, col = "red", lwd = 2, lty = 3, add = TRUE)
abline(a = 0, b = 1, col = "gray50", lty = 3)
legend("bottomright",
       legend = c(paste0("Mod 1 (AUC = ", round(auc(roc_test_for1), 3), ")"),
                  paste0("Mod forward (AUC = ", round(auc(roc_test_for2), 3), ")"),
                  paste0("Mod forward (AUC = ", round(auc(roc_test_for3), 3), ")")),
       col = c("#800032", "steelblue"), lwd = 2, lty = c(1, 2), bty = "n")


#5. Ahora a partir de los datos de la PASEM. 
pasem <- read.table("Tablas_DGS2020.txt", header = TRUE, sep = "")
head(pasem)

#Representa en un gráfico $\log(q_x)$ frente a la edad comparando:
#Las tasas brutas observadas en la cartera.
#Las tasas suavizadas obtenidas con nuestros GLM(s) 
#Las tasas oficiales de las tablas PASEM.

#Recuerde que qx = Dx/Ex (número individuos) o qx = Dx/sum(Ex) (tiempo expuesto de los individuos)
#Si se usa la opción 2 --- las qx de la PASEM habrá que ajustarlas por la Exposición
ages <- sort(unique(test$Age))

dhat_edad <- matrix(NA, nrow = length(ages), ncol= 4, 
                   dimnames = list(ages, c("real", "mod1", "mod2", "mod3")))

qxt_edad <- matrix(NA, nrow = length(ages), ncol= 4, 
                   dimnames = list(ages, c("real", "mod1", "mod2", "mod3")))
#mhat = porcentaje siniestralidad 

test$mod1 <- predict(mod1, newdata = test, type = "response")
test$mod2 <- predict(mod2, newdata = test, type = "response")
test$mod3 <- predict(mod3, newdata = test, type = "response")

i <- 1
for (i in 1:length(ages)) {
  dhat_edad[i, 1] <- sum(test[test$Age == ages[i],]$Fallecimiento)
  dhat_edad[i, 2] <- sum(test[test$Age == ages[i] & test$SEX == 1,]$mod1)
  dhat_edad[i, 3] <- sum(test[test$Age == ages[i],]$mod2)
  dhat_edad[i, 4] <- sum(test[test$Age == ages[i],]$mod3)
  
  qxt_edad[i, 1] <- sum(test[test$Age == ages[i],]$ClaimNb)/sum(test[test$Age == ages[i],]$Exposicion)
  qxt_edad[i, 2] <- sum(test[test$Age == ages[i],]$mod1)/sum(test[test$Age == ages[i],]$Exposicion)
  qxt_edad[i, 3] <- sum(test[test$Age == ages[i],]$mod2)/sum(test[test$Age == ages[i],]$Exposicion)
  qxt_edad[i, 4] <- sum(test[test$Age == ages[i],]$mod3)/sum(test[test$Age == ages[i],]$Exposicion)
  
}

par(mfrow = c(1,1))
plot(ages, dhat_edad[,1], type = "p", pch = 19, col = "blue", 
     xlab="ages", ylab = "Siniestros")
lines(ages, dhat_edad[,2], col = "red")
lines(ages, dhat_edad[,3], col = "green")
lines(ages, dhat_edad[,4], col = "black")
legend("bottom", )

par(mfrow = c(1,1))
pasem_media <- (pasem[,2] + pasem[,3])/2

min1 <- min(log(pasem_media[23:72]), 
            log(qxt_edad[,2:4]))
max1 <- max(log(pasem_media[23:72]), 
            log(qxt_edad[,2:4]))

plot(ages, log(pasem_media[23:72]), type = "p", pch = 19, col = "blue", 
     xlab="ages", ylab = "Siniestros", ylim = c(min1, max1))
lines(ages, log(qxt_edad[,2]), col = "red")
lines(ages, log(qxt_edad[,3]), col = "green")
lines(ages, log(qxt_edad[,4]), col = "black")


