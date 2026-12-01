load(file = "Tema4Data.RData")

head(dataCar)
# 1.  veh_value : Valor comercial del vehículo asegurado (en decenas de miles de dólares).
# 2.  exposure  : Exposición al riesgo en unidades anuales, en el intervalo (0, 1].
# 3.  clm       : Variable respuesta binaria de ocurrencia de siniestro (0 = No, 1 = Sí).
#                 (Variable Y en un GLM Binomial).
# 4.  numclaims : Número total de siniestros ocurridos durante el periodo de exposición
# 5.  claimcst0 : Importe total acumulado de los siniestros en dólares (0 si clm == 0;
#                 útil para modelos de severidad Gamma sobre claimcst0 > 0).
# 6.  veh_body  : Tipo de carrocería del vehículo (Factor con 13 niveles: "BUS", "CONVT",
#                 "COUPE", "HBACK", "HDTOP", "MCARA", "MIBUS", "PANVN", "RDSTR",
#                 "SEDAN", "STNWG", "TRUCK", "UTE").
# 7.  veh_age   : Antigüedad del vehículo agrupada en 4 categorías ordenadas (1 = más nuevo
#                 a 4 = más antiguo). Conviene convertirla a factor(veh_age).
# 8.  gender    : Género del conductor principal (Factor: "F" = Femenino, "M" = Masculino).
# 9.  area      : Área geográfica o zona de circulación del asegurado (Factor con 6 niveles:
#                 "A", "B", "C", "D", "E", "F").
# 10. agecat    : Grupo de edad del conductor principal codificado de 1 a 6 (1 = conductores
#                 más jóvenes a 6 = conductores de mayor edad). Conviene usar factor(agecat).

#Vamos a visualizar los datos: 
# Columna 1: veh_value
hist(dataCar$veh_value, breaks = 30, col = "lightblue",
     main = "1. Valor del Vehículo (veh_value)", xlab = "Decenas de miles ($)")

# Columna 2: exposure
hist(dataCar$exposure, breaks = 20, col = "lightblue",
     main = "2. Exposición (exposure)", xlab = "Fracción de año")
max(dataCar$exposure)
min(dataCar$exposure)
mean(dataCar$exposure)

# Columna 3: clm
hist(dataCar$clm, breaks = c(-0.5, 0.5, 1.5), col = "salmon",
     main = "3. Ocurrencia Siniestro (clm)", xlab = "0 = No, 1 = Sí", xaxt = "n")
axis(1, at = c(0, 1))

# Columna 4: numclaims
hist(dataCar$numclaims, breaks = seq(-0.5, max(dataCar$numclaims) + 0.5, by = 1),
     col = "lightblue", main = "4. Nº Siniestros (numclaims)", xlab = "Número de siniestros")

# Columna 5: claimcst0 (en escala original y/o filtrado > 0 por su fuerte asimetría)
hist(dataCar$claimcst0, breaks = 30, col = "lightblue",
     main = "5. Coste Siniestros (claimcst0)", xlab = "Dólares ($)")

# Columna 6: veh_body
table(dataCar$veh_body)

# Columna 7: veh_age
hist(dataCar$veh_age, col = "lightblue")
table(dataCar$veh_age)

# Columna 8: gender
table(dataCar$gender)

# Columna 9: veh_body
table(dataCar$veh_body)

# Columna 10: area
table(dataCar$area)

# Columna 11: agecat
table(dataCar$agecat)

##############################################################
#Construimos dicotómicas: 
#veh_body
unique(dataCar$veh_body)

#Voy agrupar en 4 grupos: 
turismo        <- c("SEDAN", "HBACK", "STNWG")
deportivo      <- c("COUPE", "CONVT", "RDSTR")
comercial      <- c("UTE", "PANVN", "TRUCK")
pasajeros_ocio <- c("MIBUS", "BUS", "HDTOP", "MCARA")

#Creamos la variable con los 4 grupos
dataCar$TipoVehiculo <- ifelse(dataCar$veh_body %in% turismo, "Turismo",
                               ifelse(dataCar$veh_body %in% deportivo, "Deportivo",
                                      ifelse(dataCar$veh_body %in% comercial, "Comercial", "Pasajeros_Ocio")))

# Convertimos a factor fijando "Turismo" (el grupo mayoritario) como referencia
dataCar$TipoVehiculo <- factor(dataCar$TipoVehiculo,
                               levels = c("Turismo", "Deportivo", "Comercial", "Pasajeros_Ocio"))

table(dataCar$TipoVehiculo)

#Luego solo creo 3 dicotómicas (recordar 1 menos)
dataCar$Veh_Deportivo      <- ifelse(dataCar$TipoVehiculo == "Deportivo", 1, 0)
dataCar$Veh_Comercial      <- ifelse(dataCar$TipoVehiculo == "Comercial", 1, 0)
dataCar$Veh_Pasajeros_Ocio <- ifelse(dataCar$TipoVehiculo == "Pasajeros_Ocio", 1, 0)

#Ahora aquí ya puedo anualar las que no voy a utilizar
dataCar$TipoVehiculo <- NULL
dataCar$veh_body <- NULL

##################3
#vamos con Género (2 niveles -> 1 dicotómica; referencia: "F")
dataCar$gender_M <- ifelse(dataCar$gender == "M", 1, 0)

#Ahora aquí ya puedo anualar las que no voy a utilizar
dataCar$gender <- NULL

##################3
#Antigüedad del vehículo (4 niveles -> 3 dicotómicas; referencia: "3")
unique(dataCar$veh_age)

dataCar$veh_age_1 <- ifelse(dataCar$veh_age == "1", 1, 0)
dataCar$veh_age_2 <- ifelse(dataCar$veh_age == "2", 1, 0)
dataCar$veh_age_4 <- ifelse(dataCar$veh_age == "4", 1, 0)

#Ahora aquí ya puedo anualar las que no voy a utilizar
dataCar$veh_age <- NULL

##################3
# 3. Área geográfica 
unique(dataCar$area)

#construyo (6 niveles -> 5 dicotómicas; referencia: "C")
dataCar$area_A <- ifelse(dataCar$area == "A", 1, 0)
dataCar$area_B <- ifelse(dataCar$area == "B", 1, 0)
dataCar$area_D <- ifelse(dataCar$area == "D", 1, 0)
dataCar$area_E <- ifelse(dataCar$area == "E", 1, 0)
dataCar$area_F <- ifelse(dataCar$area == "F", 1, 0)

#Ahora aquí ya puedo anualar las que no voy a utilizar
dataCar$area <- NULL

# 4. Grupo de edad del conductor 
unique(dataCar$agecat)

#(6 niveles -> 5 dicotómicas; referencia: "4")
dataCar$agecat_1 <- ifelse(dataCar$agecat == "1", 1, 0)
dataCar$agecat_2 <- ifelse(dataCar$agecat == "2", 1, 0)
dataCar$agecat_3 <- ifelse(dataCar$agecat == "3", 1, 0)
dataCar$agecat_5 <- ifelse(dataCar$agecat == "5", 1, 0)
dataCar$agecat_6 <- ifelse(dataCar$agecat == "6", 1, 0)

#Ahora aquí ya puedo anualar las que no voy a utilizar
dataCar$agecat <- NULL

#Fichero ya limpio
head(dataCar)
names(dataCar)

######################################################3
#Antes de empear con el glm vamos a dividir el conjunto de datos 
#en dos partes: División aleatoria 80% Train / 20% Test
set.seed(2122026)
n <- nrow(dataCar)
train_idx <- sample(1:n, size = round(0.80 * n), replace = FALSE)

train <- dataCar[train_idx, ]
test  <- dataCar[-train_idx, ]

#Antes de empezar con el GLM voy a ver la frecuencia global de la siniestralidad
sum(dataCar$clm)/length(dataCar$veh_value)
sum(train$clm)/length(train$veh_value)
sum(test$clm)/length(test$veh_value)


############################################################3
#Empezamos con el GLM 
############################################################3
#Generamos un modelo con la cte + 1 variable
mod1 <- glm(clm ~ 1 + gender_M, family = binomial(link = "probit"), 
            data = train)

summary(mod1)

# Recordar que al tratarse de un modelo Probit, la función de enlace es Phi^{-1}(p) = XB
# Para obtener la probabilidad se aplica la FDA de la Normal estándar: p = Phi(XB) = pnorm(XB)
xb <- mod1$coef[1] + mod1$coef[2] * train$gender_M[1]
prob_manual <- pnorm(xb)

# Comprobación de que coincide exactamente con el valor ajustado por glm():
prob_manual
mod1$fitted.values[1]

#Luego otra cosa importante es que la función de Log-Likelihood es valida para 
#todas las distribuciones binomiales -- logit, probit, c-log-log
loglik_binomial <- function(pi_hat, yi){
  #Para evitar que alguna probabilidad llegue a ser 0 o 1
  eps <- 1e-15
  pi_hat <- pmin(pmax(pi_hat, eps), 1 - eps)
  
  #Recordar que pi_hat = exp(xb) / (1 + exp(xb))
  #sum yi ln(pi) + (1 - yi)ln(1-pi)
  loglik <- yi*log(pi_hat/(1 - pi_hat)) + log(1 - pi_hat) 
  sum(loglik)
  
  #si lo quiero utilizar par obtener parámetros 
  #return(-sum(loglik))
  
}

#Hacemos una prueba para ver que funciona
loglik_binomial(pi_hat = mod1$fitted.values, yi = train$clm)
#Utilizando funciones internas de R
logLik(mod1)


#Otros modelos 
#Modelo con cte
fit_probit_cte <- glm(clm ~ 1,
                     family = binomial(link = "probit"), 
                     data = train)

#Selección de variables
fit_probit_completo <- glm(clm ~ 1 + . - numclaims - claimcst0, 
                          family = binomial(link = "probit"), 
                          data = train)
#He quitado esas dos variables por que afectan luego en la estimación, 
#son un efecto a consecuencia de que haya siniestro

summary(fit_probit_completo)

#Prueba con 1 o 2 variables
fit_probit <- glm(clm ~ 1 + offset(exposure) + gender_M + veh_value,
                 family = binomial(link = "probit"), 
                 data = train)
summary(fit_probit)

#Modelos con offset quieren decir: 
xb <- fit_probit$coef[1] + fit_probit$coef[2]*train$gender_M[1] + 
  fit_probit$coef[3]*train$veh_value[1] + train$exposure[1]

#Offset se mete como valor fijo inalterado por el modelo
pnorm(xb)
fit_probit$fitted.values[1]

#También prodríamos hacer forward and backward stepwise
probit_for <- step(fit_probit_cte, scope = formula(fit_probit_completo), 
                  direction = "forward")
summary(probit_for)

probit_back <- step(fit_probit_completo, direction = "backward")
summary(probit_back)


#########################################################################
#CROSS-VALIDATION
#########################################################################
#Ahora una vez llegadas aquí vamos a evaluar diferentes medidas de bondad de ajuste: 
#Medidas no penalizadas 
logLik(mod1)
logLik(fit_probit)
logLik(probit_for)
logLik(probit_back)

deviance(mod1)
deviance(fit_probit)
deviance(probit_for)
deviance(probit_back)

#Medidas penalizadas
aic(mod1)
aic(fit_probit)
aic(probit_for)
aic(probit_back)

BIC(mod1)
BIC(fit_probit)
BIC(probit_for)
BIC(probit_back)

#Otros estadísticos:
# PSEUDO-R2 (McFadden, Cox-Snell y Nagelkerke) A PARTIR DEL MODELO CON CTE
ll_0 <- as.numeric(logLik(fit_probit_cte)) # Log-verosimilitud modelo con constante
n_tr <- nrow(train)

# McFadden: 1 - ll_1 / ll_0
1 - (logLik(mod1) / ll_0)
1 - (logLik(fit_probit)/ ll_0)
1 - (logLik(probit_for)/ ll_0)
1 - (logLik(probit_back)/ ll_0)

# Cox & Snell
#1 - exp((2 / n_tr) * (ll_0 - ll_1))
1 - exp((2 / n_tr) * (ll_0 - logLik(mod1)))
1 - exp((2 / n_tr) * (ll_0 - logLik(fit_probit)))
1 - exp((2 / n_tr) * (ll_0 - logLik(probit_for)))
1 - exp((2 / n_tr) * (ll_0 - logLik(probit_back)))

#########################################################################
# TEST ANOVA -- importante la comparación exige modelos anidados
#########################################################################

anova(fit_probit_cte, mod1, fit_probit, probit_for, test = "Chisq")
#Modelo mod1 (cte + gender_M) 
#el sexo por sí solo no aporta capacidad explicativa significativa frente al modelo con cte
#Modelo fit_probit (cte + offset(exp) + gender_M + veh_value)
#Significativo impulsada fundamentalmente por incorporar la exposición al riesgo (exposure) y el valor del vehículo (veh_value).


#########################################################################
# MATRIZ DE CONFUSIÓN EN TEST (UMBRAL 0.5 vs. UMBRAL ÓPTIMO DE YOUDEN)
# Probabilidades predichas fuera de muestra (sobre 'test')
p_test <- predict(probit_for, newdata = test, type = "response")
p_train <- fitted.values(probit_for)

sum(train$clm)/length(train$clm)

punto_corte <- 0.5 #0.068
summary(p_train)
hist(p_train, breaks = 30, col = "lightblue",
     main = "Distribución de probabilidades predichas (Train)",
     xlab = "Probabilidad estimada de siniestro")
abline(v = punto_corte, col = "red", lwd = 2, lty = 2)

#Habría que bajar el punto de corte o estimarlo con esta función
#install.packages('pROC')
library(pROC)

#Usar el punto de corte óptimo mediante el Índice de Youden (Curva ROC)
#pROC busca automáticamente el umbral c* que maximiza 
#J = Sensibilidad + Especificidad - 1

roc_obj <- roc(response = train$clm, predictor = p_train, quiet = TRUE)
opt_youden <- coords(roc_obj, x = "best", best.method = "youden")
c_opt <- opt_youden$threshold

cat("Umbral óptimo de Youden (c*):", round(c_opt, 4), "\n")

# A) Con umbral por defecto c = 0.50 (en eventos raros ~6.8% clasifica todo como 0)
pred_05 <- ifelse(p_test >= c_opt, 1, 0)
train_05 <- ifelse(p_train >= c_opt, 1, 0)

#Matriz confusión Train --- (verdaderos positivos 2768)
mc_train <- table(Predicho = factor(train_05, levels = c(0, 1)),
                  Observado = factor(train$clm, levels = c(0, 1)))
print(mc_train)

#Matriz confusión Test ---- verdaderos positivos 650
mc_test <- table(Predicho = factor(pred_05, levels = c(0, 1)),
                 Observado = factor(test$clm, levels = c(0, 1)))
print(mc_test)

#1,1 --- Verdaderos Begativos (VN): Pólizas sin siniestro correctamente identificadas como bajo riesgo.
#1,2 --- Falsos Negativos (FN): Siniestros reales que el modelo no logró anticipar.
#2,1 --- Falsos positivos (FP): Pólizas sin siniestro etiquetadas como alto riesgo (falsa alarma).
#2,2 --- Verdaderos Positivos (VP): Siniestros reales correctamente detectados por el modelo.

#De aquí podemos sacar la sensibilidad = VP / (VP + FN): 
sen_train <- mc_train[2,2]/(mc_train[2,2] + mc_train[1,2])
sen_test <- mc_test[2,2]/(mc_test[2,2] + mc_test[1,2])
sen_train
sen_test
#El modelo captura casi 3 de cada 4 siniestros reales.

#Especificidad TNR = VN/(VN + FP)
mc_train[1,1]/(mc_train[1,1] + mc_train[2,1])
mc_test[1,1]/(mc_test[1,1] + mc_test[2,1])
#Identifica correctamente la mitad de las pólizas sin siniestro.

#Accuracy --- Acierto global (VP + VN)/n
(mc_train[2,2] + mc_train[1,1])/length(train$veh_value)
(mc_test[2,2] + mc_test[1,1])/length(test$veh_value)

#Precisión (PPV) = VP/(VP + FP)
mc_train[2,2]/ (mc_train[1,1] + mc_train[2,1]) 
mc_test[2,2]/ (mc_test[1,1] + mc_test[2,1])

#########################################################################
#CURVA ROC
#########################################################################
library(pROC)

roc_train_mod1  <- roc(response = train$clm, predictor = fitted.values(mod1), 
                       quiet = TRUE)
roc_train_for  <- roc(response = train$clm, predictor = fitted.values(probit_for), 
                      quiet = TRUE)

roc_test_mod1 <- roc(response = test$clm, 
                     predictor = predict(mod1, newdata = test, type = "response"),
                     quiet = TRUE)
roc_test_for <- roc(response = test$clm, 
                    predictor = predict(probit_for, newdata = test, type = "response"),
                    quiet = TRUE)

# Área Bajo la Curva (AUC)
cat("AUC Modelo 1 In-sample:", round(auc(roc_train_mod1), 4), "\n")
cat("AUC Modelo Forward In-sample:", round(auc(roc_train_for), 4), "\n")

cat("AUC Modelo 1 Out-of-sample:", round(auc(roc_test_mod1), 4), "\n")
cat("AUC Modelo Forward Out-of-sample:", round(auc(roc_test_for), 4), "\n")


#Gráfico dentro de muestra 
plot(roc_train_mod1, col = "#800032", lwd = 2,
     main = "Curva ROC in-sample mod1")
plot(roc_train_for, col = "steelblue", lwd = 2, lty = 2, add = TRUE)
abline(a = 0, b = 1, col = "gray50", lty = 3)
legend("bottomright",
       legend = c(paste0("Mod 1 (AUC = ", round(auc(roc_train_mod1), 3), ")"),
                  paste0("Mod forward (AUC = ", round(auc(roc_train_for), 3), ")")),
       col = c("#800032", "steelblue"), lwd = 2, lty = c(1, 2), bty = "n")

#Gráfico fuera de muestra 
plot(roc_test_mod1, col = "#800032", lwd = 2,
     main = "Curva ROC out-of-sample mod1")
plot(roc_test_for, col = "steelblue", lwd = 2, lty = 2, add = TRUE)
abline(a = 0, b = 1, col = "gray50", lty = 3)
legend("bottomright",
       legend = c(paste0("Mod 1 (AUC = ", round(auc(roc_test_mod1), 3), ")"),
                  paste0("Mod forward (AUC = ", round(auc(roc_test_for), 3), ")")),
       col = c("#800032", "steelblue"), lwd = 2, lty = c(1, 2), bty = "n")


