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
#en dos partes: 
# 2. División aleatoria 80% Train / 20% Test
set.seed(2122026)
n <- nrow(dataCar)
train_idx <- sample(1:n, size = round(0.80 * n), replace = FALSE)

train <- dataCar[train_idx, ]
test  <- dataCar[-train_idx, ]

#Empezamos con el GLM 
#Primero voy a ver la frecuencia global de la siniestralidad
sum(dataCar$clm)/length(dataCar$veh_value)
sum(train$clm)/length(train$veh_value)
sum(test$clm)/length(test$veh_value)

#Función log-likelihood 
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

#Función auxiliar para calcular curva-ROC
# Función auxiliar para calcular el cura roc exacto en R base (sin librerías extra)
calc_roc <- function(y_true, y_score) {
  n1 <- sum(y_true == 1)
  n0 <- sum(y_true == 0)
  if (n1 == 0 || n0 == 0) return(NA)
  r <- rank(y_score)
  auc <- (sum(r[y_true == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  return(auc)
}

#############################################################
#Ridge - Log-Likelihood-Binomial
#############################################################
# Definimos la función de coste de Log-Verosimilitud Negativa Penalizada
f_loglik_ridge <- function(params, x, y, lambda, binomial_type = "Logit") {
  x <- as.matrix(x)
  p <- ncol(x)
  
  # Extraemos el intercepto (beta0) y los p coeficientes (betas)
  # Nota: en Binomial no existe parámetro de dispersión sigma
  beta0 <- params[1]
  betas <- params[2:(p + 1)]
  
  x_c <- scale(x, center = TRUE, scale = TRUE)
  # Predictor lineal común a todos los enlaces
  eta <- as.vector(beta0 + x_c %*% betas)
  
  # Cálculo de la probabilidad según la función de enlace elegida
  if (binomial_type == "Logit") {
    # Enlace Logit: p = exp(eta) / (1 + exp(eta))
    pi_hat <- plogis(eta)
  } else if (binomial_type == "Probit") {
    # Enlace Probit: p = Phi(eta)
    pi_hat <- pnorm(eta)
  } else if (binomial_type == "cloglog") {
    # Enlace Complementary Log-Log: p = 1 - exp(-exp(eta))
    # Limitamos eta por arriba (pmin) para evitar exp(eta) -> Inf en optim()
    pi_hat <- 1 - exp(-exp(pmin(eta, 3.5)))
  } else {
    stop("binomial_type debe ser 'Logit', 'Probit' o 'cloglog'")
  }
  
  # Acotamos ligeramente pi_hat para evitar log(0) = -Inf durante las iteraciones de optim()
  eps <- 1e-15
  pi_hat <- pmin(pmax(pi_hat, eps), 1 - eps)
  
  # 1. Log-Verosimilitud Negativa Binomial pura (sin penalizar)
  # -log L = -sum( y * ln(pi_hat) + (1 - y) * ln(1 - pi_hat) )
  nll <- -sum(y*log(pi_hat) + (1-y) * log(1 - pi_hat))
  #nll <- -sum(dbinom(y, size = 1, prob = pi_hat, log = TRUE))
  
  # 2. Penalización Ridge L2 únicamente sobre los coeficientes betas (sin penalizar beta0)
  penalizacion <- lambda * sum(betas^2)
  
  return(nll + penalizacion)
}

#Probamos un modelo sencillo de glm - logit
glm_logit <- glm(clm ~ veh_value + gender_M, #offset(exposure)
                 family = binomial(link = "logit"), 
                 data = train)


#Ahora vamos a probar con el modelo Ridge

#Seleccionar las variables para el modelo ridge (se pueden añadir las que queraís)
vars_x  <- c("veh_value", "gender_M")
X_train <- as.matrix(train[, vars_x])
y_train <- train$clm
p <- ncol(X_train)

#Primera prueba de optimización de los coefcientes aplicando ridge con lambda = 10
opt_ridge <- optim(par = rep(0, p + 1), 
                   fn = f_loglik_ridge,
                   x = X_train,
                   y = y_train,
                   lambda = 10,
                   binomial_type = "Logit",
                   method = "BFGS")

##################################3
#Parametros
#Ridge 
opt_ridge$par

#Modelo logit
glm_logit$coef

###################################3
#LogLik
logLik(glm_logit)
opt_ridge$value #LL + lambda*(suma betas^2)

#############################################################################
#Bloque para probar varios valores de lambda
#############################################################################
#Errores que vamos a calcular 
nombres_errores <- c("NLL-in-ridge", "NLL-in", "Deviance-in", "Deviance-out", 
                     "clm-out", "ROC-out")
#NLL -- negative log-lik
#clm-out = sum(dxt_hat) - sum(dxt_real) 


#Voy a definir una serie de cosas que utilizaremos luego en el bucle 
vars_x  <- c("veh_value", "gender_M") #Variable incluir en el modelo en el training
X_train <- as.matrix(train[, vars_x])
y_train <- train$clm

X_test  <- as.matrix(test[, vars_x])
y_test  <- test$clm

p_vars <- ncol(X_train)
x_mean <- colMeans(X_train)
x_sd   <- apply(X_train, 2, sd)

#Valor de lambda:
grid_lambda <- 10^seq(-2, 3, length.out = 50)
round(grid_lambda, 3)
n_lam <- length(grid_lambda)

#Matriz para almacenar los valores
res_ridge_LL <- list(betas = matrix(NA, nrow = n_lam, ncol = p_vars + 1,  
                                     dimnames = list(paste0("lam_", 1:n_lam), 
                                                     c("b0", vars_x))), 
                      errores = matrix(NA, nrow = n_lam, ncol = length(nombres_errores), 
                                       dimnames = list(paste0("lam_", 1:n_lam), 
                                                       nombres_errores)))

# Bucle sobre los 50 valores de lambda
i <- 1
for (i in 1:length(grid_lambda)) {
  if (i %% 10 == 0) {
    cat("Iteración:", i, "de", length(grid_lambda), "\n") 
        #Para medir el tiempo que queda
  }
  lam <- grid_lambda[i] #almaceno el valor de lambda de cada iteracion
  
  # Minimizamos el SSE penalizado numéricamente para el lambda i-ésimo
  opt <- optim(par = rep(0, p_vars + 1), 
               fn = f_loglik_ridge,
               x = X_train, y = y_train, lambda = lam, 
               binomial_type = "Logit", 
               method = "BFGS")
  
  #Extracción de los parámetros
  beta0_std <- opt$par[1]
  beta_std  <- opt$par[2:(p_vars + 1)]
  
  # Transformación exacta a la escala original de las variables (en enlace logit)
  beta_orig  <- beta_std / x_sd
  beta0_orig <- beta0_std - sum(beta_orig * x_mean)
  
  # Guardamos coeficientes en escala original
  res_ridge_LL$betas[i, 1] <- beta0_orig
  res_ridge_LL$betas[i, 2:(p_vars + 1)] <- beta_orig
  
  # Predicciones in-sample (probabilidades de siniestro)
  eta_in    <- as.vector(beta0_orig + X_train %*% beta_orig)
  pi_hat_in <- plogis(eta_in)
  
  # Predicciones out-of-sample (probabilidades de siniestro en test)
  eta_out    <- as.vector(beta0_orig + X_test %*% beta_orig)
  pi_hat_out <- plogis(eta_out)
  
  # Cálculo de métricas de ajuste y error
  nll_in_pura  <- -loglik_binomial(pi_hat = pi_hat_in, yi = y_train)
  #Otra opción -sum(dbinom(y_train, size = 1, prob = pi_hat_in, log = TRUE))
  
  #Deviance = 2*(-Log-Likelihood)
  dev_in  <- 2*(-loglik_binomial(pi_hat = pi_hat_in, yi = y_train)) 
  dev_out <- 2*(-loglik_binomial(pi_hat = pi_hat_out, yi = y_test))
  
  #diferencia siniestros 
  diff_clm <- sum(y_test) - sum(pi_hat_out)
  
  #Curva ROC
  roc_out <- calc_roc(y_true = y_test, y_score = pi_hat_out)
  
  # Almacenamiento
  res_ridge_LL$errores[i, "NLL-in-ridge"] <- opt$value
  res_ridge_LL$errores[i, "NLL-in"]       <- nll_in_pura
  res_ridge_LL$errores[i, "Deviance-in"]  <- dev_in
  res_ridge_LL$errores[i, "Deviance-out"] <- dev_out
  res_ridge_LL$errores[i, "clm-out"] <- wape_out
  res_ridge_LL$errores[i, "ROC-out"] <- roc_out
}

#Vamos a ver los mejores valores de lambda
which.min(res_ridge_LL$errores[, 1])
which.min(res_ridge_LL$errores[, 2])
which.min(res_ridge_LL$errores[, 3])
which.min(res_ridge_LL$errores[, 4])
which.min(abs(res_ridge_LL$errores[, 5]))
which.max(res_ridge_LL$errores[, 6])

#Visualización de los resultados
matplot(
  log(grid_lambda),
  abs(res_ridge_LL$betas),
  type="l", lwd = 2,
  lty=1, xlab = "Log-lambda", ylab = "betas")
#Las líneas discontinuas corresponden a los coeficientes 
#obtenidos en el modelo OLS final tras el proceso de selección
#de variables.
abline(h = abs(coef(glm_logit)), lty = 2,
       col = 1:length(coef(glm_logit)))
abline(v = log(grid_lambda[39]),
       col = "red", lwd = 3, lty = 2)


matplot(
  res_ridge_LL$errores[, 3],
  abs(res_ridge_LL$betas),
  type="l", lwd = 2,
  lty=1, xlab = "Deviance-in", ylab = "betas")

matplot(
  res_ridge_LL$errores[, 4],
  res_ridge_LL$betas,
  type="l", lwd = 2,
  lty=1, xlab = "Deviance-out", ylab = "betas")

#Ahora vamos a ver los valores finales y los 
coef(glm_logit)

#Cogiendo los que tienen mejor 
which.max(res_ridge_LL$errores[, 6])
res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]),]

which.min(res_ridge_LL$errores[, 4])
res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]),]


#vamos a comparar la deviance (-2*LogLik) y roc de los tres modelos
#In-sample
#Primero estimo los valores de xb dentro de muestra
mod_ridge1_in <- plogis(res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 1] +
                       res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 2]*X_train[,1] + 
                       res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 3]*X_train[,2])

mod_ridge2_in <- plogis(res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 1] +
                       res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 2]*X_train[,1] + 
                       res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 3]*X_train[,2])

#Segundo estimo los valores de xb fuera de muestra
glm_logit_out <-  predict(glm_logit, newdata = test, type = "response")

mod_ridge1_out <- plogis(res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 1] +
                          res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 2]*X_test[,1] + 
                          res_ridge_LL$betas[which.max(res_ridge_LL$errores[, 6]), 3]*X_test[,2])

mod_ridge2_out <- plogis(res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 1] +
                          res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 2]*X_test[,1] + 
                          res_ridge_LL$betas[which.min(res_ridge_LL$errores[, 4]), 3]*X_test[,2])

#deviance(glm_logit) - in sample
-2*(loglik_binomial(pi_hat = fitted.values(glm_logit), yi = y_train))
-2*(loglik_binomial(pi_hat = mod_ridge1_in, yi = y_train))
-2*(loglik_binomial(pi_hat = mod_ridge2_in, yi = y_train))

#deviance(glm_logit) - out-of-sample
-2*(loglik_binomial(pi_hat = glm_logit_out, yi = y_test))
-2*(loglik_binomial(pi_hat = mod_ridge1_out, yi = y_test))
-2*(loglik_binomial(pi_hat = mod_ridge2_out, yi = y_test))


################################################################3
#Visualizar curva-ROC
# 1. Función para obtener los puntos de la curva ROC y el AUC en R base
get_roc_data <- function(y_true, y_score) {
  ord   <- order(y_score, decreasing = TRUE)
  y_ord <- y_true[ord]
  
  tpr <- c(0, cumsum(y_ord == 1) / sum(y_ord == 1), 1)
  fpr <- c(0, cumsum(y_ord == 0) / sum(y_ord == 0), 1)
  
  # AUC exacto (Mann-Whitney)
  n1  <- sum(y_true == 1)
  n0  <- sum(y_true == 0)
  r   <- rank(y_score)
  auc <- (sum(r[y_true == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  
  return(list(fpr = fpr, tpr = tpr, auc = auc))
}

# 2. Calculamos las curvas ROC out-of-sample para los 3 modelos
roc_glm    <- get_roc_data(y_test, glm_logit_out)
roc_ridge1 <- get_roc_data(y_test, mod_ridge1_out) # Óptimo según AUC-out
roc_ridge2 <- get_roc_data(y_test, mod_ridge2_out) # Óptimo según Deviance-out

# 3. Gráfico comparativo superpuesto
plot(roc_glm$fpr, roc_glm$tpr, type = "l", col = "black", lwd = 2, lty = 1,
     xlab = "1 - Especificidad (FPR)", ylab = "Sensibilidad (TPR)",
     main = "Comparativa Curvas ROC Out-of-Sample")

# Añadimos los dos modelos Ridge
lines(roc_ridge1$fpr, roc_ridge1$tpr, col = "blue", lwd = 2, lty = 2)
lines(roc_ridge2$fpr, roc_ridge2$tpr, col = "red",  lwd = 2, lty = 3)

# Línea diagonal de referencia (clasificador aleatorio)
abline(a = 0, b = 1, lty = 2, col = "gray60")

# Leyenda con los valores exactos de AUC de cada modelo
legend("bottomright",
       legend = c(
         sprintf("GLM Logit (AUC = %.4f)", roc_glm$auc),
         sprintf("Ridge Max-AUC (AUC = %.4f)", roc_ridge1$auc),
         sprintf("Ridge Min-Dev (AUC = %.4f)", roc_ridge2$auc)
       ),
       col = c("black", "blue", "red"),
       lwd = 2, lty = c(1, 2, 3), bty = "n")


