load(file = "Tema5_MTPfrance.RData")

data <- datosMTPfrance

head(data)
# ==============================================================================
# DESCRIPCIÓN DE VARIABLES: freMTPL2freq (CASdatasets / OpenML id = 41214)
# Cartera de Responsabilidad Civil de Automóviles en Francia (678.013 pólizas)
# ==============================================================================
#
# 1. IDENTIFICADOR
# - IDpol      : [num/int] Código único identificativo de cada póliza/contrato.
#
# 2. VARIABLE RESPUESTA Y EXPOSICIÓN (MODELIZACIÓN POISSON)
# - ClaimNb    : [int >= 0] Variable respuesta (Y). Número total de siniestros
#                de responsabilidad civil declarados durante el periodo de
#                vigencia de la póliza (valores observados: 0, 1, 2, ...).
# - Exposure   : [num (0, 1]] Exposición al riesgo (E_i), medida como fracción
#                del año en que la póliza estuvo en vigor (ej. 0.5 = 6 meses).
#
# 3. FACTORES DE TARIFICACIÓN (PREDICTORES)
# - Area       : [factor, 6 niveles] Código ordinal de densidad urbana del
#                municipio del asegurado: desde "A" (zona rural) hasta "F"
#                (núcleo urbano muy denso).
# - VehPower   : [int, 4-15] Potencia fiscal del vehículo asegurada en clases
#                ordenadas (de menor potencia 4 a mayor potencia 15).
# - VehAge     : [int >= 0] Antigüedad del vehículo en años desde su primera
#                matriculación (0 = vehículo nuevo). 
# - DrivAge    : [int >= 18] Edad del conductor principal en años. 
# - BonusMalus : [int, 50-350] Coeficiente del sistema francés de bonificación/
#                penalización. 100 = nivel base de entrada; < 100 = bonificación
#                por buena siniestralidad (mínimo 50); > 100 = recargo por
#                siniestralidad previa. 
# - VehBrand   : [factor, 11 niveles] Marca comercial del vehículo anonimizada
#                mediante etiquetas ("B1", "B2", ..., "B14").
# - VehGas     : [factor/chr, 2 niveles] Tipo de motorización/carburante del
#                vehículo: "Diesel" frente a "Regular" (gasolina).
# - Density    : [num > 0] Densidad de población (habitantes por km^2) del
#                municipio de residencia. 
# - Region     : [factor, 22 niveles] Región administrativa francesa de
#                suscripción según la codificación oficial ("R11" a "R94",
#                por ejemplo "R11" = Île-de-France).
# ==============================================================================
#Vamos a visualizar los datos: 
names(data)
# Columna 1: veh_value
hist(data$ClaimNb, breaks = 30, col = "lightblue",
     main = "Número de siniestros", xlab = "")

# Columna 2: exposure
hist(data$Exposure, breaks = 20, col = "lightblue",
     main = "Exposición", xlab = "Fracción de año")
max(data$Exposure)
min(data$Exposure)
mean(data$Exposure)

# Columna 3: veh-power
unique(data$VehPower)
table(data$VehPower)


# Columna 4: veh-age
hist(data$VehAge, breaks = 30, col = "salmon",
     main = "4. Edad del vehículo", xlab = "Años del vehiculo", xaxt = "n")

# Columna 5: DrivAge
hist(data$DrivAge, breaks = 30,
     col = "lightblue", main = "Edad del conductor", xlab = "Años del conductor")

# Columna 6: BonusMalus
unique(data$BonusMalus)
table(data$BonusMalus)

# Columna 7: VehBrand
unique(data$VehBrand)
table(data$VehBrand)

# Columna 8: VehGas
unique(data$VehGas)
table(data$VehGas)

# Columna 9: Area
unique(data$Area)
table(data$Area)

# COlumna 10: Density
hist(data$Density, breaks = 30, col = "lightblue",
     xlab = "habitantes por km", main = "Densidad por km2")

# Columna 11: Region
unique(data$Region)
table(data$Region)

##############################################################
# TRANSFORMACIONES Y VARIABLES DICOTÓMICAS EN freMTPL2freq
##############################################################
# 1. EXPOSURE: acotar valores mayores que 1 a 1
data$Exposure <- ifelse(data$Exposure > 1, 1, data$Exposure)

# 2. BONUSMALUS: 3 categorías (Bueno < 100, Neutro == 100, Malo > 100)
data$BonusMalus_Cat <- ifelse(data$BonusMalus < 100, "Bueno", ifelse(data$BonusMalus == 100, "Neutro", "Malo"))
data$BonusMalus_Cat <- factor(data$BonusMalus_Cat, levels = c("Bueno", "Neutro", "Malo"))

data$BonusMalus_Cat_Bueno <- ifelse(data$BonusMalus_Cat == "Bueno", 1, 0)
data$BonusMalus_Cat_Neutro <- ifelse(data$BonusMalus_Cat == "Neutro", 1, 0)

data$BonusMalus <- NULL 
data$BonusMalus_Cat <- NULL 

# 3. VEHBRAND: agrupar las 11 marcas en 3 grupos (Francesas, Europeas_Gama, Asiaticas_Otras)
#    (Según la correspondencia real del dataset: B1-B2 francesas; B3-B6, B10-B11 europeas; B12-B14 japonesas/otras)
data$VehBrand_Grupo <- ifelse(data$VehBrand %in% c("B1", "B2"), "Francesas", 
                              ifelse(data$VehBrand %in% c("B3", "B4", "B5", "B6", "B10", "B11"), "Europeas", "Asiaticas_Otras"))
data$VehBrand_Grupo <- factor(data$VehBrand_Grupo, levels = c("Francesas", "Europeas", "Asiaticas_Otras"))

data$VehBrand_Grupo_Francia <- ifelse(data$VehBrand_Grupo == "Francesas", 1, 0)
data$VehBrand_Grupo_Europeas <- ifelse(data$VehBrand_Grupo == "Europeas", 1, 0)

data$VehBrand <- NULL 
data$VehBrand_Grupo <- NULL 

# 4. VEHGAS: 2 dicotómicas (Diesel y Regular)
data$VehGas_Diesel  <- ifelse(data$VehGas == "Diesel", 1, 0)
#data$VehGas_Regular <- ifelse(data$VehGas == "Regular", 1, 0)

data$VehGas <- NULL

# 5. AREA: 6 dicotómicas (A, B, C, D, E, F)
data$Area_A <- ifelse(data$Area == "A", 1, 0)
data$Area_B <- ifelse(data$Area == "B", 1, 0)
data$Area_C <- ifelse(data$Area == "C", 1, 0)
data$Area_D <- ifelse(data$Area == "D", 1, 0)
data$Area_E <- ifelse(data$Area == "E", 1, 0)
#data$Area_F <- ifelse(data$Area == "F", 1, 0)

data$Area <- NULL

# 6. REGION: 4 dicotómicas macro-geográficas de Francia (Paris_IDF, Norte_Este, Oeste, Sur)
data$Region_Paris_IDF  <- ifelse(data$Region == "R11", 1, 0)
data$Region_Norte_Este <- ifelse(data$Region %in% c("R21", "R22", "R23", "R31", "R41", "R42", "R43"), 1, 0)
data$Region_Oeste      <- ifelse(data$Region %in% c("R24", "R25", "R26", "R52", "R53", "R54"), 1, 0)
#data$Region_Sur        <- ifelse(data$Region %in% c("R72", "R73", "R74", "R82", "R83", "R91", "R93", "R94"), 1, 0)

data$Region <- NULL

#Nos la podemos cargar ya que no vale para nada 
data$IDpol <- NULL 

#Fichero ya limpio
head(data)
names(data)

######################################################3
#Antes de empear con el glm vamos a dividir el conjunto de datos 
#en dos partes: División aleatoria 70% Train / 30% Test
set.seed(91226)
n <- nrow(data)
train_idx <- sample(1:n, size = round(0.70 * n), replace = FALSE)

train <- data[train_idx, ]
test  <- data[-train_idx, ]

#Antes de empezar con el GLM voy a ver la frecuencia global de la siniestralidad
sum(data$ClaimNb)/length(data$ClaimNb)
sum(data$ClaimNb)/sum(data$Exposure)

sum(train$ClaimNb)/length(train$ClaimNb)
sum(train$ClaimNb)/sum(train$Exposure)


loglik_conteos <- function(mu_hat, yi, modelo = "poisson", theta = NULL, phi = 1) {
  # Evitar mu_hat = 0 en los logaritmos (en conteos mu_hat > 0, no se acota por 1)
  eps <- 1e-15
  mu_hat <- pmax(mu_hat, eps)
  
  if (modelo == "poisson") {
    # Log-verosimilitud exacta de Poisson: sum( yi*ln(mu) - mu - ln(yi!) )
    # Equivalente directo a: sum(dpois(yi, lambda = mu_hat, log = TRUE))
    loglik <- yi * log(mu_hat) - mu_hat - lgamma(yi + 1)
    return(sum(loglik))
    
  } else if (modelo == "quasipoisson") {
    # Quasi-Poisson NO tiene log-verosimilitud real (R devuelve NA en logLik()).
    # Lo que sí existe es la Quasi-Log-Verosimilitud (QLL) escalada por phi:
    qll <- (yi * log(mu_hat) - mu_hat) / phi
    warning("Quasi-Poisson no tiene log-likelihood verdadera (AIC = NA); se devuelve la Quasi-Log-Likelihood.")
    return(sum(qll))
    
  } else if (modelo == "negbin") {
    # Log-verosimilitud exacta Binomial Negativa (requiere parámetro de forma theta)
    # Equivalente directo a: sum(dnbinom(yi, mu = mu_hat, size = theta, log = TRUE))
    if (is.null(theta)) stop("Para 'negbin' debes indicar el parámetro theta (ej. fit_nb$theta)")
    loglik <- lgamma(yi + theta) - lgamma(theta) - lgamma(yi + 1) +
      theta * log(theta / (theta + mu_hat)) +
      yi * log(mu_hat / (theta + mu_hat))
    return(sum(loglik))
    
  } else {
    stop("modelo debe ser 'poisson', 'quasipoisson' o 'negbin'")
  }
}

############################################################3
#Empezamos con el GLM 
############################################################3
############################################################
#Ridge - Log-Likelihood-Poisson_/quasi-poisson/binomial-negativa
#############################################################
# Definimos la función de coste de Log-Verosimilitud Negativa Penalizada
f_loglik_ridge_conteos <- function(params, x, y, lambda,
                                   count_type = "Poisson",
                                   offset = 0,
                                   phi = 1,
                                   theta = NULL) {
  x <- as.matrix(x)
  p <- ncol(x)
  
  # Extraemos el intercepto (beta0) y los p coeficientes (betas)
  beta0 <- params[1]
  betas <- params[2:(p + 1)]
  
  # Si es Binomial Negativa y no se pasa theta fijo, se estima como params[p + 2] en escala log
  if (count_type == "NegBin" && is.null(theta)) {
    if (length(params) < p + 2) {
      stop("Para NegBin sin theta fijo, params debe incluir log(theta) en la posición p + 2")
    }
    theta <- exp(params[p + 2])
  }
  
  # Estandarización de covariables (y NO se centra porque es un conteo >= 0)
  x_c <- scale(x, center = TRUE, scale = TRUE)
  
  # Predictor lineal con offset fijo (coeficiente = 1)
  # Acotamos por arriba para evitar overflow en exp() durante las iteraciones de optim()
  eta <- as.vector(beta0 + x_c %*% betas + offset)
  mu_hat <- exp(pmin(eta, 20))
  
  # Acotamos ligeramente mu_hat por abajo para evitar log(0) = -Inf
  eps <- 1e-15
  mu_hat <- pmax(mu_hat, eps)
  
  # 1. Log-Verosimilitud Negativa (o Quasi-Log-Verosimilitud Negativa) pura
  if (count_type == "Poisson") {
    # -log L = -sum( y * ln(mu_hat) - mu_hat - ln(y!) )
    nll <- -sum(dpois(y, lambda = mu_hat, log = TRUE))
    
  } else if (count_type == "QuasiPoisson") {
    # Quasi-Log-Likelihood negativa escalada por el parámetro de dispersión phi
    nll <- -sum((y * log(mu_hat) - mu_hat) / phi)
    
  } else if (count_type == "NegBin") {
    # -log L = -sum( ln Gamma(y + theta) - ln Gamma(theta) - ln(y!) + ... )
    nll <- -sum(dnbinom(y, mu = mu_hat, size = theta, log = TRUE))
    
  } else {
    stop("count_type debe ser 'Poisson', 'QuasiPoisson' o 'NegBin'")
  }
  
  # 2. Penalización Ridge L2 únicamente sobre los coeficientes betas (sin penalizar beta0)
  penalizacion <- lambda * sum(betas^2)
  
  return(nll + penalizacion)
}

#Probamos un modelo sencillo de glm - logit
mod1 <- glm(ClaimNb ~ BonusMalus_Cat_Bueno + VehAge + DrivAge,
            family = poisson(link = "log"),
            data = train)



#Ahora vamos a probar con el modelo Ridge

#Seleccionar las variables para el modelo ridge (se pueden añadir las que queraís)
vars_x  <- c("BonusMalus_Cat_Bueno", "VehAge", "DrivAge")
X_train <- as.matrix(train[, vars_x])
y_train <- train$ClaimNb
p <- ncol(X_train)

#Primera prueba de optimización de los coefcientes aplicando ridge con lambda = 10
opt_ridge <- optim(par = rep(0, p + 1), 
                   fn = f_loglik_ridge_conteos,
                   x = X_train,
                   y = y_train,
                   lambda = 10,
                   count_type = "Poisson",
                   method = "BFGS")

##################################3
#Parametros
#Ridge 
opt_ridge$par

#Modelo logit
mod1$coef

###################################3
#LogLik
logLik(mod1)
opt_ridge$value #LL + lambda*(suma betas^2)

#############################################################################
#Bloque para probar varios valores de lambda
#############################################################################
#Errores que vamos a calcular 
nombres_errores <- c("LogLik-in", "LogLik-out", "RMSE-in", "RMSE-out")

#Voy a definir una serie de cosas que utilizaremos luego en el bucle 
vars_x  <- c("BonusMalus_Cat_Bueno", "VehAge", "DrivAge") #Variable incluir en el modelo en el training
X_train <- as.matrix(train[, vars_x])
y_train <- train$ClaimNb

X_test  <- as.matrix(test[, vars_x])
y_test  <- test$ClaimNb

p_vars <- ncol(X_train)
x_mean <- colMeans(X_train)
x_sd   <- apply(X_train, 2, sd)

#Valor de lambda:
grid_lambda <- 10^seq(0, 6, length.out = 50)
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
lam <- 0.05
par_init <- c(log(sum(y_train) / sum(train$Exposure)), rep(0, p_vars))

for (i in 1:length(grid_lambda)) {
  if (i %% 10 == 0) {
    cat("Iteración:", i, "de", length(grid_lambda), "\n") 
        #Para medir el tiempo que queda
  }
  lam <- grid_lambda[i] #almaceno el valor de lambda de cada iteracion
  
  # Minimizamos el SSE penalizado numéricamente para el lambda i-ésimo
  opt <- optim(par = par_init, 
               fn = f_loglik_ridge_conteos,
               x = X_train, y = y_train, lambda = lam, 
               count_type = "Poisson", 
               method = "BFGS")
  par_init <- opt$par #valores iniciales para siguiente iteración
  
  
  #Extracción de los parámetros
  beta0_std <- opt$par[1]
  beta_std  <- opt$par[2:(p_vars + 1)]
  
  # Transformación exacta a la escala original de las variables (en enlace log)
  beta_orig  <- beta_std / x_sd
  beta0_orig <- beta0_std - sum(beta_orig * x_mean)
  
  # Guardamos coeficientes en escala original
  res_ridge_LL$betas[i, 1] <- beta0_orig
  res_ridge_LL$betas[i, 2:(p_vars + 1)] <- beta_orig
  
  # Predicciones in-sample (probabilidades de siniestro)
  eta_in    <- as.vector(beta0_orig + X_train %*% beta_orig)
  pi_hat_in <- exp(eta_in)
  
  # Predicciones out-of-sample (probabilidades de siniestro en test)
  eta_out    <- as.vector(beta0_orig + X_test %*% beta_orig)
  pi_hat_out <- exp(eta_out)
  
  # Cálculo de métricas de ajuste y error logLik
  ll_in <- loglik_conteos(mu_hat = pi_hat_in, yi = y_train, modelo = "poisson")
  ll_out <- loglik_conteos(mu_hat = pi_hat_out, yi = y_test, modelo = "poisson")
  
  #RMSE
  rmse_in <- sqrt(mean((train$ClaimNb - pi_hat_in)^2))
  rmse_out <- sqrt(mean((train$ClaimNb - pi_hat_out)^2))
  
  # Almacenamiento
  res_ridge_LL$errores[i, "LogLik-in"] <- ll_in
  res_ridge_LL$errores[i, "LogLik-out"]       <- ll_out
  res_ridge_LL$errores[i, "RMSE-in"]  <- rmse_in
  res_ridge_LL$errores[i, "RMSE-out"] <- rmse_out
}

#Vamos a ver los mejores valores de lambda
which.max(res_ridge_LL$errores[, "LogLik-out"])
which.max(res_ridge_LL$errores[, "LogLik-in"])

which.min(res_ridge_LL$errores[, "RMSE-out"])
which.min(res_ridge_LL$errores[, "RMSE-in"])

res_ridge_LL$betas[, -1]

matplot(log10(grid_lambda), res_ridge_LL$betas[, -1], type = "l", lwd = 2, lty = 1,
        xlab = "log10(lambda)", ylab = "Coeficientes Ridge (escala original)",
        main = "Trayectoria de coeficientes Poisson Ridge")
abline(h = 0, col = "gray50", lty = 2)
legend("bottomright", legend = vars_x, col = 1:p_vars, lty = 1, lwd = 2, bty = "n")

#Visualización de los resultados
matplot(
  log(grid_lambda),
  abs(res_ridge_LL$betas),
  type="l", lwd = 2,
  lty=1, xlab = "Log-lambda", ylab = "betas")
#Las líneas discontinuas corresponden a los coeficientes 
#obtenidos en el modelo OLS final tras el proceso de selección
#de variables.
abline(h = abs(coef(mod1)), lty = 2,
       col = 1:length(coef(mod1)))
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
coef(mod1)

#Cogiendo los que tienen mejor 
which.max(res_ridge_LL$errores[, "LogLik-out"])
res_ridge_LL$betas[which.max(res_ridge_LL$errores[, "LogLik-out"]),]

which.min(res_ridge_LL$errores[, "RMSE-out"])
res_ridge_LL$betas[which.min(res_ridge_LL$errores[, "RMSE-out"]),]




