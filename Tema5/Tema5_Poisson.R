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



############################################################3
#Empezamos con el GLM 
############################################################3
#Generamos un modelo con la cte + 1 variable + offset(Exposicion)
mod1 <- glm(ClaimNb ~ BonusMalus_Cat_Bueno + offset(log(Exposure)),
            family = poisson(link = "log"),
            data = train)

summary(mod1)

#Recordar que al tratarse de un modelo log, para obtener el numero siniestros
#log(ni) = XB; ni = exp(XB)
xb <- mod1$coef[1] + mod1$coef[2]*train$BonusMalus_Cat_Bueno[1] + 
  log(train$Exposure[1])
exp(xb)

mod1$fitted.values[1]

#Deben de coincidir los siniestros estimados con los reales:
sum(fitted(mod1))
sum(train$ClaimNb)

#Por lo que la tasa media real coincide con la estimada: 
sum(fitted(mod1))/ sum(train$Exposure)
sum(train$ClaimNb)/ sum(train$Exposure)

#Luego otra cosa importante es que la función de Log-Likelihood es valida para 
#todas las opciones de poisson, quasi-poisson y binomial-negativa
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

#Hacemos una prueba para ver que funciona
loglik_conteos(mu_hat = mod1$fitted.values, yi = train$ClaimNb, 
               modelo = "poisson")

#Utilizando funciones internas de R
logLik(mod1)

summary(mod1)

# ==============================================================================
# 3. DIAGNÓSTICOS: DEVIANCE, CHI-CUADRADO DE PEARSON Y DISPERSIÓN
# ==============================================================================

# --- A. Contraste de significación global frente al modelo nulo (LRT / Deviance) ---
D_nula <- mod1$null.deviance      # Deviance del modelo solo con constante
D_res  <- mod1$deviance           # Residual Deviance del modelo ajustado
dif_D  <- D_nula - D_res                # Reducción de deviance (estadístico G^2)
dif_gl <- mod1$df.null - mod1$df.residual # Grados de libertad (1)
crit_chi <- qchisq(0.95, df = dif_gl)   # Valor crítico Chi-cuadrado al 95% (3.8415)
p_val_LRT <- pchisq(dif_D, df = dif_gl, lower.tail = FALSE)

mod1$deviance 
crit_chi

#Si Deviance < Chi-cuadrado, primera aproximación de buen ajuste
#en caso contrario no es la mejor opción

# --- B. Estadístico Chi-cuadrado de Pearson (X^2) y Parámetro de Dispersión (phi) ---
# En Poisson, Var(Y_i) = mu_i, por lo que el residuo de Pearson es (y_i - mu_i)/sqrt(mu_i)
X2_pearson <- sum(residuals(mod1, type = "pearson")^2)
gl_res     <- mod1$df.residual

# Estimador alternativo basado en la Deviance (phi_hat_D = D_res / (n - p))
phi_deviance <- D_res / gl_res

phi_deviance
#Da un valor debajo de 1, debido a que hay muchos zeros en el numero de siniestros.
#Por lo tanto, en datos de pólizas individuales con muchos ceros, 
#la deviance residual no sigue una distribución $\chi^2_{n-p}$ y 
#el estimador $\hat{\phi}_D$ no es consistente para medir la dispersión. 
#Para saber si realmente hay sobredispersión debes mirar phi_pearson ($\hat{\phi}_P$), 
#que sí es un estimador consistente.

# Estimador de dispersión de Pearson (phi_hat_P = X^2 / (n - p))
phi_pearson <- X2_pearson / gl_res
phi_pearson

#phi_pearson > 1 significa que existe sobredispersión en los datos respecto al modelo Poisson ajustado:

res_p <- residuals(mod1, type = "pearson")
plot(fitted(mod1)[1:10000], res_p[1:10000], pch = 19, cex = 0.4,
     col = adjustcolor("royalblue", 0.35),
     xlab = "Valores ajustados (mu_hat)", ylab = "Residuos de Pearson",
     main = "Residuos de Pearson vs Ajustados (NB)")
abline(h = 0, col = "firebrick", lwd = 2, lty = 2)

#########################################################################
# MODELO QUASI-POISSON (CORRECCIÓN DE SOBREDISPERSIÓN)
#########################################################################
mod2 <- glm(ClaimNb ~ BonusMalus_Cat_Bueno + offset(log(Exposure)),
            family = quasipoisson(link = "log"),
            data = train)

summary(mod2)

# ------------------------------------------------------------------------------
# 1. Los coeficientes (beta_hat) son IDÉNTICOS a los de Poisson (mod1),
#    ya que el parámetro phi cancela en las ecuaciones de estimación.
cbind(Poisson = coef(mod1), QuasiPoisson = coef(mod2))

# 2. Al no cambiar beta_hat, los valores ajustados (mu_hat) y la propiedad
#    de equilibrio (siniestros estimados == reales) también se mantienen:
all.equal(fitted(mod1), fitted(mod2))
sum(fitted(mod2)) / sum(train$Exposure)
sum(fitted(mod1)) / sum(train$Exposure)

# ------------------------------------------------------------------------------
# B. QUÉ CAMBIA EN QUASI-POISSON: DISPERSIÓN, ERRORES ESTÁNDAR Y ESTADÍSTICO t
# ------------------------------------------------------------------------------
# 1. R toma automáticamente como parámetro de dispersión el phi_pearson calculado antes:
phi_qpois <- summary(mod2)$dispersion
c(phi_pearson_manual = phi_pearson, phi_R_quasipoisson = phi_qpois)

# 2. Los errores estándar (Std. Error) de Poisson se multiplican por sqrt(phi_hat):
se_pois  <- summary(mod1)$coefficients[, "Std. Error"]
se_qpois <- summary(mod2)$coefficients[, "Std. Error"]

cbind(SE_Poisson      = se_pois,
      SE_QuasiPoisson = se_qpois,
      Factor_Escala   = se_qpois / se_pois,
      Raiz_Phi        = sqrt(phi_qpois))

D_nula <- mod2$null.deviance      # Deviance del modelo solo con constante
D_res  <- mod2$deviance           # Residual Deviance del modelo ajustado
dif_D  <- D_nula - D_res                # Reducción de deviance (estadístico G^2)
dif_gl <- mod2$df.null - mod1$df.residual # Grados de libertad (1)
crit_chi <- qchisq(0.95, df = dif_gl)   # Valor crítico Chi-cuadrado al 95% (3.8415)
p_val_LRT <- pchisq(dif_D, df = dif_gl, lower.tail = FALSE)

mod2$deviance 
crit_chi

#Si Deviance < Chi-cuadrado, primera aproximación de buen ajuste
#en caso contrario no es la mejor opción

# --- B. Estadístico Chi-cuadrado de Pearson (X^2) y Parámetro de Dispersión (phi) ---
# En Poisson, Var(Y_i) = mu_i, por lo que el residuo de Pearson es (y_i - mu_i)/sqrt(mu_i)
X2_pearson <- sum(residuals(mod2, type = "pearson")^2)
gl_res     <- mod2$df.residual

# Estimador alternativo basado en la Deviance (phi_hat_D = D_res / (n - p))
phi_deviance <- D_res / gl_res

phi_deviance
#Da un valor debajo de 1, debido a que hay muchos zeros en el numero de siniestros.
#Por lo tanto, en datos de pólizas individuales con muchos ceros, 
#la deviance residual no sigue una distribución $\chi^2_{n-p}$ y 
#el estimador $\hat{\phi}_D$ no es consistente para medir la dispersión. 
#Para saber si realmente hay sobredispersión debes mirar phi_pearson ($\hat{\phi}_P$), 
#que sí es un estimador consistente.

# Estimador de dispersión de Pearson (phi_hat_P = X^2 / (n - p))
phi_pearson <- X2_pearson / gl_res
phi_pearson

#phi_pearson > 1 significa que existe sobredispersión en los datos respecto al modelo Poisson ajustado:


# Evaluamos la Quasi-Log-Likelihood (QLL) usando nuestra función ya definida:
loglik_conteos(mu_hat = mod2$fitted.values, yi = train$ClaimNb,
               modelo = "quasipoisson", phi = phi_qpois)

res_p <- residuals(mod2, type = "pearson")
plot(fitted(mod2)[1:10000], res_p[1:10000], pch = 19, cex = 0.4,
     col = adjustcolor("royalblue", 0.35),
     xlab = "Valores ajustados (mu_hat)", ylab = "Residuos de Pearson",
     main = "Residuos de Pearson vs Ajustados (NB)")
abline(h = 0, col = "firebrick", lwd = 2, lty = 2)


###################################################################
# MODELO BINOMIAL NEGATIVA (HETEROGENEIDAD POISSON-GAMMA)
###################################################################
library(MASS)

# Ajustamos el modelo Binomial Negativa con offset(log(Exposure))
# Nota: En datasets grandes (~474k filas), glm.nb() puede tardar unos segundos
# porque estima alternativamente los betas y el parámetro de forma theta.
mod3 <- glm.nb(ClaimNb ~ BonusMalus_Cat_Bueno + offset(log(Exposure)),
               data = train)
summary(mod3)

xb <- mod3$coef[1] + mod3$coef[2]*train$BonusMalus_Cat_Bueno[1] + 
  log(train$Exposure[1])
exp(xb)

mod3$fitted.values[1]

# ------------------------------------------------------------------------------
# A. PARÁMETRO DE FORMA (theta) Y ESTRUCTURA DE VARIANZA
# ------------------------------------------------------------------------------
# En glm.nb(), R estima 'theta' (llamado alpha en Wüthrich & Merz):
# Var(Y_i) = mu_i + (mu_i^2) / theta
# Si theta -> Infinito, la Binomial Negativa converge a Poisson pura.
theta_nb <- mod3$theta
se_theta <- mod3$SE.theta

c(Theta_NB = theta_nb, SE_Theta = se_theta)

# ------------------------------------------------------------------------------
# B. COEFICIENTES Y PROPIEDAD DE EQUILIBRIO (BALANCE PROPERTY)
# ------------------------------------------------------------------------------
# A diferencia de Quasi-Poisson, los coeficientes de la Binomial Negativa SÍ cambian
# ligeramente respecto a Poisson porque ponderan las observaciones de forma distinta,
# y al no usar el enlace canónico de la NB se pierde ligeramente la balance property:
cbind(Poisson      = coef(mod1),
      QuasiPoisson = coef(mod2),
      NegBin       = coef(mod3))

# Comprobación de siniestros totales y tasa media estimada frente a real:
c(Reales       = sum(train$ClaimNb),
  Est_Poisson  = sum(fitted(mod1)),
  Est_NegBin   = sum(fitted(mod3)))

c(Tasa_Real    = sum(train$ClaimNb) / sum(train$Exposure),
  Tasa_Poisson = sum(fitted(mod1)) / sum(train$Exposure),
  Tasa_NegBin  = sum(fitted(mod3)) / sum(train$Exposure))

# Comprobación de nuestra función loglik_conteos() frente a logLik() de R:
ll_nb_manual <- loglik_conteos(mu_hat = mod3$fitted.values,
                               yi     = train$ClaimNb,
                               modelo = "negbin",
                               theta  = theta_nb)

c(Manual = ll_nb_manual, Interna_R = as.numeric(logLik(mod3)))

D_nula <- mod3$null.deviance      # Deviance del modelo solo con constante
D_res  <- mod3$deviance           # Residual Deviance del modelo ajustado
dif_D  <- D_nula - D_res                # Reducción de deviance (estadístico G^2)
dif_gl <- mod3$df.null - mod1$df.residual # Grados de libertad (1)
crit_chi <- qchisq(0.95, df = dif_gl)   # Valor crítico Chi-cuadrado al 95% (3.8415)
p_val_LRT <- pchisq(dif_D, df = dif_gl, lower.tail = FALSE)

mod3$deviance 
#Da un valor debajo de 1, debido a que hay muchos zeros en el numero de siniestros.
#Por lo tanto, en datos de pólizas individuales con muchos ceros, 
#la deviance residual no sigue una distribución $\chi^2_{n-p}$ y 
#el estimador $\hat{\phi}_D$ no es consistente para medir la dispersión. 
#Para saber si realmente hay sobredispersión debes mirar phi_pearson ($\hat{\phi}_P$), 
#que sí es un estimador consistente.

# Estimador de dispersión de Pearson (phi_hat_P = X^2 / (n - p))
phi_pearson <- X2_pearson / gl_res
phi_pearson

#Si Deviance < Chi-cuadrado, primera aproximación de buen ajuste
#en caso contrario no es la mejor opción

# --- B. Estadístico Chi-cuadrado de Pearson (X^2) y Parámetro de Dispersión (phi) ---
# En Poisson, Var(Y_i) = mu_i, por lo que el residuo de Pearson es (y_i - mu_i)/sqrt(mu_i)
X2_pearson <- sum(residuals(mod3, type = "pearson")^2)
gl_res     <- mod3$df.residual

# Estimador alternativo basado en la Deviance (phi_hat_D = D_res / (n - p))
phi_deviance <- D_res / gl_res

phi_deviance

print(comparativa)

#install.packages("statmod")
library(statmod)
sub_mod1 <- update(mod1, data = train)
res_q <- statmod::qresiduals(sub_mod1)

res_p <- residuals(mod3, type = "pearson")
plot(fitted(mod3)[1:10000], res_p[1:10000], pch = 19, cex = 0.4,
     col = adjustcolor("royalblue", 0.35),
     xlab = "Valores ajustados (mu_hat)", ylab = "Residuos de Pearson",
     main = "Residuos de Pearson vs Ajustados (NB)")
abline(h = 0, col = "firebrick", lwd = 2, lty = 2)



#########################################################################
#CROSS-VALIDATION
#########################################################################
#Ahora una vez llegadas aquí vamos a evaluar diferentes medidas de bondad de ajuste: 
#Medidas no penalizadas 
logLik(mod1)
logLik(mod2)
logLik(mod3)

deviance(mod1)
deviance(mod2)
deviance(mod3)

#Medidas penalizadas
AIC(mod1)
AIC(mod2)
AIC(mod3)

BIC(mod1)
BIC(mod2)
BIC(mod3)

pred_train_m1 <- fitted(mod1)
pred_train_m2 <- fitted(mod2)
pred_train_m3 <- fitted(mod3)

#vamos a calcular la deviance-loss $d_{\text{Pois}}(y_i, \hat{\mu}_i) = 2[y_i \ln(y_i / \hat{\mu}_i) - (y_i - \hat{\mu}_i)]$
loss_deviance_pois <- function(y, mu) {
  eps <- 1e-15
  mu <- pmax(mu, eps)
  term1 <- ifelse(y == 0, 0, y * log(y / mu))
  mean(2 * (term1 - (y - mu)))
}

loss_deviance_pois(train$ClaimNb, pred_train_m1)*100
loss_deviance_pois(train$ClaimNb, pred_train_m2)*100
loss_deviance_pois(train$ClaimNb, pred_train_m3)*100

#Medidas no penalizadas

#RMSE, MAE, MAPE, R^2 (Error Cuadrático Medio en número de siniestros) ---
sqrt(mean((train$ClaimNb - pred_train_m1)^2))
sqrt(mean((train$ClaimNb - pred_train_m2)^2))
sqrt(mean((train$ClaimNb - pred_train_m3)^2))
                       
#Ahora podemos replicar estas medidas de loss-deviance y medidas no penalizadas 
#fuera de muestra 
pred_test_m1  <- predict(mod1, newdata = test, type = "response")
pred_test_m2  <- predict(mod2, newdata = test, type = "response")
pred_test_m3  <- predict(mod3, newdata = test, type = "response")

loss_deviance_pois(test$ClaimNb, pred_test_m1)*100
loss_deviance_pois(test$ClaimNb, pred_test_m2)*100
loss_deviance_pois(test$ClaimNb, pred_test_m3)*100

#Medidas no penalizadas

#RMSE, MAE, MAPE, R^2 (Error Cuadrático Medio en número de siniestros) ---
sqrt(mean((test$ClaimNb - pred_test_m1)^2))
sqrt(mean((test$ClaimNb - pred_test_m2)^2))
sqrt(mean((test$ClaimNb - pred_test_m3)^2))

#Visualización resultados: 
#ANÁLISIS GRÁFICO EXPLORATORIO: SINIESTRALIDAD POR EDAD Y NIVEL DE ÁREA
# 1. Reconstrucción de la variable categórica Area (A..F) desde tus dicotómicas
data$Area <- ifelse(data$Area_A == 1, "A",
                    ifelse(data$Area_B == 1, "B",
                           ifelse(data$Area_C == 1, "C",
                                  ifelse(data$Area_D == 1, "D",
                                         ifelse(data$Area_E == 1, "E", "F")))))
data$Area <- factor(data$Area, levels = c("A", "B", "C", "D", "E", "F"))

# Acotamos DrivAge a 90 años (estándar actuarial) para evitar ruido en edades extremas con poca exposición
data$DrivAge_cap <- pmin(data$DrivAge, 90)

# ==============================================================================
# CÁLCULOS AGREGADOS POR EDAD (DrivAge) Y POR ÁREA (Area)
# ==============================================================================

# --- A. Por Edad del Conductor (DrivAge_cap) ---
ages <- sort(unique(train$DrivAge))

claimNb_edad <- matrix(NA, nrow = length(ages), ncol= 4, 
                       dimnames = list(ages, c("real", "mod1", "mod2", "mod3")))
#mhat = porcentaje siniestralidad 
mhat_edad <- matrix(NA, nrow = length(ages), ncol= 4, 
                       dimnames = list(ages, c("real", "mod1", "mod2", "mod3")))

train$mod1 <- fitted.values(mod1)
train$mod2 <- fitted.values(mod2)
train$mod3 <- fitted.values(mod3)

i <- 1
for (i in 1:length(ages)) {
  claimNb_edad[i, 1] <- sum(train[train$VehAge == ages[i],]$ClaimNb)
  claimNb_edad[i, 2] <- sum(train[train$VehAge == ages[i],]$mod1)
  claimNb_edad[i, 3] <- sum(train[train$VehAge == ages[i],]$mod2)
  claimNb_edad[i, 4] <- sum(train[train$VehAge == ages[i],]$mod3)
  
  mhat_edad[i, 1] <- sum(train[train$VehAge == ages[i],]$ClaimNb)/sum(train[train$VehAge == ages[i],]$Exposure)
  mhat_edad[i, 2] <- sum(train[train$VehAge == ages[i],]$mod1)/sum(train[train$VehAge == ages[i],]$Exposure)
  mhat_edad[i, 3] <- sum(train[train$VehAge == ages[i],]$mod2)/sum(train[train$VehAge == ages[i],]$Exposure)
  mhat_edad[i, 4] <- sum(train[train$VehAge == ages[i],]$mod3)/sum(train[train$VehAge == ages[i],]$Exposure)
  
}

par(mfrow = c(1,1))
plot(ages, claimNb_edad[,1], type = "p", pch = 19, col = "blue", 
     xlab="ages", ylab = "Siniestros")
lines(ages, claimNb_edad[,2], col = "red")
lines(ages, claimNb_edad[,3], col = "green")
lines(ages, claimNb_edad[,4], col = "black")

par(mfrow = c(1,1))
plot(ages, log(mhat_edad[,1]), type = "p", pch = 19, col = "blue", 
     xlab="ages", ylab = "Siniestros")
lines(ages, log(mhat_edad[,2]), col = "red")
lines(ages, log(mhat_edad[,3]), col = "green")
lines(ages, log(mhat_edad[,4]), col = "black")

