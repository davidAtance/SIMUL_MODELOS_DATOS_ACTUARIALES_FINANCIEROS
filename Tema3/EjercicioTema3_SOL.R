###########################################################3
#Ejercicio respecto a scripts LASSO, RIDGE y ELASTIC-NET
###########################################################
load(file = "Tema3_Credit.RData")

head(Credit)

#Descripción de las variables
# 1.  Income    : Ingresos anuales del cliente (en miles de dólares).
# 2.  Limit     : Límite de crédito concedido en la tarjeta (en dólares).
# 3.  Rating    : Puntuación crediticia / credit score del cliente.
# 4.  Cards     : Número de tarjetas de crédito que posee el cliente.
# 5.  Age       : Edad del cliente (en años).
# 6.  Education : Años de educación formal completados por el cliente.
# 7.  Own       : Régimen de vivienda / propiedad del cliente (Factor: "No", "Yes").
#                 (Nota: en la versión antigua de ISLR esta columna se llamaba 'Gender').
# 8.  Student   : Indica si el cliente es estudiante (Factor: "No", "Yes").
# 9.  Married   : Estado civil del cliente; indica si está casado (Factor: "No", "Yes").
# 10. Region    : Región geográfica de residencia en EE. UU. (Factor: "East", "South", "West").
#                 (Nota: en la versión antigua de ISLR esta columna se llamaba 'Ethnicity').
# 11. Balance   : Saldo medio pendiente en la tarjeta de crédito (en dólares).

sum(is.na(Credit))

sum(duplicated(Credit))



#APARTADO 1)
#a) Realice un análisis descriptivo de la base de datos.
names(Credit)

hist(Credit$Income, breaks = 20, probability = T, col = "lightblue")  
hist(log(Credit$Income), breaks = 20, probability = T, col = "lightblue")  

hist(Credit$Limit, breaks = 20, probability = T, col = "lightblue")

hist(Credit$Rating, breaks = 20, probability = T, col = "lightblue")

hist(Credit$Cards, breaks = 20, probability = T, col = "lightblue")
    
hist(Credit$Age, breaks = 20, probability = T, col = "lightblue")
     
hist(Credit$Education, breaks = 20, probability = T, col = "lightblue")

table(Credit$Own)

table(Credit$Student)

table(Credit$Region)

hist(Credit$Balance, breaks = 20, probability = T, col = "lightblue")

#b) Obtenga estadísticas descriptivas de todas las variables numéricas.
summary(Credit)

#c) Represente histogramas de las variables continuas.


#d) Construya las variables indicadoras (dummies) asociadas a la variable MarcaVehiculo.
# Cards: 1, 2 y 2 o más
Credit$Cards_1 <- ifelse(Credit$Cards == 1, 1, 0)
Credit$Cards_2 <- ifelse(Credit$Cards == 2, 1, 0)
#Credit$Cards_2omas <- ifelse(Credit$Cards >= 2, 1, 0) 
#Esta sobraría su información aparece en el resto.

#Anulo la que no voy a utilizar 
Credit$Cards <- NULL

# Own (régimen de vivienda)
Credit$Own_yes <- ifelse(Credit$Own == "Yes", 1, 0)
#Anulo la que no voy a utilizar 
Credit$Own <- NULL


# Student
Credit$Student_yes <- ifelse(Credit$Student == "Yes", 1, 0)
#Anulo la que no voy a utilizar 
Credit$Student <- NULL


# Married
Credit$Married_yes <- ifelse(Credit$Married == "Yes", 1, 0)
#Anulo la que no voy a utilizar 
Credit$Married <- NULL

# Región
Credit$Region_South <- ifelse(Credit$Region == "South", 1, 0)
Credit$Region_West <- ifelse(Credit$Region == "West", 1, 0)
#Credit$Region_East <- ifelse(Credit$Region == "East", 1, 0)
#Esta sobraría su información aparece en el resto.

#Anulo la que no voy a utilizar 
Credit$Region <- NULL

#Variables finales --- aunque podríamos añadir alguna iteracción
names(Credit)

#######################################################33
#APARTADO 2)
#Dividir la muestre en dos partes 80 y 20 
set.seed(301026)
library(caret)
train_idx <- createDataPartition(Credit$Income, p = 0.80, list = FALSE)

Credit$logIncome <- log(Credit$Income)
Credit$Income <- NULL

#Training
X_train <- Credit[train_idx, ]

#Testing 
X_test <- Credit[-train_idx, ]

#a) Estime el modelo por OLS -- ls clásico y seleccione que variables son significativas
#Utilice como variable Y -- logIncome

#Anulo la que no voy a utilizar Credit$Income <- NULL

mod1 <- lm(logIncome ~ + 1 + ., data = X_train)
summary(mod1)

mod2 <- lm(logIncome ~ + 1 + Limit + Balance + 
           + Student_yes, data = X_train)
summary(mod2)

#b) Calcule una medida penalizada y no penalizada dentro de muestra,
#y fuera de muestra repita también el proceso con solo la que corresponda

########################################################3
#Dentro de muestra
residuos_mod1 <- X_train$logIncome - mod1$fitted.values

residuos <- X_train$logIncome - mod2$fitted.values
#MAPE = 100* 1/n sum(abs((y_real - y_hat)/y_real ))
mape_ols_in <- 100* mean(abs(residuos/X_train$logIncome))
mape_ols_in_mod1 <- 100* mean(abs(residuos_mod1/X_train$logIncome))


mape_ols_in_mod1
mape_ols_in

#AIC y BIC penaliadas 
AIC(mod1)
BIC(mod1)

AIC(mod2)
BIC(mod2)

########################################################3
#Fuera de muestra
yhat_out <- predict(mod2, newdata = X_test)
yhat_out_mod1 <- predict(mod1, newdata = X_test)

residuos_out <- X_test$logIncome - yhat_out
residuos_out_mod1 <- X_test$logIncome - yhat_out_mod1

#MAPE = 100* 1/n sum(abs((y_real - y_hat)/y_real ))
mape_ols_out <- 100* mean(abs(residuos_out/X_test$logIncome))
mape_ols_out_mod1 <- 100* mean(abs(residuos_out_mod1/X_test$logIncome))
mape_ols_out
mape_ols_out_mod1

#APARTADO 3) Ahora utilizando la función que teníamos generada antes de RIDGE:
#y utilizando una rejilla de 20 valores de lambda 0-50. Obtenga:
#a) el lambda que mejores resultados da fuera de muestra. 
#b) Compare los resultados de los coeficientes del modelo del apartado 2 con este. 
#c) compare el MAPE de dentro y fuera de muestra del modelo ridge y OLS. 

f_loglik_ridge <- function(params, x, y, lambda) {
  x <- as.matrix(x)
  p <- ncol(x)
  
  betas <- params[1:p]
  sigma <- params[p+1]
  
  # Control para evitar valores no válidos de la desviación típica
  if (sigma <= 0) return(1e10)
  
  # Centrado idéntico a f_sse_ridge_1var
  x_c <- scale(x, center = TRUE, scale = TRUE)
  y_c <- y - mean(y)
  mu <- x_c %*% betas
  
  # 1. Log-Verosimilitud Negativa Gaussiana pura (sin penalizar)
  # -log L = (n/2)*log(2*pi*sigma^2) + SSE / (2*sigma^2)
  nll <- -sum(dnorm(y_c, mean = mu, sd = sigma, log = TRUE))
  
  # 2. Penalización Ridge L2 sobre beta1 escalada por la varianza sigma^2
  penalizacion <- (lambda / (2 * sigma^2)) * sum(betas^2)
  
  return(nll + penalizacion)
}

X_train2 <- X_train[, !names(X_train) %in% "logIncome"] 
y_train <- X_train[, names(X_train) %in% "logIncome"]

X_test2 <- X_test[, !names(X_test) %in% "logIncome"] 
y_test <- X_test[, names(X_test) %in% "logIncome"]


#solo voy a dejar las variables que han salido significativas
p_vars <- ncol(X_test2)
grid_lambda <- seq(0, 50, length.out = 20)
grid_lambda

mape_ridge_LL <- list(betas = matrix(NA, nrow = length(grid_lambda), ncol = p_vars + 1, 
                                     dimnames = list(c(1:length(grid_lambda)), 
                                                     c("b0", names(X_train2)))), 
                      errores = matrix(NA, nrow = length(grid_lambda), ncol = 4, 
                                       dimnames = list(c(1:length(grid_lambda)), 
                                                       c("lambda", "LL-in-ridge", "MAPE-in", "MAPE-out"))))



#Genero una serie de cosas que voy a usar dentro: 
X_mat <- as.matrix(X_train2)
x_mean <- colMeans(X_mat)
x_sd   <- apply(X_mat, 2, sd)
X_test2 <- as.matrix(X_test2)

# Bucle sobre los 50 valores de lambda
i <- 1
for (i in 1:length(grid_lambda)) {
  if (i %% 10 == 0) {
    cat("Iteración:", i, "de ", length(grid_lambda),"\n") #Para medir el tiempo que queda
  }
  lam <- grid_lambda[i] #almaceno el valor de lambda de cada iteracion
  
  # Minimizamos el SSE penalizado numéricamente para el lambda i-ésimo
  opt <- optim(par = c(rep(0, p_vars), sd(y_train)), 
               fn = f_loglik_ridge,
               x = X_mat, y = y_train, lambda = lam, 
               method = "BFGS")
  
  beta_std <- opt$par[1:p_vars]
  beta_orig <- beta_std / x_sd
  beta0_orig <- mean(y_train) - sum(beta_orig * x_mean)
  
  # Guardamos los coeficientes 
  mape_ridge_LL$betas[i, 1] <- beta0_orig
  mape_ridge_LL$betas[i, 2:(p_vars + 1)] <- beta_orig
  
  #y el SSE no penalizado (medida de ajuste del modelo)
  yhat_in <- beta0_orig + X_mat %*% beta_orig 
  yhat_out <- beta0_orig + X_test2 %*% beta_orig
  
  resid_in <- (y_train - yhat_in)
  resid_out <- (y_test - yhat_out)
  
  mape_ridge_LL$errores[i, 1] <- grid_lambda[i]
  mape_ridge_LL$errores[i, 2] <- opt$value
  mape_ridge_LL$errores[i, 3] <- 100* mean(abs(resid_in/y_train))
  mape_ridge_LL$errores[i, 4] <- 100* mean(abs(resid_out/y_test))
  
}

#Valor que da los mejores resultados de lambda fuera de muestra: 
which.min(mape_ridge_LL$errores[, 4])

mape_ridge_LL$errores[1, ] #--- #lambda = 0
  
#Coeficientes anteriores 
coef(mod1)
mape_ridge_LL$betas[1,]

#DENTRO DE MUESTRA
mape_ridge_in <- mape_ridge_LL$errores[1, 3] 
mape_ridge_in
mape_ols_in

#DENTRO DE MUESTRA
mape_ridge_out <- mape_ridge_LL$errores[1, 4] 
mape_ridge_out
mape_ols_out

#APARTADO 4) Ahora utilizando la función que teníamos generada antes de LASSO
#y utilizando una rejilla de 20 valores de lambda 0-50. Obtenga:
#a) el lambda que mejores resultados da fuera de muestra. 
#b) Compare los resultados de los coeficientes del modelo del apartado 2,3 con este. 
#c) compare el MAPE de dentro y fuera de muestra del modelo ridge, lasso y OLS. 
f_loglik_lasso <- function(params, x, y, lambda) {
  x <- as.matrix(x)
  p <- ncol(x)
  
  betas <- params[1:p]
  sigma <- params[p+1]
  
  # Control para evitar valores no válidos de la desviación típica
  if (sigma <= 0) return(1e10)
  
  # Centrado idéntico a f_sse_ridge_1var
  x_c <- scale(x, center = TRUE, scale = TRUE)
  y_c <- y - mean(y)
  mu <- x_c %*% betas
  
  # 1. Log-Verosimilitud Negativa Gaussiana pura (sin penalizar)
  # -log L = (n/2)*log(2*pi*sigma^2) + SSE / (2*sigma^2)
  nll <- -sum(dnorm(y_c, mean = mu, sd = sigma, log = TRUE))
  
  # 2. Penalización Ridge L2 sobre beta1 escalada por la varianza sigma^2
  penalizacion <- (lambda / (2 * sigma^2)) * sum(abs(betas))
  
  return(nll + penalizacion)
}

mape_lasso_LL <- list(betas = matrix(NA, nrow = length(grid_lambda), ncol = p_vars + 1, 
                                     dimnames = list(c(1:length(grid_lambda)), 
                                                     c("b0", names(X_train2)))), 
                      errores = matrix(NA, nrow = length(grid_lambda), ncol = 4, 
                                       dimnames = list(c(1:length(grid_lambda)), 
                                                       c("lambda", "LL-in-lasso", "MAPE-in", "MAPE-out"))))



#Genero una serie de cosas que voy a usar dentro: 
X_mat <- as.matrix(X_train2)
x_mean <- colMeans(X_mat)
x_sd   <- apply(X_mat, 2, sd)
X_test2 <- as.matrix(X_test2)

# Bucle sobre los 50 valores de lambda
i <- 1
for (i in 1:length(grid_lambda)) {
  if (i %% 10 == 0) {
    cat("Iteración:", i, "de ", length(grid_lambda),"\n") #Para medir el tiempo que queda
  }
  lam <- grid_lambda[i] #almaceno el valor de lambda de cada iteracion
  
  # Minimizamos el SSE penalizado numéricamente para el lambda i-ésimo
  opt <- optim(par = c(rep(0, p_vars), sd(y_train)), 
               fn = f_loglik_lasso,
               x = X_mat, y = y_train, lambda = lam, 
               method = "BFGS")
  
  beta_std <- opt$par[1:p_vars]
  beta_orig <- beta_std / x_sd
  beta0_orig <- mean(y_train) - sum(beta_orig * x_mean)
  
  # Guardamos los coeficientes 
  mape_lasso_LL$betas[i, 1] <- beta0_orig
  mape_lasso_LL$betas[i, 2:(p_vars + 1)] <- beta_orig
  
  #y el SSE no penalizado (medida de ajuste del modelo)
  yhat_in <- beta0_orig + X_mat %*% beta_orig 
  yhat_out <- beta0_orig + X_test2 %*% beta_orig
  
  resid_in <- (y_train - yhat_in)
  resid_out <- (y_test - yhat_out)
  
  mape_lasso_LL$errores[i, 1] <- grid_lambda[i]
  mape_lasso_LL$errores[i, 2] <- opt$value
  mape_lasso_LL$errores[i, 3] <- 100* mean(abs(resid_in/y_train))
  mape_lasso_LL$errores[i, 4] <- 100* mean(abs(resid_out/y_test))
  
}

#Valor que da los mejores resultados de lambda fuera de muestra: 
which.min(mape_lasso_LL$errores[, 4])

mape_lasso_LL$errores[1, ] #--- #lambda = 0

#Coeficientes anteriores 
coef(mod1)
mape_ridge_LL$betas[1,]
mape_lasso_LL$betas[1,]

#DENTRO DE MUESTRA
mape_lasso_in <- mape_lasso_LL$errores[1, 3] 
mape_lasso_in
mape_ridge_in
mape_ols_in

#DENTRO DE MUESTRA
mape_lasso_out <- mape_lasso_LL$errores[1, 4] 
mape_lasso_out
mape_ridge_out
mape_ols_out

#APARTADO 5) Ahora utilizando la función que teníamos generada antes de Elastic-Net
#y utilizando una rejilla de 20 valores de lambda 0-50 y 
#estos valores de alpha <- c(0,0.3,0.6,1). 
alpha <- c(0,0.25,0.5,0.75,1)
grid_alpha <- alpha
#Obtenga:
#a) el lambda y alpha que mejores resultados da fuera de muestra. 
#b) Compare los resultados de los coeficientes del modelo del apartado 2,3,4 con este. 
#c) compare el MAPE de dentro y fuera de muestra del modelo Elastic-Net, ridge, lasso y OLS. 
#d) Cuál de las tres alternativas eligiría y porqué?. 

f_loglik_elasticnet <- function(params, x, y, lambda, alpha) {
  x <- as.matrix(x)
  p <- ncol(x)
  
  betas <- params[1:p]
  sigma <- params[p+1]
  
  # Control para evitar valores no válidos de la desviación típica
  if (sigma <= 0) return(1e10)
  
  # Centrado idéntico a f_sse_ridge_1var
  x_c <- scale(x, center = TRUE, scale = TRUE)
  y_c <- y - mean(y)
  mu <- x_c %*% betas
  
  # 1. Log-Verosimilitud Negativa Gaussiana pura (sin penalizar)
  # -log L = (n/2)*log(2*pi*sigma^2) + SSE / (2*sigma^2)
  nll <- -sum(dnorm(y_c, mean = mu, sd = sigma, log = TRUE))
  
  # 2. Penalización Elastic-Net L2 sobre beta1 escalada por la varianza sigma^2
  penalizacion <- (lambda/(2*sigma^2))*(alpha * sum(abs(betas)) + 
                                          (1-alpha) * sum(betas^2))
  return(nll + penalizacion)
}


nrep <- length(grid_alpha)*length(grid_lambda)

mape_elasticnet_LL <- list(betas = matrix(NA, nrow = nrep, ncol = p_vars + 1, 
                                          dimnames = list(c(1:nrep), 
                                                          c("b0", names(X_train2)))), 
                           errores = matrix(NA, nrow = nrep, ncol = 5, 
                                            dimnames = list(c(1:nrep), 
                                                            c("lambda", "alpha", "LL-in-lasso", "MAPE-in", "MAPE-out"))))



total_iter <- nrep # p. ej. 5 * 100 = 500

k <- 1; iter_count <- 0
i <- a <- 1
for(a in 1:length(grid_alpha)){
  
  alpha <- grid_alpha[a]
  
  for (i in 1:length(grid_lambda)) {
    # Incrementamos el contador global en cada paso de lambda
    iter_count <- iter_count + 1
    
    # Mostramos el progreso cada 10 iteraciones globales
    if (iter_count %% 10 == 0) {
      cat("Iteración:", iter_count, "de", total_iter, "\n") # Mide el tiempo restante
    }
    
    lam <- grid_lambda[i]
    # Minimizamos el SSE penalizado numéricamente para el lambda i-ésimo
    
    opt <- optim(par = c(rep(0, p_vars), sd(y_train)), 
                 fn = f_loglik_elasticnet,
                 x = X_mat, y = y_train, 
                 lambda = lam, alpha = alpha,
                 method = "BFGS")
    
    beta_std <- opt$par[1:p_vars]
    beta_orig <- beta_std / x_sd
    beta0_orig <- mean(y_train) - sum(beta_orig * x_mean)
    sigma_hat <- opt$par[p_vars+1]
    
    # Guardamos los coeficientes 
    mape_elasticnet_LL$betas[k, ] <- c(beta0_orig, 
                                       beta_orig)
    
    #y el SSE no penalizado (medida de ajuste del modelo)
    yhat_in <- beta0_orig + X_mat %*% beta_orig 
    yhat_out <- beta0_orig + X_test2 %*% beta_orig
    
    resid_in <- (y_train - yhat_in)
    resid_out <- (y_test - yhat_out)
    
    mape_elasticnet_LL$errores[k, ] <- c(grid_lambda[i], 
                                         grid_alpha[a], 
                                         opt$value, 
                                         100* mean(abs(resid_in/y_train)), 
                                         100* mean(abs(resid_out/y_test)))
    
    k <- k + 1
  }}

#Valor que da los mejores resultados de lambda fuera de muestra: 
which.min(mape_elasticnet_LL$errores[, 5])

library(scatterplot3d)
scatterplot3d(
  x = mape_elasticnet_LL$errores[,1],
  y = mape_elasticnet_LL$errores[,2],
  z = mape_elasticnet_LL$errores[,5],
  pch = 19,
  color = "blue",
  xlab = expression(lambda),
  ylab = expression(alpha),
  zlab = "MAPE out"
)

library(ggplot2)

#También puedo verlo en mapa de calor 
en_ggplot <- as.data.frame(mape_elasticnet_LL$errores)
ggplot(en_ggplot,
       aes(x = lambda,
           y = alpha,
           fill = `MAPE-out`)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(
    x = expression(lambda),
    y = expression(alpha),
    fill = "MAPE out"
  ) +
  theme_minimal()

mape_elasticnet_LL$errores[1, ] #--- #lambda = 0 y alpha = 0

#Coeficientes anteriores 
coef(mod1)
mape_ridge_LL$betas[1,]
mape_lasso_LL$betas[1,]
mape_elasticnet_LL$betas[1,]

#DENTRO DE MUESTRA
mape_elasticnet_in <- mape_elasticnet_LL$errores[1, 4] 

mape_elasticnet_in
mape_lasso_in
mape_ridge_in
mape_ols_in

#DENTRO DE MUESTRA
mape_elasticnet_out <- mape_elasticnet_LL$errores[1, 4] 
mape_elasticnet_out
mape_lasso_out
mape_ridge_out
mape_ols_out

