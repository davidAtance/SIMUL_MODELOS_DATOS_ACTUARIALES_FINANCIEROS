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
#b) Obtenga estadísticas descriptivas de todas las variables numéricas.
#c) Represente histogramas de las variables continuas.
#d) Construya las variables indicadoras (dummies) asociadas a la variable MarcaVehiculo.

names(Credit)

Income  
Limit     
Rating    
Cards     
Age      
Education
Own       
Student
Married
Region
Balance

#######################################################33
#APARTADO 2)
#Dividir la muestre en dos partes 80 y 20 
set.seed(301026)
#a) Estime el modelo por OLS -- ls clásico y seleccione que variables son significativas
#Utilice como variable Y -- logIncome
#b) Calcule una medida penalizada y no penalizada dentro de muestra,
#y fuera de muestra repita también el proceso con solo la que corresponda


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



#APARTADO 5) Ahora utilizando la función que teníamos generada antes de Elastic-Net
#y utilizando una rejilla de 20 valores de lambda 0-50 y 
#estos valores de alpha <- c(0,0.25,0.5,0.75,1). 
alpha <- c(0,0.25,0.5,0.75,1)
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