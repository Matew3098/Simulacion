set.seed(12345)

t1 <- function() {
  rexp(1, 1/6)
}
t2 <- function() {
  rexp(1, 1/8)
}
t3 <- function() {
  rexp(1, 1/10)
}
t4 <- function() {
  rexp(1, 1/5)
}

empaque <- function() {
  t <- t1()
  k <- 1
  if (runif(1) <= 0.85) {
    t <- t + t2()
    k <- k + 1
    if (runif(1) <= 0.70) {
      t <- t + t3()
      k <- k + 1
      if (runif(1) <= 0.60) {
        t <- t + t4()
        k <- k + 1
      }
    }
  }
  return(c(tiempo = t, etapas = k))
}

pph <- function(T, lambda){
  t <- 0
  I <- 0
  S <- c()
  while(t < T){
    I <- I + 1
    S[I] <- t
    t <- t + (-1/lambda)*log(runif(1))
  }
  return(S)
}

N <- 10000

tiempos_sum <- numeric(N)
ordenes   <- numeric(N)
tiempos   <- c()
etapas    <- c()

for (i in 1:N) {
  arribos <- pph(8, 4)
  n_ordenes <- length(arribos)
  ordenes[i] <- n_ordenes
  
  if (n_ordenes > 0) {
    resultados <- replicate(n_ordenes, empaque())
    
    tiempos_turno <- resultados["tiempo", ]
    etapas_turno  <- resultados["etapas", ]
    
    tiempos_sum[i] <- sum(tiempos_turno)
    
    tiempos <- c(tiempos, tiempos_turno)
    etapas  <- c(etapas, etapas_turno)
  } else {
    tiempos_sum[i] <- 0
  }
}

# Por orden individual
cat("Media:       ", mean(tiempos), "\n")
cat("Varianza:    ", var(tiempos), "\n")
cat("Percentil 90:", quantile(tiempos, 0.90), "\n\n")

# Condicionales
ordenes_30min <- etapas[tiempos >= 30]
prob3_etapas <- mean(ordenes_30min >= 3)

esp_cond <- mean(tiempos_sum[ordenes >= 35])

cat("P(k >= 3 | Tiempo >= 30):      ", prob3_etapas, "\n")
cat("E[Suma tiempos | N(8) >= 35]:  ", esp_cond, "\n")


# Ejercicio 2

# a
lambda <- function(t) {
  return(5 + 1 / (1 + (t - 5)^2))
}

ppnh <- function(T, lambda_max = 6) {
  t <- 0
  S <- numeric(0)
  
  while (TRUE) {
    t <- t - (1 / lambda_max) * log(runif(1))
    if (t > T) break
    
    if (runif(1) <= lambda(t) / lambda_max) {
      S <- c(S, t)
    }
  }
  return(S)
}

# b
set.seed(12345)
T_jornada <- 8 
N_jornadas <- 10000

jornadas_ppnh <- replicate(N_jornadas, ppnh(T_jornada, lambda_max = 6), simplify = FALSE)

arribos_por_jornada <- sapply(jornadas_ppnh, length)

cat("Media de arribos por jornada:   ", mean(arribos_por_jornada), "\n")
cat("Varianza de arribos por jornada:", var(arribos_por_jornada), "\n")

