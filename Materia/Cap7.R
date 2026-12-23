# Funcion de tiempos de llegada
Tllegada <- function() {
  return(rgamma(1, shape = 2.631521, rate = 1.280327))
}

# Funcion de tiempos de salida
Tservicio1 <- function() {
  return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}

Tservicio2 <- function() {
  return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}

sle2p <- function(TT){
t <- NNA <- C1 <- C2 <- 0
ES <- c(0)
A <- D <- S <- Tiempos <- c()
TA <- Tllegada()
T1 <- T2 <- Inf
while (ES[1] > 0 | TA < TT){
# Caso 1
      if(TA == min(TA, T1, T2)){
            t <- TA
            NNA <- NNA + 1
            TA <- t + Tllegada()
            A[NNA] <- t
            if(ES[1] == 0){
                  ES <- c(1, NNA, 0)
                  TS1 <- Tservicio1()
                  T1 <- t + TS1
                  Tiempos[NNA] <- TS1
            } else if(ES[1] == 1 & ES[2] != 0){
                  ES[1] <- 2
                  ES[3] <- NNA
                  TS2 <- Tservicio2()
                  T2 <- t + TS2
                  Tiempos[NNA] <- TS2
            } else if(ES[1] == 1 & ES[3] != 0){
                  ES[1] <- 2
                  ES[2] <- NNA
                  TS1 <- Tservicio1()
                  T1 <- t + TS1
                  Tiempos[NNA] <- TS1
            } else {
                  ES[1] <- ES[1] + 1
                  ES <- c(ES, NNA)
            }
            if(TA > TT){
                TA <- Inf
            }
      }
    # Caso 2
    if(T1 == min(TA, T1, T2)){
        t <- T1
        C1 <- C1 + 1
        D[ES[2]] <- t
        S[ES[2]] <- 1
        if(ES[1] == 1){
            ES <- c(0)
            T1 <- Inf
        } else if(ES[1] == 2){
            ES[1] <- 1
            ES[2] <- 0
            T1 <- Inf
        } else {
            ES[1] <- ES[1] - 1
            ES[2] <- ES[4]
            ES <- ES[-4]
            TS1 <- Tservicio1()
            T1 <- t + TS1
            Tiempos[ES[2]] <- TS1
        }
    }
    # Caso 3
    if(T2 == min(TA, T1, T2)){
        t <- T2
        C2 <- C2 + 1
        D[ES[3]] <- t
        S[ES[3]] <- 2
        if(ES[1] == 1){
            ES <- c(0)
            T2 <- Inf
        } else if(ES[1] == 2){
            ES[1] <- 1
            ES[3] <- 0
            T2 <- Inf
        } else {
            ES[1] <- ES[1] - 1
            ES[3] <- ES[4]
            ES <- ES[-4]
            TS2 <- Tservicio2()
            T2 <- t + TS2
            Tiempos[ES[3]] <- TS2
        }
    }
}
    return(list(TArribo = A, TSalida = D, Servidor = S, Duracion = Tiempos))
}



# Suponemos que el sistema diariamente opera en un periodo de 8 horas
# Inicia operaciones a las 9:00 y cierra el servicio a las 17:00
# Buscamos estimar la hora en que el último cliente sale del sistema
# Nivel de confianza: 95%
# Buscamos que nuestra respuesta estimada no difiera del valor real en no más de 15 segundos
set.seed(12345)
k <- 1
desviacion <- 0
m <- 0
resultados <- c()
condicion <- TRUE
tiempromedio <- 0

# Proceso que actualiza la media y desviacion con todos los datos en cada iteración
system.time(while(condicion){
  resultados <- c(resultados, max(sle2p(TT = 8*60)$TSalida))
  if(k >= 30){
    desviacion <- sd(resultados)
    tiempromedio <- mean(resultados)
    if(qnorm(0.975)*desviacion/sqrt(k) < 0.25){
      condicion <- FALSE
    }
  }
  k <- k + 1
})

# Proceso que actualiza la media y desviacion con el dato nuevo con el dato nuevo obtenido en la ultima iteración

k <- 1
desviacion <- 0
m <- 0
resultados <- c()
condicion <- TRUE
tiempromedio <- 0
system.time(while(condicion){
  resultados <- c(resultados, max(sle2p(TT = 8*60)$TSalida))
  if (k == 30){
    media_ini <- mean(resultados)
    sd_ini <- sd(resultados)
  }
  if(k > 30){
    media_new <- media_ini + (resultados[k-1] - media_ini)/(k-1)
    sd_new <- sqrt((1-1/k)*sd_ini^2 + (k+1)*(media_new-media_ini)^2)
    if(qnorm(0.975)*sd_new/sqrt(k) < 0.25){
      condicion <- FALSE
    }
    media_ini <- media_new
    sd_ini <- sd_new
  }
  k <- k + 1
})


# Variables aleatorias Bernooulli
# Si un cliente está en el sistema a las 17:30, su tiempo de salida debe ser superior a 510
# Estamos estimando la probabilidad de que haya un cliente presente a las 17:30
# d = 0.01
d <- 0.002
condicion <- TRUE
va <- c()
ejecuciones <- 0
while(condicion){
  va <- c(va,any(sle2p(TT = 8*60)$TSalida > 510)*1)
  if(ejecuciones >= 30){
    pk <- mean(va)
    if(sqrt(pk*(1-pk)/ejecuciones) < d){
      condicion <- FALSE
    }
  }
  ejecuciones <- ejecuciones + 1
}