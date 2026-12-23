###################################################
# 2 en serie
###################################################
# Función de tiempos de llegada
Tllegada <- function() {
  return(rexp(1, rate = 1 / 5))
}
# Función de tiempos de servicio
Tservicio <- function() {
  return(rexp(1, rate = 1 / 5))
}

sle2s <- function(TT) {
  t <- NNA <- NND <- 0
  A1 <- A2 <- D <- c()
  ES <- c(0, 0)
  TA <- Tllegada()
  T1 <- T2 <- Inf
  while (t <= TT || min(ES) > 0) {
    # Caso 1
    if (TA == min(TA, T1, T2)) {
      t <- TA
      NNA <- NNA + 1
      ES[1] <- ES[1] + 1
      TA <- t + Tllegada()
      if (ES[1] == 1) {
        T1 <- t + Tservicio()
      }
      A1[NNA] <- t
    }
    # Caso 2
    if (T1 == min(T1, T2, TA)) {
      t <- T1
      ES[1] <- ES[1] - 1
      ES[2] <- ES[2] + 1
      if (ES[1] == 0) {
        T1 <- Inf
      } else {
        T1 <- t + Tservicio()
      }
      if (ES[2] == 1) {
        T2 <- t + Tservicio()
      }
      A2[NNA - ES[1]] <- t
    }
    # Caso 3
    if (T2 == min(T1, T2, TA)) {
      t <- T2
      NND <- NND + 1
      ES[2] <- ES[2] - 1
      if (ES[2] == 0) {
        T2 <- Inf
      } else {
        T2 <- t + Tservicio()
      }
      D[NND] <- t
    }
  }
  return(list(ArriboS1 = A1, ArriboS2 = A2, Salidas = D))
}

###################################################
# 2 en paralelo
###################################################

# Funcion de tiempos de llegada
Tllegada <- function() {
  return(rexp(1, rate = 1 / 5))
}

# Funcion de tiempos de salida
Tservicio1 <- function() {
  return(rexp(1, rate = 1 / 5))
}

Tservicio2 <- function() {
  return(rexp(1, rate = 1 / 5))
}


# Función de tiempos de llegada
Tllegada <- function() {
  return(rexp(1, rate = 1 / 5))
}

# Función de tiempos de servicio S1
Tservicio1 <- function() {
  return(rexp(1, rate = 1 / 5))
}
# Función de tiempos de servicio S2
Tservicio2 <- function() {
  return(rexp(1, rate = 1 / 5))
}

sle2p <- function(TT) {
  t <- NNA <- C1 <- C2 <- 0
  ES <- c(0)
  A <- D <- S <- Tiempos <- c()
  TA <- Tllegada()
  T1 <- T2 <- Inf
  while (ES[1] > 0 | TA < TT) {
    # Caso 1
    if (TA == min(TA, T1, T2)) {
      t <- TA
      NNA <- NNA + 1
      TA <- t + Tllegada()
      A[NNA] <- t
      if (ES[1] == 0) {
        ES <- c(1, NNA, 0)
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
      } else if (ES[1] == 1 & ES[2] != 0) {
        ES[1] <- 2
        ES[3] <- NNA
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[NNA] <- TS2
      } else if (ES[1] == 1 & ES[3] != 0) {
        ES[1] <- 2
        ES[2] <- NNA
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
      } else {
        ES[1] <- ES[1] + 1
        ES <- c(ES, NNA)
      }
      if (TA > TT) {
        TA <- Inf
      }
    }
    # Caso 2
    if (T1 == min(TA, T1, T2)) {
      t <- T1
      C1 <- C1 + 1
      D[ES[2]] <- t
      S[ES[2]] <- 1
      if (ES[1] == 1) {
        ES <- c(0)
        T1 <- Inf
      } else if (ES[1] == 2) {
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
    if (T2 == min(TA, T1, T2)) {
      t <- T2
      C2 <- C2 + 1
      D[ES[3]] <- t
      S[ES[3]] <- 2
      if (ES[1] == 1) {
        ES <- c(0)
        T2 <- Inf
      } else if (ES[1] == 2) {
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

################################################################
# 3 paralelo
################################################################
sle3p <- function(TT) {
  t <- NNA <- C1 <- C2 <- C3 <- 0
  ES <- c(0)
  A <- D <- S <- c()
  TA <- Tllegada()
  T1 <- T2 <- T3 <- Inf
  while (TA < TT || ES[1] > 0) {
    # Caso 1
    if (TA == min(TA, T1, T2)) {
      t <- TA
      NNA <- NNA + 1
      TA <- t + Tllegada()
      A[NNA] <- t
      if (ES[1] == 0) {
        ES <- c(1, NNA, 0)
        T1 <- t + Tservicio1()
      } else if (ES[1] == 1 & ES[2] != 0) {
        ES[1] <- 2
        ES[3] <- NNA
        T2 <- t + Tservicio2()
      } else if (ES[1] == 1 & ES[3] != 0) {
        ES[1] <- 2
        ES[2] <- NNA
        T1 <- t + Tservicio1()
      } else {
        ES[1] <- ES[1] + 1
        ES <- c(ES, NNA)
      }
      if (TA > TT) {
        TA <- Inf
      }
    }
    # Caso 2
    if (T1 == min(TA, T1, T2)) {
      t <- T1
      C1 <- C1 + 1
      D[ES[2]] <- t
      if (ES[1] == 1) {
        ES <- c(0)
        T1 <- Inf
      } else if (ES[1] == 2) {
        ES[1] <- 1
        ES[2] <- 0
        T1 <- Inf
      } else {
        ES[1] <- ES[1] - 1
        ES[2] <- ES[4]
        ES <- ES[-4]
        T1 <- t + Tservicio1()
      }
    }
    # Caso 3
    if (T2 == min(TA, T1, T2)) {
      t <- T2
      C2 <- C2 + 1
      D[ES[3]] <- t
      if (ES[1] == 1) {
        ES <- c(0)
        T2 <- Inf
      } else if (ES[1] == 2) {
        ES[1] <- 1
        ES[3] <- 0
        T2 <- Inf
      } else {
        ES[1] <- ES[1] - 1
        ES[3] <- ES[4]
        ES <- ES[-4]
        T1 <- t + Tservicio2()
      }
    }
    # Caso 4
    if (T == min(TA, T1, T2)) {
      t <- T2
      C2 <- C2 + 1
      D[ES[3]] <- t
      if (ES[1] == 1) {
        ES <- c(0)
        T2 <- Inf
      } else if (ES[1] == 2) {
        ES[1] <- 1
        ES[3] <- 0
        T2 <- Inf
      } else {
        ES[1] <- ES[1] - 1
        ES[3] <- ES[4]
        ES <- ES[-4]
        T1 <- t + Tservicio2()
      }
    }
  }
  return(list(TArribo = A, TSalida = D))
}
