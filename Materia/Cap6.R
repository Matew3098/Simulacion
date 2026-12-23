# Sistema de linea de espera con un servidor
# Distribucion para las llegadas: exponencial con parametro 1/5
# Distribucion para tiempos de servicio: exponencial con parametro 1/5
# Funcion de tiempos de llegada
Tllegada <- function() {
  return(rexp(1, rate = 1 / 5))
}

# Funcion de tiempos de salida
Tservicio <- function() {
  # Es el y
  return(rexp(1, rate = 1 / 5))
}

sles1s <- function(TT) {
  t <- NNA <- NND <- 0
  ES <- 0
  ESS <- c(ES)
  eventos <- c(0)
  T0 <- Tllegada()
  TA <- T0
  TD <- Inf
  A <- D <- 0
  Tp <- 0

  while (TA <= TT || ES > 0) {
    # Caso 1: Arribo dentro del tiempo de exposición TT
    if (TA <= TD && TA <= TT) {
      t <- TA
      NNA <- NNA + 1
      ES <- ES + 1
      TA <- t + Tllegada()
      if (ES == 1) {
        TD <- t + Tservicio()
      }
      A[NNA] <- t
      ESS <- c(ESS, ES)
      eventos <- c(eventos, t)
    }
    # Caso 2: Salida (ocurre antes del próximo arribo y antes de que se cierren llegadas)
    if (TD < TA && TD <= TT) {
      t <- TD
      ES <- ES - 1
      NND <- NND + 1
      if (ES == 0) {
        TD <- Inf
      } else {
        TD <- t + Tservicio()
      }
      D[NND] <- t
      ESS <- c(ESS, ES)
      eventos <- c(eventos, t)
    }
    # Caso 3: Vaciado del sistema una vez superado TT
    if (min(TA, TD) > TT && ES > 0) {
      t <- TD
      ES <- ES - 1
      NND <- NND + 1
      if (ES == 0) {
        TD <- Inf
      } else {
        TD <- t + Tservicio()
      }
      D[NND] <- t
      ESS <- c(ESS, ES)
      eventos <- c(eventos, t)
    }
  }

  Tp <- max(t - TT, 0)

  return(list(
    TiemposArribo = A,
    TiemposSalida = D,
    TiempoExtra = Tp,
    Espera = ESS,
    Eventos = eventos
  ))
}

set.seed(12345)
res <- sles1s(TT = 50)
espera <- res$Espera
eventos <- res$Eventos
plot(eventos, espera, type = 's', col = 'red')
abline(v = 50)


# Sistema de linea de espera con dos servidores en serie
sle2s <- function(TT) {
  t <- NNA <- NND <- 0
  A1 <- A2 <- D <- 0
  ES <- c(0, 0)
  TA <- Tllegada()
  T1 <- T2 <- Inf

  while (TA <= TT || max(ES) > 0) {
    # Caso 1
    if (TA <= TT && TA == min(TA, T1, T2)) {
      t <- TA
      NNA <- NNA + 1
      ES[1] <- ES[1] + 1
      if (ES[1] == 1) {
        T1 <- t + Tservicio()
      }
      A1[NNA] <- t

      TA <- t + Tllegada()
      if (TA > TT) {
        TA <- Inf
      }
    }

    # Caso 2
    if (T1 == min(TA, T1, T2)) {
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

# Gráfico de clientes en espera
gce <- function(resultados) {
  df1 <- data.frame(Tiempo = resultados$ArriboS1, Marca = 1, Servidor = 0)
  df2 <- data.frame(Tiempo = resultados$ArriboS2, Marca = -1, Servidor = 1)
  df3 <- data.frame(Tiempo = resultados$Salidas, Marca = 1, Servidor = 2)
  df <- rbind(df1, df2, df3)
  # Sujetos en espera - Servidor 1
  dfs1 <- df |>
    dplyr::filter(Servidor %in% c(0, 1)) |>
    dplyr::arrange(Tiempo) |>
    dplyr::mutate(Clientes = cumsum(Marca), EnEspera = pmax(0, Clientes - 1)) |>
    dplyr::select(Tiempo, Clientes, EnEspera)
  # Sujetos en espera - Servidor 2
  dfs2 <- df |>
    dplyr::filter(Servidor %in% c(1, 2)) |>
    dplyr::arrange(Tiempo) |>
    dplyr::mutate(
      Clientes = -cumsum(Marca),
      EnEspera = pmax(0, Clientes - 1)
    ) |>
    dplyr::select(Tiempo, Clientes, EnEspera)
  return(list(dfs1, dfs2))
}

res <- sle2s(TT = 50)
res1 <- gce(res)

plot(
  res1[[1]]$Tiempo,
  res1[[1]]$EnEspera,
  type = "s",
  xlab = "Tiempo",
  ylab = "Clientes en espera",
  main = "Clientes en espera en S1"
)


################################################
# Linea de espera con 2 servidores en paralelo
################################################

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

sle2p <- function(TT) {
  t <- NNA <- C1 <- C2 <- 0
  ES <- c(0)
  A <- D <- S <- c()
  TA <- Tllegada()
  T1 <- T2 <- Inf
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
  }
  return(list(TArribo = A, TSalida = D))
}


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
