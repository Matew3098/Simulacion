Tllegada <- function() rexp(1, rate = 1.0)
Tservicio1 <- function() rexp(1, rate = 0.5)
Tservicio2 <- function() rexp(1, rate = 0.5)
Tservicio3 <- function() rexp(1, rate = 0.5)

sle3p <- function(TT) {
  t <- NNA <- C1 <- C2 <- C3 <- 0
  # ES[1]: número total de clientes en el sistema
  # ES[2], ES[3], ES[4]: ID del cliente en servidor 1, 2, 3 (0 si está libre)
  # ES[5:length(ES)]: IDs de clientes esperando en cola
  ES <- c(0, 0, 0, 0)
  A <- D <- c()

  TA <- Tllegada()
  T1 <- T2 <- T3 <- Inf

  while (TA < TT || ES[1] > 0) {
    # Caso 1: Llegada de un nuevo cliente
    if (TA == min(TA, T1, T2, T3)) {
      t <- TA
      NNA <- NNA + 1
      A[NNA] <- t

      TA <- t + Tllegada()
      if (TA > TT) {
        TA <- Inf
      }

      ES[1] <- ES[1] + 1
      servidores <- ES[2:4]
      libres <- which(servidores == 0)

      if (length(libres) > 0) {
        idx <- if (length(libres) == 1) {
          libres[1]
        } else {
          libres[sample(length(libres), 1)]
        }
        # Asignando directo al primer servidor libre
        #idx <- 1
        ES[idx + 1] <- NNA
        if (idx == 1) {
          T1 <- t + Tservicio1()
        }
        if (idx == 2) {
          T2 <- t + Tservicio2()
        }
        if (idx == 3) T3 <- t + Tservicio3()
      } else {
        # Los 3 servidores están ocupados: entra a la cola
        ES <- c(ES, NNA)
      }
    }

    # Caso 2: Fin de servicio en Servidor 1
    if (T1 == min(TA, T1, T2, T3)) {
      t <- T1
      C1 <- C1 + 1
      cliente_saliente <- ES[2]
      D[cliente_saliente] <- t
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        # Hay clientes en cola: pasa el primero al Servidor 1
        ES[2] <- ES[5]
        ES <- ES[-5]
        T1 <- t + Tservicio1()
      } else {
        ES[2] <- 0
        T1 <- Inf
      }
    }

    # Caso 3: Fin de servicio en Servidor 2
    if (T2 == min(TA, T1, T2, T3)) {
      t <- T2
      C2 <- C2 + 1
      cliente_saliente <- ES[3]
      D[cliente_saliente] <- t
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        ES[3] <- ES[5]
        ES <- ES[-5]
        T2 <- t + Tservicio2()
      } else {
        ES[3] <- 0
        T2 <- Inf
      }
    }

    # Caso 4: Fin de servicio en Servidor 3
    if (T3 == min(TA, T1, T2, T3)) {
      t <- T3
      C3 <- C3 + 1
      cliente_saliente <- ES[4]
      D[cliente_saliente] <- t
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        ES[4] <- ES[5]
        ES <- ES[-5]
        T3 <- t + Tservicio3()
      } else {
        ES[4] <- 0
        T3 <- Inf
      }
    }
  }

  return(list(
    TArribo = A,
    TSalida = D,
    Atendidos_S1 = C1,
    Atendidos_S2 = C2,
    Atendidos_S3 = C3
  ))
}

resultado <- sle3p(TT = 50)
