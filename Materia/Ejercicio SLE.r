## Sistema de linea de espera

# Tiempo de arribo y atención
library(tidyverse)
library(fitdistrplus)
library(ggplot2)

set.seed(12345) # resultados reproducibles

tiempos <- read_csv(
  "C:\\Users\\itsma\\OneDrive - Escuela Politécnica Nacional\\Séptimo Semestre\\Simulación\\Materia\\registros_ventanilla_banco.csv"
)

# Tiempos interarribo en MINUTOS (as.numeric de hms devuelve segundos)
segundos <- as.numeric(
  hms::as_hms(c("08:30:00", as.character(tiempos$hora_llegada)))
)
tiempos$tiempo_interarribo <- diff(segundos) / 60

n <- nrow(tiempos)

hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)

# Grafico de las ECDF observada y teorica, con la distancia KS
grafico_ks <- function(observado, teorico, titulo) {
  obs <- ecdf(observado)
  teo <- ecdf(teorico)
  grid_var <- sort(unique(c(observado, teorico)))
  abs_dif <- abs(obs(grid_var) - teo(grid_var))
  i <- which.max(abs_dif)

  df_ecdf <- data.frame(
    var = grid_var,
    obs = obs(grid_var),
    teo = teo(grid_var)
  ) |>
    tidyr::pivot_longer(
      cols = c(obs, teo),
      names_to = "Marca",
      values_to = "ecdf"
    )

  ggplot(df_ecdf, aes(x = var, y = ecdf, color = Marca)) +
    geom_line(linewidth = 1) +
    scale_color_manual(values = c("gray60", "orange")) +
    labs(
      title = titulo,
      subtitle = paste("Distancia Kolmogorov-Smirnov:", round(abs_dif[i], 4)),
      y = "Probabilidad Acumulada",
      x = "Tiempo de atención (min)"
    ) +
    annotate(
      "segment",
      x = grid_var[i],
      xend = grid_var[i],
      y = obs(grid_var[i]),
      yend = teo(grid_var[i]),
      arrow = grid::arrow(ends = "both", length = grid::unit(0.2, "cm"))
    ) +
    theme_bw() +
    theme(legend.position = "bottom", plot.title = element_text(size = 12))
}

# Prueba de la exponencial para los tiempos de atencion
media <- mean(tiempos$tiempo_atencion_min)
val_teo <- rexp(n, rate = 1 / media)
print(grafico_ks(
  tiempos$tiempo_atencion_min,
  val_teo,
  "Atención vs Exponencial"
))

ks_exp <- ks.test(tiempos$tiempo_atencion_min, "pexp", rate = 1 / media)

# Ajuste de los tiempos de atención
fit_exp_at <- fitdist(tiempos$tiempo_atencion_min, "exp")
fit_gam_at <- fitdist(tiempos$tiempo_atencion_min, "gamma")
fit_nor_at <- fitdist(tiempos$tiempo_atencion_min, "norm")
gofstat(
  list(fit_exp_at, fit_gam_at, fit_nor_at),
  fitnames = c("Exponencial", "Gamma", "Normal")
)

# Ajuste de los tiempos de interarribo
fit_exp_ia <- fitdist(tiempos$tiempo_interarribo, "exp")
fit_gam_ia <- fitdist(tiempos$tiempo_interarribo, "gamma")
fit_nor_ia <- fitdist(tiempos$tiempo_interarribo, "norm")
gofstat(
  list(fit_exp_ia, fit_gam_ia, fit_nor_ia),
  fitnames = c("Exponencial", "Gamma", "Normal")
)

# Parametros ajustados (se esperan Gamma en ambos casos)
par_at <- fit_gam_at$estimate # aprox. shape 2.10, rate 0.47
par_ia <- fit_gam_ia$estimate # aprox. shape 2.63, rate 1.28
print(par_at)
print(par_ia)

# KS para la Gamma de atencion (p optimista: parametros estimados con los mismos datos)
val_teo2 <- rgamma(n, shape = par_at["shape"], rate = par_at["rate"])
print(grafico_ks(tiempos$tiempo_atencion_min, val_teo2, "Atención vs Gamma"))

ks_gam <- ks.test(
  tiempos$tiempo_atencion_min,
  "pgamma",
  shape = par_at["shape"],
  rate = par_at["rate"]
)

# Funciones de llegada y servicio
Tllegada <- function() rgamma(1, shape = par_ia["shape"], rate = par_ia["rate"])
Tservicio1 <- function() {
  rgamma(1, shape = par_at["shape"], rate = par_at["rate"])
}
Tservicio2 <- Tservicio1
Tservicio3 <- Tservicio1

# Simulacion con 2 ventanillas
sle2p <- function(TT) {
  t <- NNA <- C1 <- C2 <- 0
  ES <- c(0)
  A <- D <- S <- Tiempos <- c()
  TA <- Tllegada()
  T1 <- T2 <- Inf
  while (ES[1] > 0 | TA < TT) {
    # Caso 1: llegada
    if (TA == min(TA, T1, T2)) {
      t <- TA
      NNA <- NNA + 1
      TA <- t + Tllegada()
      A[NNA] <- t
      if (ES[1] == 0) {
        # Ambas libres: se elige al azar
        if (runif(1) < 0.5) {
          ES <- c(1, NNA, 0)
          TS1 <- Tservicio1()
          T1 <- t + TS1
          Tiempos[NNA] <- TS1
        } else {
          ES <- c(1, 0, NNA)
          TS2 <- Tservicio2()
          T2 <- t + TS2
          Tiempos[NNA] <- TS2
        }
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
    # Caso 2: salida de la ventanilla 1
    if (T1 < Inf && T1 == min(TA, T1, T2)) {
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
    # Caso 3: salida de la ventanilla 2
    if (T2 < Inf && T2 == min(TA, T1, T2)) {
      t <- T2
      C2 <- C2 + 1 | D[ES[3]] <- t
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

# Simulacion con 3 ventanillas
sle3p <- function(TT) {
  t <- NNA <- C1 <- C2 <- C3 <- 0
  # ES[1]: número total de clientes en el sistema
  # ES[2], ES[3], ES[4]: ID del cliente en servidor 1, 2, 3 (0 si está libre)
  # ES[5:length(ES)]: IDs de clientes esperando en cola
  ES <- c(0, 0, 0, 0)
  A <- D <- S <- Tiempos <- c()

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
      libres <- which(ES[2:4] == 0)

      if (length(libres) > 0) {
        idx <- libres[sample.int(length(libres), 1)]
        ES[idx + 1] <- NNA
        if (idx == 1) {
          TS1 <- Tservicio1()
          T1 <- t + TS1
          Tiempos[NNA] <- TS1
        }
        if (idx == 2) {
          TS2 <- Tservicio2()
          T2 <- t + TS2
          Tiempos[NNA] <- TS2
        }
        if (idx == 3) {
          TS3 <- Tservicio3()
          T3 <- t + TS3
          Tiempos[NNA] <- TS3
        }
      } else {
        # Los 3 servidores están ocupados: entra a la cola
        ES <- c(ES, NNA)
      }
    }

    # Caso 2: Fin de servicio en Servidor 1
    if (T1 < Inf && T1 == min(TA, T1, T2, T3)) {
      t <- T1
      C1 <- C1 + 1
      cliente_saliente <- ES[2]
      D[cliente_saliente] <- t
      S[cliente_saliente] <- 1
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        ES[2] <- ES[5]
        ES <- ES[-5]
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[ES[2]] <- TS1
      } else {
        ES[2] <- 0
        T1 <- Inf
      }
    }

    # Caso 3: Fin de servicio en Servidor 2
    if (T2 < Inf && T2 == min(TA, T1, T2, T3)) {
      t <- T2
      C2 <- C2 + 1
      cliente_saliente <- ES[3]
      D[cliente_saliente] <- t
      S[cliente_saliente] <- 2
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        ES[3] <- ES[5]
        ES <- ES[-5]
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[ES[3]] <- TS2
      } else {
        ES[3] <- 0
        T2 <- Inf
      }
    }

    # Caso 4: Fin de servicio en Servidor 3
    if (T3 < Inf && T3 == min(TA, T1, T2, T3)) {
      t <- T3
      C3 <- C3 + 1
      cliente_saliente <- ES[4]
      D[cliente_saliente] <- t
      S[cliente_saliente] <- 3
      ES[1] <- ES[1] - 1

      if (length(ES) > 4) {
        ES[4] <- ES[5]
        ES <- ES[-5]
        TS3 <- Tservicio3()
        T3 <- t + TS3
        Tiempos[ES[4]] <- TS3
      } else {
        ES[4] <- 0
        T3 <- Inf
      }
    }
  }

  return(list(
    TArribo = A,
    TSalida = D,
    Servidor = S,
    Duracion = Tiempos,
    Atendidos_S1 = C1,
    Atendidos_S2 = C2,
    Atendidos_S3 = C3
  ))
}

calcular_metricas <- function(semana, TT = 8.5 * 60, n_servidores = 2) {
  resumen_dias <- sapply(semana, function(dia) {
    tc <- dia$TSalida - dia$TArribo - dia$Duracion

    # Reconstrucción de longitud de cola
    inicio_at <- dia$TSalida - dia$Duracion
    t_ev <- c(dia$TArribo, inicio_at)
    cambios <- c(rep(1, length(dia$TArribo)), rep(-1, length(inicio_at)))
    ord <- order(t_ev)
    cola_tramo <- head(cumsum(cambios[ord]), -1)
    dur_tramo <- diff(t_ev[ord])

    tiempo_real <- max(TT, max(dia$TSalida))

    metricas <- c(
      clientes = length(dia$TArribo),
      espera_prom = mean(tc),
      long_cola = sum(cola_tramo * dur_tramo) / tiempo_real,
      prob_espera = mean(tc > 1e-9),
      extra_min = max(0, max(dia$TSalida) - TT),
      sin_atender = sum(dia$TSalida > TT),
      en_cola_17h = sum(inicio_at > TT + 1e-9),
      en_atencion_17h = sum(inicio_at <= TT + 1e-9 & dia$TSalida > TT)
    )

    # Utilizacion de cada cajero
    util <- sapply(seq_len(n_servidores), function(j) {
      sum(dia$Duracion[dia$Servidor == j]) / tiempo_real * 100
    })
    names(util) <- paste0("util_c", seq_len(n_servidores))

    c(metricas, util)
  })

  # Promedio diario de cada fila
  rowMeans(resumen_dias)
}

TT <- 8.5 * 60

# 4. y 5. Una semana (5 dias) con 2 ventanillas
semana <- replicate(5, sle2p(TT), simplify = FALSE)
resultado_semana <- calcular_metricas(semana, TT, n_servidores = 2)
print(round(resultado_semana, 2))

# 6. Tercera ventanilla toda la jornada
dias_2p <- replicate(200, sle2p(TT), simplify = FALSE)
dias_3p <- replicate(200, sle3p(TT), simplify = FALSE)

p2 <- calcular_metricas(dias_2p, TT, n_servidores = 2)
p3 <- calcular_metricas(dias_3p, TT, n_servidores = 3)

comunes <- names(p2)
comparacion <- rbind(
  dos = p2,
  tres = p3[comunes],
  diferencia = p3[comunes] - p2
)
print(round(comparacion, 2))
cat("Utilizacion ventanilla 3:", round(p3["util_c3"], 2), "%\n")

# Costos diarios:
costo_hora_cajero <- 10
costo_hora_extra <- 15

# Supuesto: todos los cajeros se quedan hasta que sale el ultimo cliente
costo_dia <- function(metricas, cajeros) {
  cajeros *
    (TT / 60) *
    costo_hora_cajero +
    cajeros * (metricas[["extra_min"]] / 60) * costo_hora_extra
}

costo_2p <- costo_dia(p2, 2)
costo_3p <- costo_dia(p3, 3)
cat("Costo diario con 2:", costo_2p, "\n")
cat("Costo diario con 3:", costo_3p, "\n")
cat("Costo adicional:", costo_3p - costo_2p, "\n")
cat(
  "Reduccion de espera (min):",
  p2[["espera_prom"]] - p3[["espera_prom"]],
  "\n"
)
cat(
  "Reduccion de tiempo extra (min):",
  p2[["extra_min"]] - p3[["extra_min"]],
  "\n"
)
