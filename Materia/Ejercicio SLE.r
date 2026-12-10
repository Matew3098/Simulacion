## Sistema de linea de espera

# Tiempo de arribo y atención
library(tidyverse)
library(fitdistrplus)
library(ggplot2)

tiempos <- read_csv("C:/Users/math.epn.edu.ec/Documents/Simulación/Materia/registros_ventanilla_banco.csv")
tiempos$tiempo_interarribo <- as.numeric(
  diff(c(hms::as_hms("08:30:00"), hms::as_hms(tiempos$hora_llegada))),
  units = "mins"
) # diff resta entre columnas para tiempos interarribo

hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)

ls("package:fitdistrplus")

# Promedio de tiempos de atención
media <- mean(tiempos$tiempo_atencion_min)

# Asumiendo que la distribucion es exponencial, por tanto el parametro rate lo obtendriamos como rate = 1/media
val_teo <- rexp(247, rate = 1 / media)

# Funciones de distribucion empiricas
df <- data.frame(
  distribucion = c(rep(0, 247), rep(1, 247)),
  valores = c(tiempos$tiempo_atencion_min, val_teo)
)

obs <- ecdf(df |> dplyr::filter(distribucion == 0) |> dplyr::pull(valores))
teo <- ecdf(df |> dplyr::filter(distribucion == 1) |> dplyr::pull(valores))
grid_var <- unique(df |> dplyr::pull(valores))
prob_acumulada_ecdf_obs <- obs(grid_var)
prob_acumulada_ecdf_teo <- teo(grid_var)

df_ecdf <- data.frame(
  var = grid_var,
  obs = prob_acumulada_ecdf_obs,
  teo = prob_acumulada_ecdf_teo
) |>
  tidyr::pivot_longer(cols = c(obs, teo), names_to = "Marca", values_to = "ecdf")

grafico_ecdf <- ggplot2::ggplot(data = df_ecdf, ggplot2::aes(x = var, y = ecdf, color = Marca)) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_color_manual(values = c("gray60", "orange")) +
  ggplot2::labs(color = "Marca", y = "Probabilidad Acumulada", x = "Tiempo de atención") +
  ggplot2::theme_bw() +
  ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = 12))

grafico_ecdf

abs_dif <- abs(prob_acumulada_ecdf_obs - prob_acumulada_ecdf_teo)
distancia_ks <- max(abs_dif)
paste("Distancia Kolmogorov-Smirnov", distancia_ks)
indice_ks <- which.max(abs_dif)

grafico_ecdf +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = grid_var[indice_ks],
      xend = grid_var[indice_ks],
      y = prob_acumulada_ecdf_obs[indice_ks],
      yend = prob_acumulada_ecdf_teo[indice_ks]
    ),
    arrow = grid::arrow(ends = "both", length = grid::unit(0.2, "cm")),
    color = "black"
  )

# Test de Kolmogorov - Smirnov
ks.test(tiempos$tiempo_atencion_min, val_teo)

# Conclusion: Los datos no provienen de una distribucion exponencial

# Tiempos de llegada
# Posibles distribuciones a evaluar
# Exponencial
fit_exp <- fitdist(tiempos$tiempo_atencion_min, 'exp')
# Gamma
fit_gam <- fitdist(tiempos$tiempo_atencion_min, 'gamma')
# Normal
fit_nor <- fitdist(tiempos$tiempo_atencion_min, 'norm')
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c('Exponencial', 'Gamma', 'Normal'))

# Los tiempos de atención provienen de una Gamma con parametros:
# shape 2.1004717
# rate  0.4697754


# Tiempos_interarribo
# Posibles distribuciones a evaluar
# Exponencial
fit_exp <- fitdist(tiempos$tiempo_interarribo, 'exp')
# Gamma
fit_gam <- fitdist(tiempos$tiempo_interarribo, 'gamma')
# Normal
fit_nor <- fitdist(tiempos$tiempo_interarribo, 'norm')
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c('Exponencial', 'Gamma', 'Normal'))
# Los tiempos de atención provienen de una Gamma con parametros:
# shape 2.63206179
# rate  0.02134631

# Asumiendo gamma ahora probamos nuevamente el test de kolmogorov
val_teo2 <- rgamma(247, shape = 2.1004717, rate = 0.4697754)
# Funciones de distribucion empiricas
df <- data.frame(
  distribucion = c(rep(0, 247), rep(1, 247)),
  valores = c(tiempos$tiempo_atencion_min, val_teo2)
)

obs <- ecdf(df |> dplyr::filter(distribucion == 0) |> dplyr::pull(valores))
teo <- ecdf(df |> dplyr::filter(distribucion == 1) |> dplyr::pull(valores))
grid_var <- unique(df |> dplyr::pull(valores))
prob_acumulada_ecdf_obs <- obs(grid_var)
prob_acumulada_ecdf_teo <- teo(grid_var)

df_ecdf <- data.frame(
  var = grid_var,
  obs = prob_acumulada_ecdf_obs,
  teo = prob_acumulada_ecdf_teo
) |>
  tidyr::pivot_longer(cols = c(obs, teo), names_to = "Marca", values_to = "ecdf")

grafico_ecdf <- ggplot2::ggplot(data = df_ecdf, ggplot2::aes(x = var, y = ecdf, color = Marca)) +
  ggplot2::geom_line(linewidth = 1) +
  ggplot2::scale_color_manual(values = c("gray60", "orange")) +
  ggplot2::labs(color = "Marca", y = "Probabilidad Acumulada", x = "Tiempo de atención") +
  ggplot2::theme_bw() +
  ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = 12))

grafico_ecdf

abs_dif <- abs(prob_acumulada_ecdf_obs - prob_acumulada_ecdf_teo)
distancia_ks <- max(abs_dif)
paste("Distancia Kolmogorov-Smirnov", distancia_ks)
indice_ks <- which.max(abs_dif)

grafico_ecdf +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = grid_var[indice_ks],
      xend = grid_var[indice_ks],
      y = prob_acumulada_ecdf_obs[indice_ks],
      yend = prob_acumulada_ecdf_teo[indice_ks]
    ),
    arrow = grid::arrow(ends = "both", length = grid::unit(0.2, "cm")),
    color = "black"
  )

# Test de Kolmogorov - Smirnov
ks.test(tiempos$tiempo_atencion_min, val_teo)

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

sle2p(TT = 8.5*60)

# 4. Estime para la semana: tiempo promedio de espera en cola, longitud promedio de cola, porcentaje de utilización de 
# cada cajero, probabilidad de espera y minutos de tiempo extra diario promedio.
# Tiempo promedio en cola = tiempo salida - tiempo llegada - tiempo atencion
# Probabilidad de espera cuantas personas ingresaron con tiempo de espera nula, versus el total

# tiempo_cola <- 

# 5. Calcule cuántos clientes quedarían sin atender si se cerrara la puerta y se detuviera el servicio exactamente a las
# 17:00, frente al tiempo extra real requerido para evacuar la fila.


# 6. Evalúe abrir una tercera ventanilla únicamente durante las horas pico o durante toda la jornada. Compare el costo 
# adicional de la tercera ventanilla frente a la reducción en el tiempo promedio de espera y en horas extra.