## Sistema de linea de espera

# Tiempo de arribo y atención
library(tidyverse)
tiempos <- read_csv("C:/Users/math.epn.edu.ec/Documents/Simulación/Materia/registros_ventanilla_banco.csv")
tiempos$tiempo_interarribo <- as.numeric(hms(diff(c(hms::as.hms("08:30:00"), tiempos$hora_llegada))), units = 'mins') # diff resta entre columnas para timpos interarribo
hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)