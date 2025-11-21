calcular_momentos_centrales_16 <- function(tabla) {
  xi <- tabla$Marca_de_Clase
  fi <- tabla$Frecuencia_Absoluta
  N <- sum(fi)
  
  # Media aritmética
  media <- sum(fi * xi) / N
  
  # Inicializar vector de momentos
  momentos <- numeric(16)
  
  # Calcular momentos centrales de orden 1 a 16
  for (k in 1:16) {
    momentos[k] <- sum(fi * (xi - media)^k) / N
  }
  
  # Crear nombres
  nombres <- paste0("Momento_Central_", 1:16)
  
  # Devolver como data.frame
  return(setNames(data.frame(t(round(momentos, 6))), nombres))
}
