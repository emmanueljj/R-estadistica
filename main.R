# main.R

rm(list=ls())
library("here")
library("ggplot2")

# Cargar las funciones individuales desde la carpeta 'funciones'
source("functions/tabla.R")
source("functions/medias.R")
source("functions/tendenciaCentral.R")
source("functions/momentos.R")
source("functions/graficas.R")



#nombre del archivo en /data
archivo_nombre <- 'datos_equipo_2.txt'

# Se llama a la función para crear la tabla en base a los datos
resultados_tabla <- crear_tabla(nombre_archivo=archivo_nombre)
tabla <- resultados_tabla$tabla
datos_originales <- resultados_tabla$datos

#_______________medidas de tendencia central_________________________________

medias <- calcular_medias(tabla)

#_______________medias de tendencia central_________________________________


medidas_centrales <- calcular_medidas_tendencia_central(tabla)
#_________________________momentos__________________________________________

# momentos centrales
momentos <- calcular_momentos_centrales_16(tabla)

#_________________________graficos__________________________________________

#histograma
crear_histograma(tabla)

#llamar funcion de ojiba
graf_ojiba <- crear_ojiva(tabla)

#distribucion
distribucion <- crear_poligono_suavizado(tabla)

#_________________________Imprimir__________________________________________

print(tabla)
print(medias)
print(medidas_centrales)
print(momentos)
