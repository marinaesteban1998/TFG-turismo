#Establecemos el directorio:
#Session -> Set Working directory -> To source file location

##Comparaciones entre Cádiz y Andalucía Series temporales

#Comparacion estancia media entre Cádiz y Andalucía
library(readxl) #Cargamos la librería para la lectura de datos



datos_estancia <- read_xlsx(path = "estancia_media_cadiz_andalucia.xlsx" , na= "-" )
datos_estancia

#Andalucía
datos_estancia_andalucia<-datos_estancia[datos_estancia$`Territorio` == 'Andalucía',]$`Estancia media`
datos_estancia_andalucia
serie_estancia_andalucia<-ts(datos_estancia_andalucia,frequency=4,start=c(2015,1), end=c(2024,12))
serie_estancia_andalucia
plot(serie_estancia_andalucia)

#Cádiz
datos_estancia_cad<-datos_estancia[datos_estancia$`Territorio` == 'Cádiz',]$`Estancia media`
datos_estancia_cad
serie_estancia_cad<-ts(datos_estancia_cad,frequency=4,start=c(2015,1), end=c(2024,12))
serie_estancia_cad
plot(serie_estancia_cad)

#Ambas representaciones juntas
colores <- c("red", "blue")
par(mar = c(5, 4, 4, 2))
plot(serie_estancia_andalucia, col=colores[1],ylab="Estancia media",xlab="Figura 1: Estancia media en Andalucía y Cádiz", ylim=c(4, 18), yaxt="n", xlim=c(2015, 2024))
lines(serie_estancia_cad, col=colores[2],ylab="")
axis(side=2, at=seq(4, 18, by=2), las=1)

legend("top", legend = c("Andalucía", "Cádiz"),
       col = c(colores[1],colores[2]), lty = 1,ncol=4)


# Si hay hay NA:
library(imputeTS)

serie_estancia_andalucia <- as.numeric(serie_estancia_andalucia)
serie_estancia_cad <- as.numeric(serie_estancia_cad)

# 1. Volvemos a decir que son series temporales de 4 trimestres
serie_estancia_andalucia <- ts(serie_estancia_andalucia, frequency=4, start=c(2015,1))
serie_estancia_cad <- ts(serie_estancia_cad, frequency=4, start=c(2015,1))

#Componentes de las series
comp_serie_Andaducia<-decompose(na_interpolation(serie_estancia_andalucia),type="additive")
comp_serie_cad<-decompose(na_interpolation(serie_estancia_cad),type="additive")

#Representacion de la tendencia
colores <- c("red", "blue")
plot(comp_serie_Andaducia$trend, col=colores[1],ylab="",xlab="Figura 2", ylim=c(6, 16), xlim=c(2015, 2024))
lines(comp_serie_cad$trend, col=colores[2],ylab="")
legend("top", legend = c("Andalucía", "Cádiz"),
col = c(colores[1],colores[2]), lty = 1,ncol=4)

#Representacion de la estacionalidad
colores <- c("red", "blue")
plot(comp_serie_Andaducia$seasonal[1:4], col=colores[1],ylim=c(-3,6),ylab="Estacionalidad",xlab="Figura 3",,type="l")
lines(comp_serie_cad$seasonal[1:4], col=colores[2],ylab="",type="l")
legend("top", legend = c("Andalucía", "Cádiz"),
       col = c(colores[1],colores[2]), lty = 1,ncol=4)
abline(h=0,col="black")


comp_serie_Andaducia$seasonal[1:4]
comp_serie_cad$seasonal[1:4]



###Porcentaje de turistas

datos_porcentaje <- read_xlsx(path = "porcentaje_anual.xlsx" , na= "-" )
datos_porcentaje
datos_porAlmeria<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Almería',]$`% Turistas`
datos_porCad<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Cádiz',]$`% Turistas`
datos_porCor<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Córdoba',]$`% Turistas`
datos_porGran<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Granada',]$`% Turistas`
datos_porHuelva<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Huelva',]$`% Turistas`
datos_porMal<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Málaga',]$`% Turistas`
datos_porSevilla<-datos_porcentaje[datos_porcentaje$`Territorio` == 'Sevilla',]$`% Turistas`
boxplot(datos_porAlmeria,datos_porCad,datos_porCor,datos_porGran,datos_porHuelva,datos_porMal,datos_porSevilla,
        names=c("Almería","Cádiz","Córdoba","Granada","Huelva","Málaga","Sevilla"),
        col=terrain.colors(8))



