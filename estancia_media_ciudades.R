library(readxl) #Cargamos la librería para la lectura de datos
datos <- read_xlsx("Estancia media y pernoctaciones_Cadiz_Tarifa_Jerez_El Puerto.xlsx")
head(datos)
datos


# 2. CREAR SERIES )
s_cad <- ts(as.numeric(datos[datos$Territorio == "Cádiz", ]$`Estancia media`), frequency=12, start=c(2015,1), end=c(2024,12))
s_tar <- ts(as.numeric(datos[datos$Territorio == "Tarifa", ]$`Estancia media`), frequency=12, start=c(2015,1), end=c(2024,12))
s_jer <- ts(as.numeric(datos[grep("Jerez", datos$Territorio), ]$`Estancia media`), frequency=12, start=c(2015,1), end=c(2024,12))
s_pue <- ts(as.numeric(datos[grep("Puerto", datos$Territorio), ]$`Estancia media`), frequency=12, start=c(2015,1), end=c(2024,12))

# 3. GRÁFICO 
colores <- c("red", "blue", "green", "black")

# Dibujar la primera serie (Cádiz)
plot(s_cad, col=colores[1], lwd=1.5, 
     main="Comparativa Estancia Media entre ciudades Gaditanas", 
     ylab="Días", xlab="Año", 
     xlim=c(2015, 2025), ylim=c(1, 5)) 

# Las demás series
lines(s_tar, col=colores[2], lwd=1.5)
lines(s_jer, col=colores[3], lwd=1.5)
lines(s_pue, col=colores[4], lwd=1.5)

# 4. LA LEYENDA 
legend("topleft", 
       legend = c("Cádiz", "Tarifa", "Jerez", "El Puerto"), 
       col = colores, 
       lty = 1, 
       lwd = 2, 
       bty = "n",       # Quita el recuadro de la leyenda
       cex = 0.8,       # Tamaño de letra 
       ncol = 2)        # Es para dividir la leyenda en 2 columnas
#Componentes:

library(imputeTS)
comp_Cad<-decompose(na_interpolation(s_cad),type="additive")
comp_tar<-decompose(na_interpolation(s_tar),type="additive")
comp_jer<-decompose(na_interpolation(s_jer),type="additive")
comp_pue<-decompose(na_interpolation(s_pue),type="additive")
#Tendencia
options(scipen = 999)
colores <- c("red", "blue", "green", "black")
plot(comp_Cad$trend, col=colores[1],ylab="",xlab="Figura ....",ylim=c(1.5,3.5))
lines(comp_tar$trend,col=colores[2], lwd=1.5)
lines(comp_jer$trend,col=colores[3], lwd=1.5)
lines(comp_pue$trend,col=colores[4], lwd=1.5)
legend("topleft", 
       legend = c("Cádiz", "Tarifa", "Jerez", "El Puerto"), 
       col = colores, 
       lty = 1, 
       lwd = 2, 
       bty = "n",       # Quita el recuadro de la leyenda
       cex = 0.8,       # Tamaño de letra 
       ncol = 2)        # Es para dividir la leyenda en 2 columnas

#Componente estacional

colores <- c("red", "blue", "green", "black")
plot(comp_Cad$seasonal[1:12], col=colores[1],ylab="",xlab="Figura ....",type="b",ylim=c(-1,1.5))
lines(comp_tar$seasonal[1:12],col=colores[2], lwd=1.5,type="b")
lines(comp_jer$seasonal[1:12],col=colores[3], lwd=1.5,type="b")
lines(comp_pue$seasonal[1:12],col=colores[4], lwd=1.5,type="b")
abline(h=0,col="orange")
legend("topleft", 
       legend = c("Cádiz", "Tarifa", "Jerez", "El Puerto"), 
       col = colores, 
       lty = 1, 
       lwd = 2, 
       bty = "n",       # Quita el recuadro de la leyenda
       cex = 0.8,       # Tamaño de letra 
       ncol = 2)        # Es para dividir la leyenda en 2 columnas


####PREDICCIONES#############################
library(forecast)

#Predicción y datos reales de 2025 para Cádiz
modelo_cad<-auto.arima(s_cad)
modelo_cad
reales_cad<-ts(datos[datos$Territorio == "Cádiz" & datos$Año==2025 ,]$`Estancia media`,frequency=12,start=c(2025,1))
reales_cad
#Predicción y datos reales de 2025 para Tarifa
modelo_tar<-auto.arima(s_tar)
modelo_tar
reales_tar<-ts(datos[datos$Territorio == "Tarifa" & datos$Año==2025 ,]$`Estancia media`,frequency=12,start=c(2025,1))
reales_tar
#Predicción y datos reales de 2025 para Jerez
modelo_jer<-auto.arima(s_jer)
modelo_jer
reales_jer<-ts(datos[datos$Territorio == "Jerez de la Frontera" & datos$Año==2025 ,]$`Estancia media`,frequency=12,start=c(2025,1))
reales_jer
#Predicción y datos reales de 2025 para El Puerto
modelo_pue<-auto.arima(s_pue)
modelo_pue
reales_pue<-ts(datos[datos$Territorio == "El Puerto de Santa María" & datos$Año==2025 ,]$`Estancia media`,frequency=12,start=c(2025,1))
reales_pue


#Las cuatro representaciones gráficas de los resultados

par(mfrow = c(2, 2))
plot(forecast(modelo_cad),col="transparent",xlab="Modelo de predicción para estancia media en Cádiz.")
lines(s_cad, col="red")
lines(reales_cad,col="darkred",lwd=2)

plot(forecast(modelo_tar),col="transparent",xlab="Modelo de predicción para estancia media en Tarifa.")
lines(s_tar, col="blue")
lines(reales_tar,col="darkred",lwd=2)

plot(forecast(modelo_jer),col="transparent",xlab="Modelo de predicción para estancia media en Jerez.")
lines(s_jer, col="green")
lines(reales_jer,col="darkred",lwd=2)

plot(forecast(modelo_pue),col="transparent",xlab="Modelo de predicción para estancia media en El Puerto.")
lines(s_pue, col="black")
lines(reales_pue,col="darkred",lwd=2)
par(mfrow = c(1, 1))

#TABLA DE predicciones
forecast_values_cad <- forecast(modelo_cad, h = 12)
#forecast_values_cad
accuracy(as.numeric(forecast_values_cad$mean), as.numeric(reales_cad))

forecast_values_tar <- forecast(modelo_tar, h = 12)
#forecast_values_tar
accuracy(as.numeric(forecast_values_tar$mean), as.numeric(reales_tar))

forecast_values_jer <- forecast(modelo_jer, h = 12)
#forecast_values_jer
accuracy(as.numeric(forecast_values_jer$mean), as.numeric(reales_jer))

forecast_values_pue <- forecast(modelo_pue, h = 12)
#forecast_values_pue
accuracy(as.numeric(forecast_values_pue$mean), as.numeric(reales_pue))

