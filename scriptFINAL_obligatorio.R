# Obligatorio: Econometría Aplicada
# Caso de estudio: Parte A --> Series de PIB Brasil y Uruguay
#                  Parte B --> Series de cotización financiera del índice Dow-Jones y JP Morgan

# Comenzamos por limpiar la consola:
rm(list=ls())

# Instalamos y cargamos los paquetes que se utilizarán:
paquetes <- c("rJava", "readxl", "xts", "zoo", "lubridate", "forecast", "astsa",
              "urca", "lmtest", "tseries", "ggplot2", "RJDemetra", "mFilter",
              "descomponer", "plotly")
#install.packages(paquetes)

load_libraries <- function(libraries = paquetes) 
{for (paquetes in libraries) 
  library(paquetes, character.only=T)
}

load_libraries(paquetes) 

# Establecemos el directorio de trabajo e importamos las bases de datos:
setwd("~/Library/CloudStorage/OneDrive-Personal/top_Documents/Licenciatura en Economía/Material relevante de la facultad/Taller de econometría aplicada")
# NOTA IMPORTANTE: CAMBIAR EL WD A SU CARPETA DE TRABAJO RESPECTIVA
data_A <- readxl::read_excel("~/Library/CloudStorage/OneDrive-Personal/top_Documents/Licenciatura en Economía/Material relevante de la facultad/Taller de econometría aplicada/Series Obligatorio - Parte I.xlsx")
data_B <- readxl::read_excel("~/Library/CloudStorage/OneDrive-Personal/top_Documents/Licenciatura en Economía/Material relevante de la facultad/Taller de econometría aplicada/Series Obligatorio - Parte II.xlsx")

###########################################################
###########################################################
#                       PARTE A                           #
###########################################################
###########################################################

# Importamos la base de datos como serie de tiempo
data_A <- ts(data_A[,2:3], start=c(1980,2), end=c(2025,3), frequency = 4)
PIB_UY <- data_A[,1]
PIB_BR <- data_A[,2]

# Logaritmizamos las series
lPIB_UY <- log(PIB_UY)
lPIB_BR <- log(PIB_BR)


###########################################################
# A.1) DESCRIPCIÓN DE LOS DATOS Y CARACTERIZACIÓN DEL PGD
###########################################################

## Visualización gráfica ----
# PIB de Brasil
# en niveles -->
autoplot(PIB_BR, colour = "darkgreen") +
  labs(title = "PIB de Brasil (en niveles)", x = "Año", y = "PIB") +
  scale_x_continuous(breaks = seq(1980, 2025, by = 5)) +
  scale_y_continuous(breaks = seq(0, 250, by = 25))
# en logaritmo -->
autoplot(lPIB_BR, colour = "darkgreen") +
  labs(title = "PIB de Brasil (logaritmizado)", x = "Año", y = "log(PIB)") +
  scale_x_continuous(breaks = seq(1980, 2025, by = 5))

# PIB de Uruguay
# en niveles -->
autoplot(PIB_UY, colour = "dodgerblue") +
  labs(title = "PIB de Uruguay (en niveles)", x = "Año", y = "PIB") +
  scale_x_continuous(breaks = seq(1980, 2025, by = 5)) +
  scale_y_continuous(breaks = seq(0, 200, by = 25))
# en logaritmo -->
autoplot(lPIB_UY, colour = "dodgerblue") +
  labs(title = "PIB de Uruguay (logaritmizado)", x = "Año", y = "log(PIB)") +
  scale_x_continuous(breaks = seq(1980, 2025, by = 5))


## Funciones de autocorrelación ----
# Brasil
# en niveles
acf2(ts(as.numeric(lPIB_BR)), max.lag = 48, main = "ACF/PACF log(PIB_BR) - Niveles", col = "darkgreen")
# en primera diferencia regular
dlPIB_BR <- diff(lPIB_BR)
acf2(ts(dlPIB_BR), max.lag = 48, main = "ACF/PACF log(PIB_BR) - 1ra diferencia", col = "darkgreen")
# delta/delta4
dd4lPIB_BR <- diff(dlPIB_BR, 4)
acf2(ts(dd4lPIB_BR), max.lag = 48, main = "ACF/PACF log(PIB_BR) - delta/delta4", col = "darkgreen")

# Uruguay
# en niveles
acf2(ts(as.numeric(lPIB_UY)), max.lag = 48, main = "ACF/PACF log(PIB_UY) - Niveles", col = "dodgerblue")
# en primera diferencia regular
dlPIB_UY <- diff(lPIB_UY)
acf2(ts(dlPIB_UY), max.lag = 48, main = "ACF/PACF log(PIB_UY) - 1ra diferencia", col = "dodgerblue")
# delta/delta4
dd4lPIB_UY <- diff(dlPIB_UY, 4)
acf2(ts(dd4lPIB_UY), max.lag = 48, main = "ACF/PACF log(PIB_UY) - delta/delta4", col = "dodgerblue")


## Tests de raíz unitaria (Dickey-Fuller aumentado) ----
# Brasil
y_BR <- as.numeric(na.omit(lPIB_BR))
# I(2) vs I(1) + cte
t_BR <- urca::ur.df(diff(y_BR), type = "drift", selectlags = "AIC")
t_BR@teststat
t_BR@cval
# I(1) + cte vs I(0) + cte + b*t
t_BR2 <- urca::ur.df(y_BR, type = "trend", selectlags = "AIC")
t_BR2@teststat
t_BR2@cval

# Uruguay
y_UY <- as.numeric(na.omit(lPIB_UY))
# I(2) vs I(1) + cte
t_UY <- urca::ur.df(diff(y_UY), type = "drift", selectlags = "AIC")
t_UY@teststat
t_UY@cval
# I(1) + cte vs I(0) + cte + b*t
t_UY2 <- urca::ur.df(y_UY, type = "trend", selectlags = "AIC")
t_UY2@teststat
t_UY2@cval


## Contrastes de raíz unitaria con cambio estructural (Zivot-Andrews) ----
# Brasil
# I(2) vs I(1) + cte (con cambio estructural en constante)
ceBR <- urca::ur.za(diff(y_BR), model = "intercept",
                    lag = urca::ur.df(diff(y_BR), type="drift", selectlags="AIC")@lags)
ceBR@teststat
ceBR@cval
summary(ceBR)
zoo::index(na.omit(lPIB_BR))[-1][ceBR@bpoint] # Decision:
# I(1) + cte vs I(0) + cte + b*t (con cambio estructural en constante y pendiente)
ceBR2 <- urca::ur.za(y_BR, model = "both",
                     lag = urca::ur.df(y_BR, type="trend", selectlags="AIC")@lags)
ceBR2@teststat
ceBR2@cval
summary(ceBR2)
zoo::index(na.omit(lPIB_BR))[ceBR2@bpoint] # Decision:

# Uruguay
# I(2) vs I(1) + cte (con cambio estructural en constante)
ceUY <- urca::ur.za(diff(y_UY), model = "intercept",
                    lag = urca::ur.df(diff(y_UY), type="drift", selectlags="AIC")@lags)
ceUY@teststat
ceUY@cval
summary(ceUY)
zoo::index(na.omit(lPIB_UY))[-1][ceUY@bpoint] # Decision:
# I(1) + cte vs I(0) + cte + b*t (con cambio estructural en constante y pendiente)
ceUY2 <- urca::ur.za(y_UY, model = "both",
                     lag = urca::ur.df(y_UY, type="trend", selectlags="AIC")@lags)
ceUY2@teststat
ceUY2@cval
summary(ceUY2)
zoo::index(na.omit(lPIB_UY))[ceUY2@bpoint] # Decision:


#####################
### Periodogramas ###
#####################
# Brasil
# en niveles
PeriodogramaPIB_BR <- periodograma(lPIB_BR)
ggplotly(
  PeriodogramaPIB_BR %>%
    ggplot(aes(y = densidad, x = omega)) +
    geom_line(color = "darkgreen") +
    labs(title = "Periodograma log(PIB_BR) - Niveles",
         x = "Frecuencia (omega)",
         y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)
PeriodogramaPIB_BR
# en diferencias
PeriodogramaDifPIB_BR <- periodograma(diff(lPIB_BR))
ggplotly(PeriodogramaDifPIB_BR %>%
           ggplot(aes(y=densidad, x=omega)) +
           geom_line(color = "darkgreen") +
           labs(title = "Periodograma log(PIB_BR) - 1ra diferencia",
                x = "Frecuencia (omega)",
                y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)
PeriodogramaDifPIB_BR
# en delta/delta4 (solo para visualizar, no tiene utilidad en nuestro análisis)
PeriodogramaDD4PIB_BR <- periodograma(diff(diff(lPIB_BR),4))
ggplotly(
  PeriodogramaDD4PIB_BR %>%
    ggplot(aes(y = densidad, x = omega)) +
    geom_line(color = "darkgreen") +
    labs(title = "Periodograma log(PIB_BR) - delta/delta4",
         x = "Frecuencia (omega)",
         y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)
# Uruguay
# en niveles 
PeriodogramaPIB_UY <- periodograma(lPIB_UY)
ggplotly(
  PeriodogramaPIB_UY %>%
    ggplot(aes(x = omega, y = densidad)) +
    geom_line(colour = "dodgerblue") +
    labs(
      title = "Periodograma log(PIB_UY) - Niveles",
      x = "Frecuencia (ω)",
      y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)
PeriodogramaPIB_UY
# en diferencias
PeriodogramaDifPIB_UY <- periodograma(diff(lPIB_UY))
ggplotly(
  PeriodogramaDifPIB_UY %>%
    ggplot(aes(x = omega, y = densidad)) +
    geom_line(colour = "dodgerblue") +
    labs(
      title = "Periodograma log(PIB_UY) - 1ra diferencia",
      x = "Frecuencia (ω)",
      y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)
PeriodogramaDifPIB_UY
# en delta/delta4 (solo para visualizar, no tiene utilidad en nuestro análisis)
PeriodogramaDD4PIB_UY <- periodograma(diff(diff(lPIB_UY),4))
ggplotly(
  PeriodogramaDD4PIB_UY %>%
    ggplot(aes(x = omega, y = densidad)) +
    geom_line(colour = "dodgerblue") +
    labs(
      title = "Periodograma log(PIB_UY) - delta/delta4",
      x = "Frecuencia (ω)",
      y = "Densidad espectral") + scale_x_continuous(breaks = seq(0, pi, by = 0.5))
)


############################################################
# A.2) EXTRACCIÓN DE SEÑALES: X-13 BASADO EN MODELOS ARIMA #
############################################################

## Uruguay ----
model_uy_x13 <- x13(lPIB_UY)
series_uy_x13 <- as.data.frame(model_uy_x13$final["series"])

x13_UY_PIB <- ts(series_uy_x13$series.y, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_UY_TC  <- ts(series_uy_x13$series.t, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_UY_SA  <- ts(series_uy_x13$series.sa, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_UY_S   <- ts(series_uy_x13$series.s, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_UY_I   <- ts(series_uy_x13$series.i, start = c(1980,2), end = c(2025,3), frequency = 4)

# Serie original con tendencia-ciclo
autoplot(cbind(x13_UY_PIB, x13_UY_TC)) +
  labs(title="Uruguay X13: Serie Original y Tendencia-Ciclo", x="Tiempo", y="") +
  theme_minimal()
# Estacionalidad
autoplot(x13_UY_S, colour= "dodgerblue") +
  labs(title="Uruguay X13: Componente Estacional", x="Tiempo", y="") +
  theme_minimal()
# Irregular
autoplot(x13_UY_I, colour= "dodgerblue") +
  labs(title="Uruguay X13: Componente Irregular", x="Tiempo", y="") +
  theme_minimal()

# ---
summary(model_uy_x13)
model_uy_x13$regarima

# Coeficeinte de crecimeinto de tendecia a largo plazo
trend_UY <- lm(diff(lPIB_UY) ~ 1)
coef(trend_UY)


## Brasil ----
model_BR_x13 <- x13(lPIB_BR)
series_BR_x13 <- as.data.frame(model_BR_x13$final["series"])

x13_BR_PIB <- ts(series_BR_x13$series.y, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_BR_TC  <- ts(series_BR_x13$series.t, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_BR_SA  <- ts(series_BR_x13$series.sa, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_BR_S   <- ts(series_BR_x13$series.s, start = c(1980,2), end = c(2025,3), frequency = 4)
x13_BR_I   <- ts(series_BR_x13$series.i, start = c(1980,2), end = c(2025,3), frequency = 4)

# Serie original con tendencia-ciclo
autoplot(cbind(x13_BR_PIB, x13_BR_TC)) +
  labs(title="Brasil X13: Serie Original y Tendencia-Ciclo", x="Tiempo", y="") +
  theme_minimal()
# Estacionalidad
autoplot(x13_BR_S, colour = "darkgreen") +
  labs(title="Brasil X13: Componente Estacional", x="Tiempo", y="") +
  theme_minimal()
# Irregular
autoplot(x13_BR_I, colour = "darkgreen") +
  labs(title="Brasil X13: Componente Irregular", x="Tiempo", y="") +
  theme_minimal()

# ---
summary(model_BR_x13)
model_BR_x13$regarima

# Coeficeinte de crecimeinto de tendecia a largo plazo
trend_BR <- lm(diff(lPIB_BR) ~ 1)
coef(trend_BR)

###########################################################
# A.3) FILTRO HP Y VOLATILIDAD CÍCLICA
###########################################################

## Uruguay ----
hp_UY <- mFilter::hpfilter(x13_UY_TC, freq = 1600, type = "lambda")

hp_UY_trend <- ts(hp_UY$trend, start=start(PIB_UY), frequency=frequency(PIB_UY))
hp_UY_cycle <- ts(hp_UY$cycle, start=start(PIB_UY), frequency=frequency(PIB_UY))

# Comparación tendencia-ciclo vs tendencia HP
autoplot(cbind(x13_UY_TC, hp_UY_trend)) +
  labs(title="Uruguay: Tendencia-Ciclo X13 vs Tendencia HP (λ=1600)", x="Tiempo", y="") +
  theme_minimal()
# Ciclo
autoplot(hp_UY_cycle, colour= "dodgerblue") +
  labs(title="Uruguay: Ciclo HP", x="Tiempo", y="") +
  theme_minimal()

# Persistencia cíclica
eqciclo_UY <- Arima(hp_UY_cycle, order = c(1,0,0), include.mean = F)
eqciclo_UY

# Residuos
res_eqciclo_UY <- residuals(eqciclo_UY)
autoplot(res_eqciclo_UY, colour= "dodgerblue") +
  labs(title = "Residuos AR(1) del Ciclo HP - Uruguay",
       x = "Tiempo",
       y = "Residuo")

# Indicador de volatilidad cíclica
vol_ciclico_UY <- sqrt(pi/2)*abs(res_eqciclo_UY)
vol_ciclico_UY <- ts(vol_ciclico_UY, start = time(hp_UY_cycle)[2], frequency = 4)
autoplot(vol_ciclico_UY, colour= "dodgerblue") +
  labs(title = "Volatilidad Cíclica (HP) - Uruguay",
       x = "Tiempo",
       y = "Volatilidad")

# Cambio estructural en nivel de volatilidad (Zivot-Andrews)
y_vol_UY <- as.numeric(na.omit(vol_ciclico_UY))
za1_UY <- urca::ur.za(y_vol_UY, model = "intercept",
                      lag = urca::ur.df(y_vol_UY, type="drift", selectlags="AIC")@lags)
za1_UY@teststat
za1_UY@cval
summary(za1_UY)
zoo::index(na.omit(vol_ciclico_UY))[za1_UY@bpoint] # Decision:

## Brasil ----
hp_BR <- mFilter::hpfilter(x13_BR_TC, freq = 1600, type = "lambda")

hp_BR_trend <- ts(hp_BR$trend, start=start(PIB_BR), frequency=frequency(PIB_BR))
hp_BR_cycle <- ts(hp_BR$cycle, start=start(PIB_BR), frequency=frequency(PIB_BR))

# Comparación tendencia-ciclo vs tendencia HP
autoplot(cbind(x13_BR_TC, hp_BR_trend)) +
  labs(title="Brasil: Tendencia-Ciclo X13 vs Tendencia HP (λ=1600)", x="Tiempo", y="") +
  theme_minimal()
# Ciclo
autoplot(hp_BR_cycle, colour= "darkgreen") +
  labs(title="Brasil: Ciclo HP", x="Tiempo", y="") +
  theme_minimal()

# Persistencia cíclica
eqciclo_BR <- Arima(hp_BR_cycle, order = c(1,0,0), include.mean = F)
eqciclo_BR

# Residuos
res_eqciclo_BR <- residuals(eqciclo_BR)
autoplot(res_eqciclo_BR, colour= "darkgreen") +
  labs(title = "Residuos AR(1) del Ciclo HP - Brasil",
       x = "Tiempo",
       y = "Residuo")


# Indicador de volatilidad cíclica
vol_ciclico_BR <- sqrt(pi/2)*abs(res_eqciclo_BR)
vol_ciclico_BR <- ts(vol_ciclico_BR, start = time(hp_BR_cycle)[2], frequency = 4)
autoplot(vol_ciclico_BR, colour= "darkgreen") +
  labs(title = "Volatilidad Cíclica (HP) - Brasil",
       x = "Tiempo",
       y = "Volatilidad")

# Cambio estructural en nivel de volatilidad (Zivot-Andrews)
y_vol_BR <- as.numeric(na.omit(vol_ciclico_BR))
za1_BR <- urca::ur.za(y_vol_BR, model = "intercept",
                      lag = urca::ur.df(y_vol_BR, type="drift", selectlags="AIC")@lags)
za1_BR@teststat
za1_BR@cval
summary(za1_BR)
zoo::index(na.omit(vol_ciclico_BR))[za1_BR@bpoint] # Decision:


###########################################################
###########################################################
#                       PARTE B                           #
###########################################################
###########################################################

# Cargamos paquetes adicionales para la Parte B
paquetes_B <- c("PerformanceAnalytics", "FinTS", "rugarch", "tsoutliers")
#install.packages(paquetes_B)

load_libraries_B <- function(libraries = paquetes_B) 
{for (paquetes in libraries) 
  library(paquetes, character.only=T)
}

load_libraries_B(paquetes_B)

# Importamos las series financieras como series de tiempo
DJ  <- ts(data_B$DJ, start=c(2006,7), end=c(2026,1), frequency = 12)
JPM <- ts(data_B$`JP MORGAN`, start=c(2006,7), end=c(2026,1), frequency = 12)


###########################################################
# B.1) ANÁLISIS DESCRIPTIVO Y RANDOM WALK
###########################################################

## DJ ----

# Gráfico del logaritmo
autoplot(log(DJ), colour="orange") +
  labs(title = "Logaritmo del índice DJ",
       x = "Tiempo",
       y = "log(DJ)")

# Correlograma
acf2(ts(log(DJ)), max.lag = 36, main = "Autocorrelación de DJ en Niveles")
acf2(ts(diff(log(DJ))), max.lag = 36, main = "Autocorrelación de DJ en Primera Diferencia")

# Modelo random walk con drift
dj_model <- Arima(log(DJ), order=c(0,1,0), include.constant = T)
print(dj_model)

# Residuos
autoplot(dj_model$residuals) +
  labs(title = "Residuos del modelo Random Walk - DJ",
       x = "Tiempo",
       y = "Residuo")

# ACF/PACF de residuos
acf2(ts(dj_model$residuals), max.lag=36, main="Autocorrelación de los Residuos DJ")

# Ljung-Box de residuos
for(i in seq(1:36)) {
  print(Box.test(dj_model$residuals, lag = i, type = "Ljung-Box")$p.value)
}

# Histograma de residuos
gghistogram(dj_model$residuals) +
  labs(title = "Histograma de los Residuos - DJ",
       x = "Residuo",
       y = "Frecuencia")

chart.Histogram(dj_model$residuals,
                methods = c("add.density", "add.normal"),
                main = "Histograma con Densidad y Normal - DJ")

# Jarque-Bera
JarqueBera.test(dj_model$residuals)

# ACF/PACF de residuos al cuadrado
acf2(ts(dj_model$residuals^2), max.lag=36,
     main="Autocorrelación de los Residuos al Cuadrado DJ")

# Ljung-Box de residuos al cuadrado
for(i in seq(1:36)) {
  print(Box.test(dj_model$residuals^2, lag = i, type = "Ljung-Box")$p.value)
}

# ARCH-LM Test
for(i in seq(1:4)){
  print(paste("Arch con rezago",i))
  print(ArchTest(dj_model$residuals^2, lags=i)$p.value)
}


## JP Morgan ----

autoplot(log(JPM), colour = "firebrick") +
  labs(title = "Logaritmo del índice JP Morgan",
       x = "Tiempo",
       y = "log(JPM)")

# Correlograma
acf2(ts(log(JPM)), max.lag = 36, main = "Autocorrelación de JP Morgan en Niveles")
acf2(ts(diff(log(JPM))), max.lag = 36, main = "Autocorrelación de JP Morgan en Primera Diferencia")

# Modelo random walk con drift
jpm_model <- Arima(log(JPM), order=c(0,1,0), include.constant = T)
print(jpm_model)

# Residuos
autoplot(jpm_model$residuals) +
  labs(title = "Residuos del modelo Random Walk - JP Morgan",
       x = "Tiempo",
       y = "Residuo")

# ACF/PACF de residuos
acf2(ts(jpm_model$residuals), max.lag=36,
     main="Autocorrelación de los Residuos JP Morgan")

# Ljung-Box de residuos
for(i in seq(1:36)) {
  print(Box.test(jpm_model$residuals, lag = i, type = "Ljung-Box")$p.value)
}

# Histograma de residuos
gghistogram(jpm_model$residuals) +
  labs(title = "Histograma de los Residuos - JP Morgan",
       x = "Residuo",
       y = "Frecuencia")

chart.Histogram(jpm_model$residuals,
                methods = c("add.density", "add.normal"),
                main = "Histograma con Densidad y Normal - JP Morgan")

# Jarque-Bera
JarqueBera.test(jpm_model$residuals)

# ACF/PACF de residuos al cuadrado
acf2(ts(jpm_model$residuals^2), max.lag=36,
     main="Autocorrelación de los Residuos al Cuadrado JP Morgan")

# Ljung-Box de residuos al cuadrado
for(i in seq(1:36)) {
  print(Box.test(jpm_model$residuals^2, lag = i, type = "Ljung-Box")$p.value)
}

# ARCH-LM Test
for(i in seq(1:4)){
  print(paste("Arch con rezago",i))
  print(ArchTest(jpm_model$residuals^2, lags=i)$p.value)
}


###########################################################
# B.2) MODELIZACIÓN GARCH
###########################################################

# ## DJ - ARCH(4) ---- (LO DEJAMOS A MODO DE TESTEAR LOS RESULTADOS TEÓRICOS)
# 
# arch_spec <- ugarchspec(mean.model = list(armaOrder=c(0,0), include.mean=T),
#                         variance.model = list(model="sGARCH", garchOrder=c(4,0)),
#                         distribution.model = "norm")
# 
# arch_model_dj <- ugarchfit(data=diff(log(DJ)), spec=arch_spec)
# 
# round(arch_model_dj@fit$matcoef, 6)
# 
# # Residuos estandarizados
# autoplot(ts(arch_model_dj@fit$residuals)) +
#   labs(title = "Residuos ARCH(4) - DJ",
#        x = "Tiempo",
#        y = "Residuo")
# 
# acf2(ts(residuals(arch_model_dj, standardize=T)), max.lag=36,
#      main="Autocorrelación de los Residuos DJ")
# 
# for(i in seq(1:36)) {
#   print(Box.test(residuals(arch_model_dj, standardize=T),
#                  lag = i, type = "Ljung-Box")$p.value)
# }
# 
# gghistogram(residuals(arch_model_dj, standardize=T)) +
#   labs(title = "Histograma Residuos Estandarizados - DJ (ARCH)",
#        x = "Residuo",
#        y = "Frecuencia")
# 
# chart.Histogram(residuals(arch_model_dj, standardize=T),
#                 methods = c("add.density", "add.normal"),
#                 main = "Histograma con Densidad - DJ (ARCH)")
# 
# JarqueBera.test(residuals(arch_model_dj, standardize=T))
# 
# acf2(ts(residuals(arch_model_dj, standardize=T)^2), max.lag=36,
#      main="Autocorrelación Residuos al Cuadrado DJ")
# 
# for(i in seq(1:36)) {
#   print(Box.test(residuals(arch_model_dj, standardize=T)^2,
#                  lag = i, type = "Ljung-Box")$p.value)
# }
# 
# # Volatilidad
# autoplot(diff(log(DJ))) +
#   labs(title = "Retornos Logarítmicos DJ",
#        x = "Tiempo",
#        y = "Δ log(DJ)")
# 
# autoplot(sigma(arch_model_dj)) +
#   labs(title = "Volatilidad Condicional ARCH(4) - DJ",
#        x = "Tiempo",
#        y = "Sigma")
# 
# autoplot(sqrt(12)*sigma(arch_model_dj)) +
#   labs(title = "Volatilidad Anualizada ARCH(4) - DJ",
#        x = "Tiempo",
#        y = "Sigma anualizada")
# 
# mean(sqrt(12)*sigma(arch_model_dj))

## DJ - GARCH(1,1) ----

garch11_spec_dj <- ugarchspec(mean.model = list(armaOrder=c(0,0), include.mean=T),
                              variance.model = list(model="sGARCH", garchOrder=c(1,1)),
                              distribution.model = "norm")

garch11_model_dj <- ugarchfit(data=diff(log(DJ)), spec=garch11_spec_dj)

round(garch11_model_dj@fit$matcoef, 6)

# Residuos estandarizados
autoplot(ts(as.numeric(residuals(garch11_model_dj, standardize=T)))) +
  labs(title = "Residuos Estandarizados GARCH(1,1) - DJ", x = "Tiempo", y = "Residuo estandarizado")

acf2(ts(residuals(garch11_model_dj, standardize=T)), max.lag=36,
     main="Autocorrelación de los Residuos DJ - GARCH(1,1)")

for(i in seq(1:36)) {
  print(Box.test(residuals(garch11_model_dj, standardize=T),
                 lag = i, type = "Ljung-Box")$p.value)
}

gghistogram(residuals(garch11_model_dj, standardize=T)) +
  labs(title = "Histograma Residuos Estandarizados - DJ (GARCH)",
       x = "Residuo", y = "Frecuencia")

chart.Histogram(residuals(garch11_model_dj, standardize=T),
                methods = c("add.density", "add.normal"),
                main = "Histograma con Densidad - DJ (GARCH)")

JarqueBera.test(residuals(garch11_model_dj, standardize=T))

acf2(ts(residuals(garch11_model_dj, standardize=T)^2), max.lag=36,
     main="Autocorrelación Residuos al Cuadrado DJ - GARCH(1,1)")

for(i in seq(1:36)) {
  print(Box.test(residuals(garch11_model_dj, standardize=T)^2,
                 lag = i, type = "Ljung-Box")$p.value)
}
autoplot(diff(log(DJ))) +
  labs(title = "Retornos Logarítmicos DJ", x = "Tiempo", y = "Δ log(DJ)")

# Volatilidad
autoplot(sigma(garch11_model_dj)) +
  labs(title = "Volatilidad Condicional GARCH(1,1) - DJ", x = "Tiempo", y = "Sigma")

autoplot(sqrt(12)*sigma(garch11_model_dj)) +
  labs(title = "Volatilidad Anualizada GARCH(1,1) - DJ", x = "Tiempo", y = "Sigma anualizada")

mean(sqrt(12)*sigma(garch11_model_dj))

## JP Morgan - GARCH(1,1) ----

garch11_spec_jpm <- ugarchspec(mean.model = list(armaOrder=c(0,0), include.mean=T),
                               variance.model = list(model="sGARCH", garchOrder=c(1,1)),
                               distribution.model = "norm")

garch11_model_jpm <- ugarchfit(data=diff(log(JPM)), spec=garch11_spec_jpm)

round(garch11_model_jpm@fit$matcoef, 6)

autoplot(ts(as.numeric(residuals(garch11_model_jpm, standardize=T)))) +
  labs(title = "Residuos Estandarizados GARCH(1,1) - JP Morgan", x = "Tiempo", y = "Residuo estandarizado")

acf2(ts(residuals(garch11_model_jpm, standardize=T)), max.lag=36,
     main="Autocorrelación de los Residuos JP Morgan - GARCH(1,1)")

for(i in seq(1:36)) {
  print(Box.test(residuals(garch11_model_jpm, standardize=T),
                 lag = i, type = "Ljung-Box")$p.value)
}

gghistogram(residuals(garch11_model_jpm, standardize=T)) +
  labs(title = "Histograma Residuos Estandarizados - JP Morgan (GARCH)",
       x = "Residuo",
       y = "Frecuencia")

chart.Histogram(residuals(garch11_model_jpm, standardize=T),
                methods = c("add.density", "add.normal"),
                main = "Histograma con Densidad - JP Morgan (GARCH)")

JarqueBera.test(residuals(garch11_model_jpm, standardize=T))

acf2(ts(residuals(garch11_model_jpm, standardize=T)^2), max.lag=36,
     main="Autocorrelación Residuos al Cuadrado JP Morgan - GARCH(1,1)")
for(i in seq(1:36)) {
  print(Box.test(residuals(garch11_model_jpm, standardize=T)^2,
                 lag = i, type = "Ljung-Box")$p.value)
}

autoplot(diff(log(JPM))) +
  labs(title = "Retornos Logarítmicos JP Morgan",
       x = "Tiempo",
       y = "Δ log(JPM)")

autoplot(sigma(garch11_model_jpm)) +
  labs(title = "Volatilidad Condicional GARCH(1,1) - JP Morgan",
       x = "Tiempo",
       y = "Sigma")

autoplot(sqrt(12)*sigma(garch11_model_jpm)) +
  labs(title = "Volatilidad Anualizada GARCH(1,1) - JP Morgan",
       x = "Tiempo",
       y = "Sigma anualizada")

mean(sqrt(12)*sigma(garch11_model_jpm))