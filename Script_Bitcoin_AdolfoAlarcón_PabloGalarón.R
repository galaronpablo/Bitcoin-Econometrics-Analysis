# ==============================================================================
# Título: Entrega Grupal Econometría: Dinámica entre Bitcoin, el Nasdaq y la Tasa
#                                 de Interés de la FED: Un Análisis Econométrico.
# Autor:  Adolfo Alarcón Martínez y Pablo Galarón Mateo
# Fecha:  Noviembre 2025
# ==============================================================================

# ==============================================================================
# 1. LIBRERÍAS
# ==============================================================================

library(quantmod)
library(tidyverse)
library(tseries)
library(lmtest)
library(urca)     
library(vars)
library(forecast)
library(AER)
library(stargazer)
library(gridExtra)
library(moments)  
library(dynlm) 
library(car)
library(ggplot2)
library(sandwich)

# ==============================================================================
# 2. CARGA Y PREPARACIÓN DE DATOS
# ==============================================================================

# --- Descargar Bitcoin y NASDAQ (fijando tope 2025-10-31) ---
getSymbols("BTC-USD", src = "yahoo", from = "2015-01-01", to = "2025-10-31")
getSymbols("^IXIC", src = "yahoo", from = "2015-01-01", to = "2025-10-31")

BTC <- `BTC-USD`
NAS <- IXIC

# --- Convertir ambas a frecuencia mensual (último valor de cada mes) ---
btc_monthly <- to.monthly(BTC, indexAt = "lastof", OHLC = FALSE)
nas_monthly <- to.monthly(NAS, indexAt = "lastof", OHLC = FALSE)

# --- Unir ambas series por fecha exacta ---
bitcoin_nasdaq <- merge(btc_monthly, nas_monthly, join = "inner")

# --- Crear dataframe limpio ---
bitcoin_nasdaq <- data.frame(
  date = index(bitcoin_nasdaq),
  btc = as.numeric(bitcoin_nasdaq$BTC.USD.Close),
  nasdaq = as.numeric(bitcoin_nasdaq$IXIC.Close)
)

# --- Verificación inicial ---
head(bitcoin_nasdaq)
tail(bitcoin_nasdaq)
summary(bitcoin_nasdaq)

# --- Comprobación de NAs y duplicados ---
sum(is.na(bitcoin_nasdaq))
any(duplicated(bitcoin_nasdaq$date)) 

# --- Gráfico inicial de la forma temporal ---
plot(bitcoin_nasdaq$date, bitcoin_nasdaq$btc, type="l", col="blue", ylab="BTC / NASDAQ")
lines(bitcoin_nasdaq$date, bitcoin_nasdaq$nasdaq, col="red")
legend("topleft", legend=c("BTC","NASDAQ"), col=c("blue","red"), lty=1)

# ------------------------------------------------------------------------------
# Bloque Adicional 1: Volatilidad
# ------------------------------------------------------------------------------

# Calcular retorno diario logarítmico
btc_returns <- dailyReturn(BTC$`BTC-USD.Close`, type = "log")

# Volatilidad móvil (30 días) anualizada
btc_volatility <- runSD(btc_returns, n = 30) * sqrt(365)  

# Convertir a frecuencia mensual
btc_vol_monthly <- to.monthly(btc_volatility, indexAt = "lastof", OHLC = FALSE)
colnames(btc_vol_monthly) <- "btc_vol"

# Incorporar al dataset principal
bitcoin_nasdaq <- merge(
  bitcoin_nasdaq,
  data.frame(date = index(btc_vol_monthly),
             btc_vol = as.numeric(btc_vol_monthly$btc_vol)),
  by = "date",
  all.x = TRUE
)

# ------------------------------------------------------------------------------
# Bloque Adicional 2: Tasa FED
# ------------------------------------------------------------------------------

# Descargar tasa de fondos federales
getSymbols("FEDFUNDS", src = "FRED", from = "2015-01-01", to = "2025-10-31")

# Convertir a frecuencia mensual
fed_monthly <- to.monthly(FEDFUNDS, indexAt = "lastof", OHLC = FALSE)
colnames(fed_monthly) <- "fed_rate"

# Incorporar al dataset principal
bitcoin_nasdaq <- merge(
  bitcoin_nasdaq,
  data.frame(date = index(fed_monthly),
             fed_rate = as.numeric(fed_monthly$fed_rate)),
  by = "date",
  all.x = TRUE
)

# ------------------------------------------------------------------------------
# Verificación final y creación de objetos ts
# ------------------------------------------------------------------------------

# Verificar estructura final
summary(bitcoin_nasdaq)
head(bitcoin_nasdaq)
tail(bitcoin_nasdaq)

# Graficar todas las series juntas
plot(bitcoin_nasdaq$date, bitcoin_nasdaq$btc, type="l", col="blue", ylab="Valor", main="BTC - NASDAQ - FED Funds")
lines(bitcoin_nasdaq$date, bitcoin_nasdaq$nasdaq, col="red")
lines(bitcoin_nasdaq$date, bitcoin_nasdaq$fed_rate*1000, col="green")  # escalado visual
legend("topleft", legend=c("BTC","NASDAQ","FED Funds (x1000)"), col=c("blue","red","green"), lty=1)

# Crear series temporales (ts)
btc.ts     <- ts(bitcoin_nasdaq$btc,     start = c(2015, 1), frequency = 12)
nasdaq.ts  <- ts(bitcoin_nasdaq$nasdaq,  start = c(2015, 1), frequency = 12)
fed.ts     <- ts(bitcoin_nasdaq$fed_rate, start = c(2015, 1), frequency = 12)
btcvol.ts  <- ts(bitcoin_nasdaq$btc_vol,  start = c(2015, 1), frequency = 12)


# ==============================================================================
# 3. ANÁLISIS EXPLORATORIO INICIAL
# ==============================================================================

# --- Gráfico: Series en Niveles ---
g1 <- ggplot(bitcoin_nasdaq, aes(x=date, y=btc)) + 
  geom_line(color="orange") + theme_minimal() + labs(title="Bitcoin ($)")

g2 <- ggplot(bitcoin_nasdaq, aes(x=date, y=nasdaq)) + 
  geom_line(color="blue") + theme_minimal() + labs(title="Nasdaq (Puntos)")

g3 <- ggplot(bitcoin_nasdaq, aes(x=date, y=fed_rate)) + 
  geom_line(color="darkgreen") + theme_minimal() + labs(title="Tasa FED (%)")

g4 <- ggplot(bitcoin_nasdaq, aes(x=date, y=btc_vol)) + 
  geom_line(color="red") + theme_minimal() + labs(title="Volatilidad Bitcoin (30d)")

grid.arrange(g1, g2, g3, g4, ncol=2)

# --- Gráfico: Comparativa Escala Absoluta ---
g_comparativo <- ggplot(bitcoin_nasdaq, aes(x=date)) +
  geom_line(aes(y=btc, color="Bitcoin (Precio USD)"), size=1) +
  geom_line(aes(y=nasdaq, color="Nasdaq (Puntos)"), size=1) +
  scale_color_manual(values=c("Bitcoin (Precio USD)"="orange", "Nasdaq (Puntos)"="blue")) +
  labs(title = "Comparación: Bitcoin vs Nasdaq", y = "Valor", x = "Fecha", color = "Activo") + 
  theme_minimal() + 
  theme(legend.position = "top")

print(g_comparativo)

# --- Gráficos de Distribución (Histograma + Densidad + Normal) ---
datos_hist <- bitcoin_nasdaq %>%
  mutate(
    d_btc = c(NA, diff(log(btc))),    # Retorno Log Bitcoin
    d_nasdaq = c(NA, diff(log(nasdaq))) # Retorno Log Nasdaq
  ) %>%
  na.omit()

# 1. Gráfico BITCOIN
g_hist_btc <- ggplot(datos_hist, aes(x=d_btc)) + 
  geom_histogram(aes(y=..density..), bins=30, fill="orange", alpha=0.3, color="white") +
  geom_density(aes(color="Densidad Real"), size=1.2) +
  stat_function(fun = dnorm, args = list(mean = mean(datos_hist$d_btc), sd = sd(datos_hist$d_btc)), 
                aes(color="Normal Teórica"), linetype = "dashed", size=1) +
  scale_color_manual(name="Leyenda", values=c("Densidad Real"="darkorange", "Normal Teórica"="black")) +
  labs(title="Distribución Bitcoin vs Normal", x="Retornos Logarítmicos", y="Densidad") + 
  theme_minimal() + theme(legend.position="bottom")

# 2. Gráfico NASDAQ
g_hist_nas <- ggplot(datos_hist, aes(x=d_nasdaq)) + 
  geom_histogram(aes(y=..density..), bins=30, fill="blue", alpha=0.3, color="white") +
  geom_density(aes(color="Densidad Real"), size=1.2) +
  stat_function(fun = dnorm, args = list(mean = mean(datos_hist$d_nasdaq), sd = sd(datos_hist$d_nasdaq)), 
                aes(color="Normal Teórica"), linetype = "dashed", size=1) +
  scale_color_manual(name="Leyenda", values=c("Densidad Real"="darkblue", "Normal Teórica"="black")) +
  labs(title="Distribución Nasdaq vs Normal", x="Retornos Logarítmicos", y="Densidad") + 
  theme_minimal() + theme(legend.position="bottom")

grid.arrange(g_hist_btc, g_hist_nas, ncol=2)

# --- Tabla de Estadísticos Descriptivos ---
df_stats <- bitcoin_nasdaq %>%
  mutate(
    d_btc = c(NA, diff(log(btc))),       
    d_nasdaq = c(NA, diff(log(nasdaq))), 
    FED_RATE = fed_rate,                 
    BTC_VOL = btc_vol                    
  ) %>%
  na.omit()

# Tabla Stargazer
stargazer(df_stats[, c("d_btc", "d_nasdaq", "FED_RATE", "BTC_VOL")], type = "text", 
          title = "Estadísticos Descriptivos (con Volatilidad)", digits = 3)

# Tabla de Asimetría y Curtosis
skew_kurt <- data.frame(
  Variable = c("Bitcoin", "Nasdaq"),
  Skewness = c(skewness(df_stats$d_btc), skewness(df_stats$d_nasdaq)),
  Kurtosis = c(kurtosis(df_stats$d_btc), kurtosis(df_stats$d_nasdaq))
)
print(skew_kurt)


# ==============================================================================
# 4. ESTACIONARIEDAD
# ==============================================================================

# --- Nasdaq ---
ggtsdisplay(nasdaq.ts, main="Nasdaq en niveles")
ggtsdisplay(diff(nasdaq.ts), main="Diferencias del Nasdaq (ΔNasdaq)")
summary(ur.df(nasdaq.ts, type = "trend", selectlags = "AIC"))
kpss.test(as.numeric(nasdaq.ts))

# --- FED Funds ---
ggtsdisplay(fed.ts, main="FED Funds en niveles")
ggtsdisplay(diff(fed.ts), main="Diferencias del FED Funds (ΔFED)")
summary(ur.df(fed.ts, type = "trend", selectlags = "AIC"))
kpss.test(as.numeric(fed.ts))

# --- Bitcoin ---
ggtsdisplay(btc.ts, main="Bitcoin en niveles")
ggtsdisplay(diff(btc.ts), main="Diferencias del Bitcoin (ΔBTC)")
summary(ur.df(btc.ts, type = "trend", selectlags = "AIC"))
kpss.test(as.numeric(btc.ts))

# --- Volatilidad Bitcoin ---
ggtsdisplay(btcvol.ts, main="Volatilidad de Bitcoin en niveles")
ggtsdisplay(diff(btcvol.ts), main="Diferencias de la Volatilidad (ΔBTC_VOL)")
summary(ur.df(btcvol.ts, type = "trend", selectlags = "AIC"))
kpss.test(as.numeric(btcvol.ts), null = "Level")

# --- Número de diferencias requeridas (ndiffs) ---


# ==============================================================================
# 5. DIAGNÓSTICO DEL MODELO Y NORMALIDAD DE RESIDUOS
# ==============================================================================

# Ajuste del modelo lineal base
modelo_residuos <- lm(btc ~ nasdaq + fed_rate + btc_vol, data = bitcoin_nasdaq)
res <- residuals(modelo_residuos)

# Test de Normalidad (Shapiro-Wilk)
shapiro.test(res)

# Test de Homocedasticidad (Breusch-Pagan y White)
bptest(modelo_residuos)
bptest(modelo_residuos, 
       ~ nasdaq + fed_rate + btc_vol + I(nasdaq^2) + I(fed_rate^2) + I(btc_vol^2),
       data = bitcoin_nasdaq)

# Test de Autocorrelación (Durbin-Watson)
dwtest(modelo_residuos)

# Multicolinealidad (VIF)
car::vif(modelo_residuos)


# ==============================================================================
# 6. MODELOS ECONOMÉTRICOS
# ==============================================================================

# ------------------------------------------------------------------------------
# 6.1 Cointegración
# ------------------------------------------------------------------------------
coint_btc <- lm(btc.ts ~ nasdaq.ts + fed.ts + btcvol.ts)
summary(coint_btc)

res_coint <- residuals(coint_btc)

# Test ADF sobre los residuos (Engle-Granger)
adf_res <- ur.df(res_coint, type="none", selectlags="AIC")
summary(adf_res)

# Diagnóstico de autocorrelación en residuos de cointegración
dwtest(coint_btc)
bgtest(coint_btc, order = 1)
bgtest(coint_btc, order = 2)

# ACF y PACF de residuos
acf(res_coint, lag.max = 16, main = "ACF residuos cointegración")
pacf(res_coint, lag.max = 16, main = "PACF residuos cointegración")

# Prueba Ljung–Box
for (i in 1:8) {
  print(Box.test(res_coint, lag = i, type = "Ljung-Box"))
}

# ------------------------------------------------------------------------------
# 6.2 Modelo de Corrección del Error (ECM)
# ------------------------------------------------------------------------------

# Diferencias (variaciones mensuales)
dbtc    <- diff(btc.ts)
dnasdaq <- diff(nasdaq.ts)
dfed    <- diff(fed.ts)
dvol    <- diff(btcvol.ts)

# Rezago del residuo (u_{t-1})
u_lag <- stats::lag(res_coint, -1)

# Data frame ECM
ecm_df <- na.omit(data.frame(
  dbtc    = dbtc,
  dnasdaq = dnasdaq,
  dfed    = dfed,
  dvol    = dvol,
  u_lag   = u_lag[-1]
))

# Estimación del ECM
modelo_ecm <- lm(dbtc ~ dnasdaq + dfed + dvol + u_lag, data = ecm_df)
summary(modelo_ecm)

# Diagnóstico del ECM
dwtest(modelo_ecm)
bgtest(modelo_ecm, order = 1)
bgtest(modelo_ecm, order = 2)
acf(residuals(modelo_ecm), main = "ACF residuos ECM")
pacf(residuals(modelo_ecm), main = "PACF residuos ECM")
checkresiduals(modelo_ecm, test = FALSE)

# Test de Causalidad de Granger
grangertest(dbtc ~ dnasdaq, order = 2)
grangertest(dbtc ~ dfed, order = 2)
grangertest(dbtc ~ dvol, order = 2)


# ==============================================================================
# 7. MODELADO Y PRONÓSTICO (ARIMA / ARIMAX)
# ==============================================================================

# Transformación logarítmica
lbtc.ts <- log(btc.ts)
lnas.ts <- log(nasdaq.ts)

# --- Modelo ARIMA Univariante (d=1 impuesto) ---
arima_btc <- auto.arima(lbtc.ts, d=1)
print("--- Resumen ARIMA Univariante ---")
summary(arima_btc)

forecast_arima <- forecast(arima_btc, h=12)
print(autoplot(forecast_arima) + ggtitle("Pronóstico ARIMA para log(BTC)") + theme_minimal())

# --- Modelo ARIMAX Multivariante ---
# Matriz de regresores actuales
xreg_actual <- cbind(nasdaq = lnas.ts, fed = fed.ts)

arimax_btc <- auto.arima(lbtc.ts, xreg = xreg_actual, d=1)
print("--- Resumen ARIMAX Multivariante ---")
summary(arimax_btc)

# --- Escenario de Predicción (Naive) ---
# Asumimos que Nasdaq y FED se mantienen constantes (último valor)
last_nasdaq <- tail(lnas.ts, 1)
last_fed <- tail(fed.ts, 1)

xreg_future <- cbind(
  nasdaq = rep(last_nasdaq, 12),
  fed = rep(last_fed, 12)
)

forecast_arimax <- forecast(arimax_btc, xreg = xreg_future, h = 12)

print(
  autoplot(forecast_arimax) +
    labs(
      title = "Pronóstico ARIMAX para log(BTC)",
      subtitle = "Proyección condicionada a Nasdaq y FED constantes",
      y = "Log Precio Bitcoin",
      x = "Año"
    ) + theme_minimal()
)


# ==============================================================================
# 8. ENDOGENEIDAD (Variables Instrumentales)
# ==============================================================================

# Transformaciones en diferencias logarítmicas
d_lbtc <- diff(log(btc.ts))
d_lnas <- diff(log(nasdaq.ts))
d_fed  <- diff(fed.ts)
d_vol  <- diff(btcvol.ts)

df_endog <- na.omit(data.frame(d_lbtc, d_lnas, d_fed, d_vol))

# --- Modelo OLS base ---
modelo_ols <- lm(d_lbtc ~ d_lnas + d_fed + d_vol, data = df_endog)
summary(modelo_ols)
bptest(modelo_ols)

# --- Construcción de Instrumentos (Rezagos) ---
df_endog <- df_endog %>%
  mutate(
    d_lnas_l1 = dplyr::lag(d_lnas, 1),   # rezago del Nasdaq
    d_fed_l1  = dplyr::lag(d_fed, 1),    # rezago de la FED
    d_vol_l1  = dplyr::lag(d_vol, 1)     # rezago volatilidad
  )

df_iv <- na.omit(df_endog)

# Correlación de instrumentos con la variable endógena
cor.test(df_endog$d_lnas, df_endog$d_lnas_l1)
cor.test(df_endog$d_lnas, df_endog$d_fed_l1)

# --- Mínimos Cuadrados en 2 Etapas (Manual) ---
etapa1 <- lm(d_lnas ~ d_fed_l1 + d_fed, data = df_iv)
summary(etapa1)
df_iv$d_lnas_hat <- fitted(etapa1)

etapa2_mc2e <- lm(d_lbtc ~ d_lnas_hat + d_fed + d_vol, data = df_iv)
summary(etapa2_mc2e)

# --- Estimación IV correcta con AER::ivreg ---
modelo_iv <- ivreg(
  d_lbtc ~ d_lnas + d_fed + d_vol | d_fed_l1 + d_fed,
  data = df_iv
)
summary(modelo_iv, diagnostics = TRUE)

# Test de homocedasticidad en modelo IV
bptest(modelo_iv)